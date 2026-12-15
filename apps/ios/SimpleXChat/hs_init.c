//
//  hs_init.c
//  SimpleXChat
//
//  Created by Evgeny on 22/11/2023.
//  Copyright © 2023 SimpleX Chat. All rights reserved.
//

#include "hs_init.h"
#include <dlfcn.h>
#include <mach-o/dyld.h>
#include <mach-o/loader.h>
#include <mach/mach.h>
#include <malloc/malloc.h>
#include <os/lock.h>
#include <os/proc.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>

extern void hs_init_with_rtsopts(int * argc, char **argv[]);

__attribute__((weak)) bool rtsSupportsKeepCAFs(void) { return false; }
__attribute__((weak)) unsigned long mblocks_allocated = 0;
__attribute__((weak)) unsigned long peak_mblocks_allocated = 0;
__attribute__((weak)) int sqlite3_config(int option, ...) { return -1; }
__attribute__((weak)) long long sqlite3_memory_used(void) { return -1; }
__attribute__((weak)) long long sqlite3_memory_highwater(int reset) { return -1; }

static const double MiB = 1024 * 1024;
static const int sqlite_config_memstatus = 9;
static const char mincore_paged_out = 0x20;

typedef struct {
    double dirty;
    double compressed;
} data_pages;

static const data_pages pages_failed = {-1, -1};

typedef struct {
    uintptr_t start;
    size_t size;
} address_range;

static address_range core_data_range(void) {
    Dl_info info;
    if (!dladdr((void *)hs_init_with_rtsopts, &info)) return (address_range){0, 0};
    const struct mach_header_64 *header = info.dli_fbase;
    const struct load_command *cmd = (const struct load_command *)(header + 1);
    const struct segment_command_64 *data = NULL;
    intptr_t slide = 0;
    for (uint32_t i = 0; i < header->ncmds; i++) {
        if (cmd->cmd == LC_SEGMENT_64) {
            const struct segment_command_64 *seg = (const struct segment_command_64 *)cmd;
            if (strcmp(seg->segname, "__TEXT") == 0) slide = (intptr_t)header - (intptr_t)seg->vmaddr;
            if (strcmp(seg->segname, "__DATA") == 0) data = seg;
        }
        cmd = (const struct load_command *)((const char *)cmd + cmd->cmdsize);
    }
    return data ? (address_range){(uintptr_t)(data->vmaddr + slide), data->vmsize} : (address_range){0, 0};
}

static data_pages core_data_pages(void) {
    address_range data = core_data_range();
    if (data.size == 0) return pages_failed;
    size_t page = (size_t)getpagesize(), pages = (data.size + page - 1) / page, modified = 0, paged_out = 0;
    char *vec = calloc(pages, 1);
    if (!vec) return pages_failed;
    int measured = mincore((void *)data.start, data.size, vec) == 0;
    for (size_t i = 0; measured && i < pages; i++) {
        if (vec[i] & MINCORE_MODIFIED) modified++;
        if (vec[i] & mincore_paged_out) paged_out++;
    }
    free(vec);
    if (!measured) return pages_failed;
    return (data_pages){modified * page / MiB, paged_out * page / MiB};
}

static double footprint_mib(int peak) {
    task_vm_info_data_t vm;
    mach_msg_type_number_t n = TASK_VM_INFO_COUNT;
    if (task_info(mach_task_self(), TASK_VM_INFO, (task_info_t)&vm, &n) != KERN_SUCCESS) return -1;
    return (peak ? vm.ledger_phys_footprint_peak : vm.phys_footprint) / MiB;
}

static double limit_mib(double footprint) {
    size_t available = os_proc_available_memory();
    return available == 0 || footprint < 0 ? -1 : footprint + available / MiB;
}

typedef struct {
    double anonymous;
    double core;
    double images;
    double malloc;
    double stack;
    double other;
    double total;
    int other_tags[2];
    double other_sizes[2];
} regions;

static regions region_dirty(void) {
    double by_tag[256] = {0};
    regions r = {0};
    double page = getpagesize() / MiB;
    address_range core = core_data_range();
    vm_address_t address = 0;
    natural_t depth = 0;
    for (;;) {
        vm_size_t size = 0;
        vm_region_submap_info_data_64_t info;
        mach_msg_type_number_t count = VM_REGION_SUBMAP_INFO_COUNT_64;
        if (vm_region_recurse_64(mach_task_self(), &address, &size, &depth, (vm_region_recurse_info_t)&info, &count) != KERN_SUCCESS) break;
        if (info.is_submap) {
            depth++;
            continue;
        }
        double pages = (double)info.pages_dirtied + info.pages_swapped_out - info.pages_reusable;
        double dirty = pages > 0 ? pages * page : 0;
        unsigned int tag = info.user_tag;
        r.total += dirty;
        if (address >= core.start && address < core.start + core.size) r.core += dirty;
        else if (tag == 0 && (depth > 0 || info.share_mode == SM_COW || info.external_pager)) r.images += dirty;
        else if (tag == 0) r.anonymous += dirty;
        else if (tag >= VM_MEMORY_MALLOC && tag <= VM_MEMORY_MALLOC_MEDIUM) r.malloc += dirty;
        else if (tag == VM_MEMORY_STACK) r.stack += dirty;
        else if (tag < 256) by_tag[tag] += dirty;
        address += size;
    }
    for (int tag = 1; tag < 256; tag++) {
        r.other += by_tag[tag];
        if (by_tag[tag] > r.other_sizes[0]) {
            r.other_tags[1] = r.other_tags[0];
            r.other_sizes[1] = r.other_sizes[0];
            r.other_tags[0] = tag;
            r.other_sizes[0] = by_tag[tag];
        } else if (by_tag[tag] > r.other_sizes[1]) {
            r.other_tags[1] = tag;
            r.other_sizes[1] = by_tag[tag];
        }
    }
    return r;
}

static const char *mib(char text[16], double value) {
    if (value < 0) return "failed";
    snprintf(text, 16, "%.2f", value);
    return text;
}

typedef struct {
    char name[8];
    double footprint;
    double core_dirty;
    unsigned long heap;
} memory_mark;

static os_unfair_lock marks_lock = OS_UNFAIR_LOCK_INIT;
static memory_mark marks[12];
static int marks_count = 0, notes_count = 0, keep_cafs = 0, sqlite_memstatus = 0;

void nse_memory_mark(const char *name) {
    memory_mark mark = {.footprint = footprint_mib(0), .core_dirty = core_data_pages().dirty, .heap = mblocks_allocated};
    snprintf(mark.name, sizeof(mark.name), "%s", name);
    os_unfair_lock_lock(&marks_lock);
    int i = 0;
    while (i < marks_count && strcmp(marks[i].name, mark.name) != 0) i++;
    if (i < (int)(sizeof(marks) / sizeof(marks[0]))) {
        marks[i] = mark;
        if (i == marks_count) marks_count++;
    }
    os_unfair_lock_unlock(&marks_lock);
}

__attribute__((constructor)) static void nse_memory_load(void) {
    nse_memory_mark("load");
}

void nse_memory_note(char *buf, int size) {
    char t[12][16];
    double now = footprint_mib(0), peak = footprint_mib(1), limit = limit_mib(now);
    data_pages core = core_data_pages();
    malloc_statistics_t heap;
    malloc_zone_statistics(NULL, &heap);
    long long sqlite_now = sqlite3_memory_used(), sqlite_max = sqlite3_memory_highwater(0);
    regions r = region_dirty();
    int n = snprintf(buf, size,
                     "NSE peak %s MiB, now %s, limit %s\n"
                     "heap %lu (max %lu), malloc %s, sqlite %s (max %s), core %s\n",
                     mib(t[0], peak), mib(t[1], now), limit < 0 ? "none" : mib(t[2], limit),
                     mblocks_allocated, peak_mblocks_allocated, mib(t[3], heap.size_in_use / MiB),
                     sqlite_memstatus ? mib(t[4], sqlite_now / MiB) : "off", sqlite_memstatus ? mib(t[5], sqlite_max / MiB) : "off",
                     mib(t[6], core.dirty));
    os_unfair_lock_lock(&marks_lock);
    int notes = ++notes_count;
    for (int i = 0; i < marks_count && n > 0 && n < size; i++) {
        n += snprintf(buf + n, size - n, "%s%s %s d%s h%lu", i ? ", " : "", marks[i].name,
                      mib(t[0], marks[i].footprint), mib(t[1], marks[i].core_dirty), marks[i].heap);
    }
    os_unfair_lock_unlock(&marks_lock);
    if (n <= 0 || n >= size) return;
    snprintf(buf + n, size - n,
             "\ncore __DATA %s compressed; regions %s: anon %s, core image data %s, other images %s, malloc %s, stack %s, other %s (tag %d %s, tag %d %s)\n"
             "images %u, --keep-cafs %s, notifications %d",
             mib(t[0], core.compressed), mib(t[1], r.total), mib(t[2], r.anonymous), mib(t[3], r.core), mib(t[4], r.images), mib(t[5], r.malloc),
             mib(t[6], r.stack), mib(t[7], r.other), r.other_tags[0], mib(t[8], r.other_sizes[0]), r.other_tags[1], mib(t[9], r.other_sizes[1]),
             _dyld_image_count(), keep_cafs ? "on" : "off", notes);
}

void haskell_init(void) {
    int argc = 5;
    char *argv[] = {
        "simplex",
        "+RTS", // requires `hs_init_with_rtsopts`
        "-A4m", // chunk size for new allocations
        "-kc4k",
        "-xn", // non-moving GC
        0
    };
    char **pargv = argv;
    hs_init_with_rtsopts(&argc, &pargv);
}

void haskell_init_nse(void) {
    int argc = 8;
    char *argv[] = {
        "simplex",
        "+RTS", // requires `hs_init_with_rtsopts`
        "-A256k", // chunk size for new allocations
        "-kc4k",
        "-H512k", // initial heap size
        "-F0.5", // heap growth triggering GC
        "-Fd0.3", // memory return
        "-c", // compacting garbage collector
        0,
        0
    };
    nse_memory_mark("core");
    sqlite_memstatus = sqlite3_config(sqlite_config_memstatus, 1) == 0;
    if (__builtin_available(iOS 16, *)) {
        if (rtsSupportsKeepCAFs()) {
            argv[argc++] = "--keep-cafs";
            keep_cafs = 1;
        }
    }
    char **pargv = argv;
    hs_init_with_rtsopts(&argc, &pargv);
    nse_memory_mark("rts");
}

void haskell_init_se(void) {
    int argc = 8;
    char *argv[] = {
        "simplex",
        "+RTS", // requires `hs_init_with_rtsopts`
        "-A1m", // chunk size for new allocations
        "-kc4k",
        "-H1m", // initial heap size
        "-F0.5", // heap growth triggering GC
        "-Fd1", // memory return
        "-c", // compacting garbage collector
        0
    };
    char **pargv = argv;
    hs_init_with_rtsopts(&argc, &pargv);
}
