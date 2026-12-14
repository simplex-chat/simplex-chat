//
//  hs_init.c
//  SimpleXChat
//
//  Created by Evgeny on 22/11/2023.
//  Copyright © 2023 SimpleX Chat. All rights reserved.
//

#include "hs_init.h"
#include <dlfcn.h>
#include <mach-o/loader.h>
#include <mach/mach.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>

extern void hs_init_with_rtsopts(int * argc, char **argv[]);

__attribute__((weak)) bool rtsSupportsKeepCAFs(void) { return false; }

typedef struct {
    double dirty;
    double resident;
} data_pages;

static const data_pages pages_failed = {-1, -1};

static data_pages core_data_pages(void) {
    Dl_info info;
    if (!dladdr((void *)hs_init_with_rtsopts, &info)) return pages_failed;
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
    if (!data) return pages_failed;
    size_t page = (size_t)getpagesize(), pages = (data->vmsize + page - 1) / page, modified = 0, resident = 0;
    char *vec = calloc(pages, 1);
    if (!vec) return pages_failed;
    int measured = mincore((void *)(uintptr_t)(data->vmaddr + slide), data->vmsize, vec) == 0;
    for (size_t i = 0; measured && i < pages; i++) {
        if (vec[i] & MINCORE_MODIFIED) modified++;
        if (vec[i] & MINCORE_INCORE) resident++;
    }
    free(vec);
    if (!measured) return pages_failed;
    return (data_pages){(double)(modified * page) / (1024 * 1024), (double)(resident * page) / (1024 * 1024)};
}

static double footprint_mib(int peak) {
    task_vm_info_data_t vm;
    mach_msg_type_number_t n = TASK_VM_INFO_COUNT;
    if (task_info(mach_task_self(), TASK_VM_INFO, (task_info_t)&vm, &n) != KERN_SUCCESS) return -1;
    return (double)(peak ? vm.ledger_phys_footprint_peak : vm.phys_footprint) / (1024 * 1024);
}

static const char *mib(char text[16], double value) {
    if (value < 0) return "failed";
    snprintf(text, 16, "%.2f", value);
    return text;
}

static int started = 0, keep_cafs = 0;
static data_pages launch_pages;
static double launch_footprint;

void nse_memory_note(char *buf, int size) {
    char t[7][16];
    if (!started) {
        snprintf(buf, size, "core not started in this process; footprint %s MiB, peak %s", mib(t[0], footprint_mib(0)), mib(t[1], footprint_mib(1)));
        return;
    }
    data_pages now = core_data_pages();
    snprintf(buf, size, "core __DATA: dirty %s of %s MiB resident at start, %s of %s now; footprint %s MiB at start, %s now, peak %s; --keep-cafs %s",
             mib(t[0], launch_pages.dirty), mib(t[1], launch_pages.resident), mib(t[2], now.dirty), mib(t[3], now.resident),
             mib(t[4], launch_footprint), mib(t[5], footprint_mib(0)), mib(t[6], footprint_mib(1)), keep_cafs ? "on" : "off");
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
    launch_pages = core_data_pages();
    launch_footprint = footprint_mib(0);
    started = 1;
    if (__builtin_available(iOS 16, *)) {
        if (rtsSupportsKeepCAFs()) {
            argv[argc++] = "--keep-cafs";
            keep_cafs = 1;
        }
    }
    char **pargv = argv;
    hs_init_with_rtsopts(&argc, &pargv);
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
