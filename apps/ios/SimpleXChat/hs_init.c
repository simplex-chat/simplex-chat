//
//  hs_init.c
//  SimpleXChat
//
//  Created by Evgeny on 22/11/2023.
//  Copyright © 2023 SimpleX Chat. All rights reserved.
//

#include "hs_init.h"
#include <stdint.h>
#include <stdio.h>
#include <sys/sysctl.h>

extern void hs_init_with_rtsopts(int * argc, char **argv[]);

static void heap_reserve_opt(char *opt, size_t len) {
    uint64_t mem = 0;
    size_t size = sizeof(mem);
    if (sysctlbyname("hw.memsize", &mem, &size, NULL, 0) != 0 || mem == 0) mem = 4ULL << 30;
    snprintf(opt, len, "-xr%lluM", (unsigned long long) (mem / 2 >> 20));
}

void haskell_init(void) {
    char xr[32];
    heap_reserve_opt(xr, sizeof(xr));
    int argc = 6;
    char *argv[] = {
        "simplex",
        "+RTS", // requires `hs_init_with_rtsopts`
        "-A64m", // chunk size for new allocations
        "-H64m", // initial heap size
        "-xn", // non-moving GC
        xr,
        0
    };
    char **pargv = argv;
    hs_init_with_rtsopts(&argc, &pargv);
}

void haskell_init_nse(void) {
    char xr[32];
    heap_reserve_opt(xr, sizeof(xr));
    int argc = 8;
    char *argv[] = {
        "simplex",
        "+RTS", // requires `hs_init_with_rtsopts`
        "-A256k", // chunk size for new allocations
        "-H512k", // initial heap size
        "-F0.5", // heap growth triggering GC
        "-Fd0.3", // memory return
        "-c", // compacting garbage collector
        xr,
        0
    };
    char **pargv = argv;
    hs_init_with_rtsopts(&argc, &pargv);
}

void haskell_init_se(void) {
    char xr[32];
    heap_reserve_opt(xr, sizeof(xr));
    int argc = 8;
    char *argv[] = {
        "simplex",
        "+RTS", // requires `hs_init_with_rtsopts`
        "-A1m", // chunk size for new allocations
        "-H1m", // initial heap size
        "-F0.5", // heap growth triggering GC
        "-Fd1", // memory return
        "-c", // compacting garbage collector
        xr,
        0
    };
    char **pargv = argv;
    hs_init_with_rtsopts(&argc, &pargv);
}
