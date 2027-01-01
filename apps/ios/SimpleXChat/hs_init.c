//
//  hs_init.c
//  SimpleXChat
//
//  Created by Evgeny on 22/11/2023.
//  Copyright © 2023 SimpleX Chat. All rights reserved.
//

#include <TargetConditionals.h>
#include "hs_init.h"

extern void hs_init_with_rtsopts(int * argc, char **argv[]);

void haskell_init(void) {
    char *argv[] = {
        "simplex",
        "+RTS", // requires `hs_init_with_rtsopts`
        "-A4m", // chunk size for new allocations
        "-kc4k",
        "-xn", // non-moving GC
#if !TARGET_OS_SIMULATOR
        "--return-unused-memory=5",
#endif
        0
    };
    int argc = sizeof(argv) / sizeof(argv[0]) - 1;
    char **pargv = argv;
    hs_init_with_rtsopts(&argc, &pargv);
}

void haskell_init_nse(void) {
    char *argv[] = {
        "simplex",
        "+RTS", // requires `hs_init_with_rtsopts`
        "-A256k", // chunk size for new allocations
        "-kc4k",
        "-H512k", // initial heap size
        "-F0.5", // heap growth triggering GC
        "-Fd0.3", // memory return
        "-c", // compacting garbage collector
#if !TARGET_OS_SIMULATOR
        "--return-unused-memory=0",
#endif
        0
    };
    int argc = sizeof(argv) / sizeof(argv[0]) - 1;
    char **pargv = argv;
    hs_init_with_rtsopts(&argc, &pargv);
}

void haskell_init_se(void) {
    char *argv[] = {
        "simplex",
        "+RTS", // requires `hs_init_with_rtsopts`
        "-A1m", // chunk size for new allocations
        "-kc4k",
        "-H1m", // initial heap size
        "-F0.5", // heap growth triggering GC
        "-Fd1", // memory return
        "-c", // compacting garbage collector
#if !TARGET_OS_SIMULATOR
        "--return-unused-memory=0",
#endif
        0
    };
    int argc = sizeof(argv) / sizeof(argv[0]) - 1;
    char **pargv = argv;
    hs_init_with_rtsopts(&argc, &pargv);
}
