//
//  hs_init.h
//  SimpleXChat
//
//  Created by Evgeny on 22/11/2023.
//  Copyright © 2023 SimpleX Chat. All rights reserved.
//

#ifndef hs_init_h
#define hs_init_h

void haskell_init(void);

void haskell_init_nse(void);

void haskell_init_se(void);

void nse_memory_mark(const char *name);

void nse_memory_note(char *buf, int size);

#endif /* hs_init_h */
