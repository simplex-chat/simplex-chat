#include <stdio.h>

extern void haskell_init_nse(void);

int main(void) {
    haskell_init_nse();
    puts("haskell_init_nse returned");
    return 0;
}
