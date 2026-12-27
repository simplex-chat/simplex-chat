#include <stdbool.h>
#include <stdio.h>

extern void haskell_init_nse(void);
extern bool keepCAFs;

int main(void) {
    haskell_init_nse();
    printf("haskell_init_nse returned, keepCAFs %d\n", keepCAFs);
    return 0;
}
