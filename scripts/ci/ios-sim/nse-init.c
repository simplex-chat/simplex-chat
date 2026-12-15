#include <stdbool.h>
#include <stdio.h>

extern void haskell_init_nse(void);
extern void nse_memory_note(char *buf, int size);
extern bool keepCAFs;

int main(void) {
    haskell_init_nse();
    printf("haskell_init_nse returned, keepCAFs %d\n", keepCAFs);
    char note[1024];
    nse_memory_note(note, sizeof(note));
    printf("%s\n", note);
    return 0;
}
