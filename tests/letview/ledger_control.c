/* The control of the gates that link the ledger.  It must see a block released
   twice, and a block it took back must read as its pattern: the whole block, by
   the size the ledger wrote down and not the one the release names, and no
   block beside it. */
#include <stdio.h>

typedef void *(*alloc_fn_t)(void *, unsigned long);
typedef void (*free_fn_t)(void *, void *, unsigned long);
struct ex_Allocator { void *state; alloc_fn_t alloc_fn; free_fn_t free_fn; };
struct ex_Allocator make_c_allocator(void);

int main(void) {
    struct ex_Allocator a = make_c_allocator();
    unsigned char *p = (unsigned char *)a.alloc_fn(a.state, 16);
    unsigned char *q = (unsigned char *)a.alloc_fn(a.state, 16);
    int k;
    for (k = 0; k < 16; k++) { p[k] = 1; q[k] = 2; }
    a.free_fn(a.state, p, 1);
    printf("released once\n");
    for (k = 0; k < 16; k++) {
        if (p[k] != 0xDD) { printf("a released block still reads as what it held\n"); return 5; }
        if (q[k] != 2) { printf("a release paints a block still out\n"); return 5; }
    }
    fflush(stdout);
    a.free_fn(a.state, q, 16);
    a.free_fn(a.state, p, 16);
    printf("not reached\n");
    return 0;
}
