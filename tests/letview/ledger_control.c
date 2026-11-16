/* selfhost-letview's control: the ledger must see a block released twice. */
#include <stdio.h>

typedef void *(*alloc_fn_t)(void *, unsigned long);
typedef void (*free_fn_t)(void *, void *, unsigned long);
struct ex_Allocator { void *state; alloc_fn_t alloc_fn; free_fn_t free_fn; };
struct ex_Allocator make_c_allocator(void);

int main(void) {
    struct ex_Allocator a = make_c_allocator();
    void *p = a.alloc_fn(a.state, 16);
    void *q = a.alloc_fn(a.state, 16);
    a.free_fn(a.state, p, 16);
    printf("released once\n");
    fflush(stdout);
    a.free_fn(a.state, q, 16);
    a.free_fn(a.state, p, 16);
    printf("not reached\n");
    return 0;
}
