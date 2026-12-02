/* tests/runtime/dummy/sys_host.c - a stand-in for runtime/sys_host.c with the
 * two seam functions tests/runtime/seam.exl calls, which says at exit that it was
 * the file linked: the cases of tools/runtime_answer.sh tell by it which place
 * the driver took its runtime from (#447). */

#include <stdio.h>
#include <stdlib.h>

static int marked;

static void mark(void) {
    printf("runtime: tests/runtime/dummy\n");
}

void *sys_alloc(void *_state, unsigned long n) {
    (void)_state;
    if (!marked) { marked = 1; atexit(mark); }
    return malloc((size_t)n);
}

void sys_free(void *_state, void *p, unsigned long _n) {
    (void)_state;
    (void)_n;
    free(p);
}
