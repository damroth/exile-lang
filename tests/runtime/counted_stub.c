/* tests/runtime/counted_stub.c - the default allocator's two seam functions over
 * libc malloc, counting blocks so the run ends with the balance. It defines the
 * seam itself, so it is linked with `--no-runtime`; beside the driver's runtime
 * file the link meets `sys_alloc` twice (#447). */

#include <stdio.h>
#include <stdlib.h>

static long live_blocks;
static int reported;

static void report_balance(void) {
    printf("alloc-balance %ld\n", live_blocks);
}

void *sys_alloc(void *_state, unsigned long n) {
    (void)_state;
    if (!reported) { reported = 1; atexit(report_balance); }
    live_blocks++;
    return malloc((size_t)n);
}

void sys_free(void *_state, void *p, unsigned long _n) {
    (void)_state;
    (void)_n;
    live_blocks--;
    free(p);
}
