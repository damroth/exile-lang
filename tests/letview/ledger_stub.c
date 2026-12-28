/* The allocator selfhost-letview and its kin link into every program they run.
   It writes down each block it hands out, with its size, and on a release only
   marks it and paints it: the memory is never given back, so no later block can
   take its address, a second release of the same block is seen for certain - it
   prints so and exits 3 - and a read after the release gives 0xDD in every byte
   and not what the block held.  At exit it prints how many blocks are still
   out. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef void *(*alloc_fn_t)(void *, unsigned long);
typedef void (*free_fn_t)(void *, void *, unsigned long);

struct ex_Allocator {
    void *state;
    alloc_fn_t alloc_fn;
    free_fn_t free_fn;
};

#define LEDGER_MAX 4096
static void *ledger_block[LEDGER_MAX];
static unsigned long ledger_size[LEDGER_MAX];
static int ledger_out[LEDGER_MAX];
static int ledger_n = 0;
static int ledger_armed = 0;

static void ledger_report(void) {
    int k;
    int live = 0;
    for (k = 0; k < ledger_n; k++) { live = live + ledger_out[k]; }
    printf("ledger-live %d\n", live);
}

static void *ledger_alloc(void *state, unsigned long n) {
    void *p;
    (void)state;
    if (!ledger_armed) { ledger_armed = 1; atexit(ledger_report); }
    p = malloc((size_t)(n == 0 ? 1 : n));
    if (p == 0 || ledger_n >= LEDGER_MAX) { printf("ledger exhausted\n"); fflush(stdout); exit(4); }
    ledger_block[ledger_n] = p;
    ledger_size[ledger_n] = n;
    ledger_out[ledger_n] = 1;
    ledger_n = ledger_n + 1;
    return p;
}

static void ledger_free(void *state, void *p, unsigned long n) {
    int k;
    (void)state;
    (void)n;
    if (p == 0) { return; }
    for (k = 0; k < ledger_n; k++) {
        if (ledger_block[k] == p) {
            if (ledger_out[k]) { ledger_out[k] = 0; memset(p, 0xDD, (size_t)ledger_size[k]); return; }
            printf("second free of a block\n");
            fflush(stdout);
            exit(3);
        }
    }
    printf("free of a block never handed out\n");
    fflush(stdout);
    exit(3);
}

struct ex_Allocator make_c_allocator(void) {
    struct ex_Allocator a;
    a.state = 0;
    a.alloc_fn = ledger_alloc;
    a.free_fn = ledger_free;
    return a;
}
