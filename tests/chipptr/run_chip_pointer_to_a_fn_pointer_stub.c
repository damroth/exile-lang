/* The memory the device shares, as the board would hold it when the program reads it. */
static long twice(long x) { return 2 * x; }
static long thrice(long x) { return 3 * x; }
volatile struct { long (*data[2])(long); } FP = { { twice, thrice } };
