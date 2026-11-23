/* The memory the device shares, as the board would hold it when the program reads it. */
struct ex_P { unsigned short x; unsigned short y; };
volatile struct ex_P CL = { 5, 6 };
