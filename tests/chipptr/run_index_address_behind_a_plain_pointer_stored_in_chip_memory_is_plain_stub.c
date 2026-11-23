/* The memory the device shares, as the board would hold it when the program reads it. */
struct s_a2 { long data[2]; };
struct s_a2 a0 = { { 1, 2 } }, a1 = { { 3, 4 } };
volatile struct { struct s_a2 *data[2]; } AP = { { &a0, &a1 } };
