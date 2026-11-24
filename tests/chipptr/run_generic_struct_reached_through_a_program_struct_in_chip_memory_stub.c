/* The memory the device shares, as the board would hold it when the program reads it. */
struct s_h { unsigned short v; unsigned short k; };
volatile struct { struct s_h data[2]; } CH = { { { 5, 1 }, { 6, 2 } } };
