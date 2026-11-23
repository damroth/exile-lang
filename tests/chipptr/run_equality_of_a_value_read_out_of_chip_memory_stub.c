/* The memory the device shares, as the board would hold it when the program reads it. */
struct s_p { unsigned short x; unsigned short y; };
volatile struct { struct s_p data[2]; } CL = { { { 5, 6 }, { 7, 8 } } };
