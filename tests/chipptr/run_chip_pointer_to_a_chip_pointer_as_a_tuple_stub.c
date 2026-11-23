/* The memory the device shares, as the board would hold it when the program reads it. */
struct s_p { unsigned short x; unsigned short y; };
volatile struct s_p CL[2] = { { 5, 6 }, { 7, 8 } };
volatile struct { volatile struct s_p *data[2]; } CP = { { &CL[0], &CL[1] } };
