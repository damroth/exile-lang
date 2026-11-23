/* The memory the device shares, as the board would hold it when the program reads it. */
struct s_p { unsigned short x; unsigned short y; };
struct s_p p0 = { 5, 6 }, p1 = { 5, 6 };
volatile struct { struct s_p *data[2]; } TP = { { &p0, &p1 } };
