/* The memory the device shares, as the board would hold it when the program reads it. */
struct ex_arr4_u16 { unsigned short data[4]; };
volatile struct ex_arr4_u16 M = { { 11, 22, 33, 44 } };
