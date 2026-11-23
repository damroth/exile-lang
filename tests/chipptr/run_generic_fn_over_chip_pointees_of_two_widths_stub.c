/* The memory the device shares, as the board would hold it when the program reads it. */
struct ex_arr4_u16 { unsigned short data[4]; };
struct ex_arr2_u32 { unsigned long data[2]; };
volatile struct ex_arr4_u16 M = { { 11, 22, 33, 44 } };
volatile struct ex_arr2_u32 N = { { 70000, 80000 } };
