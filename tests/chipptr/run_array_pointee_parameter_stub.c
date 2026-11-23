/* The memory the device shares, as the board would hold it when the program reads it. */
struct ex_arr2_u16 { unsigned short data[2]; };
struct ex_arr2_arr2_u16 { struct ex_arr2_u16 data[2]; };
volatile struct ex_arr2_arr2_u16 CA = { { { { 1, 2 } }, { { 3, 4 } } } };
