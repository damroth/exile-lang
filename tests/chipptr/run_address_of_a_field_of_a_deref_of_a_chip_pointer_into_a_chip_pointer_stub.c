/* The memory the device shares, as the board would hold it when the program reads it. */
struct ex_P { unsigned short x; unsigned short y; };
struct ex_arr4_u16 { unsigned short data[4]; };
struct ex_arr2_ex_P { struct ex_P data[2]; };
struct ex_arr2_u16 { unsigned short data[2]; };
struct ex_arr2_arr2_u16 { struct ex_arr2_u16 data[2]; };
volatile struct ex_arr4_u16 M = { { 11, 22, 33, 44 } };
volatile struct ex_arr2_ex_P CL = { { { 5, 6 }, { 7, 8 } } };
volatile struct ex_P ONE = { 9, 10 };
volatile struct ex_arr2_arr2_u16 CA = { { { { 1, 2 } }, { { 3, 4 } } } };
