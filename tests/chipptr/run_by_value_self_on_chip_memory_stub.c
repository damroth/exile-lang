struct ex_P { unsigned short x; unsigned short y; };
struct ex_arr2_ex_P { struct ex_P data[2]; };
volatile struct ex_arr2_ex_P CL = { { { 1, 2 }, { 3, 4 } } };
