/* The memory the device shares, as the board would hold it when the program reads it. */
struct m__Q { unsigned short a; unsigned short b; };
struct ex_arr2_m__Q { struct m__Q data[2]; };
volatile struct ex_arr2_m__Q CQ = { { { 7, 8 }, { 9, 10 } } };
