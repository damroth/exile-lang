/* The memory the device shares, as the board would hold it when the program reads it. */
enum ex_E_tag { ex_E_A, ex_E_B };
struct ex_E { enum ex_E_tag tag; };
struct ex_arr2_ex_E { struct ex_E data[2]; };
volatile struct ex_arr2_ex_E CE = { { { ex_E_A }, { ex_E_B } } };
