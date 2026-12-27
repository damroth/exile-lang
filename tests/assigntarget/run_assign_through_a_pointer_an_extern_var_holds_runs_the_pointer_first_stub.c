/* Storage for the extern variables the program assigns through. */
struct ex_Pt { long x; long y; };
struct ex_Hd { struct ex_Pt *p; long n; };
struct ex_arr2_ptr_ex_Pt { struct ex_Pt *data[2]; };
struct ex_Pt *P;
long *N;
struct ex_Hd G;
struct ex_arr2_ptr_ex_Pt PS;
long I;
