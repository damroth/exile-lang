/* The memory the device shares, as the board would hold it when the program reads it. */
long i0 = 70, i1 = 71;
volatile struct { const long *data[2]; } KP = { { &i0, &i1 } };
