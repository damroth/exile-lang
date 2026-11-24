/* The memory the device shares, as the board would hold it when the program reads it. */
volatile struct { unsigned short data[2]; } CR = { { 3, 4 } };
