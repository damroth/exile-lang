/* The memory the device shares, as the board would hold it when the program reads it. */
volatile struct { const char *data[2]; } SS = { { "a", "b" } };
