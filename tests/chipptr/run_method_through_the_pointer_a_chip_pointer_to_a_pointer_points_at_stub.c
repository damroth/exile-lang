/* The memory the device shares, as the board would hold it when the program reads it. */
struct s_node { long v; };
struct s_node n0 = { 40 }, n1 = { 41 };
volatile struct { struct s_node *data[2]; } TABLE = { { &n0, &n1 } };
