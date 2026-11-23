/* The memory the device shares, as the board would hold it when the program reads it. */
struct s_node { long v; };
struct s_node n0 = { 40 }, n1 = { 41 };
struct s_q { struct s_node *n; unsigned short k; };
volatile struct { struct s_q data[2]; } CQ = { { { &n0, 1 }, { &n1, 2 } } };
