/* The memory the device shares, as the board would hold it when the program reads it. */
struct s_node { long v; };
struct s_node n0 = { 40 }, n1 = { 41 };
struct s_q { struct s_node *n; unsigned short k; };
volatile struct s_q QQ = { &n1, 3 };
