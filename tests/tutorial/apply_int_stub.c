/* The C side of the tutorial's function-pointer block (section 17): the
   function it declares, under the name it declares. */
int apply_int(int x, int (*f)(int)) { return f(x); }
