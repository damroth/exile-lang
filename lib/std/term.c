/* The write under lib/std/term.exl. */
#include <stdio.h>
#include <unistd.h>
#include <errno.h>

/* One write of at most n bytes of buf to fd, after what C's stdio holds for
   stdout: the count written, or -1 with the system's code in *code. A write a
   signal interrupted before it wrote anything is made again. */
long std_term_write(int fd, const unsigned char *buf, unsigned long n, int *code) {
    long r;
    fflush(stdout);
    do { r = (long)write(fd, buf, n); } while (r < 0 && errno == EINTR);
    if (r < 0) *code = errno;
    return r;
}
