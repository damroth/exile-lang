/* The system calls under lib/std/proc.exl: each gives its result, or -1 with
   the system's code in *code. */
#include <unistd.h>
#include <errno.h>

/* The working directory into buf, its length without the NUL. */
long std_proc_cwd(unsigned char *buf, unsigned long n, int *code) {
    char *p = getcwd((char *)buf, n);
    unsigned long k = 0;
    if (p == 0) { *code = errno; return -1; }
    while (buf[k] != 0) k++;
    return (long)k;
}

/* Whether getcwd failed only because the buffer was too short. */
int std_proc_cwd_short(int code) { return code == ERANGE; }
