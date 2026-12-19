/* std_shim.c - for tests/std: a library preloaded under a fixture's program
   (LD_PRELOAD), so that the library's own writes and reads meet what a
   command line cannot bring about on demand. Its `write` to fd 1 and 2 is
   interrupted (EINTR) every other call and takes at most 3 bytes; its `read`
   of a descriptor above 2 is interrupted every other call and gives at most 5
   bytes, and with STD_SHIM_READ_EIO set every read after the first that gave
   bytes fails with EIO. With STD_SHIM_DENY set, `open` and `stat` of the path
   it names are refused (EACCES), as they are for a user without the right -
   the gate may run as root, whom a mode does not stop. C's stdio writes by
   an inner call of its own, so `print` and `println` do not come through
   here. Built by a fixture's `// run:` line into `$T/x`. */
#define _GNU_SOURCE
#include <unistd.h>
#include <errno.h>
#include <stdlib.h>
#include <string.h>
#include <stdarg.h>
#include <fcntl.h>
#include <sys/stat.h>
#include <sys/syscall.h>

static int writes = 0, reads = 0, reads_with_bytes = 0;

ssize_t write(int fd, const void *buf, size_t n) {
    if (fd == 1 || fd == 2) {
        if (writes++ % 2 == 0) { errno = EINTR; return -1; }
        if (n > 3) n = 3;
    }
    return syscall(SYS_write, fd, buf, n);
}

ssize_t read(int fd, void *buf, size_t n) {
    if (fd > 2) {
        if (reads++ % 2 == 0) { errno = EINTR; return -1; }
        if (getenv("STD_SHIM_READ_EIO") && reads_with_bytes > 0) { errno = EIO; return -1; }
        if (n > 5) n = 5;
        reads_with_bytes++;
    }
    return syscall(SYS_read, fd, buf, n);
}

static int denied(const char *p) {
    const char *d = getenv("STD_SHIM_DENY");
    return d != 0 && strcmp(p, d) == 0;
}

int open(const char *p, int flags, ...) {
    mode_t m = 0;
    if (flags & O_CREAT) { va_list ap; va_start(ap, flags); m = (mode_t)va_arg(ap, int); va_end(ap); }
    if (denied(p)) { errno = EACCES; return -1; }
    return syscall(SYS_openat, AT_FDCWD, p, flags, m);
}

int stat(const char *p, struct stat *st) {
    if (denied(p)) { errno = EACCES; return -1; }
    return fstatat(AT_FDCWD, p, st, 0);
}
