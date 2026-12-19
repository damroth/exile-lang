/* The system calls under lib/std/file.exl: each gives its result, or -1 with
   the system's code in *code. */
#include <fcntl.h>
#include <unistd.h>
#include <errno.h>
#include <sys/stat.h>

int std_file_open(const char *path, int *code) {
    int fd;
    do { fd = open(path, O_RDONLY); } while (fd < 0 && errno == EINTR);
    if (fd < 0) *code = errno;
    return fd;
}

long std_file_read(int fd, unsigned char *buf, unsigned long n, int *code) {
    long r;
    do { r = (long)read(fd, buf, n); } while (r < 0 && errno == EINTR);
    if (r < 0) *code = errno;
    return r;
}

void std_file_close(int fd) { close(fd); }

/* The mode of what path names, a link followed. */
int std_file_mode(const char *path, int *code) {
    struct stat st;
    if (stat(path, &st) != 0) { *code = errno; return -1; }
    return (int)st.st_mode;
}

/* Whether a failed look names nothing there: no such entry, or a directory
   on the way that is not one. */
int std_file_absent(int code) { return code == ENOENT || code == ENOTDIR; }

int std_file_is_file(int mode) { return S_ISREG((mode_t)mode); }

int std_file_is_dir(int mode) { return S_ISDIR((mode_t)mode); }
