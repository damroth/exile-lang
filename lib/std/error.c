/* The system's error codes the library names, for lib/std/error.exl: each
   answers whether a code is of one kind. */
#include <errno.h>

int std_error_missing(int code) { return code == ENOENT; }

/* A stream nobody reads any more: the descriptor is closed (EBADF), or the
   pipe's reader is gone and SIGPIPE does not end the program (EPIPE). */
int std_error_closed(int code) { return code == EBADF || code == EPIPE; }

int std_error_denied(int code) { return code == EACCES; }

int std_error_is_dir(int code) { return code == EISDIR; }

int std_error_not_dir(int code) { return code == ENOTDIR; }
