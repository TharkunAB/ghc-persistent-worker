#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/un.h>
#include <unistd.h>

/* Create, bind, and listen on an AF_UNIX stream socket. */
int cw_unix_listen(const char *path, int backlog) {
    struct sockaddr_un addr;
    size_t len = strlen(path);
    if (len == 0 || len >= sizeof(addr.sun_path)) {
        errno = ENAMETOOLONG;
        return -1;
    }

    int fd = socket(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0);
    if (fd < 0) {
        return -1;
    }

    unlink(path);

    memset(&addr, 0, sizeof(addr));
    addr.sun_family = AF_UNIX;
    memcpy(addr.sun_path, path, len + 1);

    if (bind(fd, (struct sockaddr *)&addr, sizeof(addr)) < 0) {
        int saved = errno;
        close(fd);
        errno = saved;
        return -1;
    }

    chmod(path, 0600);

    if (listen(fd, backlog) < 0) {
        int saved = errno;
        close(fd);
        unlink(path);
        errno = saved;
        return -1;
    }

    return fd;
}

/* Accept one client connection with FD_CLOEXEC set. */
int cw_unix_accept(int listen_fd) {
    for (;;) {
#ifdef __linux__
        int client_fd = accept4(listen_fd, NULL, NULL, SOCK_CLOEXEC);
#else
        int client_fd = accept(listen_fd, NULL, NULL);
        if (client_fd >= 0) {
            int flags = fcntl(client_fd, F_GETFD);
            if (flags >= 0) {
                fcntl(client_fd, F_SETFD, flags | FD_CLOEXEC);
            }
        }
#endif
        if (client_fd < 0 && errno == EINTR) {
            continue;
        }
        return client_fd;
    }
}

/* Close a file descriptor. */
int cw_close_fd(int fd) {
    return close(fd);
}

/* Read exactly len bytes. Returns 0 on success, 1 on clean EOF at byte 0, -1 on error. */
int cw_read_exact(int fd, uint8_t *buf, size_t len) {
    size_t off = 0;
    while (off < len) {
        ssize_t n = read(fd, buf + off, len - off);
        if (n < 0) {
            if (errno == EINTR) {
                continue;
            }
            return -1;
        }
        if (n == 0) {
            return (off == 0) ? 1 : -1;
        }
        off += (size_t)n;
    }
    return 0;
}

/* Write all len bytes without raising SIGPIPE. Returns 0 on success, -1 on error. */
int cw_write_all(int fd, const uint8_t *buf, size_t len) {
    size_t off = 0;
    while (off < len) {
#ifdef MSG_NOSIGNAL
        ssize_t n = send(fd, buf + off, len - off, MSG_NOSIGNAL);
#else
        ssize_t n = write(fd, buf + off, len - off);
#endif
        if (n < 0) {
            if (errno == EINTR) {
                continue;
            }
            return -1;
        }
        if (n == 0) {
            return -1;
        }
        off += (size_t)n;
    }
    return 0;
}

/* Create an anonymous in-memory file descriptor on Linux. */
int cw_memfd_create(void) {
#ifdef __linux__
    return memfd_create("ghc_cli_worker", MFD_CLOEXEC);
#else
    errno = ENOSYS;
    return -1;
#endif
}

/* Return byte length of a seekable fd from offset 0 to end. */
ssize_t cw_fd_size(int fd) {
    struct stat st;
    if (fstat(fd, &st) < 0) {
        return -1;
    }
    return (ssize_t)st.st_size;
}

/* Read exact len bytes from offset 0 of a seekable fd using pread. */
int cw_pread_all(int fd, uint8_t *buf, size_t len) {
    size_t off = 0;
    while (off < len) {
        ssize_t n = pread(fd, buf + off, len - off, (off_t)off);
        if (n < 0) {
            if (errno == EINTR) {
                continue;
            }
            return -1;
        }
        if (n == 0) {
            break;
        }
        off += (size_t)n;
    }
    return (off == len) ? 0 : -1;
}
