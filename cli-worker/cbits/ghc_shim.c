/*
 * ghc-shim: Low-overhead CLI front-end for ghc-worker-daemon.
 *
 * The shim inspects GHC command-line arguments and intercepts only single-file
 * Haskell compile invocations (-c with one .hs/.lhs/.hs-boot/.lhs-boot input).
 * All other invocations execute real_ghc directly via execv.
 */
#define _GNU_SOURCE
#include <ctype.h>
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/file.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/un.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

extern char **environ;

#define MAX_RESPONSE_DEPTH 16

typedef struct {
    char **items;
    size_t len;
    size_t cap;
} StrVec;

static void vec_init(StrVec *v) {
    v->items = NULL;
    v->len = 0;
    v->cap = 0;
}

static void vec_push(StrVec *v, char *s) {
    if (v->len == v->cap) {
        size_t ncap = v->cap ? v->cap * 2 : 64;
        char **nitems = realloc(v->items, ncap * sizeof(char *));
        if (!nitems) {
            perror("ghc-shim: realloc");
            _exit(2);
        }
        v->items = nitems;
        v->cap = ncap;
    }
    v->items[v->len++] = s;
}

static char *xstrdup(const char *s) {
    char *p = strdup(s);
    if (!p) {
        perror("ghc-shim: strdup");
        _exit(2);
    }
    return p;
}

/* Read first line of a companion config file, trimming trailing CR/LF. */
static int read_first_line(const char *path, char *buf, size_t bufsz) {
    FILE *f = fopen(path, "r");
    if (!f) {
        return -1;
    }
    if (!fgets(buf, (int)bufsz, f)) {
        fclose(f);
        return -1;
    }
    fclose(f);
    size_t n = strlen(buf);
    while (n > 0 && (buf[n - 1] == '\n' || buf[n - 1] == '\r')) {
        buf[--n] = '\0';
    }
    return (n > 0) ? 0 : -1;
}

static void resolve_self_exe(const char *argv0, char *out, size_t outsz) {
#ifdef __linux__
    ssize_t n = readlink("/proc/self/exe", out, outsz - 1);
    if (n > 0) {
        out[n] = '\0';
        return;
    }
#endif
    if (realpath(argv0, out)) {
        return;
    }
    snprintf(out, outsz, "%s", argv0);
}

/* Expand @response_file arguments using GHC.ResponseFile quoting rules. */
static int expand_response_file(const char *path, StrVec *out, int depth);

static int expand_args(int argc, char **argv, StrVec *out, int depth) {
    for (int i = 0; i < argc; i++) {
        const char *a = argv[i];
        if (a[0] == '@' && a[1] != '\0') {
            if (depth >= MAX_RESPONSE_DEPTH) {
                return -1;
            }
            if (expand_response_file(a + 1, out, depth + 1) < 0) {
                return -1;
            }
        } else {
            vec_push(out, xstrdup(a));
        }
    }
    return 0;
}

static int expand_response_file(const char *path, StrVec *out, int depth) {
    FILE *f = fopen(path, "rb");
    if (!f) {
        return -1;
    }
    if (fseek(f, 0, SEEK_END) != 0) {
        fclose(f);
        return -1;
    }
    long fsz = ftell(f);
    if (fsz < 0) {
        fclose(f);
        return -1;
    }
    rewind(f);

    char *content = malloc((size_t)fsz + 1);
    if (!content) {
        fclose(f);
        return -1;
    }
    size_t rd = fread(content, 1, (size_t)fsz, f);
    fclose(f);
    content[rd] = '\0';

    char *tok = malloc(rd + 1);
    if (!tok) {
        free(content);
        return -1;
    }

    size_t i = 0;
    while (i < rd) {
        while (i < rd && isspace((unsigned char)content[i])) {
            i++;
        }
        if (i >= rd) {
            break;
        }
        size_t tlen = 0;
        int quote = 0;
        while (i < rd) {
            char c = content[i];
            if (quote) {
                if (c == '\\' && i + 1 < rd) {
                    tok[tlen++] = content[++i];
                } else if (c == quote) {
                    quote = 0;
                } else {
                    tok[tlen++] = c;
                }
                i++;
            } else {
                if (isspace((unsigned char)c)) {
                    break;
                }
                if (c == '\'' || c == '"') {
                    quote = c;
                    i++;
                } else if (c == '\\' && i + 1 < rd) {
                    tok[tlen++] = content[++i];
                    i++;
                } else {
                    tok[tlen++] = c;
                    i++;
                }
            }
        }
        tok[tlen] = '\0';
        if (tok[0] == '@' && tok[1] != '\0') {
            if (depth >= MAX_RESPONSE_DEPTH ||
                expand_response_file(tok + 1, out, depth + 1) < 0) {
                free(tok);
                free(content);
                return -1;
            }
        } else {
            vec_push(out, xstrdup(tok));
        }
    }

    free(tok);
    free(content);
    return 0;
}

static int has_suffix(const char *s, const char *suf) {
    size_t slen = strlen(s);
    size_t ulen = strlen(suf);
    return slen >= ulen && strcmp(s + slen - ulen, suf) == 0;
}

static int is_haskell_source(const char *s) {
    return has_suffix(s, ".hs") ||
           has_suffix(s, ".lhs") ||
           has_suffix(s, ".hs-boot") ||
           has_suffix(s, ".lhs-boot");
}

/* Exact table of GHC flags that consume a separate following argument token. */
static int flag_takes_separate_arg(const char *arg) {
    static const char *const sep_flags[] = {
        "-o", "-dyno", "-ohi", "-dynohi",
        "-odir", "-hidir", "-hiedir", "-gbcdir", "-stubdir", "-dumpdir",
        "-tmpdir", "-outputdir", "-hpcdir",
        "-osuf", "-dynosuf", "-hcsuf", "-hisuf", "-dynhisuf", "-hiesuf", "-gbcsuf",
        "-ddump-file-prefix",
        "-package", "-package-id", "-package-db", "-package-conf",
        "-package-env", "-package-name", "-this-unit-id", "-this-package-name",
        "-unit-id", "-base-unit-id", "-this-component-id", "-instantiated-with",
        "-hide-package", "-ignore-package", "-trust", "-distrust", "-syslib",
        "-plugin-package", "-plugin-package-id",
        "-hidden-module", "-reexported-module", "-working-dir",
        "-main-is", "-fplugin", "-fplugin-opt", "-fplugin-library", "-ffrontend-opt",
        "-drule-check", "-dunfolding-report-prefix",
        "-pgmL", "-pgmP", "-pgmJSP", "-pgmCmmP", "-pgmF", "-pgmc", "-pgmcxx",
        "-pgms", "-pgma", "-pgml", "-pgmlm", "-pgmdll", "-pgmi", "-pgmwindres",
        "-pgmlibtool", "-pgmar", "-pgmotool", "-pgminstall_name_tool", "-pgmranlib",
        "-pgmlo", "-pgmlc", "-pgmlas",
        "-optL", "-optP", "-optJSP", "-optCmmP", "-optF", "-optc", "-optcxx",
        "-opta", "-optl", "-optlm", "-opti", "-optwindres",
        "-optlo", "-optlc", "-optlas",
        "-dep-suffix", "-dep-makefile", "-exclude-module",
        "-dynload", "-dylib-install-name",
        "-framework", "-framework-path", "-l", "-H", "-jsem",
        "-with-rtsopts", "-ghcversion-file", "-haddock-opts",
        "-ghci-script", "-interactive-print", "-fghci-browser-host",
        "-fghci-browser-assets-dir", "-fghci-browser-puppeteer-launch-opts",
        "-fghci-browser-playwright-browser-type",
        "-fghci-browser-playwright-launch-opts",
        "-fprof-caller-cc-filters",
        NULL
    };
    for (size_t i = 0; sep_flags[i] != NULL; i++) {
        if (strcmp(arg, sep_flags[i]) == 0) {
            return 1;
        }
    }
    return 0;
}

static int is_forbidden_flag(const char *arg) {
    if (strcmp(arg, "--make") == 0 ||
        strcmp(arg, "--interactive") == 0 ||
        strcmp(arg, "--run") == 0 ||
        strcmp(arg, "-e") == 0 ||
        strcmp(arg, "-M") == 0 ||
        strcmp(arg, "-E") == 0 ||
        strcmp(arg, "-C") == 0 ||
        strcmp(arg, "-S") == 0 ||
        strcmp(arg, "-V") == 0 ||
        strcmp(arg, "-?") == 0 ||
        strcmp(arg, "--help") == 0 ||
        strcmp(arg, "--version") == 0 ||
        strcmp(arg, "--numeric-version") == 0 ||
        strcmp(arg, "--info") == 0 ||
        strcmp(arg, "--show-iface") == 0 ||
        strcmp(arg, "--show-byte-code") == 0 ||
        strcmp(arg, "--show-options") == 0 ||
        strcmp(arg, "--show-packages") == 0 ||
        strcmp(arg, "--abi-hash") == 0 ||
        strcmp(arg, "--frontend") == 0 ||
        strcmp(arg, "--backpack") == 0 ||
        strcmp(arg, "-fexternal-interpreter") == 0 ||
        strcmp(arg, "-unit") == 0 ||
        strcmp(arg, "-x") == 0 ||
        strncmp(arg, "--print-", 8) == 0 ||
        strncmp(arg, "--supported-", 12) == 0 ||
        strncmp(arg, "--show-", 7) == 0 ||
        strncmp(arg, "-dinitial-unique", 16) == 0 ||
        strncmp(arg, "-dunique-increment", 18) == 0) {
        return 1;
    }
    return 0;
}

/* 128-bit FNV-1a / SplitMix64 hash state for collision-free socket keys. */
typedef struct {
    uint64_t h1;
    uint64_t h2;
} Hash128;

static void hash_init(Hash128 *h) {
    h->h1 = 0xcbf29ce484222325ULL;
    h->h2 = 0x84222325cbf29ce4ULL;
}

static uint64_t mix64(uint64_t z) {
    z = (z ^ (z >> 30)) * 0xbf58476d1ce4e5b9ULL;
    z = (z ^ (z >> 27)) * 0x94d049bb133111ebULL;
    return z ^ (z >> 31);
}

static void hash_bytes(Hash128 *h, const void *data, size_t len) {
    const uint8_t *p = (const uint8_t *)data;
    for (size_t i = 0; i < len; i++) {
        h->h1 ^= p[i];
        h->h1 *= 0x100000001b3ULL;
        h->h2 ^= (uint64_t)p[i] + 0x9e3779b97f4a7c15ULL + (h->h2 << 6) + (h->h2 >> 2);
    }
    h->h2 = mix64(h->h2 ^ h->h1);
}

static void hash_str(Hash128 *h, const char *s) {
    hash_bytes(h, s, strlen(s) + 1);
}

static void hash_u64(Hash128 *h, uint64_t v) {
    hash_bytes(h, &v, sizeof(v));
}

static void hash_file_stat(Hash128 *h, const char *path) {
    struct stat st;
    if (stat(path, &st) == 0) {
        hash_u64(h, (uint64_t)st.st_mtime);
#ifdef __linux__
        hash_u64(h, (uint64_t)st.st_mtim.tv_nsec);
#endif
        hash_u64(h, (uint64_t)st.st_size);
    } else {
        hash_u64(h, 0xffffffffffffffffULL);
    }
}

static int cmp_strptr(const void *a, const void *b) {
    const char *sa = *(const char *const *)a;
    const char *sb = *(const char *const *)b;
    return strcmp(sa, sb);
}

/* Query `real_ghc --print-libdir` only if neither -B nor .libdir was set. */
static int query_libdir_from_ghc(const char *real_ghc, char *out, size_t outsz) {
    int pipefd[2];
    if (pipe(pipefd) < 0) {
        return -1;
    }
    pid_t pid = fork();
    if (pid < 0) {
        close(pipefd[0]);
        close(pipefd[1]);
        return -1;
    }
    if (pid == 0) {
        close(pipefd[0]);
        dup2(pipefd[1], STDOUT_FILENO);
        close(pipefd[1]);
        int devnull = open("/dev/null", O_WRONLY);
        if (devnull >= 0) {
            dup2(devnull, STDERR_FILENO);
            close(devnull);
        }
        char *const args[] = {(char *)real_ghc, "--print-libdir", NULL};
        execv(real_ghc, args);
        _exit(127);
    }
    close(pipefd[1]);
    size_t off = 0;
    while (off + 1 < outsz) {
        ssize_t n = read(pipefd[0], out + off, outsz - 1 - off);
        if (n <= 0) {
            break;
        }
        off += (size_t)n;
    }
    close(pipefd[0]);
    out[off] = '\0';
    int status = 0;
    waitpid(pid, &status, 0);
    if (!WIFEXITED(status) || WEXITSTATUS(status) != 0) {
        return -1;
    }
    while (off > 0 && (out[off - 1] == '\n' || out[off - 1] == '\r')) {
        out[--off] = '\0';
    }
    return (off > 0) ? 0 : -1;
}

static int connect_unix(const char *sock_path) {
    struct sockaddr_un addr;
    size_t len = strlen(sock_path);
    if (len == 0 || len >= sizeof(addr.sun_path)) {
        return -1;
    }
    int fd = socket(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0);
    if (fd < 0) {
        return -1;
    }
    memset(&addr, 0, sizeof(addr));
    addr.sun_family = AF_UNIX;
    memcpy(addr.sun_path, sock_path, len + 1);
    if (connect(fd, (struct sockaddr *)&addr, sizeof(addr)) < 0) {
        close(fd);
        return -1;
    }
    return fd;
}

static int connect_or_spawn_daemon(
    const char *sock_dir,
    const char *sock_path,
    const char *daemon_bin,
    const char *topdir,
    const char *idle_timeout
) {
    int fd = connect_unix(sock_path);
    if (fd >= 0) {
        return fd;
    }

    mkdir(sock_dir, 0700);

    char lock_path[PATH_MAX + 96];
    snprintf(lock_path, sizeof(lock_path), "%s.lock", sock_path);
    int lock_fd = open(lock_path, O_CREAT | O_RDWR | O_CLOEXEC, 0600);
    if (lock_fd < 0) {
        return -1;
    }
    if (flock(lock_fd, LOCK_EX) < 0) {
        close(lock_fd);
        return -1;
    }

    /* Retry once under lock in case a concurrent shim already started the daemon. */
    fd = connect_unix(sock_path);
    if (fd >= 0) {
        flock(lock_fd, LOCK_UN);
        close(lock_fd);
        return fd;
    }

    char log_path[PATH_MAX + 96];
    snprintf(log_path, sizeof(log_path), "%s.log", sock_path);

    pid_t pid = fork();
    if (pid < 0) {
        flock(lock_fd, LOCK_UN);
        close(lock_fd);
        return -1;
    }
    if (pid == 0) {
        setsid();
        /* Double-fork so the daemon is reparented cleanly to init/subreaper. */
        pid_t pid2 = fork();
        if (pid2 < 0) {
            _exit(127);
        }
        if (pid2 > 0) {
            _exit(0);
        }
        int devnull = open("/dev/null", O_RDONLY);
        if (devnull >= 0) {
            dup2(devnull, STDIN_FILENO);
            close(devnull);
        }
        int logfd = open(log_path, O_CREAT | O_WRONLY | O_APPEND, 0600);
        if (logfd >= 0) {
            dup2(logfd, STDOUT_FILENO);
            dup2(logfd, STDERR_FILENO);
            close(logfd);
        }
        if (chdir("/") != 0) {
            /* Ignore chdir failure in restricted sandboxes. */
        }
        if (topdir && topdir[0] != '\0') {
            char *const dargv[] = {
                (char *)daemon_bin,
                "--socket", (char *)sock_path,
                "--topdir", (char *)topdir,
                "--idle-timeout", (char *)idle_timeout,
                NULL
            };
            execv(daemon_bin, dargv);
        } else {
            char *const dargv[] = {
                (char *)daemon_bin,
                "--socket", (char *)sock_path,
                "--idle-timeout", (char *)idle_timeout,
                NULL
            };
            execv(daemon_bin, dargv);
        }
        _exit(127);
    }

    int status = 0;
    waitpid(pid, &status, 0);

    /* Poll every 2ms up to 10s for the daemon socket to accept connections. */
    struct timespec ts = {.tv_sec = 0, .tv_nsec = 2000000L};
    for (int attempt = 0; attempt < 5000; attempt++) {
        fd = connect_unix(sock_path);
        if (fd >= 0) {
            break;
        }
        nanosleep(&ts, NULL);
    }

    flock(lock_fd, LOCK_UN);
    close(lock_fd);
    return fd;
}

static int write_all_fd(int fd, const void *buf, size_t len) {
    const uint8_t *p = (const uint8_t *)buf;
    size_t off = 0;
    while (off < len) {
        ssize_t n = write(fd, p + off, len - off);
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

static int read_exact_fd(int fd, void *buf, size_t len) {
    uint8_t *p = (uint8_t *)buf;
    size_t off = 0;
    while (off < len) {
        ssize_t n = read(fd, p + off, len - off);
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

static int write_u32_be(int fd, uint32_t v) {
    uint8_t b[4] = {
        (uint8_t)(v >> 24),
        (uint8_t)(v >> 16),
        (uint8_t)(v >> 8),
        (uint8_t)(v)
    };
    return write_all_fd(fd, b, 4);
}

static int read_u32_be(int fd, uint32_t *out) {
    uint8_t b[4];
    if (read_exact_fd(fd, b, 4) < 0) {
        return -1;
    }
    *out = ((uint32_t)b[0] << 24) |
           ((uint32_t)b[1] << 16) |
           ((uint32_t)b[2] << 8)  |
           ((uint32_t)b[3]);
    return 0;
}

static int write_str_frame(int fd, const char *s) {
    size_t len = strlen(s);
    if (write_u32_be(fd, (uint32_t)len) < 0) {
        return -1;
    }
    return (len == 0) ? 0 : write_all_fd(fd, s, len);
}

static int is_relevant_env(const char *entry) {
    static const char *const prefixes[] = {
        "PATH=", "TMPDIR=", "TEMP=", "TMP=", "HOME=",
        "LANG=", "LC_", "TERM=", "TZ=",
        "GHC_", "C_INCLUDE_PATH=", "CPLUS_INCLUDE_PATH=",
        "LIBRARY_PATH=", "LD_LIBRARY_PATH=", "CPATH=",
        "CC=", "CXX=", "NO_COLOR=",
        NULL
    };
    for (size_t i = 0; prefixes[i] != NULL; i++) {
        size_t plen = strlen(prefixes[i]);
        if (strncmp(entry, prefixes[i], plen) == 0) {
            return 1;
        }
    }
    return 0;
}

static void exec_real_ghc(const char *real_ghc, char **argv) {
    argv[0] = (char *)real_ghc;
    execv(real_ghc, argv);
    fprintf(stderr, "ghc-shim: execv(%s) failed: %s\n", real_ghc, strerror(errno));
    _exit(127);
}

int main(int argc, char **argv) {
    signal(SIGPIPE, SIG_IGN);

    char self_exe[PATH_MAX];
    resolve_self_exe(argv[0], self_exe, sizeof(self_exe));

    char real_ghc[PATH_MAX];
    const char *env_real = getenv("GHC_WORKER_REAL_GHC");
    if (env_real && env_real[0] != '\0') {
        snprintf(real_ghc, sizeof(real_ghc), "%s", env_real);
    } else {
        char cfg_path[PATH_MAX + 32];
        snprintf(cfg_path, sizeof(cfg_path), "%s.real-ghc", self_exe);
        if (read_first_line(cfg_path, real_ghc, sizeof(real_ghc)) < 0) {
            fprintf(
                stderr,
                "ghc-shim: missing GHC_WORKER_REAL_GHC or %s\n",
                cfg_path
            );
            return 2;
        }
    }

    char real_ghc_canon[PATH_MAX];
    if (!realpath(real_ghc, real_ghc_canon)) {
        snprintf(real_ghc_canon, sizeof(real_ghc_canon), "%s", real_ghc);
    }
    char self_canon[PATH_MAX];
    if (realpath(self_exe, self_canon) && strcmp(real_ghc_canon, self_canon) == 0) {
        fprintf(stderr, "ghc-shim: real_ghc points to ghc-shim itself (%s)\n", self_canon);
        return 2;
    }

    /* Fast scan: expand @response files only if needed, then classify arguments. */
    StrVec expanded;
    vec_init(&expanded);
    if (expand_args(argc - 1, argv + 1, &expanded, 0) < 0) {
        exec_real_ghc(real_ghc, argv);
    }

    StrVec daemon_args;
    vec_init(&daemon_args);
    StrVec pkg_dbs;
    vec_init(&pkg_dbs);

    int has_minus_c = 0;
    int forbidden = 0;
    int num_inputs = 0;
    const char *single_input = NULL;
    const char *cli_topdir = NULL;
    uint64_t way_mask = 0;
    uint64_t pkg_db_flags_mask = 0;
    int in_rts = 0;

    for (size_t i = 0; i < expanded.len; i++) {
        char *arg = expanded.items[i];

        if (strcmp(arg, "+RTS") == 0) {
            in_rts = 1;
            continue;
        }
        if (in_rts) {
            if (strcmp(arg, "-RTS") == 0) {
                in_rts = 0;
            }
            continue;
        }

        if (strncmp(arg, "-B", 2) == 0 && arg[2] != '\0') {
            cli_topdir = arg + 2;
            continue;
        }

        vec_push(&daemon_args, arg);

        if (strcmp(arg, "-c") == 0) {
            has_minus_c = 1;
            continue;
        }
        if (is_forbidden_flag(arg)) {
            forbidden = 1;
            break;
        }
        if (strcmp(arg, "-prof") == 0) {
            way_mask |= 1ULL;
            continue;
        }
        if (strcmp(arg, "-dynamic") == 0) {
            way_mask |= 2ULL;
            continue;
        }
        if (strcmp(arg, "-static") == 0) {
            way_mask |= 4ULL;
            continue;
        }
        if (strcmp(arg, "-dynamic-too") == 0) {
            way_mask |= 8ULL;
            continue;
        }
        if (strcmp(arg, "-clear-package-db") == 0) {
            pkg_db_flags_mask |= 1ULL;
            continue;
        }
        if (strcmp(arg, "-no-global-package-db") == 0) {
            pkg_db_flags_mask |= 2ULL;
            continue;
        }
        if (strcmp(arg, "-no-user-package-db") == 0) {
            pkg_db_flags_mask |= 4ULL;
            continue;
        }

        if ((strcmp(arg, "-package-db") == 0 || strcmp(arg, "-package-conf") == 0) &&
            i + 1 < expanded.len) {
            char *db = expanded.items[++i];
            vec_push(&daemon_args, db);
            vec_push(&pkg_dbs, db);
            continue;
        }
        if (strncmp(arg, "-package-db=", 12) == 0) {
            vec_push(&pkg_dbs, arg + 12);
            continue;
        }
        if (strncmp(arg, "-package-conf=", 14) == 0) {
            vec_push(&pkg_dbs, arg + 14);
            continue;
        }

        if (flag_takes_separate_arg(arg)) {
            if (i + 1 < expanded.len) {
                vec_push(&daemon_args, expanded.items[++i]);
            }
            continue;
        }

        if (arg[0] == '-') {
            continue;
        }

        num_inputs++;
        single_input = arg;
        if (num_inputs > 1) {
            break;
        }
    }

    if (!has_minus_c || forbidden || num_inputs != 1 || !is_haskell_source(single_input)) {
        exec_real_ghc(real_ghc, argv);
    }

    /* Resolve daemon binary and default libdir. */
    char daemon_bin[PATH_MAX];
    const char *env_daemon = getenv("GHC_WORKER_DAEMON");
    if (env_daemon && env_daemon[0] != '\0') {
        snprintf(daemon_bin, sizeof(daemon_bin), "%s", env_daemon);
    } else {
        char cfg_daemon[PATH_MAX + 32];
        snprintf(cfg_daemon, sizeof(cfg_daemon), "%s.daemon", self_exe);
        if (read_first_line(cfg_daemon, daemon_bin, sizeof(daemon_bin)) < 0) {
            char *slash = strrchr(self_exe, '/');
            if (slash) {
                size_t dlen = (size_t)(slash - self_exe);
                snprintf(
                    daemon_bin,
                    sizeof(daemon_bin),
                    "%.*s/ghc-worker-daemon",
                    (int)dlen,
                    self_exe
                );
            } else {
                snprintf(daemon_bin, sizeof(daemon_bin), "ghc-worker-daemon");
            }
        }
    }

    char libdir_buf[PATH_MAX] = {0};
    const char *effective_topdir = cli_topdir;
    if (!effective_topdir) {
        const char *env_libdir = getenv("GHC_WORKER_LIBDIR");
        if (env_libdir && env_libdir[0] != '\0') {
            effective_topdir = env_libdir;
        } else {
            char cfg_libdir[PATH_MAX + 32];
            snprintf(cfg_libdir, sizeof(cfg_libdir), "%s.libdir", self_exe);
            if (read_first_line(cfg_libdir, libdir_buf, sizeof(libdir_buf)) == 0) {
                effective_topdir = libdir_buf;
            }
        }
    }

    char cwd[PATH_MAX];
    if (!getcwd(cwd, sizeof(cwd))) {
        exec_real_ghc(real_ghc, argv);
    }

    /* Compute deterministic worker socket key. */
    Hash128 h;
    hash_init(&h);
    hash_str(&h, "ghc-cli-worker-v1");
    hash_str(&h, real_ghc_canon);
    hash_file_stat(&h, real_ghc_canon);

    char daemon_canon[PATH_MAX];
    if (!realpath(daemon_bin, daemon_canon)) {
        snprintf(daemon_canon, sizeof(daemon_canon), "%s", daemon_bin);
    }
    hash_str(&h, daemon_canon);
    hash_file_stat(&h, daemon_canon);

    if (effective_topdir && effective_topdir[0] != '\0') {
        hash_str(&h, effective_topdir);
        char global_cache[PATH_MAX + 64];
        snprintf(
            global_cache,
            sizeof(global_cache),
            "%s/package.conf.d/package.cache",
            effective_topdir
        );
        hash_file_stat(&h, global_cache);
    }

    hash_u64(&h, way_mask);
    hash_u64(&h, pkg_db_flags_mask);

    if (pkg_dbs.len > 1) {
        qsort(pkg_dbs.items, pkg_dbs.len, sizeof(char *), cmp_strptr);
    }
    for (size_t i = 0; i < pkg_dbs.len; i++) {
        char db_resolved[PATH_MAX];
        if (!realpath(pkg_dbs.items[i], db_resolved)) {
            snprintf(db_resolved, sizeof(db_resolved), "%s", pkg_dbs.items[i]);
        }
        hash_str(&h, db_resolved);
        char db_cache[PATH_MAX + 32];
        snprintf(db_cache, sizeof(db_cache), "%s/package.cache", db_resolved);
        hash_file_stat(&h, db_cache);
    }

    char sock_dir[PATH_MAX];
    const char *env_sock_dir = getenv("GHC_WORKER_SOCKET_DIR");
    if (env_sock_dir && env_sock_dir[0] != '\0') {
        snprintf(sock_dir, sizeof(sock_dir), "%s", env_sock_dir);
    } else {
        snprintf(sock_dir, sizeof(sock_dir), "/tmp/ghc-cli-worker-%u", (unsigned)geteuid());
    }

    char sock_path[PATH_MAX + 64];
    snprintf(sock_path, sizeof(sock_path), "%s/%016llx%016llx.sock",
             sock_dir,
             (unsigned long long)h.h1,
             (unsigned long long)h.h2);

    const char *idle_timeout = getenv("GHC_WORKER_IDLE_TIMEOUT");
    if (!idle_timeout || idle_timeout[0] == '\0') {
        idle_timeout = "900";
    }

    const char *strict_mode = getenv("GHC_WORKER_STRICT");
    int is_strict = strict_mode && strcmp(strict_mode, "1") == 0;

    /* Populate libdir lazily only if we actually have to spawn a new daemon. */
    int fd = connect_unix(sock_path);
    if (fd < 0) {
        if (!effective_topdir &&
            query_libdir_from_ghc(real_ghc, libdir_buf, sizeof(libdir_buf)) == 0) {
            effective_topdir = libdir_buf;
        }
        fd = connect_or_spawn_daemon(
            sock_dir,
            sock_path,
            daemon_canon,
            effective_topdir,
            idle_timeout
        );
    }

    if (fd < 0) {
        if (is_strict) {
            fprintf(stderr, "ghc-shim: failed to connect/spawn daemon at %s\n", sock_path);
            return 2;
        }
        exec_real_ghc(real_ghc, argv);
    }

    /* Count relevant environment entries. */
    uint32_t env_count = 0;
    for (char **ep = environ; ep && *ep; ep++) {
        if (is_relevant_env(*ep)) {
            env_count++;
        }
    }

    /* Send CompileRequest over the Unix stream socket. */
    int send_err = 0;
    send_err |= write_all_fd(fd, "GHCW", 4);
    send_err |= write_u32_be(fd, 1);
    send_err |= write_str_frame(fd, cwd);
    send_err |= write_u32_be(fd, (uint32_t)daemon_args.len);
    for (size_t i = 0; i < daemon_args.len && !send_err; i++) {
        send_err |= write_str_frame(fd, daemon_args.items[i]);
    }
    send_err |= write_u32_be(fd, env_count);
    for (char **ep = environ; ep && *ep && !send_err; ep++) {
        if (is_relevant_env(*ep)) {
            send_err |= write_str_frame(fd, *ep);
        }
    }

    if (send_err) {
        close(fd);
        if (is_strict) {
            fprintf(stderr, "ghc-shim: failed sending request to daemon\n");
            return 2;
        }
        exec_real_ghc(real_ghc, argv);
    }

    /* Read CompileResponse from the daemon. */
    char rmagic[4];
    uint32_t exit_u32 = 1;
    uint32_t out_len = 0;
    uint32_t err_len = 0;

    if (read_exact_fd(fd, rmagic, 4) < 0 ||
        memcmp(rmagic, "GHCR", 4) != 0 ||
        read_u32_be(fd, &exit_u32) < 0 ||
        read_u32_be(fd, &out_len) < 0) {
        close(fd);
        if (is_strict) {
            fprintf(stderr, "ghc-shim: malformed response header from daemon\n");
            return 2;
        }
        exec_real_ghc(real_ghc, argv);
    }

    if (out_len > 0) {
        uint8_t *obuf = malloc(out_len);
        if (!obuf || read_exact_fd(fd, obuf, out_len) < 0) {
            free(obuf);
            close(fd);
            return 2;
        }
        write_all_fd(STDOUT_FILENO, obuf, out_len);
        free(obuf);
    }

    if (read_u32_be(fd, &err_len) < 0) {
        close(fd);
        return 2;
    }

    if (err_len > 0) {
        uint8_t *ebuf = malloc(err_len);
        if (!ebuf || read_exact_fd(fd, ebuf, err_len) < 0) {
            free(ebuf);
            close(fd);
            return 2;
        }
        write_all_fd(STDERR_FILENO, ebuf, err_len);
        free(ebuf);
    }

    close(fd);
    return (int)(int32_t)exit_u32;
}
