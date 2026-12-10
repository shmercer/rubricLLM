#define _POSIX_C_SOURCE 200809L
#ifdef __linux__
#define _GNU_SOURCE
#endif
#include <errno.h>
#include <fcntl.h>
#include <inttypes.h>
#include <poll.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

#if defined(__linux__) && defined(__has_include)
#if __has_include(<linux/magic.h>) && __has_include(<sys/vfs.h>)
#include <linux/magic.h>
#include <sys/vfs.h>
#if defined(EXT4_SUPER_MAGIC) && defined(O_DIRECTORY) && defined(O_CLOEXEC) && defined(O_NOFOLLOW)
#define RUBRICLLM_RECEIPT_SYNC 1
#endif
#endif
#endif

#ifdef RUBRICLLM_RECEIPT_SYNC
/* A successful fsync on a volatile filesystem is insufficient. Qualify the
   ext-family filesystem used by the installed check. */
static int local_receipt_fs(int fd)
{
    struct statfs info;
    return fstatfs(fd, &info) == 0 && info.f_type == EXT4_SUPER_MAGIC;
}

static int sync_file(int directory, const char *name)
{
    if (!*name || strchr(name, '/')) return 0;
    int fd = openat(directory, name, O_RDONLY | O_CLOEXEC | O_NOFOLLOW | O_NONBLOCK);
    if (fd == -1) return 0;
    struct stat info;
    int ok = fstat(fd, &info) == 0 && S_ISREG(info.st_mode) &&
             local_receipt_fs(fd) && fsync(fd) == 0;
    return close(fd) == 0 && ok;
}

/* The store was newly created by R. Sync its entry in the parent too. */
static int sync_receipts(int argc, char *argv[])
{
    if (argc < 4 || argv[2][0] != '/') return 125;
    int directory = open(argv[2], O_RDONLY | O_DIRECTORY | O_CLOEXEC | O_NOFOLLOW);
    if (directory == -1) return 125;
    int parent = openat(directory, "..", O_RDONLY | O_DIRECTORY | O_CLOEXEC);
    int ok = parent != -1 && local_receipt_fs(directory) && local_receipt_fs(parent);
    for (int i = 3; i < argc && ok; ++i) ok = sync_file(directory, argv[i]);
    ok = ok && fsync(directory) == 0 && fsync(parent) == 0;
    if (parent != -1 && close(parent) == -1) ok = 0;
    if (close(directory) == -1) ok = 0;
    return ok ? 0 : 125;
}

#if defined(O_TMPFILE) && defined(STATX_BTIME) && defined(PROC_SUPER_MAGIC)
#define RESULT_REFERENCE_LIMIT (16 * 1024)
static const char reference_name[] = "rubricllm-result-reference.json";
static const int directory_flags = O_RDONLY | O_DIRECTORY | O_CLOEXEC | O_NOFOLLOW;

/* R supplies the canonical absolute store path. Resolve each component
   without following a replacement symlink. */
static int open_reference_store(const char *path)
{
    if (path[0] != '/' || !path[1]) return -1;
    char *copy = strdup(path);
    if (!copy) return -1;
    int fd = open("/", directory_flags);
    char *rest = NULL;
    for (char *part = strtok_r(copy, "/", &rest); part && fd != -1;
         part = strtok_r(NULL, "/", &rest)) {
        int next = strcmp(part, ".") && strcmp(part, "..") ?
            openat(fd, part, directory_flags) : -1;
        close(fd);
        fd = next;
    }
    free(copy);
    return fd;
}

/* Include creation identity so a recycled directory inode is not accepted. */
static int reference_store_stamp(int directory, int parent, char stamp[160])
{
    struct statx info;
    struct stat above;
    if (!local_receipt_fs(directory) || !local_receipt_fs(parent) ||
        fstat(parent, &above) == -1 ||
        statx(directory, "", AT_EMPTY_PATH, STATX_INO | STATX_BTIME, &info) == -1 ||
        (info.stx_mask & (STATX_INO | STATX_BTIME)) != (STATX_INO | STATX_BTIME)) return 0;
    int size = snprintf(stamp, 160, "%u:%u:%ju:%jd:%u:%ju:%ju",
                        info.stx_dev_major, info.stx_dev_minor, (uintmax_t) info.stx_ino,
                        (intmax_t) info.stx_btime.tv_sec, info.stx_btime.tv_nsec,
                        (uintmax_t) above.st_dev, (uintmax_t) above.st_ino);
    return size > 0 && size < 160;
}

static int reference_store_matches(const char *path, const char *expected)
{
    int directory = open_reference_store(path);
    if (directory == -1) return 0;
    int parent = openat(directory, "..", directory_flags);
    char actual[160];
    int ok = parent != -1 && reference_store_stamp(directory, parent, actual) &&
             !strcmp(actual, expected);
    if (parent != -1) close(parent);
    close(directory);
    return ok;
}

static int same_reference_file(const struct stat *left, const struct stat *right)
{
    return left->st_dev == right->st_dev && left->st_ino == right->st_ino &&
           left->st_mode == right->st_mode && left->st_size == right->st_size &&
           left->st_ctim.tv_sec == right->st_ctim.tv_sec &&
           left->st_ctim.tv_nsec == right->st_ctim.tv_nsec &&
           left->st_mtim.tv_sec == right->st_mtim.tv_sec &&
           left->st_mtim.tv_nsec == right->st_mtim.tv_nsec;
}

static int current_reference(int directory, int fd, const struct stat *expected)
{
    struct stat opened, named;
    return fstat(fd, &opened) == 0 && same_reference_file(&opened, expected) &&
           fstatat(directory, reference_name, &named, AT_SYMLINK_NOFOLLOW) == 0 &&
           same_reference_file(&opened, &named);
}

static int read_reference_bytes(int fd, const struct stat *info, char *bytes)
{
    if (!S_ISREG(info->st_mode) || info->st_size <= 0 ||
        info->st_size > RESULT_REFERENCE_LIMIT) return 0;
    size_t limit = (size_t) info->st_size + 1;
    size_t used = 0;
    while (used < limit) {
        ssize_t n = pread(fd, bytes + used, limit - used, (off_t) used);
        if (n == 0) break;
        if (n < 0 && errno == EINTR) continue;
        if (n < 0) return 0;
        used += (size_t) n;
    }
    return used == (size_t) info->st_size && !memchr(bytes, '\0', used);
}

/* Link only the unnamed inode we populated, using the kernel's descriptor
   path on procfs. The destination link never replaces an existing entry. */
static int publish_reference_fd(int directory, int fd)
{
    int proc = open("/proc/self/fd", directory_flags);
    if (proc == -1) return 0;
    struct statfs fs;
    struct stat opened, source;
    char name[32];
    snprintf(name, sizeof(name), "%d", fd);
    int ok = fstatfs(proc, &fs) == 0 && fs.f_type == PROC_SUPER_MAGIC &&
             fstat(fd, &opened) == 0 && opened.st_nlink == 0 &&
             fstatat(proc, name, &source, 0) == 0 && same_reference_file(&opened, &source) &&
             linkat(proc, name, directory, reference_name, AT_SYMLINK_FOLLOW) == 0;
    close(proc);
    return ok;
}

static int reference_missing(int directory)
{
    struct stat info;
    return fstatat(directory, reference_name, &info, AT_SYMLINK_NOFOLLOW) == -1 && errno == ENOENT;
}

static int result_reference(int argc, char *argv[])
{
    if (argc != 3 && argc != 6) return 125;
    int save = argc == 6;
    int directory = open_reference_store(argv[2]);
    if (directory == -1) return 125;
    int parent = openat(directory, "..", directory_flags);
    char store[160];
    int ok = parent != -1 && reference_store_stamp(directory, parent, store) &&
             (!save || !strcmp(store, argv[3]));
    int fd = -1;
    struct stat named, opened;
    char bytes[RESULT_REFERENCE_LIMIT + 1];
    char file[160] = "-";
    size_t size = 0;

    if (!ok) goto done;
    if (save && !strcmp(argv[4], "-")) {
        size = strlen(argv[5]);
        ok = size > 0 && size <= RESULT_REFERENCE_LIMIT && reference_missing(directory);
        if (!ok) goto done;
        fd = openat(directory, ".", O_TMPFILE | O_RDWR | O_CLOEXEC, S_IRUSR | S_IWUSR);
        ok = fd != -1 && write(fd, argv[5], size) == (ssize_t) size &&
             fsync(fd) == 0 && reference_store_matches(argv[2], store) &&
             publish_reference_fd(directory, fd) && fstat(fd, &opened) == 0 &&
             read_reference_bytes(fd, &opened, bytes) &&
             opened.st_size == (off_t) size && !memcmp(bytes, argv[5], size);
    } else if (!save && reference_missing(directory)) {
        ok = reference_store_matches(argv[2], store) && reference_missing(directory);
    } else {
        ok = fstatat(directory, reference_name, &named, AT_SYMLINK_NOFOLLOW) == 0 &&
             S_ISREG(named.st_mode);
        if (!ok) goto done;
        fd = openat(directory, reference_name,
                    O_RDONLY | O_CLOEXEC | O_NOFOLLOW | O_NONBLOCK | O_NOCTTY);
        ok = fd != -1 && fstat(fd, &opened) == 0 && same_reference_file(&opened, &named) &&
             read_reference_bytes(fd, &opened, bytes);
        if (!ok) goto done;
        size = (size_t) opened.st_size;
        int n = snprintf(file, sizeof(file), "%ju:%ju:%jd:%ld",
                         (uintmax_t) opened.st_dev, (uintmax_t) opened.st_ino,
                         (intmax_t) opened.st_ctim.tv_sec, opened.st_ctim.tv_nsec);
        ok = n > 0 && (size_t) n < sizeof(file) &&
             (!save || (!strcmp(file, argv[4]) && strlen(argv[5]) == size &&
                        !memcmp(bytes, argv[5], size)));
    }
    if (save && ok)
        ok = reference_store_matches(argv[2], store) &&
             current_reference(directory, fd, &opened) && fsync(fd) == 0 &&
             fsync(directory) == 0 && fsync(parent) == 0;
    if (ok && fd != -1)
        ok = reference_store_matches(argv[2], store) && current_reference(directory, fd, &opened);

done:
    if (fd != -1 && close(fd) == -1) ok = 0;
    if (parent != -1 && close(parent) == -1) ok = 0;
    if (close(directory) == -1) ok = 0;
    if (ok && !save)
        ok = printf("%s %s\n", store, file) > 0 &&
             fwrite(bytes, 1, size, stdout) == size && fflush(stdout) == 0;
    return ok ? 0 : 125;
}
#endif
#endif

/* The scoring reader sends only validated display lines. Keep stderr I/O in
   this separate process and drop lines whenever the output is busy. A write
   can still block after poll (e.g. a competing writer or a slow filesystem).
   Bound that wait without changing the parent's file flags or signal state. */
static int display_scoring_progress(void)
{
    /* processx maps the caller's stderr to fd 3 without making it blocking. */
    struct pollfd sink = { .fd = 3, .events = POLLOUT };
    sigset_t deadline;
    if (signal(SIGALRM, SIG_DFL) == SIG_ERR || sigemptyset(&deadline) == -1 ||
        sigaddset(&deadline, SIGALRM) == -1 ||
        sigprocmask(SIG_UNBLOCK, &deadline, NULL) == -1) return 0;

    char line[512];
    while (fgets(line, sizeof(line), stdin)) {
        size_t size = strlen(line);
        if (!size || line[size - 1] != '\n') break;
        if (poll(&sink, 1, 0) != 1) continue;
        if (sink.revents & (POLLERR | POLLHUP | POLLNVAL)) break;
        if (!(sink.revents & POLLOUT)) continue;
        alarm(1);
        ssize_t written = write(sink.fd, line, size);
        alarm(0);
        if (written != (ssize_t) size) break;
    }
    return 0;
}

/* processx supplies its poll connection as fd 3. Keep launch status out of
   stdout and stderr, and close this descriptor when execv succeeds. */
static int notify(char byte)
{
    ssize_t written;
    do {
        written = write(3, &byte, 1);
    } while (written == -1 && errno == EINTR);
    return written == 1;
}

int main(int argc, char *argv[])
{
    if (argc == 2 && strcmp(argv[1], "--display-scoring-progress") == 0)
        return display_scoring_progress();
#ifdef RUBRICLLM_RECEIPT_SYNC
    if (argc > 1 && strcmp(argv[1], "--sync-receipts") == 0)
        return sync_receipts(argc, argv);
#if defined(O_TMPFILE) && defined(STATX_BTIME) && defined(PROC_SUPER_MAGIC)
    if (argc > 1 && strcmp(argv[1], "--result-reference") == 0)
        return result_reference(argc, argv);
#endif
#endif
    if (argc < 2 || argv[1][0] != '/' ||
        fcntl(3, F_SETFD, FD_CLOEXEC) == -1 || !notify(1))
        _exit(125);

    /* A second byte reports a returned execv. The exit code is kept separate
       because a successfully launched backend can also exit with 125. */
    execv(argv[1], argv + 1);
    notify(0);
    _exit(125);
}
