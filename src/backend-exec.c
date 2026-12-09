#define _POSIX_C_SOURCE 200809L
#include <errno.h>
#include <fcntl.h>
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
#endif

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
#ifdef RUBRICLLM_RECEIPT_SYNC
    if (argc > 1 && strcmp(argv[1], "--sync-receipts") == 0)
        return sync_receipts(argc, argv);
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
