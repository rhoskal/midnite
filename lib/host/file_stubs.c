/* The Unix module opens a path, not a name in an already open directory. */
#define _GNU_SOURCE
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <string.h>
#include <sys/stat.h>
#include <stdio.h>
#include <unistd.h>
#if defined(__APPLE__) || defined(__linux__)
#include <sys/xattr.h>
#endif
#ifdef __APPLE__
#include <sys/acl.h>
#include <sys/clonefile.h>
#endif

#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/unixsupport.h>

/* Never pass a path to openat. O_NOFOLLOW covers only the last component.
   Check the kind before opening, too: opening even an ordinary-looking name
   could have side effects on a device, or block on a pipe. */
enum entry { ABSENT, REGULAR, DIRECTORY };

static const char *component(value name)
{
    caml_unix_check_path(name, "openat");
    const char *part = String_val(name);
    if (!*part || strchr(part, '/') || !strcmp(part, "..") || !strcmp(part, "."))
        caml_unix_error(EACCES, "openat", name);
    return part;
}

static enum entry inspect(value parent, value name, int creating)
{
    struct stat st;
    if (fstatat(Int_val(parent), component(name), &st, AT_SYMLINK_NOFOLLOW) == -1) {
        if (creating && errno == ENOENT) return ABSENT;
        caml_uerror("fstatat", name);
    }
    if (S_ISDIR(st.st_mode)) return DIRECTORY;
    if (S_ISLNK(st.st_mode)) caml_unix_error(ELOOP, "openat", name);
    if (!S_ISREG(st.st_mode) || st.st_nlink != 1)
        caml_unix_error(EACCES, "openat", name);
    return REGULAR;
}

/* A missing name raises ENOENT. Only a regular file gives false. */
CAMLprim value midnite_is_directory_at(value parent, value name)
{
    return Val_bool(inspect(parent, name, 0) == DIRECTORY);
}

static value open_directory(value parent, const char *part, value name)
{
    /* Traversal is not listing. Only the latter needs read access. */
    int flags = O_DIRECTORY | O_NOFOLLOW | O_CLOEXEC;
#if defined(O_PATH)
    flags |= O_PATH;
#elif defined(O_SEARCH)
    flags |= O_SEARCH;
#else
    flags |= O_RDONLY;
#endif
    int fd = openat(Int_val(parent), part, flags);
    if (fd == -1) caml_uerror("openat", name);
    return Val_int(fd);
}

CAMLprim value midnite_directory_at(value parent, value name)
{
    if (inspect(parent, name, 0) != DIRECTORY)
        caml_unix_error(ENOTDIR, "openat", name);
    return open_directory(parent, String_val(name), name);
}

/* Only the compiler's path walks can step up, never a file grant. */
CAMLprim value midnite_parent_directory(value directory)
{
    return open_directory(directory, "..", Nothing);
}

CAMLprim value midnite_mkdir_at(value parent, value name)
{
    const char *part = component(name);
    if (mkdirat(Int_val(parent), part, 0777) == -1)
        caml_uerror("mkdirat", name);
    /* We need a readable directory, not just traversal. A restrictive umask
       or a descriptor limit can prevent even the first open. */
    int flags = O_RDONLY | O_DIRECTORY | O_NOFOLLOW | O_CLOEXEC;
    int fd = openat(Int_val(parent), part, flags);
    if (fd == -1) {
        int error = errno;
        unlinkat(Int_val(parent), part, AT_REMOVEDIR);
        caml_unix_error(error, "openat", name);
    }
    return Val_int(fd);
}

/* Best-effort rollback. Leave a replaced name or a nonempty directory alone. */
CAMLprim value midnite_discard_at(value parent, value name, value opened)
{
    struct stat made, now;
    const char *part = component(name);
    if (fstat(Int_val(opened), &made) == 0 &&
        fstatat(Int_val(parent), part, &now, AT_SYMLINK_NOFOLLOW) == 0 &&
        made.st_dev == now.st_dev && made.st_ino == now.st_ino)
        unlinkat(Int_val(parent), part, S_ISDIR(made.st_mode) ? AT_REMOVEDIR : 0);
    return Val_unit;
}

/* In the order of Directory.mode. */
enum file_mode { READ_FILE, WRITE_FILE, CREATE_FILE };

CAMLprim value midnite_file_at(value parent, value name, value mode)
{
    /* No O_TRUNC: Files checks the descriptor itself before changing it.
       O_EXCL, not the kind check, decides which creator takes the name. */
    int flags = O_NOFOLLOW | O_CLOEXEC | O_NONBLOCK | O_NOCTTY;
    switch (Int_val(mode)) {
    case READ_FILE:   flags |= O_RDONLY; break;
    case WRITE_FILE:  flags |= O_WRONLY | O_CREAT; break;
    case CREATE_FILE: flags |= O_WRONLY | O_CREAT | O_EXCL; break;
    default: caml_unix_error(EINVAL, "openat", name);
    }
    if (inspect(parent, name, flags & O_CREAT) == DIRECTORY)
        caml_unix_error(EISDIR, "openat", name);
    int fd = openat(Int_val(parent), String_val(name), flags, 0600);
    if (fd == -1) caml_uerror("openat", name);
    return Val_int(fd);
}

/* Only the compiler edits sources. Check actual write access to the existing
   file, without ever opening with O_CREAT or O_TRUNC. */
CAMLprim value midnite_edit_at(value parent, value name)
{
    if (inspect(parent, name, 0) != REGULAR)
        caml_unix_error(EISDIR, "edit", name);
    int flags = O_RDWR | O_NOFOLLOW | O_CLOEXEC | O_NONBLOCK | O_NOCTTY;
    int fd = openat(Int_val(parent), String_val(name), flags);
    if (fd == -1) caml_uerror("openat", name);
    return Val_int(fd);
}

#ifdef __APPLE__
static int plain_file(int fd)
{
    struct stat st;
    if (fstat(fd, &st) || st.st_flags != 0) return 0;
    acl_t acl = acl_get_fd_np(fd, ACL_TYPE_EXTENDED);
    if (acl == NULL) return errno == ENOENT;
    acl_free(acl);
    return 0;
}
#define list_attrs(fd, buf, n) flistxattr(fd, buf, n, 0)
#define get_attr(fd, name, buf) fgetxattr(fd, name, buf, sizeof(buf), 0, 0)
#elif defined(__linux__)
#define list_attrs(fd, buf, n) flistxattr(fd, buf, n)
#define get_attr(fd, name, buf) fgetxattr(fd, name, buf, sizeof(buf))
#endif

/* Don't copy arbitrary security attributes. Require all visible attributes
   to be present on the sibling with exactly the same values. This allows
   automatic labels and provenance. Fail closed on ACLs, large attributes,
   unsupported platforms or an error inspecting either file. */
CAMLprim value midnite_same_attributes(value original, value staged)
{
#if defined(__APPLE__) || defined(__linux__)
    int a = Int_val(original), b = Int_val(staged);
#ifdef __APPLE__
    if (!plain_file(a) || !plain_file(b)) return Val_false;
#endif
    char names[4096], left[4096], right[4096];
    ssize_t n = list_attrs(a, names, sizeof(names));
    if (n < 0 || list_attrs(b, NULL, 0) != n) return Val_false;
    for (char *key = names; key < names + n; key += strlen(key) + 1) {
        if (!strcmp(key, "system.posix_acl_access")) return Val_false;
        ssize_t len = get_attr(a, key, left);
        if (len < 0 || get_attr(b, key, right) != len ||
            memcmp(left, right, len) != 0) return Val_false;
    }
    return Val_true;
#else
    return Val_false;
#endif
}

static int still_named(int dir, const char *part, int fd)
{
    struct stat opened, now;
    return fstat(fd, &opened) == 0 &&
           fstatat(dir, part, &now, AT_SYMLINK_NOFOLLOW) == 0 &&
           S_ISREG(now.st_mode) && now.st_nlink == 1 &&
           now.st_dev == opened.st_dev && now.st_ino == opened.st_ino;
}

/* Atomic visibility for one file, not a compare-and-swap. Neither side of
   the rename can traverse a symlink, even if a name changes after the check. */
CAMLprim value midnite_replace_at(value parent, value name, value original,
                                 value temporary, value staged)
{
    int dir = Int_val(parent);
    const char *to = component(name), *from = component(temporary);
    if (!still_named(dir, from, Int_val(staged)) ||
        !still_named(dir, to, Int_val(original))) return Val_false;
    if (renameat(dir, from, dir, to) == -1) caml_uerror("renameat", name);
    return Val_true;
}

CAMLprim value midnite_vacant(value parent, value name)
{
    enum entry kind = inspect(parent, name, 1);
    if (kind == DIRECTORY) caml_unix_error(EISDIR, "publish", name);
    return Val_bool(kind == ABSENT);
}

/* On macOS the command already has a private directory for this invocation.
   Pin it once. Never invent, rename or unlink a sibling of the granted name. */
CAMLprim value midnite_workspace(value path)
{
    CAMLparam1(path);
#if defined(__APPLE__) && defined(CLONE_NOFOLLOW_ANY)
    caml_unix_check_path(path, "open");
    int fd = open(String_val(path), O_RDONLY | O_DIRECTORY | O_NOFOLLOW | O_CLOEXEC);
    if (fd >= 0) CAMLreturn(caml_alloc_some(Val_int(fd)));
#endif
    CAMLreturn(Val_none);
}

CAMLprim value midnite_stage(value workspace, value parent)
{
    int fd;
#if defined(__APPLE__) && defined(CLONE_NOFOLLOW_ANY)
    if (Is_none(workspace)) caml_unix_error(ENOTSUP, "stage", Nothing);
    int dir = Int_val(Some_val(workspace));
    struct stat work, dest;
    if (fstat(dir, &work) || fstat(Int_val(parent), &dest))
        caml_uerror("fstat", Nothing);
    if (work.st_dev != dest.st_dev) caml_unix_error(EXDEV, "stage", Nothing);
    if (work.st_ino == dest.st_ino || work.st_uid != geteuid() || (work.st_mode & 077))
        caml_unix_error(EACCES, "stage", Nothing);
    /* File changes run alone. Remove the private name before the first byte. */
    fd = openat(dir, ".stage", O_RDWR | O_CREAT | O_EXCL | O_NOFOLLOW | O_CLOEXEC, 0600);
    if (fd >= 0 && unlinkat(dir, ".stage", 0) == -1) {
        int error = errno;
        close(fd);
        caml_unix_error(error, "stage", Nothing);
    }
#elif defined(__linux__) && defined(O_TMPFILE) && defined(AT_EMPTY_PATH)
    (void)workspace;
    /* O_EXCL with O_TMPFILE would forbid giving the file a name later. */
    fd = openat(Int_val(parent), ".", O_TMPFILE | O_WRONLY | O_CLOEXEC, 0600);
#else
    (void)workspace;
    (void)parent;
    caml_unix_error(ENOTSUP, "stage", Nothing);
#endif
    if (fd == -1) caml_uerror("stage", Nothing);
    struct stat file;
    if (fstat(fd, &file) == -1) {
        int error = errno;
        close(fd);
        caml_unix_error(error, "fstat", Nothing);
    }
    if (!S_ISREG(file.st_mode) || file.st_nlink != 0 || (file.st_mode & 077)) {
        close(fd);
        caml_unix_error(EACCES, "stage", Nothing);
    }
    return Val_int(fd);
}

/* [midnite_vacant] checked the single component, not its continued absence.
   The operation itself must refuse replacement and never follow a late link. */
CAMLprim value midnite_publish(value fd, value parent, value name)
{
#if defined(__APPLE__) && defined(CLONE_NOFOLLOW_ANY)
    int flags = CLONE_NOOWNERCOPY | CLONE_NOFOLLOW_ANY;
    if (fclonefileat(Int_val(fd), Int_val(parent), String_val(name), flags) == -1)
        caml_uerror("fclonefileat", name);
#elif defined(__linux__) && defined(O_TMPFILE) && defined(AT_EMPTY_PATH)
    if (linkat(Int_val(fd), "", Int_val(parent), String_val(name), AT_EMPTY_PATH) == -1)
        caml_uerror("linkat", name);
#else
    (void)fd;
    (void)parent;
    caml_unix_error(ENOTSUP, "publish", name);
#endif
    return Val_unit;
}

CAMLprim value midnite_entries(value directory)
{
    CAMLparam1(directory);
    CAMLlocal1(handle);
    handle = caml_alloc_small(1, Abstract_tag);
    /* A new open, not dup: each listing needs its own offset. */
    int fd = openat(Int_val(directory), ".", O_RDONLY | O_DIRECTORY | O_CLOEXEC);
    if (fd == -1) caml_uerror("openat", Nothing);
    DIR *dir = fdopendir(fd);
    if (dir == NULL) {
        int error = errno;
        close(fd);
        caml_unix_error(error, "fdopendir", Nothing);
    }
    DIR_Val(handle) = dir;
    CAMLreturn(handle);
}
