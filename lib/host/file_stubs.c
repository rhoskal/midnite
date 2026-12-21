/* The Unix module opens a path, not a name in an already open directory. */
#define _GNU_SOURCE
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>
#ifdef __APPLE__
#include <sys/clonefile.h>
#endif

#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/unixsupport.h>

/* Never pass a path to openat. O_NOFOLLOW covers only the last component.
   Check the kind before opening, too: opening even an ordinary-looking name
   could have side effects on a device, or block on a pipe. */
enum entry { ABSENT, REGULAR, DIRECTORY };

static enum entry inspect(value parent, value name, int creating)
{
    struct stat st;
    caml_unix_check_path(name, "openat");
    const char *part = String_val(name);
    if (!*part || strchr(part, '/') || !strcmp(part, "..") || !strcmp(part, "."))
        caml_unix_error(EACCES, "openat", name);
    if (fstatat(Int_val(parent), part, &st, AT_SYMLINK_NOFOLLOW) == -1) {
        if (creating && errno == ENOENT) return ABSENT;
        caml_uerror("fstatat", name);
    }
    if (S_ISDIR(st.st_mode)) return DIRECTORY;
    if (!S_ISREG(st.st_mode) || st.st_nlink != 1)
        caml_unix_error(EACCES, "openat", name);
    return REGULAR;
}

/* A missing name raises ENOENT. Only a regular file gives false. */
CAMLprim value midnite_is_directory_at(value parent, value name)
{
    return Val_bool(inspect(parent, name, 0) == DIRECTORY);
}

CAMLprim value midnite_directory_at(value parent, value name)
{
    if (inspect(parent, name, 0) != DIRECTORY)
        caml_unix_error(ENOTDIR, "openat", name);
    /* Traversal is not listing. Only the latter needs read access. */
    int flags = O_DIRECTORY | O_NOFOLLOW | O_CLOEXEC;
#if defined(O_PATH)
    flags |= O_PATH;
#elif defined(O_SEARCH)
    flags |= O_SEARCH;
#else
    flags |= O_RDONLY;
#endif
    int fd = openat(Int_val(parent), String_val(name), flags);
    if (fd == -1) caml_uerror("openat", name);
    return Val_int(fd);
}

/* In the order of Files.mode. */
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
