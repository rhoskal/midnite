/* The Unix module opens a path, not a name in an already open directory.
   Only these three operations need to know about openat and fdopendir. */
#define _GNU_SOURCE
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/unixsupport.h>

/* Never pass a path to openat. O_NOFOLLOW covers only the last component.
   Check the kind before opening, too: opening even an ordinary-looking name
   could have side effects on a device, or block on a pipe. */
static int is_directory(value parent, value name, int creating)
{
    struct stat st;
    caml_unix_check_path(name, "openat");
    const char *part = String_val(name);
    if (!*part || strchr(part, '/') || !strcmp(part, "..") || !strcmp(part, "."))
        caml_unix_error(EACCES, "openat", name);
    if (fstatat(Int_val(parent), part, &st, AT_SYMLINK_NOFOLLOW) == -1) {
        if (creating && errno == ENOENT) return 0;
        caml_uerror("fstatat", name);
    }
    if (S_ISDIR(st.st_mode)) return 1;
    if (!S_ISREG(st.st_mode) || st.st_nlink != 1)
        caml_unix_error(EACCES, "openat", name);
    return 0;
}

CAMLprim value midnite_directory_at(value parent, value name)
{
    if (!is_directory(parent, name, 0))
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
    if (is_directory(parent, name, flags & O_CREAT))
        caml_unix_error(EISDIR, "openat", name);
    int fd = openat(Int_val(parent), String_val(name), flags, 0600);
    if (fd == -1) caml_uerror("openat", name);
    return Val_int(fd);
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
