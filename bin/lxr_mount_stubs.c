/* The part of libfuse3 that lxr_mount needs: a read-only file system served by
   one thread. Its operations are the OCaml closures of the record Lxr_mount.ops.
   libfuse is LGPL: it must stay dynamically linked. */
#define FUSE_USE_VERSION 31
#include <fuse.h>

#include <errno.h>
#include <fcntl.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>

#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/signals.h>

/* fields of the record Lxr_mount.ops */
enum { GETATTR, READDIR, READLINK, OPEN, READ, RELEASE };

static value ops = Val_unit;

/* The OCaml runtime is released while libfuse waits for requests, so that other
   threads and domains of the process are not blocked. Every operation takes it
   back: it is the thread that called fuse_loop. */

/* the constructors of Lxr_mount.error */
static int error_of(value result) {
  static const int errnos[] = { ENOENT, EIO, ENOTDIR, EISDIR };
  return -errnos[Int_val(Field(result, 0))];
}

/* calls the operation [op] with the path; *out (a root of the caller) receives
   the value of Ok. An exception becomes EIO */
static int call_path(int op, const char *path, value *out) {
  CAMLparam0();
  CAMLlocal1(arg);
  arg = caml_copy_string(path);
  value r = caml_callback_exn(Field(ops, op), arg);
  if (Is_exception_result(r)) CAMLreturnT(int, -EIO);
  if (Tag_val(r) != 0) CAMLreturnT(int, error_of(r));
  *out = Field(r, 0);
  CAMLreturnT(int, 0);
}

static int ml_getattr(const char *path, struct stat *st) {
  CAMLparam0();
  CAMLlocal1(attr);
  int rc = call_path(GETATTR, path, &attr);
  if (rc == 0) {
    /* Reldirs.kind: File, Dir, Symlink */
    static const mode_t types[] = { S_IFREG, S_IFDIR, S_IFLNK };
    long us = Long_val(Field(attr, 5));
    long sec = us / 1000000, rest = us % 1000000;
    if (rest < 0) { sec -= 1; rest += 1000000; }
    memset(st, 0, sizeof *st);
    st->st_mode = types[Int_val(Field(attr, 0))] | (Long_val(Field(attr, 1)) & 07777);
    st->st_nlink = Int_val(Field(attr, 0)) == 1 ? 2 : 1;
    st->st_size = Long_val(Field(attr, 2));
    st->st_blocks = (st->st_size + 511) / 512;
    st->st_uid = Long_val(Field(attr, 3));
    st->st_gid = Long_val(Field(attr, 4));
    st->st_mtim.tv_sec = sec;
    st->st_mtim.tv_nsec = rest * 1000;
    st->st_atim = st->st_ctim = st->st_mtim;
  }
  CAMLreturnT(int, rc);
}

static int ml_readdir(const char *path, void *buf, fuse_fill_dir_t fill) {
  CAMLparam0();
  CAMLlocal1(names);
  int rc = call_path(READDIR, path, &names);
  if (rc == 0) {
    fill(buf, ".", NULL, 0, 0);
    fill(buf, "..", NULL, 0, 0);
    /* nothing is allocated here: the list does not move */
    for (value l = names; l != Val_emptylist; l = Field(l, 1))
      fill(buf, String_val(Field(l, 0)), NULL, 0, 0);
  }
  CAMLreturnT(int, rc);
}

static int ml_readlink(const char *path, char *buf, size_t size) {
  CAMLparam0();
  CAMLlocal1(target);
  int rc = call_path(READLINK, path, &target);
  if (rc == 0 && size > 0) {
    size_t n = caml_string_length(target);
    if (n > size - 1) n = size - 1;
    memcpy(buf, String_val(target), n);
    buf[n] = 0;
  }
  CAMLreturnT(int, rc);
}

static int ml_open(const char *path, struct fuse_file_info *fi) {
  CAMLparam0();
  CAMLlocal1(handle);
  int rc = call_path(OPEN, path, &handle);
  if (rc == 0) fi->fh = Long_val(handle);
  CAMLreturnT(int, rc);
}

static int ml_read(char *buf, size_t size, off_t off, struct fuse_file_info *fi) {
  /* the arguments are integers and the result is copied before anything is
     allocated: no roots are needed */
  value r = caml_callback3_exn(Field(ops, READ), Val_long(fi->fh), Val_long(off), Val_long(size));
  if (Is_exception_result(r)) return -EIO;
  if (Tag_val(r) != 0) return error_of(r);
  value data = Field(r, 0);
  size_t n = caml_string_length(data);
  if (n > size) n = size;
  memcpy(buf, String_val(data), n);
  return (int)n;
}

static int op_getattr(const char *path, struct stat *st, struct fuse_file_info *fi) {
  (void)fi;
  caml_leave_blocking_section();
  int rc = ml_getattr(path, st);
  caml_enter_blocking_section();
  return rc;
}

static int op_readdir(const char *path, void *buf, fuse_fill_dir_t fill, off_t off,
                      struct fuse_file_info *fi, enum fuse_readdir_flags flags) {
  (void)off; (void)fi; (void)flags;
  caml_leave_blocking_section();
  int rc = ml_readdir(path, buf, fill);
  caml_enter_blocking_section();
  return rc;
}

static int op_readlink(const char *path, char *buf, size_t size) {
  caml_leave_blocking_section();
  int rc = ml_readlink(path, buf, size);
  caml_enter_blocking_section();
  return rc;
}

static int op_open(const char *path, struct fuse_file_info *fi) {
  if ((fi->flags & O_ACCMODE) != O_RDONLY) return -EROFS;
  caml_leave_blocking_section();
  int rc = ml_open(path, fi);
  caml_enter_blocking_section();
  return rc;
}

static int op_read(const char *path, char *buf, size_t size, off_t off, struct fuse_file_info *fi) {
  (void)path;
  caml_leave_blocking_section();
  int rc = ml_read(buf, size, off, fi);
  caml_enter_blocking_section();
  return rc;
}

static int op_release(const char *path, struct fuse_file_info *fi) {
  (void)path;
  caml_leave_blocking_section();
  (void)caml_callback_exn(Field(ops, RELEASE), Val_long(fi->fh));
  caml_enter_blocking_section();
  return 0;
}

static const struct fuse_operations operations = {
  .getattr = op_getattr,
  .readdir = op_readdir,
  .readlink = op_readlink,
  .open = op_open,
  .read = op_read,
  .release = op_release,
};

/* Mounts and serves until the file system is unmounted or a signal arrives:
   0 then, 1 on an error. [args] are the program name and mount options.
   fuse_main is not used: it changes the working directory, which relative paths
   of the database, the chunks and the sinks do not survive, and it reports a
   signal as a failure */
CAMLprim value lxr_fuse_run(value args, value mountpoint, value closures) {
  CAMLparam3(args, mountpoint, closures);
  int argc = Wosize_val(args);
  char **argv = calloc(argc + 1, sizeof *argv);
  char *dir = strdup(String_val(mountpoint));
  if (argv == NULL || dir == NULL) CAMLreturn(Val_int(1));
  for (int i = 0; i < argc; i++) argv[i] = strdup(String_val(Field(args, i)));
  ops = closures;
  caml_register_generational_global_root(&ops);
  caml_enter_blocking_section();
  int rc = 1;
  struct fuse_args fargs = FUSE_ARGS_INIT(argc, argv);
  struct fuse *fs = fuse_new(&fargs, &operations, sizeof operations, NULL);
  if (fs != NULL) {
    if (fuse_mount(fs, dir) == 0) {
      struct fuse_session *session = fuse_get_session(fs);
      if (fuse_set_signal_handlers(session) == 0) {
        /* one thread; positive: ended by that signal */
        rc = fuse_loop(fs) < 0;
        fuse_remove_signal_handlers(session);
      }
      fuse_unmount(fs);
    }
    fuse_destroy(fs);
  }
  caml_leave_blocking_section();
  caml_remove_generational_global_root(&ops);
  /* the process ends: the copies of the arguments are not freed */
  CAMLreturn(Val_int(rc));
}
