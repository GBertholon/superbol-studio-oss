/**************************************************************************/
/*                                                                        */
/*                        SuperBOL OSS Studio                             */
/*                                                                        */
/*                                                                        */
/*  Copyright (c) 2026 OCamlPro SAS                                       */
/*                                                                        */
/*  All rights reserved.                                                  */
/*  This source code is licensed under the MIT license found in the       */
/*  LICENSE.md file in the root directory of this source tree.            */
/*                                                                        */
/*                                                                        */
/**************************************************************************/

#define CAML_NAME_SPACE

#ifdef _WIN32
#include <winsock2.h>
#include <windows.h>
#else
#include <fcntl.h>
#include <sys/stat.h>
#include <unistd.h>
#endif

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/signals.h>
#include <caml/version.h>
#include <caml/unixsupport.h>

#if OCAML_VERSION_MAJOR < 5
#define caml_uerror uerror
#define caml_unix_error unix_error
#define caml_win32_maperr win32_maperr
#define caml_win32_alloc_handle win_alloc_handle
#endif

struct ez_pipe {
  char *path;
  /* [ez_pipe_delete] was called */
  int deleted;
#ifdef _WIN32
  /* Server end of the pipe, until it is closed */
  HANDLE handle;
  /* [ez_pipe_wait_writer] is in ConnectNamedPipe */
  int waiting;
#endif
};

#define EzPipe_val(v) (*((struct ez_pipe **) Data_custom_val(v)))

static void ez_pipe_finalize(value vpipe)
{
  struct ez_pipe *p = EzPipe_val(vpipe);
#ifdef _WIN32
  /* No thread can be waiting, since it would keep [vpipe] alive */
  if (p->handle != INVALID_HANDLE_VALUE) {
    CloseHandle(p->handle);
  }
#endif
  caml_stat_free(p->path);
  caml_stat_free(p);
}

static struct custom_operations ez_pipe_ops = {
  "ez_pipe",
  ez_pipe_finalize,
  custom_compare_default,
  custom_hash_default,
  custom_serialize_default,
  custom_deserialize_default,
  custom_compare_ext_default,
  custom_fixed_length_default
};

static value alloc_pipe(struct ez_pipe *p)
{
  value vpipe =
    caml_alloc_custom(&ez_pipe_ops, sizeof(struct ez_pipe *), 0, 1);
  EzPipe_val(vpipe) = p;
  return vpipe;
}

CAMLprim value ez_pipe_path(value vpipe)
{
  return caml_copy_string(EzPipe_val(vpipe)->path);
}

/* Writes 16 random hexadecimal digits to [suffix]. They are not meant to
   be unpredictable: creating a pipe fails if its name exists */
static void randomize_suffix(char suffix[17])
{
  static int seeded = 0;
  if (!seeded) {
    /* Servers running at the same time have different pids, so they try
       different names */
#ifdef _WIN32
    srand(GetCurrentProcessId());
#else
    srand(getpid());
#endif
    seeded = 1;
  }
  snprintf(suffix, 17, "%04x%04x%04x%04x", rand() & 0xffff,
           rand() & 0xffff, rand() & 0xffff, rand() & 0xffff);
}

#ifdef _WIN32

#define PIPE_PREFIX "\\\\.\\pipe\\ez-pipe-"

CAMLprim value ez_pipe_create(value unit)
{
  size_t len = sizeof(PIPE_PREFIX) + 16;
  char *path = caml_stat_alloc(len);
  HANDLE handle;
  strcpy(path, PIPE_PREFIX);
  while (1) {
    randomize_suffix(path + sizeof(PIPE_PREFIX) - 1);
    /* The first instance flag makes the creation fail if the name exists */
    handle = CreateNamedPipeA(
      path, PIPE_ACCESS_INBOUND | FILE_FLAG_FIRST_PIPE_INSTANCE,
      PIPE_TYPE_BYTE | PIPE_WAIT | PIPE_REJECT_REMOTE_CLIENTS,
      1, 0, 4096, 0, NULL);
    if (handle != INVALID_HANDLE_VALUE) {
      break;
    }
    DWORD err = GetLastError();
    if (err != ERROR_ACCESS_DENIED) {
      caml_stat_free(path);
      caml_win32_maperr(err);
      caml_uerror("CreateNamedPipe", Nothing);
    }
  }
  struct ez_pipe *p = caml_stat_alloc(sizeof(struct ez_pipe));
  p->path = path;
  p->deleted = 0;
  p->handle = handle;
  p->waiting = 0;
  return alloc_pipe(p);
}

CAMLprim value ez_pipe_wait_writer(value vpipe)
{
  CAMLparam1(vpipe);
  struct ez_pipe *p = EzPipe_val(vpipe);
  if (p->deleted) {
    caml_unix_error(ENOENT, "ez_pipe_wait_writer", Nothing);
  }
  /* [deleted] and [waiting] are only accessed with the runtime lock: the
     last of [ez_pipe_wait_writer] and [ez_pipe_delete] closes the handle */
  HANDLE handle = p->handle;
  p->waiting = 1;
  caml_enter_blocking_section();
  DWORD err = ConnectNamedPipe(handle, NULL) ? ERROR_SUCCESS : GetLastError();
  caml_leave_blocking_section();
  p->waiting = 0;
  /* The writer may have connected before, and even closed its end already:
     the data it wrote remains readable */
  if (err == ERROR_PIPE_CONNECTED || err == ERROR_NO_DATA) {
    err = ERROR_SUCCESS;
  }
  HANDLE dup = INVALID_HANDLE_VALUE;
  if (err == ERROR_SUCCESS
      && !DuplicateHandle(GetCurrentProcess(), handle, GetCurrentProcess(),
                          &dup, 0, FALSE, DUPLICATE_SAME_ACCESS)) {
    err = GetLastError();
  }
  if (p->deleted) {
    CloseHandle(handle);
    p->handle = INVALID_HANDLE_VALUE;
  }
  if (err != ERROR_SUCCESS) {
    caml_win32_maperr(err);
    caml_uerror("ConnectNamedPipe", Nothing);
  }
  CAMLreturn(caml_win32_alloc_handle(dup));
}

CAMLprim value ez_pipe_delete(value vpipe)
{
  struct ez_pipe *p = EzPipe_val(vpipe);
  if (p->deleted) {
    return Val_unit;
  }
  p->deleted = 1;
  /* A client that connects releases a ConnectNamedPipe in progress; this
     fails if a writer is already connected */
  HANDLE client =
    CreateFileA(p->path, GENERIC_WRITE, 0, NULL, OPEN_EXISTING, 0, NULL);
  if (client != INVALID_HANDLE_VALUE) {
    CloseHandle(client);
  }
  if (!p->waiting) {
    CloseHandle(p->handle);
    p->handle = INVALID_HANDLE_VALUE;
  }
  return Val_unit;
}

#else

#define PIPE_PREFIX "/ez-pipe-"

CAMLprim value ez_pipe_create(value unit)
{
  CAMLparam1(unit);
  CAMLlocal1(vpath);
  const char *dir = getenv("TMPDIR");
  if (dir == NULL || dir[0] == '\0') {
    dir = "/tmp";
  }
  size_t len = strlen(dir) + sizeof(PIPE_PREFIX) + 16;
  char *path = caml_stat_alloc(len);
  int prefix_len = snprintf(path, len, "%s" PIPE_PREFIX, dir);
  while (1) {
    randomize_suffix(path + prefix_len);
    /* Fails if the name exists */
    if (mkfifo(path, 0600) == 0) {
      break;
    }
    if (errno != EEXIST) {
      int err = errno;
      vpath = caml_copy_string(path);
      caml_stat_free(path);
      caml_unix_error(err, "mkfifo", vpath);
    }
  }
  struct ez_pipe *p = caml_stat_alloc(sizeof(struct ez_pipe));
  p->path = path;
  p->deleted = 0;
  CAMLreturn(alloc_pipe(p));
}

CAMLprim value ez_pipe_wait_writer(value vpipe)
{
  CAMLparam1(vpipe);
  struct ez_pipe *p = EzPipe_val(vpipe);
  if (p->deleted) {
    caml_unix_error(ENOENT, "ez_pipe_wait_writer", Nothing);
  }
  /* [p] stays allocated meanwhile, since [vpipe] is a root */
  int fd, err;
  caml_enter_blocking_section();
  do {
    fd = open(p->path, O_RDONLY | O_CLOEXEC);
    err = errno;
  } while (fd == -1 && err == EINTR);
  caml_leave_blocking_section();
  if (fd == -1) {
    caml_unix_error(err, "open", caml_copy_string(p->path));
  }
  CAMLreturn(Val_int(fd));
}

CAMLprim value ez_pipe_delete(value vpipe)
{
  CAMLparam1(vpipe);
  struct ez_pipe *p = EzPipe_val(vpipe);
  if (p->deleted) {
    CAMLreturn(Val_unit);
  }
  p->deleted = 1;
  /* A writer that opens the pipe releases an [open] in progress; this fails
     with ENXIO if there is no reader */
  int fd = open(p->path, O_WRONLY | O_NONBLOCK | O_CLOEXEC);
  if (fd != -1) {
    close(fd);
  }
  if (unlink(p->path) == -1) {
    caml_uerror("unlink", caml_copy_string(p->path));
  }
  CAMLreturn(Val_unit);
}

#endif
