#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/unixsupport.h>
#include <errno.h>
#include <time.h>

#ifndef _WIN32
#include <sys/uio.h>
#include <unistd.h>
#endif

/* ax_epoch_seconds () -> int
   CLOCK_REALTIME_COARSE on Linux (vDSO, no allocation, ~ns); time(NULL)
   elsewhere. [@@noalloc]: returns an unboxed immediate. */
CAMLprim value ax_epoch_seconds(value unit)
{
  (void)unit;
#ifdef __linux__
  struct timespec ts;
  if (clock_gettime(CLOCK_REALTIME_COARSE, &ts) == 0)
    return Val_int((int)ts.tv_sec);
#endif
  return Val_int((int)time(NULL));
}

#define AX_IOV_MAX 64

static void check_slice(value vbuf, int ofs, int len)
{
  mlsize_t blen = caml_string_length(vbuf);
  if (ofs < 0 || len < 0 || (mlsize_t)ofs > blen
      || (mlsize_t)len > blen - (mlsize_t)ofs)
    caml_invalid_argument("writev: slice out of bounds");
}

#ifndef _WIN32

static void push_iov(struct iovec *iov, int *n, value vbuf, int ofs, int len)
{
  if (len <= 0)
    return;
  check_slice(vbuf, ofs, len);
  iov[*n].iov_base = Bytes_val(vbuf) + ofs;
  iov[*n].iov_len = (size_t)len;
  (*n)++;
}

static int ax_writev_syscall(int fd, struct iovec *iov, int iovcnt)
{
  int n;
  do {
    n = writev(fd, iov, (int)iovcnt);
  } while (n < 0 && errno == EINTR);
  if (n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK))
    return -1;
  if (n < 0)
    caml_unix_error(errno, "writev", Nothing);
  return n;
}

/* ax_writev_arrays fd datas offs lens count -> int
   Exactly 5 arguments — the native/bytecode FFI cutoff, so no
   *_bytecode wrapper is needed. [datas]/[offs]/[lens] are parallel
   arrays; only the first [count] entries are read, zero-length slices
   are skipped, and at most AX_IOV_MAX slices are written per call
   (callers loop for the rest). Returns bytes written, 0 when every
   slice is empty, -1 on EAGAIN/EWOULDBLOCK (zero-allocation
   backpressure), and raises [Unix.Unix_error] on fatal errors. The
   runtime lock is never released while holding heap pointers. */
CAMLprim value ax_writev_arrays(value vfd, value vdatas, value voffs,
                                value vlens, value vcount)
{
  struct iovec iov[AX_IOV_MAX];
  int cnt = Int_val(vcount);
  int n = 0;
  int i;
  if (cnt < 0 || (mlsize_t)cnt > Wosize_val(vdatas)
      || (mlsize_t)cnt > Wosize_val(voffs)
      || (mlsize_t)cnt > Wosize_val(vlens))
    caml_invalid_argument("writev_arrays: count out of bounds");
  for (i = 0; i < cnt && n < AX_IOV_MAX; i++)
    push_iov(iov, &n, Field(vdatas, i), Int_val(Field(voffs, i)),
             Int_val(Field(vlens, i)));
  if (n == 0)
    return Val_int(0);
  return Val_int(ax_writev_syscall(Int_val(vfd), iov, n));
}

#else /* _WIN32 */

/* Windows has no writev; send() the first non-empty slice. The caller
   advances by the returned count and re-issues for the remainder. */
static int ax_send_first(value vfd, value vdatas, value voffs, value vlens,
                         int cnt)
{
  int i;
  for (i = 0; i < cnt; i++)
  {
    value vb = Field(vdatas, i);
    int ofs = Int_val(Field(voffs, i));
    int len = Int_val(Field(vlens, i));
    char *base;
    int sent;
    if (len > 0)
    {
      check_slice(vb, ofs, len);
      base = Bytes_val(vb) + ofs;
      sent = send(Socket_val(vfd), base, len, 0);
      if (sent < 0 && (WSAGetLastError() == WSAEWOULDBLOCK))
        return -1;
      if (sent < 0)
        caml_unix_error(WSAGetLastError(), "send", Nothing);
      return sent;
    }
  }
  return 0;
}

CAMLprim value ax_writev_arrays(value vfd, value vdatas, value voffs,
                                value vlens, value vcount)
{
  int cnt = Int_val(vcount);
  if (cnt < 0 || (mlsize_t)cnt > Wosize_val(vdatas)
      || (mlsize_t)cnt > Wosize_val(voffs)
      || (mlsize_t)cnt > Wosize_val(vlens))
    caml_invalid_argument("writev_arrays: count out of bounds");
  return Val_int(ax_send_first(vfd, vdatas, voffs, vlens, cnt));
}

#endif
