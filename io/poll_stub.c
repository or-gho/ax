#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <poll.h>
#include <unistd.h>

/* ax_poll fds events timeout_ms -> ready_count
   fds:     array of file descriptors (OCaml Unix.file_descr = int)
   events:  int array, in: requested event mask per fd, out: revents per fd
   timeout: milliseconds, -1 = infinite */
CAMLprim value ax_poll(value vfds, value vevents, value vtimeout)
{
  mlsize_t n = Wosize_val(vfds);
  struct pollfd *pfds = caml_stat_alloc(n * sizeof(struct pollfd));
  for (mlsize_t i = 0; i < n; i++) {
    pfds[i].fd = Int_val(Field(vfds, i));
    pfds[i].events = Int_val(Field(vevents, i));
    pfds[i].revents = 0;
  }
  int ready = poll(pfds, (nfds_t)n, Int_val(vtimeout));
  if (ready < 0) ready = 0;
  for (mlsize_t i = 0; i < n; i++)
    Store_field(vevents, i, Val_int(pfds[i].revents));
  caml_stat_free(pfds);
  return Val_int(ready);
}
