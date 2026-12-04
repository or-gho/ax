/* ax Poller: unified level-triggered readiness multiplexer.

   Backends: epoll (Linux), kqueue (macOS/BSD), poll (portable fallback).
   The readiness set lives in C: [wait] fills a pre-allocated
   {id, flags} array and returns the count; [event_id]/[event_flags]
   index it with no OCaml allocation. A per-poller wakeup descriptor
   (eventfd on Linux, self-pipe elsewhere) is registered at reserved
   id = -1 so [wakeup] can interrupt a blocked [wait] cross-domain.

   Ownership: single-domain for add/modify/remove/wait/close;
   [wakeup] and the GC finalizer are the only cross-thread entries and
   are guarded by [ax_poller_wake_lock]. */

#define _GNU_SOURCE
#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/unixsupport.h>
#include <errno.h>
#include <poll.h>
#include <stdatomic.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>
#include <fcntl.h>

#if defined(__linux__)
#include <sys/epoll.h>
#include <sys/eventfd.h>
#define AX_POLL_EPOLL 1
#elif defined(__APPLE__) || defined(__FreeBSD__) || defined(__OpenBSD__) \
    || defined(__NETBSD__)
#include <sys/event.h>
#include <sys/time.h>
#define AX_POLL_KQUEUE 1
#endif

#define AX_BACKEND_EPOLL 1
#define AX_BACKEND_KQUEUE 2
#define AX_BACKEND_POLL 3

#define AX_FLAG_READ 1
#define AX_FLAG_WRITE 2
#define AX_FLAG_ERROR 4
#define AX_FLAG_HUP 8

#define AX_WAKE_ID (-1)

struct ax_ev
{
  int id;
  int flags;
};

/* Per-fd registration slot for the kqueue/poll backends. [want] is the
   desired enabled mask; [en] the currently-enabled mask; [reg] the set
   of kqueue notes that exist (enabled or disabled via EV_DISABLE). */
typedef struct
{
  int fd;
  int id;
  int want;
  int en;
  int reg;
} ax_slot;

typedef struct
{
  int backend; /* AX_BACKEND_* */
  int kq;      /* epoll fd / kqueue fd; -1 for poll or when closed */
  int wake_r;
  int wake_w;
  int wake_eventfd;
  int max_events;
  int last_n;
  atomic_int closed;
  struct ax_ev *events;   /* max_events entries, filled by wait */
  ax_slot *slots;         /* kqueue/poll registry */
  int nslots;
  int slotcap;
  void *native_evs;       /* struct epoll_event[] or struct kevent[] */
  struct pollfd *pfds;    /* poll backend scratch: [0]=wakeup, then slots */
} ax_poller;

/* Serializes [wakeup] against [close] on the wakeup fds only; the ops
   are rare so a single global spinlock is sufficient. */
static atomic_flag ax_poller_wake_lock = ATOMIC_FLAG_INIT;

static void lock_wake (void)
{
  while (atomic_flag_test_and_set (&ax_poller_wake_lock))
    ;
}

static void unlock_wake (void)
{
  atomic_flag_clear (&ax_poller_wake_lock);
}

/* Frees C allocations and closes fds. Idempotent via [closed]. */
static void poller_cleanup (ax_poller *p)
{
  if (atomic_load (&p->closed))
    return;
  atomic_store (&p->closed, 1);
  /* Wake fds go first under the lock so an in-flight [wakeup] either
     completes its write or observes [closed] and skips. */
  lock_wake ();
  if (p->wake_r >= 0)
    {
      close (p->wake_r);
      p->wake_r = -1;
    }
  if (p->wake_w >= 0 && p->wake_w != p->wake_r)
    {
      close (p->wake_w);
      p->wake_w = -1;
    }
  else
    p->wake_w = -1;
  unlock_wake ();
  if (p->kq >= 0)
    {
      close (p->kq);
      p->kq = -1;
    }
  free (p->events);
  p->events = NULL;
  free (p->slots);
  p->slots = NULL;
  p->nslots = 0;
  p->slotcap = 0;
  free (p->native_evs);
  p->native_evs = NULL;
  free (p->pfds);
  p->pfds = NULL;
}

static void poller_finalize (value v)
{
  poller_cleanup ((ax_poller *) Data_custom_val (v));
}

static struct custom_operations ax_poller_ops = {
  "ax.io.poller",
  poller_finalize,
  custom_compare_default,
  custom_hash_default,
  custom_serialize_default,
  custom_deserialize_default,
  custom_compare_ext_default,
  custom_fixed_length_default
};

static void set_cloexec (int fd)
{
  if (fd >= 0)
    fcntl (fd, F_SETFD, FD_CLOEXEC);
}

static int make_wakeup (int *wr, int *ww, int *is_eventfd)
{
#if defined(__linux__)
  int fd = eventfd (0, EFD_NONBLOCK | EFD_CLOEXEC);
  if (fd < 0 && (errno == ENOSYS || errno == EINVAL))
    {
      fd = eventfd (0, 0);
      if (fd >= 0)
        {
          fcntl (fd, F_SETFL, fcntl (fd, F_GETFL, 0) | O_NONBLOCK);
          set_cloexec (fd);
        }
    }
  if (fd >= 0)
    {
      *wr = fd;
      *ww = fd;
      *is_eventfd = 1;
      return 0;
    }
#endif
  {
    int pfd[2];
    if (pipe (pfd) < 0)
      return -1;
    fcntl (pfd[0], F_SETFL, fcntl (pfd[0], F_GETFL, 0) | O_NONBLOCK);
    fcntl (pfd[1], F_SETFL, fcntl (pfd[1], F_GETFL, 0) | O_NONBLOCK);
    set_cloexec (pfd[0]);
    set_cloexec (pfd[1]);
    *wr = pfd[0];
    *ww = pfd[1];
    *is_eventfd = 0;
    return 0;
  }
}

/* Drains the wakeup descriptor after wait observed it. */
static void drain_wakeup (ax_poller *p)
{
  char buf[256];
  if (p->wake_eventfd)
    {
      uint64_t v;
      while (read (p->wake_r, &v, sizeof v) == (ssize_t) sizeof v)
        ;
      return;
    }
  while (read (p->wake_r, buf, sizeof buf) > 0)
    ;
}

static int slot_find (ax_poller *p, int fd)
{
  for (int i = 0; i < p->nslots; i++)
    if (p->slots[i].fd == fd)
      return i;
  return -1;
}

static ax_slot *slot_reserve (ax_poller *p)
{
  if (p->nslots >= p->slotcap)
    {
      int ncap = p->slotcap == 0 ? 64 : p->slotcap * 2;
      /* Grow the poll scratch first: an oversized pfds is harmless
         (wait only reads nslots + 1 entries), a too-small one is not. */
      if (p->backend == AX_BACKEND_POLL)
        {
          struct pollfd *np =
            realloc (p->pfds, ((size_t) ncap + 1) * sizeof (struct pollfd));
          if (np == NULL)
            return NULL;
          p->pfds = np;
        }
      ax_slot *ns = realloc (p->slots, (size_t) ncap * sizeof (ax_slot));
      if (ns == NULL)
        return NULL;
      p->slots = ns;
      p->slotcap = ncap;
    }
  return &p->slots[p->nslots++];
}

static int want_to_poll_events (int want)
{
  int ev = 0;
  if (want & AX_FLAG_READ)
    ev |= POLLIN;
  if (want & AX_FLAG_WRITE)
    ev |= POLLOUT;
  return ev;
}

static int poll_flags (int rev)
{
  int f = 0;
  if (rev & (POLLIN | POLLPRI))
    f |= AX_FLAG_READ;
  if (rev & POLLOUT)
    f |= AX_FLAG_WRITE;
  if (rev & (POLLERR | POLLNVAL))
    f |= AX_FLAG_ERROR;
  if (rev & (POLLHUP | POLLRDHUP))
    f |= AX_FLAG_HUP;
  return f;
}

#ifdef AX_POLL_EPOLL
static int epoll_flags (uint32_t ev)
{
  int f = 0;
  if (ev & EPOLLIN)
    f |= AX_FLAG_READ;
  if (ev & EPOLLOUT)
    f |= AX_FLAG_WRITE;
  if (ev & EPOLLERR
#ifdef EPOLLNVAL
      || ev & EPOLLNVAL
#endif
      )
    f |= AX_FLAG_ERROR;
  if (ev & EPOLLHUP)
    f |= AX_FLAG_HUP;
  return f;
}
#endif

#ifdef AX_POLL_KQUEUE
static int kqueue_filter_flags (struct kevent *kev)
{
  int f = 0;
  if (kev->filter == EVFILT_READ)
    f |= AX_FLAG_READ;
  else if (kev->filter == EVFILT_WRITE)
    f |= AX_FLAG_WRITE;
  if (kev->flags & EV_ERROR)
    f |= AX_FLAG_ERROR;
  if (kev->fflags & (NOTE_HUP | NOTE_ERR))
    f |= AX_FLAG_ERROR;
  if (kev->fflags & NOTE_HUP)
    f |= AX_FLAG_HUP;
  if (kev->flags & EV_EOF)
    f |= AX_FLAG_HUP;
  return f;
}
#endif

#ifdef AX_POLL_EPOLL
static void epoll_add_fd (ax_poller *p, int fd, int id, int want)
{
  struct epoll_event ev;
  ev.events = 0;
  if (want & AX_FLAG_READ)
    ev.events |= EPOLLIN;
  if (want & AX_FLAG_WRITE)
    ev.events |= EPOLLOUT;
  ev.events |= EPOLLERR | EPOLLHUP;
  ev.data.u64 = (uint64_t) (intptr_t) id;
  if (epoll_ctl (p->kq, EPOLL_CTL_ADD, fd, &ev) < 0)
    {
      if (errno == EEXIST)
        {
          if (epoll_ctl (p->kq, EPOLL_CTL_MOD, fd, &ev) < 0)
            caml_unix_error (errno, "epoll_ctl", Nothing);
        }
      else
        caml_unix_error (errno, "epoll_ctl", Nothing);
    }
}
#endif

#ifdef AX_POLL_KQUEUE
/* EVFILT_READ/WRITE note changes for one fd. [reg] tracks which notes
   exist so EV_DISABLE is only issued for previously-added filters. */
static void kqueue_change (ax_poller *p, int fd, int id, int want, int old_reg)
{
  struct kevent ch[4];
  int nch = 0;
  /* EV_ADD|EV_ENABLE both registers and (re)enables; EV_DISABLE keeps
     the note but stops events — level-triggered semantics on both. */
  if (want & AX_FLAG_READ)
    EV_SET (&ch[nch++], (uintptr_t) fd, EVFILT_READ, EV_ADD | EV_ENABLE, 0, 0,
            (void *) (intptr_t) id);
  else if (old_reg & AX_FLAG_READ)
    EV_SET (&ch[nch++], (uintptr_t) fd, EVFILT_READ, EV_DISABLE, 0, 0,
            (void *) (intptr_t) id);
  if (want & AX_FLAG_WRITE)
    EV_SET (&ch[nch++], (uintptr_t) fd, EVFILT_WRITE, EV_ADD | EV_ENABLE, 0, 0,
            (void *) (intptr_t) id);
  else if (old_reg & AX_FLAG_WRITE)
    EV_SET (&ch[nch++], (uintptr_t) fd, EVFILT_WRITE, EV_DISABLE, 0, 0,
            (void *) (intptr_t) id);
  if (nch > 0 && kevent (p->kq, ch, nch, NULL, 0, NULL) < 0)
    caml_unix_error (errno, "kevent", Nothing);
}
#endif

#ifdef AX_POLL_KQUEUE
/* Upserts [fd]'s slot record (used by the kqueue backend). */
static void slot_upsert (ax_poller *p, int fd, int id, int want)
{
  int idx = slot_find (p, fd);
  if (idx < 0)
    {
      ax_slot *s = slot_reserve (p);
      if (s == NULL)
        caml_raise_out_of_memory ();
      s->fd = fd;
      s->id = id;
      s->want = want;
      s->en = want;
      s->reg = want;
    }
  else
    {
      p->slots[idx].id = id;
      p->slots[idx].want = want;
      p->slots[idx].en = want;
      p->slots[idx].reg |= want;
    }
}
#endif

/* Poll-backend upsert: no kernel registration, just the slot table. */
static void poll_upsert (ax_poller *p, int fd, int id, int want)
{
  int idx = slot_find (p, fd);
  if (idx < 0)
    {
      ax_slot *s = slot_reserve (p);
      if (s == NULL)
        caml_raise_out_of_memory ();
      s->fd = fd;
      s->id = id;
      s->want = want;
      s->en = 0;
      s->reg = 0;
    }
  else
    {
      p->slots[idx].id = id;
      p->slots[idx].want = want;
    }
}

/* Registers or updates interest for [fd] with user id [id]. */
static void backend_add (ax_poller *p, int fd, int id, int want)
{
  if (p->backend == AX_BACKEND_EPOLL)
    {
#ifdef AX_POLL_EPOLL
      epoll_add_fd (p, fd, id, want);
#else
      caml_failwith ("epoll backend unavailable");
#endif
    }
#ifdef AX_POLL_KQUEUE
  else if (p->backend == AX_BACKEND_KQUEUE)
    {
      int idx = slot_find (p, fd);
      int old_reg = idx >= 0 ? p->slots[idx].reg : 0;
      kqueue_change (p, fd, id, want, old_reg);
      slot_upsert (p, fd, id, want);
    }
#endif
  else /* poll */
    poll_upsert (p, fd, id, want);
}

/* Removes all interest for [fd]; tolerates already-closed fds. */
static void backend_remove (ax_poller *p, int fd)
{
  if (p->backend == AX_BACKEND_EPOLL)
    {
      if (epoll_ctl (p->kq, EPOLL_CTL_DEL, fd, NULL) < 0)
        {
          int e = errno;
          /* ESRCH: transient teardown/race cleanup — the fd is already
             gone from the set, which is the desired end state. */
          if (e != ENOENT && e != EBADF && e != ESRCH)
            caml_unix_error (e, "epoll_ctl", Nothing);
        }
      return;
    }
  int idx = slot_find (p, fd);
  if (idx < 0)
    return;
#ifdef AX_POLL_KQUEUE
  if (p->backend == AX_BACKEND_KQUEUE)
    {
      ax_slot *s = &p->slots[idx];
      struct kevent ch[2];
      int nch = 0;
      if (s->reg & AX_FLAG_READ)
        EV_SET (&ch[nch++], (uintptr_t) fd, EVFILT_READ, EV_DELETE, 0, 0,
                (void *) (intptr_t) s->id);
      if (s->reg & AX_FLAG_WRITE)
        EV_SET (&ch[nch++], (uintptr_t) fd, EVFILT_WRITE, EV_DELETE, 0, 0,
                (void *) (intptr_t) s->id);
      if (nch > 0 && kevent (p->kq, ch, nch, NULL, 0, NULL) < 0
          && errno != ENOENT)
        caml_unix_error (errno, "kevent", Nothing);
    }
#endif
  p->slots[idx] = p->slots[p->nslots - 1];
  p->nslots--;
}

/* Resolves the requested backend code to a compiled backend, or
   raises [Failure] when a forced backend is unsupported. */
static int select_backend (int req)
{
#if defined(AX_POLL_EPOLL)
  if (req == 0 || req == AX_BACKEND_EPOLL)
    return AX_BACKEND_EPOLL;
#endif
#if defined(AX_POLL_KQUEUE)
  if (req == 0 || req == AX_BACKEND_KQUEUE)
    return AX_BACKEND_KQUEUE;
#endif
  if (req == 0 || req == AX_BACKEND_POLL)
    return AX_BACKEND_POLL;
  caml_failwith (req == AX_BACKEND_EPOLL
                   ? "epoll is not supported on this platform"
                   : req == AX_BACKEND_KQUEUE
                       ? "kqueue is not supported on this platform"
                       : "poll is not supported on this platform");
}

/* Opens the backend control descriptor into [p->kq]; poll needs none. */
static void open_backend (ax_poller *p)
{
  if (p->backend == AX_BACKEND_EPOLL)
    {
#ifdef AX_POLL_EPOLL
      p->kq = epoll_create1 (EPOLL_CLOEXEC);
      if (p->kq < 0 && errno == EINVAL)
        {
          p->kq = epoll_create (1);
          set_cloexec (p->kq);
        }
#else
      p->kq = -1;
#endif
    }
#ifdef AX_POLL_KQUEUE
  else if (p->backend == AX_BACKEND_KQUEUE)
    {
      p->kq = kqueue ();
      set_cloexec (p->kq);
    }
#endif
  if (p->kq < 0 && p->backend != AX_BACKEND_POLL)
    {
      int e = errno;
      poller_cleanup (p);
      caml_unix_error (e, "poller_create", Nothing);
    }
}

/* Allocates the backend-native event scratch buffer. */
static void alloc_native_evs (ax_poller *p)
{
#ifdef AX_POLL_EPOLL
  if (p->backend == AX_BACKEND_EPOLL)
    p->native_evs = malloc ((size_t) p->max_events * sizeof (struct epoll_event));
#endif
#ifdef AX_POLL_KQUEUE
  if (p->backend == AX_BACKEND_KQUEUE)
    p->native_evs = malloc ((size_t) p->max_events * sizeof (struct kevent));
#endif
  if (p->native_evs == NULL && p->backend != AX_BACKEND_POLL)
    {
      poller_cleanup (p);
      caml_raise_out_of_memory ();
    }
}

/* Registers the wakeup fd at reserved id -1 on kqueue/epoll. */
static void register_wakeup (ax_poller *p)
{
  if (p->backend == AX_BACKEND_EPOLL)
    {
#ifdef AX_POLL_EPOLL
      struct epoll_event ev;
      memset (&ev, 0, sizeof ev);
      ev.events = EPOLLIN;
      ev.data.u64 = (uint64_t) (intptr_t) AX_WAKE_ID;
      if (epoll_ctl (p->kq, EPOLL_CTL_ADD, p->wake_r, &ev) < 0)
        {
          int e = errno;
          poller_cleanup (p);
          caml_unix_error (e, "epoll_ctl", Nothing);
        }
#endif
    }
#ifdef AX_POLL_KQUEUE
  else if (p->backend == AX_BACKEND_KQUEUE)
    {
      struct kevent ch;
      EV_SET (&ch, (uintptr_t) p->wake_r, EVFILT_READ, EV_ADD | EV_ENABLE, 0, 0,
              (void *) (intptr_t) AX_WAKE_ID);
      if (kevent (p->kq, &ch, 1, NULL, 0, NULL) < 0)
        {
          int e = errno;
          poller_cleanup (p);
          caml_unix_error (e, "kevent", Nothing);
        }
    }
#endif
}

/* Poll-backend scratch: slot table plus pfds (index 0 = wakeup fd). */
static void alloc_poll_scratch (ax_poller *p)
{
  p->slotcap = 64;
  p->slots = calloc ((size_t) p->slotcap, sizeof (ax_slot));
  p->pfds = calloc ((size_t) p->slotcap + 1, sizeof (struct pollfd));
  if (p->slots == NULL || p->pfds == NULL)
    {
      poller_cleanup (p);
      caml_raise_out_of_memory ();
    }
}

/* Zero-initializes a fresh custom-block payload. */
static void poller_init (ax_poller *p, int backend, int max_events)
{
  memset (p, 0, sizeof (*p));
  p->backend = backend;
  p->kq = -1;
  p->wake_r = -1;
  p->wake_w = -1;
  p->wake_eventfd = 0;
  p->max_events = max_events;
  p->last_n = 0;
  atomic_store (&p->closed, 0);
}

CAMLprim value ax_poller_create (value vbackend, value vmax_events)
{
  int max_events = Int_val (vmax_events);
  ax_poller *p;
  value v;

  if (max_events < 1 || max_events > 1000000)
    caml_invalid_argument ("ax_poller_create: max_events out of range");
  if (Int_val (vbackend) < 0 || Int_val (vbackend) > 3)
    caml_invalid_argument ("ax_poller_create: unknown backend code");
  int backend = select_backend (Int_val (vbackend));

  v = caml_alloc_custom (&ax_poller_ops, sizeof (ax_poller), 0, 1);
  p = (ax_poller *) Data_custom_val (v);
  poller_init (p, backend, max_events);

  p->events = malloc ((size_t) max_events * sizeof (struct ax_ev));
  if (p->events == NULL)
    {
      poller_cleanup (p);
      caml_raise_out_of_memory ();
    }

  open_backend (p);
  alloc_native_evs (p);
  if (make_wakeup (&p->wake_r, &p->wake_w, &p->wake_eventfd) < 0)
    {
      int e = errno;
      poller_cleanup (p);
      caml_unix_error (e, "poller_create", Nothing);
    }
  register_wakeup (p);
  if (backend == AX_BACKEND_POLL)
    alloc_poll_scratch (p);

  return v;
}

CAMLprim value ax_poller_add (value v, value vfd, value vid, value vread,
                              value vwrite)
{
  ax_poller *p = (ax_poller *) Data_custom_val (v);
  int fd = Int_val (vfd);
  int id = Int_val (vid);
  int want = (Int_val (vread) ? AX_FLAG_READ : 0)
             | (Int_val (vwrite) ? AX_FLAG_WRITE : 0);
  if (atomic_load (&p->closed))
    caml_invalid_argument ("ax_poller_add: poller is closed");
  if (fd < 0)
    caml_invalid_argument ("ax_poller_add: fd < 0");
  if (id < 0)
    caml_invalid_argument ("ax_poller_add: id must be >= 0 (-1 is reserved)");
  backend_add (p, fd, id, want);
  return Val_unit;
}

CAMLprim value ax_poller_modify (value v, value vfd, value vid, value vread,
                                 value vwrite)
{
  ax_poller *p = (ax_poller *) Data_custom_val (v);
  int fd = Int_val (vfd);
  int id = Int_val (vid);
  int want = (Int_val (vread) ? AX_FLAG_READ : 0)
             | (Int_val (vwrite) ? AX_FLAG_WRITE : 0);
  if (atomic_load (&p->closed))
    caml_invalid_argument ("ax_poller_modify: poller is closed");
  if (fd < 0 || id < 0)
    caml_invalid_argument ("ax_poller_modify: fd/id out of range");
  backend_add (p, fd, id, want);
  return Val_unit;
}

CAMLprim value ax_poller_remove (value v, value vfd)
{
  ax_poller *p = (ax_poller *) Data_custom_val (v);
  int fd = Int_val (vfd);
  if (atomic_load (&p->closed))
    return Val_unit;
  if (fd < 0)
    caml_invalid_argument ("ax_poller_remove: fd < 0");
  backend_remove (p, fd);
  return Val_unit;
}

/* Poll backend: rebuild the pollfd array from slots. Must run before
   [caml_enter_blocking_section] — it reads the custom-block payload. */
static void poll_build_fds (ax_poller *p)
{
  struct pollfd *pfds = p->pfds;
  pfds[0].fd = p->wake_r;
  pfds[0].events = POLLIN;
  pfds[0].revents = 0;
  for (int i = 0; i < p->nslots; i++)
    {
      pfds[i + 1].fd = p->slots[i].fd;
      pfds[i + 1].events = want_to_poll_events (p->slots[i].want);
      pfds[i + 1].revents = 0;
    }
}

/* Issues the readiness syscall inside a blocking section, retrying
   on EINTR. All backend state is passed by value — the custom-block
   payload is copied to the C stack before blocking so no OCaml heap
   memory is touched while the domain is blocked. */
static int wait_syscall (int backend, int kq, void *native_evs, int max_events,
                         struct pollfd *pfds, int nslots, int timeout, int *err)
{
  int r;
  for (;;)
    {
      caml_enter_blocking_section ();
      if (backend == AX_BACKEND_EPOLL)
        r = epoll_wait (kq, (struct epoll_event *) native_evs, max_events,
                        timeout);
#ifdef AX_POLL_KQUEUE
      else if (backend == AX_BACKEND_KQUEUE)
        {
          struct timespec ts, *tsp = NULL;
          if (timeout >= 0)
            {
              ts.tv_sec = timeout / 1000;
              ts.tv_nsec = (long) (timeout % 1000) * 1000000L;
              tsp = &ts;
            }
          r = kevent (kq, NULL, 0, (struct kevent *) native_evs, max_events,
                      tsp);
        }
#endif
      else
        r = poll (pfds, (nfds_t) (nslots + 1), timeout);
      *err = errno;
      caml_leave_blocking_section ();
      if (r >= 0 || *err != EINTR)
        return r;
    }
}

/* Appends ready epoll events to [p->events], skipping the wakeup id. */
static int collect_epoll (ax_poller *p, int r, int *wake_seen)
{
  struct epoll_event *evs = (struct epoll_event *) p->native_evs;
  int m = 0;
  for (int i = 0; i < r && m < p->max_events; i++)
    {
      int id = (int) (intptr_t) evs[i].data.u64;
      if (id == AX_WAKE_ID)
        *wake_seen = 1;
      else
        {
          p->events[m].id = id;
          p->events[m].flags = epoll_flags (evs[i].events);
          m++;
        }
    }
  return m;
}

#ifdef AX_POLL_KQUEUE
/* Appends ready kevents to [p->events], coalescing read+write (and
   duplicates) for the same id into one entry. */
static int collect_kqueue (ax_poller *p, int r, int *wake_seen)
{
  struct kevent *kvs = (struct kevent *) p->native_evs;
  int m = 0;
  for (int i = 0; i < r; i++)
    {
      int id = (int) (intptr_t) kvs[i].udata;
      int f = kqueue_filter_flags (&kvs[i]);
      if (id == AX_WAKE_ID)
        {
          *wake_seen = 1;
          continue;
        }
      int j;
      for (j = 0; j < m; j++)
        if (p->events[j].id == id)
          {
            p->events[j].flags |= f;
            break;
          }
      if (j == m && m < p->max_events)
        {
          p->events[m].id = id;
          p->events[m].flags = f;
          m++;
        }
    }
  return m;
}
#endif

/* Appends ready pollfd entries to [p->events], skipping the wakeup fd
   at index 0. */
static int collect_poll (ax_poller *p, int *wake_seen)
{
  int m = 0;
  for (int i = 0; i <= p->nslots && m < p->max_events; i++)
    {
      if (p->pfds[i].revents == 0)
        continue;
      int id = i == 0 ? AX_WAKE_ID : p->slots[i - 1].id;
      if (id == AX_WAKE_ID)
        *wake_seen = 1;
      else
        {
          p->events[m].id = id;
          p->events[m].flags = poll_flags (p->pfds[i].revents);
          m++;
        }
    }
  return m;
}

CAMLprim value ax_poller_wait (value v, value vtimeout)
{
  /* [v] must be a registered GC root: the custom block may move while
     the domain is inside [caml_enter_blocking_section] (a stop-the-world
     collection on any domain can promote/compact it). Every field the
     syscall needs is copied to the C stack before blocking; afterwards
     the payload pointer is re-fetched so [events]/[last_n] are updated
     on the block's current location. */
  CAMLparam1 (v);
  ax_poller *p = (ax_poller *) Data_custom_val (v);
  int timeout = Int_val (vtimeout);
  int wake_seen = 0, m;

  if (timeout < -1)
    caml_invalid_argument ("ax_poller_wait: timeout_ms < -1");
  if (atomic_load (&p->closed))
    CAMLreturn (Val_int (0));
  /* Copy every field the syscall needs onto the C stack before the
     blocking section (the payload lives in the OCaml custom block). */
  int backend = p->backend;
  if (backend == AX_BACKEND_POLL)
    poll_build_fds (p);
  int e = 0;
  int r =
    wait_syscall (backend, p->kq, p->native_evs, p->max_events, p->pfds,
                  p->nslots, timeout, &e);
  p = (ax_poller *) Data_custom_val (v);
  if (r < 0)
    caml_unix_error (e, "ax_poller_wait", Nothing);

  /* Translate backend-native results into p->events[]. */
  if (p->backend == AX_BACKEND_EPOLL)
    m = collect_epoll (p, r, &wake_seen);
#ifdef AX_POLL_KQUEUE
  else if (p->backend == AX_BACKEND_KQUEUE)
    m = collect_kqueue (p, r, &wake_seen);
#endif
  else
    m = collect_poll (p, &wake_seen);

  if (wake_seen)
    drain_wakeup (p);
  p->last_n = m;
  CAMLreturn (Val_int (m));
}

CAMLprim value ax_poller_event_id (value v, value vi)
{
  ax_poller *p = (ax_poller *) Data_custom_val (v);
  int i = Int_val (vi);
  if (i < 0 || i >= p->last_n)
    caml_invalid_argument ("ax_poller_event_id: index out of range");
  return Val_int (p->events[i].id);
}

CAMLprim value ax_poller_event_flags (value v, value vi)
{
  ax_poller *p = (ax_poller *) Data_custom_val (v);
  int i = Int_val (vi);
  if (i < 0 || i >= p->last_n)
    caml_invalid_argument ("ax_poller_event_flags: index out of range");
  return Val_int (p->events[i].flags);
}

CAMLprim value ax_poller_wakeup (value v)
{
  ax_poller *p = (ax_poller *) Data_custom_val (v);
  if (atomic_load (&p->closed))
    return Val_unit;
  lock_wake ();
  if (!atomic_load (&p->closed) && p->wake_w >= 0)
    {
      if (p->wake_eventfd)
        {
          uint64_t one = 1;
          while (write (p->wake_w, &one, sizeof one) < 0 && errno == EINTR)
            ;
        }
      else
        {
          char b = 1;
          while (write (p->wake_w, &b, 1) < 0 && errno == EINTR)
            ;
        }
    }
  unlock_wake ();
  return Val_unit;
}

CAMLprim value ax_poller_close (value v)
{
  poller_cleanup ((ax_poller *) Data_custom_val (v));
  return Val_unit;
}

CAMLprim value ax_poller_backend_name (value v)
{
  ax_poller *p = (ax_poller *) Data_custom_val (v);
  const char *name =
    p->backend == AX_BACKEND_EPOLL   ? "epoll"
    : p->backend == AX_BACKEND_KQUEUE ? "kqueue"
                                      : "poll";
  return caml_copy_string (name);
}

/* Unix.file_descr is abstract in the stdlib but represented as an int;
   expose its numeric value so ids can be the descriptor number itself. */
CAMLprim value ax_descr_of_fd (value v)
{
  return Val_int (Int_val (v));
}

/* Test support: setenv/unsetenv bindings (stdlib exposes getenv only). */
CAMLprim value ax_setenv (value name, value val)
{
  setenv (String_val (name), String_val (val), 1);
  return Val_unit;
}

CAMLprim value ax_unsetenv (value name)
{
  unsetenv (String_val (name));
  return Val_unit;
}
