/* The part of Simplex.Watch that talks to kqueue (macOS and the BSDs).  The
 * layout of struct kevent differs between the systems (FreeBSD 12 added
 * fields), so C does the work and Haskell sees only ints.  On other systems
 * this file has no code. */

#if defined(__APPLE__) || defined(__FreeBSD__) || defined(__NetBSD__) \
    || defined(__OpenBSD__) || defined(__DragonFly__)

#include <sys/types.h>
#include <sys/event.h>
#include <sys/time.h>
#include <fcntl.h>
#include <time.h>
#include <unistd.h>

#ifndef O_EVTONLY
#define O_EVTONLY O_RDONLY
#endif

/* A new kqueue, or -1. */
int simplex_kqueue(void)
{
    int kq = kqueue();
    if (kq >= 0)
        (void) fcntl(kq, F_SETFD, FD_CLOEXEC);
    return kq;
}

/* Opens a file or a folder and asks the queue to tell when it is written to,
 * extended, renamed, deleted or changed.  The events are cleared when they
 * are read, and wait in the queue until then.  The result is the descriptor
 * of the file (closing it ends the watch), or -1. */
int simplex_kq_watch(int kq, const char *path)
{
    struct kevent ev;
    int fd = open(path, O_EVTONLY);
    if (fd < 0)
        return -1;
    (void) fcntl(fd, F_SETFD, FD_CLOEXEC);
    EV_SET(&ev, fd, EVFILT_VNODE, EV_ADD | EV_CLEAR,
           NOTE_WRITE | NOTE_EXTEND | NOTE_DELETE | NOTE_RENAME | NOTE_ATTRIB
           | NOTE_LINK | NOTE_REVOKE, 0, NULL);
    if (kevent(kq, &ev, 1, NULL, 0, NULL) < 0) {
        close(fd);
        return -1;
    }
    return fd;
}

/* Takes all the events out of the queue without waiting; tells how many there
 * were. */
int simplex_kq_drain(int kq)
{
    struct kevent evs[16];
    struct timespec zero;
    int total = 0, n;
    zero.tv_sec = 0;
    zero.tv_nsec = 0;
    while ((n = kevent(kq, NULL, 0, evs, 16, &zero)) > 0)
        total += n;
    return total;
}

#else

/* an empty file is not allowed by the standard */
typedef int simplex_kqueue_unused;

#endif
