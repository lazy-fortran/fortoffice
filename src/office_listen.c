/* A listening socket on 127.0.0.1 for fortoffice's local API: accepting
 * without waiting, reading one small request, answering, closing. POSIX
 * sockets, or Winsock on Windows. A watching thread wakes the event loop
 * when a client connects or sends, so an idle window draws no frames. */
#include <string.h>
#include <stdlib.h>
#ifdef _WIN32
#include <winsock2.h>
#include <ws2tcpip.h>
#include <windows.h>
typedef int socklen_t;
#define poll WSAPoll
#define CLOSE closesocket
static void unblock(int fd, int on) {
    u_long mode = on ? 1 : 0;
    ioctlsocket((SOCKET)fd, FIONBIO, &mode);
}
static int would_block(void) { return WSAGetLastError() == WSAEWOULDBLOCK; }
static void start(void) {
    static int started = 0;
    WSADATA w;
    if (!started && WSAStartup(MAKEWORD(2, 2), &w) == 0) started = 1;
}
#else
#include <arpa/inet.h>
#include <errno.h>
#include <fcntl.h>
#include <netinet/in.h>
#include <poll.h>
#include <pthread.h>
#include <sys/socket.h>
#include <unistd.h>
#define CLOSE close
static void unblock(int fd, int on) {
    int f = fcntl(fd, F_GETFL);
    fcntl(fd, F_SETFL, on ? (f | O_NONBLOCK) : (f & ~O_NONBLOCK));
}
static int would_block(void) { return errno == EAGAIN || errno == EWOULDBLOCK; }
static void start(void) {}
#endif

/* A socket listening on a free port of 127.0.0.1, accepting without
 * waiting; its port in *port, -1 when there is none. */
int fortoffice_listen(int *port) {
    int fd, on = 1;
    struct sockaddr_in a;
    socklen_t n = sizeof a;
    start();
    fd = (int)socket(AF_INET, SOCK_STREAM, 0);
    if (fd < 0) return -1;
    setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, (const char *)&on, sizeof on);
    memset(&a, 0, sizeof a);
    a.sin_family = AF_INET;
    a.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
    if (bind(fd, (struct sockaddr *)&a, sizeof a) || listen(fd, 8)) {
        CLOSE(fd);
        return -1;
    }
    getsockname(fd, (struct sockaddr *)&a, &n);
    *port = ntohs(a.sin_port);
    unblock(fd, 1);
    return fd;
}

/* A waiting client, accepted without waiting: its socket, -1 for none. */
int fortoffice_accept(int fd) {
    int c = (int)accept(fd, NULL, NULL);
    if (c >= 0) unblock(c, 1);
    return c;
}

/* What client c has sent so far, without waiting: bytes read into buf, 0
 * when nothing more is there yet, -1 once the client has closed. */
long fortoffice_read(int c, char *buf, long cap) {
    long r = recv(c, buf, (int)cap, 0);
    if (r > 0) return r;
    if (r == 0) return -1;
    return would_block() ? 0 : -1;
}

/* An answer to client c, sent waiting, then the socket closed. */
void fortoffice_answer(int client, const char *text, long n) {
    long sent = 0;
    unblock(client, 0);
    while (sent < n) {
        long k = send(client, text + sent, (int)(n - sent), 0);
        if (k <= 0) break;
        sent += k;
    }
    CLOSE(client);
}

/* --- the watching thread --------------------------------------------------
 * It waits until armed, then until the listening socket or the client being
 * read has something (or two seconds pass while a client is being read, so
 * a silent one times out), wakes the event loop and waits to be armed again
 * by the next look at the API. */
static struct {
    int listening, client, armed, started;
    void (*wake)(void);
#ifdef _WIN32
    CRITICAL_SECTION lock;
    CONDITION_VARIABLE cond;
#else
    pthread_mutex_t lock;
    pthread_cond_t cond;
#endif
} watch;

#ifdef _WIN32
#define LOCK() EnterCriticalSection(&watch.lock)
#define UNLOCK() LeaveCriticalSection(&watch.lock)
#define WAIT() SleepConditionVariableCS(&watch.cond, &watch.lock, INFINITE)
#define SIGNAL() WakeConditionVariable(&watch.cond)
#else
#define LOCK() pthread_mutex_lock(&watch.lock)
#define UNLOCK() pthread_mutex_unlock(&watch.lock)
#define WAIT() pthread_cond_wait(&watch.cond, &watch.lock)
#define SIGNAL() pthread_cond_signal(&watch.cond)
#endif

static void watch_loop(void) {
    struct pollfd fds[2];
    int n;
    for (;;) {
        LOCK();
        while (!watch.armed) WAIT();
        watch.armed = 0;
        fds[0].fd = watch.listening;
        fds[0].events = POLLIN;
        fds[0].revents = 0;
        n = 1;
        if (watch.client >= 0) {
            fds[1].fd = watch.client;
            fds[1].events = POLLIN;
            fds[1].revents = 0;
            n = 2;
        }
        UNLOCK();
        poll(fds, n, n == 2 ? 2000 : -1);
        watch.wake();
    }
}

#ifdef _WIN32
static DWORD WINAPI watch_run(LPVOID p) {
    (void)p;
    watch_loop();
    return 0;
}
#else
static void *watch_run(void *p) {
    (void)p;
    watch_loop();
    return NULL;
}
#endif

/* The thread watching listening socket fd, waking with wake(); 0 when it
 * runs, -1 when there is none (then the caller looks on its own). */
int fortoffice_watch(int fd, void (*wake)(void)) {
    if (watch.started) return 0;
    if (!wake || fd < 0) return -1;
    watch.listening = fd;
    watch.client = -1;
    watch.armed = 1;
    watch.wake = wake;
#ifdef _WIN32
    InitializeCriticalSection(&watch.lock);
    InitializeConditionVariable(&watch.cond);
    if (!CreateThread(NULL, 0, watch_run, NULL, 0, NULL)) return -1;
#else
    pthread_t t;
    pthread_mutex_init(&watch.lock, NULL);
    pthread_cond_init(&watch.cond, NULL);
    if (pthread_create(&t, NULL, watch_run, NULL)) return -1;
    pthread_detach(t);
#endif
    watch.started = 1;
    return 0;
}

/* Watching again, now also client (-1 for none). */
void fortoffice_arm(int client) {
    if (!watch.started) return;
    LOCK();
    watch.client = client;
    watch.armed = 1;
    SIGNAL();
    UNLOCK();
}
