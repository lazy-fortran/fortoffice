/* A listening socket on 127.0.0.1 for fortoffice's local API: accepting
 * without waiting, reading one small request, answering, closing. POSIX
 * sockets, or Winsock on Windows. */
#include <string.h>
#include <stdlib.h>
#ifdef _WIN32
#include <winsock2.h>
#include <ws2tcpip.h>
typedef int socklen_t;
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
