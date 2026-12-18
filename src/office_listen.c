/* A listening socket on 127.0.0.1 for fortoffice's local API: accepting
 * without waiting, reading one small request, answering, closing. */
#include <arpa/inet.h>
#include <errno.h>
#include <fcntl.h>
#include <netinet/in.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/time.h>
#include <stdlib.h>
#include <strings.h>
#include <unistd.h>

/* A socket listening on a free port of 127.0.0.1, accepting without
 * waiting; its port in *port, -1 when there is none. */
int fortoffice_listen(int *port) {
    int fd = socket(AF_INET, SOCK_STREAM, 0), on = 1;
    struct sockaddr_in a;
    socklen_t n = sizeof a;
    if (fd < 0) return -1;
    setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, &on, sizeof on);
    memset(&a, 0, sizeof a);
    a.sin_family = AF_INET;
    a.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
    if (bind(fd, (struct sockaddr *)&a, sizeof a) || listen(fd, 8)) {
        close(fd);
        return -1;
    }
    getsockname(fd, (struct sockaddr *)&a, &n);
    *port = ntohs(a.sin_port);
    fcntl(fd, F_SETFL, fcntl(fd, F_GETFL) | O_NONBLOCK);
    return fd;
}

/* A waiting client, accepted without waiting: its socket, -1 for none. */
int fortoffice_accept(int fd) {
    int c = accept(fd, NULL, NULL);
    if (c >= 0) fcntl(c, F_SETFL, fcntl(c, F_GETFL) | O_NONBLOCK);
    return c;
}

/* What client c has sent so far, without waiting: bytes read into buf, 0
 * when nothing more is there yet, -1 once the client has closed. */
long fortoffice_read(int c, char *buf, long cap) {
    long r = recv(c, buf, (size_t)cap, 0);
    if (r > 0) return r;
    if (r == 0) return -1;
    return (errno == EAGAIN || errno == EWOULDBLOCK) ? 0 : -1;
}

/* An answer to client c, sent waiting, then the socket closed. */
void fortoffice_answer(int client, const char *text, long n) {
    long sent = 0;
    fcntl(client, F_SETFL, fcntl(client, F_GETFL) & ~O_NONBLOCK);
    while (sent < n) {
        long k = send(client, text + sent, (size_t)(n - sent), 0);
        if (k <= 0) break;
        sent += k;
    }
    close(client);
}
