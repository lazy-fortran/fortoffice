/* A scripted model for the tests: a child process on a free port of
 * 127.0.0.1 answers each POST with the next of its scripted event streams,
 * as an OpenAI-compatible server streams chat completions, and keeps the
 * request bodies it got in a file. */
#include <arpa/inet.h>
#include <netinet/in.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/wait.h>
#include <unistd.h>

static const char *script[] = {
    /* a tool call whose arguments arrive in two pieces */
    "data: {\"choices\":[{\"delta\":{\"role\":\"assistant\",\"content\":null}}]}\n\n"
    "data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"id\":\"c1\",\"type\":\"function\","
    "\"function\":{\"name\":\"office_edit\",\"arguments\":\"{\\\"edits\\\":[{\\\"op\\\":"
    "\\\"add_paragraph\\\",\\\"at\\\":\\\"end\\\",\\\"text\\\":\\\"Reviewed by \"}}]}}]}\n\n"
    "data: {\"choices\":[{\"delta\":{\"tool_calls\":[{\"index\":0,\"function\":{\"arguments\":"
    "\"Punchy.\\\"}]}\"}}]}}]}\n\n"
    "data: {\"choices\":[{\"delta\":{},\"finish_reason\":\"tool_calls\"}]}\n\n"
    "data: [DONE]\n\n",
    /* the answer in words, in two pieces */
    "data: {\"choices\":[{\"delta\":{\"content\":\"Do\"}}]}\n\n"
    "data: {\"choices\":[{\"delta\":{\"content\":\"ne.\"}}]}\n\n"
    "data: {\"choices\":[{\"delta\":{},\"finish_reason\":\"stop\"}]}\n\n"
    "data: [DONE]\n\n",
};

int fortoffice_model_server(const char *log, int *pid) {
    int fd = socket(AF_INET, SOCK_STREAM, 0);
    struct sockaddr_in a;
    socklen_t n = sizeof a;
    memset(&a, 0, sizeof a);
    a.sin_family = AF_INET;
    a.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
    if (fd < 0 || bind(fd, (struct sockaddr *)&a, sizeof a) || listen(fd, 4)) return -1;
    getsockname(fd, (struct sockaddr *)&a, &n);
    *pid = fork();
    if (*pid != 0) {
        close(fd);
        return ntohs(a.sin_port);
    }
    for (size_t k = 0; k < sizeof script / sizeof *script; k++) {
        int c = accept(fd, NULL, NULL);
        char buf[65536];
        size_t got = 0, want = 0;
        char *body;
        if (c < 0) break;
        /* the head, then Content-Length bytes of body */
        for (;;) {
            ssize_t r = recv(c, buf + got, sizeof buf - 1 - got, 0);
            if (r <= 0) break;
            got += (size_t)r;
            buf[got] = 0;
            body = strstr(buf, "\r\n\r\n");
            if (body) {
                char *cl = strstr(buf, "Content-Length: ");
                want = (size_t)(body - buf) + 4 + (cl ? (size_t)atol(cl + 16) : 0);
                if (got >= want) break;
            }
        }
        FILE *f = fopen(log, "a");
        if (f) {
            body = strstr(buf, "\r\n\r\n");
            fprintf(f, "%s\n", body ? body + 4 : "");
            fclose(f);
        }
        const char *head = "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nConnection: close\r\n\r\n";
        send(c, head, strlen(head), 0);
        send(c, script[k], strlen(script[k]), 0);
        close(c);
    }
    _exit(0);
}

void fortoffice_model_server_stop(int pid) {
    int st;
    kill(pid, SIGKILL);
    waitpid(pid, &st, 0);
}

/* A client in a child process: fortoffice_app_tool(name, arguments) as an
 * outside agent calls it while the window goes on drawing in the parent;
 * its answer (or error) goes to `out`. */
int fortoffice_app_tool(const char *name, const char *arguments, char *out, size_t cap, size_t *needed);
size_t fortoffice_last_error(char *out, size_t cap);

int fortoffice_test_client(const char *name, const char *arguments, const char *out) {
    int pid = fork();
    if (pid != 0) return pid;
    static char buf[200000];
    size_t needed = 0;
    int rc = fortoffice_app_tool(name, arguments, buf, sizeof buf, &needed);
    if (rc != 0) fortoffice_last_error(buf, sizeof buf);
    FILE *f = fopen(out, "w");
    if (f) {
        fprintf(f, "%d %s", rc, buf);
        fclose(f);
    }
    _exit(0);
}
