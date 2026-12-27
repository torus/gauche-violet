// -*- c-basic-offset: 4 -*-
#include <stdio.h>
#include <stdlib.h>
#include <unistd.h>
#include <assert.h>
#include <sys/socket.h>
#include <netinet/in.h>
#include <signal.h>
#include <string.h>
#include <getopt.h>

#include <uv.h>

#include <gauche.h>
#include <gauche/static.h>

#define DEFAULT_PORT 2222
#define DEFAULT_BACKLOG 128
#define MAX_CONNECTIONS 1024
#define IDLE_TIMEOUT_MS 30000

uv_loop_t *loop;
uv_timer_t timeout;

ScmObj result_proc = SCM_UNDEFINED;
ScmObj init_proc = SCM_UNDEFINED;
ScmObj dequeue_response_proc = SCM_UNDEFINED;
ScmObj new_conn_proc = SCM_UNDEFINED;
ScmObj read_proc = SCM_UNDEFINED;
ScmObj write_done_proc = SCM_UNDEFINED;
ScmObj disconnect_proc = SCM_UNDEFINED;
static int num_connections = 0;

void error_exit(ScmObj c)
{
    ScmObj m = Scm_ConditionMessage(c);
    if (SCM_FALSEP(m)) {
        Scm_Printf(SCM_CURERR, "gosh: Thrown unknown condition: %S\n", c);
    } else {
        Scm_ReportError(c, SCM_TRUE);
    }
    Scm_Exit(1);
}

static const char *listen_host = "0.0.0.0";
static int listen_port = DEFAULT_PORT;

typedef struct {
    uv_write_t req;
    uv_buf_t buf;
    uv_stream_t *client;
} write_req_t;

typedef struct client_s {
    uv_tcp_t tcp;
    uv_timer_t timer;
    int closing;
    long id;                 /* opaque id handed to Scheme */
    char peer[64];           /* "ip:port" of the remote end */
    struct client_s *next;
} client_t;

static client_t *clients = NULL;
static long next_client_id = 1;

static client_t *find_client(long id) {
    for (client_t *c = clients; c; c = c->next)
        if (c->id == id) return c;
    return NULL;
}

static void on_client_close(uv_handle_t *handle) {
    client_t *c = (client_t*)handle;
    client_t **pp = &clients;
    while (*pp && *pp != c) pp = &(*pp)->next;
    if (*pp) *pp = c->next;
    num_connections--;
    free(c);
}

/* The timer lives inside client_t, so the TCP handle (whose close
 * callback frees client_t) may only be closed once the timer is fully
 * closed.  libuv runs close callbacks in reverse order of uv_close(),
 * so closing both at once would free the timer before libuv is done
 * with it. */
static void on_timer_close(uv_handle_t *handle) {
    client_t *c = (client_t*)handle->data;
    uv_close((uv_handle_t*)&c->tcp, on_client_close);
}

static void close_client(uv_stream_t *client) {
    client_t *c = (client_t*)client;
    if (c->closing) return;
    c->closing = 1;
    uv_read_stop(client);
    uv_timer_stop(&c->timer);
    /* Tell Scheme so it can drop the vsock and unblock its reader. */
    ScmEvalPacket epak;
    if (Scm_Apply(disconnect_proc, SCM_LIST1(SCM_MAKE_INT(c->id)), &epak) < 0) {
        Scm_ReportError(epak.exception, SCM_TRUE);
    }
    uv_close((uv_handle_t*)&c->timer, on_timer_close);
}

static void on_idle_timeout(uv_timer_t *timer) {
    client_t *c = (client_t*)timer->data;
    close_client((uv_stream_t*)&c->tcp);
}

void free_write_req(uv_write_t *req) {
    write_req_t *wr = (write_req_t*) req;
    free(wr->buf.base);
    free(wr);
}

void echo_write(uv_write_t *req, int status) {
    write_req_t *wr = (write_req_t*)req;
    client_t *c = (client_t*)wr->client;

    if (status) {
        Scm_Printf(SCM_CURERR, "Write error [client: %ld] %s\n",
                   c->id, uv_strerror(status));
    }

    free_write_req(req);

    ScmEvalPacket epak;
    if (Scm_Apply(write_done_proc, SCM_LIST1(SCM_MAKE_INT(c->id)), &epak) < 0) {
        Scm_ReportError(epak.exception, SCM_TRUE);
    }
}

void echo_read(uv_stream_t *client, ssize_t nread, const uv_buf_t *buf) {
    client_t *c = (client_t*)client;
    if (nread > 0) {
        uv_timer_again(&c->timer);
        ScmEvalPacket epak;
        if (Scm_Apply(read_proc, SCM_LIST3(
                          SCM_MAKE_INT(c->id),
                          /* COPYING: buf is freed below, but Scheme
                           * keeps the string for the task thread. */
                          Scm_MakeString(buf->base, nread, -1,
                                         SCM_STRING_COPYING),
                          SCM_MAKE_STR(c->peer)),
                      &epak) < 0) {
            Scm_ReportError(epak.exception, SCM_TRUE);
        } else if (SCM_FALSEP(epak.results[0])) {
            /* Task queue full: dropping this chunk would corrupt the
             * request, so drop the connection instead. */
            Scm_Printf(SCM_CURERR, "Task queue full, closing client %ld\n", c->id);
            close_client(client);
        }
    } else if (nread < 0) {
        if (nread != UV_EOF)
            Scm_Printf(SCM_CURERR, "Read error %s\n", uv_err_name(nread));
        free(buf->base);
        close_client(client);
        return;
    }
    free(buf->base);
}

void alloc_buffer(uv_handle_t *handle, size_t suggested_size, uv_buf_t *buf) {
    if (suggested_size > 65536) suggested_size = 65536;
    buf->base = (char*) malloc(suggested_size);
    buf->len = buf->base ? suggested_size : 0;
}

void on_new_connection(uv_stream_t *server, int status) {
    if (status < 0) {
        Scm_Printf(SCM_CURERR, "New connection error %s\n", uv_strerror(status));
        return;
    }
    client_t *c = (client_t*) calloc(1, sizeof(client_t));
    if (!c) return;
    uv_tcp_init(loop, &c->tcp);
    if (uv_accept(server, (uv_stream_t*) &c->tcp) != 0
        || num_connections >= MAX_CONNECTIONS) {
        uv_close((uv_handle_t*) &c->tcp, on_client_close);
        num_connections++; /* balanced by on_client_close */
        return;
    }
    num_connections++;
    c->id = next_client_id++;
    c->next = clients;
    clients = c;
    {
        struct sockaddr_storage peer;
        int len = sizeof(peer);
        c->peer[0] = '\0';
        if (uv_tcp_getpeername(&c->tcp, (struct sockaddr*)&peer, &len) == 0) {
            char ip[46];
            int port = 0;
            if (peer.ss_family == AF_INET) {
                uv_ip4_name((struct sockaddr_in*)&peer, ip, sizeof(ip));
                port = ntohs(((struct sockaddr_in*)&peer)->sin_port);
            } else if (peer.ss_family == AF_INET6) {
                uv_ip6_name((struct sockaddr_in6*)&peer, ip, sizeof(ip));
                port = ntohs(((struct sockaddr_in6*)&peer)->sin6_port);
            } else {
                strcpy(ip, "unknown");
            }
            snprintf(c->peer, sizeof(c->peer), "%s:%d", ip, port);
        }
    }
    uv_timer_init(loop, &c->timer);
    c->timer.data = c;
    uv_timer_start(&c->timer, on_idle_timeout, IDLE_TIMEOUT_MS, IDLE_TIMEOUT_MS);
    uv_read_start((uv_stream_t*) &c->tcp, alloc_buffer, echo_read);

    ScmEvalPacket epak;
    if (Scm_Apply(new_conn_proc, SCM_NIL, &epak) < 0) {
        Scm_ReportError(epak.exception, SCM_TRUE);
    }
}

void write_response(ScmObj body)
{
    client_t *c = find_client(SCM_INT_VALUE(SCM_CAR(body)));
    if (!c) return; /* client already gone */
    uv_stream_t *client = (uv_stream_t*)&c->tcp;
    const ScmStringBody* content = SCM_STRING_BODY(SCM_CADR(body));
    write_req_t *req = (write_req_t*) malloc(sizeof(write_req_t));
    int size = SCM_STRING_BODY_SIZE(content);
    char *string = (char*)malloc(size);

    memcpy(string, SCM_STRING_BODY_START(content), size);
    req->buf = uv_buf_init(string, size);
    req->client = client;
    if (c->closing
        || uv_write((uv_write_t*) req, client, &req->buf, 1, echo_write) < 0) {
        /* Still report write-done so Scheme can release the vsock. */
        echo_write((uv_write_t*) req, UV_ECANCELED);
    }
}

void handle_response(uv_idle_t* handle) {
    while (1) {
        ScmEvalPacket epak;
        if (Scm_Apply(dequeue_response_proc, SCM_NIL, &epak) < 0) {
            error_exit(epak.exception);
        }
        ScmObj result = epak.results[0];
        if (SCM_PAIRP(result)) {
            // (id 'res client "response")
            // (id 'close client)
            const char *tag =
                SCM_STRING_BODY_START(
                    SCM_STRING_BODY(SCM_SYMBOL_NAME(SCM_CADR(result))));
            ScmObj body = SCM_CDDR(result);

            if (!strcmp("res", tag)) {
                write_response(body);
            } else if (!strcmp("close", tag)) {
                client_t *c = find_client(SCM_INT_VALUE(SCM_CAR(body)));
                if (c) close_client((uv_stream_t*)&c->tcp);
            } else {
                Scm_Printf(SCM_CURERR, "handle_response: unknown tag %s\n", tag);
                abort();
            }
        } else {
            usleep(1000);
            return;
        }
    }
}

void setup_signal_handlers()
{
    struct sigaction sa;
    sa.sa_handler = SIG_IGN;
    sa.sa_flags = 0;
    if (sigaction(SIGPIPE, &sa, NULL) < 0) {
        Scm_Printf(SCM_CURERR, "sigaction failed.");
        Scm_Exit(1);
    }
}

int start_main_loop()
{
    uv_idle_t idler;

    uv_idle_init(uv_default_loop(), &idler);
    uv_idle_start(&idler, handle_response);

    uv_tcp_t server;
    uv_tcp_init(loop, &server);

    struct sockaddr_storage addr;
    int r = uv_ip4_addr(listen_host, listen_port, (struct sockaddr_in*)&addr);
    if (r) r = uv_ip6_addr(listen_host, listen_port, (struct sockaddr_in6*)&addr);
    if (r) {
        Scm_Printf(SCM_CURERR, "Invalid host %s: %s\n", listen_host, uv_strerror(r));
        return 1;
    }
    r = uv_tcp_bind(&server, (const struct sockaddr*)&addr, 0);
    if (r) {
        Scm_Printf(SCM_CURERR, "Bind error %s\n", uv_strerror(r));
        return 1;
    }
    r = uv_listen((uv_stream_t*) &server, DEFAULT_BACKLOG, on_new_connection);
    if (r) {
        Scm_Printf(SCM_CURERR, "Listen error %s\n", uv_strerror(r));
        return 1;
    }
    Scm_Printf(SCM_CURERR, "%s: starting server on %s:%d\n",
               __FUNCTION__, listen_host, listen_port);

    return uv_run(loop, UV_RUN_DEFAULT);
}

void load_violet_module()
{
    ScmLoadPacket lpak;
    Scm_AddLoadPath(LIBDIR, 0);
    if (Scm_Load("violet", 0, &lpak) < 0) {
        error_exit(lpak.exception);
    }
    ScmModule *violet_mod = SCM_FIND_MODULE("violet", 0);

    SCM_BIND_PROC(init_proc,             "violet-init",              violet_mod);
    SCM_BIND_PROC(new_conn_proc,         "violet-on-new-connection", violet_mod);
    SCM_BIND_PROC(read_proc,             "violet-on-read",           violet_mod);
    SCM_BIND_PROC(write_done_proc,       "violet-on-write-done",     violet_mod);
    SCM_BIND_PROC(disconnect_proc,       "violet-on-disconnect",     violet_mod);
    SCM_BIND_PROC(dequeue_response_proc, "violet-dequeue-response!", violet_mod);
    SCM_DEFINE(violet_mod, "*violet-version*", SCM_MAKE_STR(VERSION));
}

static void usage(const char *prog) {
    fprintf(stderr,
               "usage: %s [--host HOST] [--port PORT] infile\n"
               "  --host HOST  address to bind (default 0.0.0.0)\n"
               "  --port PORT  port to listen on (default %d)\n",
               prog, DEFAULT_PORT);
}

void load_script(const char *infile) {
    ScmLoadPacket lpak;

    Scm_AddLoadPath(".", 0);
    if (Scm_Load(infile, 0, &lpak) < 0) {
        error_exit(lpak.exception);
    }
}

void init_violet() {
    ScmEvalPacket epak;
    if (Scm_Apply(init_proc, SCM_NIL, &epak) < 0) {
        error_exit(epak.exception);
    }
}

int main(int argc, char **argv) {
    static struct option long_options[] = {
        { "host", required_argument, NULL, 'h' },
        { "port", required_argument, NULL, 'p' },
        { "help", no_argument,       NULL, '?' },
        { NULL, 0, NULL, 0 }
    };
    int opt;
    while ((opt = getopt_long(argc, argv, "h:p:", long_options, NULL)) != -1) {
        switch (opt) {
        case 'h':
            listen_host = optarg;
            break;
        case 'p': {
            char *end;
            long port = strtol(optarg, &end, 10);
            if (*end || port < 1 || port > 65535) {
                fprintf(stderr, "invalid port: %s\n", optarg);
                return 1;
            }
            listen_port = (int)port;
            break;
        }
        default:
            usage(argv[0]);
            return opt == '?' && optopt == 0 ? 0 : 1;
        }
    }
    if (optind >= argc) {
        usage(argv[0]);
        return 1;
    }

    loop = uv_default_loop();

    Scm_Init(GAUCHE_SIGNATURE);
    load_violet_module();
    load_script(argv[optind]);
    init_violet();
    setup_signal_handlers();
    uv_timer_init(loop, &timeout);
    return start_main_loop();
}
