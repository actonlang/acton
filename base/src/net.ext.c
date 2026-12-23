#define GC_THREADS 1
#ifdef _WIN32
#include <winsock2.h>
#endif
#include <gc.h>

#include <stdint.h>
#include <stdatomic.h>
#include <stdbool.h>
#include <tlsuv/tlsuv.h>
#include <uv.h>
#include <errno.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#ifndef _WIN32
#include <arpa/inet.h>
#include <net/if.h>
#include <netinet/in.h>
#include <unistd.h>
#endif
#include "../rts/io.h"
#include "../rts/log.h"

void netQ___ext_init__() {
    // NOP
}

// For a str that holds an address already checked to have no NUL in it
static struct B_ValueError netQ_address_nul_error =
    STATIC_EXCEPTION(B_ValueError, "address contains a NUL byte");

// Longest address string: an IPv6 address with a zone (fe80::1%eth0)
#define NET_ADDRSTRLEN (INET6_ADDRSTRLEN + UV_IF_NAMESIZE)
// ...with a port: [fe80::1%eth0]:65535
#define NET_ADDRPORTSTRLEN (NET_ADDRSTRLEN + 8)
// A destination named in messages: a host name or address, and a port
#define NET_DESTSTRLEN (NET_ADDRPORTSTRLEN + 256)

// Parses an IPv6 address, optionally with a zone given by interface name or
// index: fe80::1%eth0 or fe80::1%2. Unlike uv_ip6_addr, an unknown interface
// is an error rather than silently ignored.
static int parse_ip6(const char *address, int port, struct sockaddr_in6 *addr6) {
    const char *zone = strchr(address, '%');
    if (zone == NULL) {
        return uv_ip6_addr(address, port, addr6);
    }
    char ip[INET6_ADDRSTRLEN];
    size_t ip_len = (size_t)(zone - address);
    zone++;
    if (ip_len >= sizeof(ip) || *zone == '\0') {
        return UV_EINVAL;
    }
    memcpy(ip, address, ip_len);
    ip[ip_len] = '\0';
    int r = uv_ip6_addr(ip, port, addr6);
    if (r != 0) {
        return r;
    }
    char *end = NULL;
    unsigned long index = strtoul(zone, &end, 10);
    if (*end != '\0') {
#ifdef _WIN32
        return UV_EINVAL;
#else
        index = if_nametoindex(zone);
#endif
    }
    if (index == 0 || index > UINT32_MAX) {
        return UV_EINVAL;
    }
    addr6->sin6_scope_id = (uint32_t)index;
    return 0;
}


// A str with a NUL in it is no address, but inet_pton, which takes a C string,
// would read the part before the NUL as one
bool netQ_is_ipv4 (B_str address) {
    const char *addr = actStrToCString(address, NULL);
    struct sockaddr_in sa;
    return addr != NULL && inet_pton(AF_INET, addr, &(sa.sin_addr)) == 1;
}

bool netQ_is_ipv6 (B_str address) {
    const char *addr = actStrToCString(address, NULL);
    struct sockaddr_in6 sa;
    return addr != NULL && parse_ip6(addr, 0, &sa) == 0;
}

// Holds GC pointers (callback closures, the name) but is referenced only from
// the libc-allocated uv request while a lookup is in flight, so it must be
// GC_malloc_uncollectable: GC-scanned (keeping the closures alive) with an
// explicit lifetime ending in the resolve callback.
struct dns_cb_data {
    B_str name;
    $action on_resolve;
    $action2 on_error;
};

static B_NoneType net_lookup_address(B_str name,
                                     $action on_resolve,
                                     $action on_error,
                                     int family,
                                     int socktype,
                                     int protocol,
                                     uv_getaddrinfo_cb cb) {
    // getaddrinfo takes the name as a C string, which ends at a NUL byte, so
    // a name with a NUL in it is reported rather than the part before the NUL
    // looked up
    const char *hostname = actStrToCString(name, NULL);
    if (hostname == NULL) {
        $action2 f = ($action2)on_error;
        f->$class->__asyn__(f, name, actStrFromCString("Unable to run DNS query: name contains a NUL byte"));
        return B_None;
    }

    // libuv copies node/service/hints synchronously into its own request
    // buffer, so hints can live on the stack.
    struct addrinfo hints = {0};
    hints.ai_family = family;
    hints.ai_socktype = socktype;
    hints.ai_protocol = protocol;
#ifdef __APPLE__
    // Apple's getaddrinfo reads ai_flags 0 as AI_DEFAULT, whose
    // AI_V4MAPPED_CFG answers an AAAA lookup of an IPv4 address, or of a
    // name with only IPv4 addresses, with IPv4-mapped addresses
    // (::ffff:127.0.0.1). Linux finds no address. Keep the rest.
    hints.ai_flags = AI_DEFAULT & ~AI_V4MAPPED_CFG;
#endif

    struct dns_cb_data *cb_data = (struct dns_cb_data *)GC_malloc_uncollectable(sizeof(struct dns_cb_data));
    if (cb_data == NULL) {
        $action2 f = ($action2)on_error;
        f->$class->__asyn__(f, name, actStrFromCString("Unable to run DNS query: out of memory"));
        return B_None;
    }
    cb_data->name = name;
    cb_data->on_resolve = on_resolve;
    cb_data->on_error = ($action2)on_error;

    // The request enters libuv's threadpool work queue, whose intrusive links
    // pass through libc-allocated nodes (tlsuv connects); a GC-allocated
    // request would be invisible to the collector while queued behind one.
    uv_getaddrinfo_t *req = (uv_getaddrinfo_t*)malloc(sizeof(uv_getaddrinfo_t));
    if (req == NULL) {
        GC_free(cb_data);
        $action2 f = ($action2)on_error;
        f->$class->__asyn__(f, name, actStrFromCString("Unable to run DNS query: out of memory"));
        return B_None;
    }
    req->data = cb_data;

    int r = uv_getaddrinfo(get_uv_loop(), req, cb, hostname, NULL, &hints);
    if (r != 0) {
        char errmsg[1024] = "Unable to run DNS query: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        $action2 f = ($action2)cb_data->on_error;
        f->$class->__asyn__(f, name, actStrFromCStringCopy(errmsg));
        GC_free(cb_data);
        free(req);
        return B_None;
    }

    return B_None;
}

static void _lookup_a__on_resolve (uv_getaddrinfo_t *req, int status, struct addrinfo *dns_res) {
    struct dns_cb_data *cb_data = req->data;
    B_list $res = B_listG_new(NULL, NULL);

    if (status != 0) {
        char errmsg[1024] = "DNS lookup error: ";
        uv_strerror_r(status, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        $action2 f = ($action2)cb_data->on_error;
        f->$class->__asyn__(f, cb_data->name, actStrFromCStringCopy(errmsg));

        uv_freeaddrinfo(dns_res);
        GC_free(cb_data);
        free(req);
        return;
    }

    struct addrinfo *rp;
    char addr[17] = {'\0'};
    for (rp = dns_res; rp != NULL; rp = rp->ai_next) {
        uv_ip4_name((struct sockaddr_in*) rp->ai_addr, addr, 16);
        B_SequenceD_listG_witness->$class->append(B_SequenceD_listG_witness, $res, actStrFromCStringCopy(addr));
    }

    $action f = ($action)cb_data->on_resolve;
    f->$class->__asyn__(f, $res);

    uv_freeaddrinfo(dns_res);
    GC_free(cb_data);
    free(req);
}

B_NoneType netQ__lookup_a (B_str name, $action on_resolve, $action on_error) {
    return net_lookup_address(name, on_resolve, on_error, PF_INET, SOCK_STREAM, IPPROTO_TCP, _lookup_a__on_resolve);
}

static void _lookup_aaaa__on_resolve (uv_getaddrinfo_t *req, int status, struct addrinfo *dns_res) {
    struct dns_cb_data *cb_data = req->data;
    B_list $res = B_listG_new(NULL, NULL);

    if (status != 0) {
        char errmsg[1024] = "DNS lookup error: ";
        uv_strerror_r(status, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        $action2 f = ($action2)cb_data->on_error;
        f->$class->__asyn__(f, cb_data->name, actStrFromCStringCopy(errmsg));

        uv_freeaddrinfo(dns_res);
        GC_free(cb_data);
        free(req);
        return;
    }

    struct addrinfo *rp;
    char addr[40] = {'\0'};
    for (rp = dns_res; rp != NULL; rp = rp->ai_next) {
        uv_ip6_name((struct sockaddr_in6*)rp->ai_addr, addr, 39);
        B_SequenceD_listG_witness->$class->append(B_SequenceD_listG_witness, $res, actStrFromCStringCopy(addr));
    }

    $action f = ($action)cb_data->on_resolve;
    f->$class->__asyn__(f, $res);

    uv_freeaddrinfo(dns_res);
    GC_free(cb_data);
    free(req);
}

B_NoneType netQ__lookup_aaaa (B_str name, $action on_resolve, $action on_error) {
    return net_lookup_address(name, on_resolve, on_error, PF_INET6, SOCK_STREAM, IPPROTO_TCP, _lookup_aaaa__on_resolve);
}

B_NoneType netQ__lookup_udp_a (B_str name, $action on_resolve, $action on_error) {
    return net_lookup_address(name, on_resolve, on_error, PF_INET, SOCK_DGRAM, IPPROTO_UDP, _lookup_a__on_resolve);
}

B_NoneType netQ__lookup_udp_aaaa (B_str name, $action on_resolve, $action on_error) {
    return net_lookup_address(name, on_resolve, on_error, PF_INET6, SOCK_DGRAM, IPPROTO_UDP, _lookup_aaaa__on_resolve);
}

struct udp_send_req_state {
    char *buf;
    size_t len;
    $WORD actor;
    bool listener;
    char dest[NET_DESTSTRLEN];
};

static void udp_call_receive($WORD cb, $WORD actor, B_bytes data, B_str address, B_int port) {
    ((B_Msg (*)($WORD, $WORD, $WORD, $WORD, $WORD))(($action)cb)->$class->__asyn__)(cb, actor, data, address, port);
}

// Formats an address as a string. An IPv6 address with a scope, like a
// link-local address, gets its zone: fe80::1%eth0.
static int sockaddr_to_addr_port(const struct sockaddr *addr, char *addrbuf, size_t addrbuf_len, int *port) {
    if (addr == NULL) {
        return UV_EINVAL;
    }
    if (addr->sa_family == AF_INET) {
        const struct sockaddr_in *addr4 = (const struct sockaddr_in *)addr;
        int r = uv_ip4_name(addr4, addrbuf, addrbuf_len);
        if (r != 0) {
            return r;
        }
        *port = (int)ntohs(addr4->sin_port);
        return 0;
    } else if (addr->sa_family == AF_INET6) {
        const struct sockaddr_in6 *addr6 = (const struct sockaddr_in6 *)addr;
        int r = uv_ip6_name(addr6, addrbuf, addrbuf_len);
        if (r != 0) {
            return r;
        }
        if (addr6->sin6_scope_id != 0) {
            size_t len = strlen(addrbuf);
            char zone[UV_IF_NAMESIZE];
            size_t zone_len = sizeof(zone);
            if (uv_if_indextoname(addr6->sin6_scope_id, zone, &zone_len) != 0) {
                snprintf(zone, sizeof(zone), "%u", (unsigned)addr6->sin6_scope_id);
            }
            snprintf(addrbuf + len, addrbuf_len - len, "%%%s", zone);
        }
        *port = (int)ntohs(addr6->sin6_port);
        return 0;
    }
    return UV_EINVAL;
}

// Formats address and port for messages: 192.0.2.1:161 or [2001:db8::1]:161
static void format_addr_port(char *buf, size_t buf_len, const char *address, int64_t port) {
    if (strchr(address, ':') != NULL) {
        snprintf(buf, buf_len, "[%s]:%lld", address, (long long)port);
    } else {
        snprintf(buf, buf_len, "%s:%lld", address, (long long)port);
    }
}

// The message for a listener address that is not an IPv4 or IPv6 address
static void invalid_address_message(char *buf, size_t buf_len, B_str address) {
    const char *addr = actStrToCString(address, NULL);
    if (addr == NULL) {
        snprintf(buf, buf_len, "Address contains a NUL byte");
    } else {
        snprintf(buf, buf_len, "Address is not an IPv4 or IPv6 address: %s", addr);
    }
}

// Parses an IPv4 or IPv6 address, see parse_ip6 for zones. A str with a NUL
// in it is no address.
static int make_sockaddr(B_str address, int64_t port, struct sockaddr_storage *dest) {
    // TODO: port should be uint16 at the Acton API boundary.
    const char *addr = actStrToCString(address, NULL);
    if (addr == NULL) {
        return UV_EINVAL;
    }
    struct sockaddr_in addr4;
    struct sockaddr_in6 addr6;
    if (uv_ip4_addr(addr, (int)port, &addr4) == 0) {
        memcpy(dest, &addr4, sizeof(addr4));
        return 0;
    }
    int r = parse_ip6(addr, (int)port, &addr6);
    if (r == 0) {
        memcpy(dest, &addr6, sizeof(addr6));
    }
    return r;
}

// Turns an IPv4 address into an IPv4-mapped IPv6 address, ::ffff:192.0.2.1
static void map_ipv4_to_ipv6(struct sockaddr_storage *addr) {
    struct sockaddr_in addr4 = *(struct sockaddr_in *)addr;
    struct sockaddr_in6 *addr6 = (struct sockaddr_in6 *)addr;
    uv_ip6_addr("::ffff:0.0.0.0", ntohs(addr4.sin_port), addr6);
    memcpy(&addr6->sin6_addr.s6_addr[12], &addr4.sin_addr, 4);
}

// The unspecified address of family, 0.0.0.0 or ::
static int make_unspecified_sockaddr(int family, int64_t port, struct sockaddr_storage *dest) {
    if (family == AF_INET) {
        struct sockaddr_in addr4;
        int r = uv_ip4_addr("0.0.0.0", (int)port, &addr4);
        if (r == 0) {
            memcpy(dest, &addr4, sizeof(addr4));
        }
        return r;
    } else if (family == AF_INET6) {
        struct sockaddr_in6 addr6;
        int r = uv_ip6_addr("::", (int)port, &addr6);
        if (r == 0) {
            memcpy(dest, &addr6, sizeof(addr6));
        }
        return r;
    }
    return UV_EINVAL;
}

static struct udp_send_req_state *udp_send_req_state_new(B_bytes data, $WORD actor, bool listener, const char *dest) {
    struct udp_send_req_state *state = (struct udp_send_req_state *)malloc(sizeof(*state));
    if (state == NULL) {
        return NULL;
    }

    state->len = data->nbytes;
    state->buf = (char *)malloc(state->len > 0 ? state->len : 1);
    if (state->buf == NULL) {
        free(state);
        return NULL;
    }
    if (state->len > 0) {
        actBytesCopyTo((unsigned char *)state->buf, data);
    }
    state->actor = actor;
    state->listener = listener;
    snprintf(state->dest, sizeof(state->dest), "%s", dest);
    return state;
}

static void udp_send_req_state_free(struct udp_send_req_state *state) {
    if (state != NULL) {
        free(state->buf);
        free(state);
    }
}

static void udp_send_cb(uv_udp_send_t *req, int status) {
    struct udp_send_req_state *state = (struct udp_send_req_state *)req->data;
    if (status < 0 && status != UV_ECANCELED && state != NULL && state->actor != NULL) {
        char errmsg[1024];
        snprintf(errmsg, sizeof(errmsg), "Failed to send UDP datagram to %s: ", state->dest);
        uv_strerror_r(status, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        if (state->listener) {
            netQ_UDPListener self = (netQ_UDPListener)state->actor;
            $action2 f = ($action2)self->on_error;
            f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        } else {
            netQ_UDPConnection self = (netQ_UDPConnection)state->actor;
            $action2 f = ($action2)self->on_error;
            f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        }
    }
    udp_send_req_state_free(state);
    free(req);
}

static void udp_connection_on_receive(uv_udp_t *handle, ssize_t nread, const uv_buf_t *buf, const struct sockaddr *addr, unsigned flags) {
    (void)flags;
    netQ_UDPConnection self = (netQ_UDPConnection)handle->data;
    if (self == NULL) {
        return;
    }

    if (nread >= 0 && addr != NULL) {
        char addrbuf[NET_ADDRSTRLEN] = { '\0' };
        int port = 0;
        int r = sockaddr_to_addr_port(addr, addrbuf, sizeof(addrbuf), &port);
        if (r != 0) {
            char errmsg[1024] = "Failed to format UDP source address: ";
            uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
            log_warn("%s", errmsg);
            $action2 f = ($action2)self->on_error;
            f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
            return;
        }
        B_bytes data = actBytesFromCStringLengthCopy(buf->base, nread);
        udp_call_receive(($WORD)self->on_receive, ($WORD)self, data, actStrFromCStringCopy(addrbuf), toB_int(port));
        self->_bytes_in += nread;
        self->_datagrams_in += 1;
    } else if (nread < 0) {
        char errmsg[1024] = "UDP receive error: ";
        uv_strerror_r((int)nread, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        $action2 f = ($action2)self->on_error;
        f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
    }
}

static void udp_listener_on_receive(uv_udp_t *handle, ssize_t nread, const uv_buf_t *buf, const struct sockaddr *addr, unsigned flags) {
    (void)flags;
    netQ_UDPListener self = (netQ_UDPListener)handle->data;
    if (self == NULL) {
        return;
    }

    if (nread >= 0 && addr != NULL) {
        char addrbuf[NET_ADDRSTRLEN] = { '\0' };
        int port = 0;
        int r = sockaddr_to_addr_port(addr, addrbuf, sizeof(addrbuf), &port);
        if (r != 0) {
            char errmsg[1024] = "Failed to format UDP source address: ";
            uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
            log_warn("%s", errmsg);
            $action2 f = ($action2)self->on_error;
            f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
            return;
        }
        B_bytes data = actBytesFromCStringLengthCopy(buf->base, nread);
        udp_call_receive(($WORD)self->on_receive, ($WORD)self, data, actStrFromCStringCopy(addrbuf), toB_int(port));
        self->_bytes_in += nread;
        self->_datagrams_in += 1;
    } else if (nread < 0) {
        char errmsg[1024] = "UDP receive error: ";
        uv_strerror_r((int)nread, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        $action2 f = ($action2)self->on_error;
        f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
    }
}

static void udp_close_handle(void **sock_ptr) {
    uv_udp_t *udp = *sock_ptr;
    if (udp == NULL) {
        return;
    }

    uv_udp_recv_stop(udp);
    if (uv_is_closing((uv_handle_t *)udp) == 0) {
        io_close((uv_handle_t *)udp);
    }
    *sock_ptr = NULL;
}

static void udp_close_initialized_handle(uv_udp_t *udp) {
    if (udp != NULL && uv_is_closing((uv_handle_t *)udp) == 0) {
        io_close((uv_handle_t *)udp);
    }
}

#ifdef __APPLE__
// macOS picks the port of a dual-stack socket that binds port 0 without
// looking at IPv4 sockets. When an IPv4 socket has that port, datagrams and
// connections to an IPv4 address on the port go to the IPv4 socket. An IPv4
// socket on 0.0.0.0 that binds port 0 gets a port that no IPv4 or dual-stack
// socket has. The dual-stack socket binds that port while the IPv4 socket
// still has it, so no other socket takes the port in between. An IPv6 socket
// can have the port, so the bind tries again on EADDRINUSE, up to
// DUAL_STACK_BIND_TRIES times.
#define DUAL_STACK_BIND_TRIES 8

// Opens an IPv4 socket of type, SOCK_DGRAM or SOCK_STREAM, on 0.0.0.0 with
// port 0. Sets fd, which the caller closes, and port, in network byte order.
static int open_ipv4_port_0(int type, int *fd, in_port_t *port) {
    int s = socket(AF_INET, type, 0);
    if (s < 0) {
        return uv_translate_sys_error(errno);
    }
    struct sockaddr_in addr = { .sin_len = sizeof(addr), .sin_family = AF_INET };
    socklen_t len = sizeof(addr);
    if (bind(s, (struct sockaddr *)&addr, sizeof(addr)) != 0
        || getsockname(s, (struct sockaddr *)&addr, &len) != 0) {
        int r = uv_translate_sys_error(errno);
        close(s);
        return r;
    }
    *fd = s;
    *port = addr.sin_port;
    return 0;
}

static bool is_unspecified_port_0(const struct sockaddr_in6 *addr) {
    return addr->sin6_port == 0 && IN6_IS_ADDR_UNSPECIFIED(&addr->sin6_addr);
}

static int udp_bind_dual_stack_port_0(uv_udp_t *udp, const struct sockaddr_in6 *addr) {
    struct sockaddr_in6 addr6 = *addr;
    int r = UV_EADDRINUSE;
    for (int i = 0; i < DUAL_STACK_BIND_TRIES && r == UV_EADDRINUSE; i++) {
        int fd4;
        r = open_ipv4_port_0(SOCK_DGRAM, &fd4, &addr6.sin6_port);
        if (r != 0) {
            return r;
        }
        r = uv_udp_bind(udp, (const struct sockaddr *)&addr6, 0);
        close(fd4);
    }
    return r;
}

static int tcp_bind_dual_stack_port_0(uv_tcp_t *server, const struct sockaddr_in6 *addr) {
    struct sockaddr_in6 addr6 = *addr;
    int r = UV_EADDRINUSE;
    for (int i = 0; i < DUAL_STACK_BIND_TRIES && r == UV_EADDRINUSE; i++) {
        int fd4;
        r = open_ipv4_port_0(SOCK_STREAM, &fd4, &addr6.sin6_port);
        if (r != 0) {
            return r;
        }
        r = uv_tcp_bind(server, (const struct sockaddr *)&addr6, 0);
        if (r == 0) {
            // uv_tcp_bind returns 0 on EADDRINUSE and keeps the error for
            // later calls, such as this one
            struct sockaddr_storage name;
            int len = sizeof(name);
            r = uv_tcp_getsockname(server, (struct sockaddr *)&name, &len);
        }
        close(fd4);
    }
    return r;
}
#endif

// Binds a UDP listener. The socket must be open already. With any, for the
// address "", an IPv6 socket takes IPv4 too, also where IPV6_V6ONLY
// defaults to 1.
static int udp_bind(uv_udp_t *udp, const struct sockaddr *addr, bool any) {
#ifndef _WIN32
    if (addr->sa_family == AF_INET6) {
        uv_os_fd_t fd;
        int r = uv_fileno((uv_handle_t *)udp, &fd);
        if (r != 0) {
            return r;
        }
        // On Windows, uv_udp_bind does it
        if (any) {
            int off = 0;
            if (setsockopt(fd, IPPROTO_IPV6, IPV6_V6ONLY, &off, sizeof(off)) != 0) {
                return uv_translate_sys_error(errno);
            }
        }
#ifdef __APPLE__
        const struct sockaddr_in6 *addr6 = (const struct sockaddr_in6 *)addr;
        if (is_unspecified_port_0(addr6)) {
            int v6only;
            socklen_t len = sizeof(v6only);
            if (getsockopt(fd, IPPROTO_IPV6, IPV6_V6ONLY, &v6only, &len) != 0) {
                return uv_translate_sys_error(errno);
            }
            if (!v6only) {
                return udp_bind_dual_stack_port_0(udp, addr6);
            }
        }
#endif
    }
#endif
    return uv_udp_bind(udp, addr, 0);
}

// Local address and port of a UDP socket, "" and 0 if they cannot be read
static void udp_local_names(const uv_udp_t *udp, char *addr, size_t addr_len, int *port) {
    addr[0] = '\0';
    *port = 0;
    struct sockaddr_storage name;
    int namelen = sizeof(name);
    if (uv_udp_getsockname(udp, (struct sockaddr *)&name, &namelen) == 0) {
        if (sockaddr_to_addr_port((struct sockaddr *)&name, addr, addr_len, port) != 0) {
            addr[0] = '\0';
            *port = 0;
        }
    }
}

static int udp_connection_start(netQ_UDPConnection self, B_str ip_address, int family) {
    uv_udp_t *udp = (uv_udp_t *)acton_malloc_rescanned(sizeof(uv_udp_t));
    int r = uv_udp_init(get_uv_loop(), udp);
    if (r != 0) {
        return r;
    }

    struct sockaddr_storage bind_addr;
    r = make_unspecified_sockaddr(family, 0, &bind_addr);
    if (r != 0) {
        udp_close_initialized_handle(udp);
        return r;
    }

    r = uv_udp_bind(udp, (const struct sockaddr *)&bind_addr, 0);
    if (r != 0) {
        udp_close_initialized_handle(udp);
        return r;
    }

    struct sockaddr_storage remote_addr;
    r = make_sockaddr(ip_address, self->port, &remote_addr);
    if (r != 0) {
        udp_close_initialized_handle(udp);
        return r;
    }

    r = uv_udp_connect(udp, (const struct sockaddr *)&remote_addr);
    if (r != 0) {
        udp_close_initialized_handle(udp);
        return r;
    }

    udp->data = self;
    r = uv_udp_recv_start(udp, alloc_buffer, udp_connection_on_receive);
    if (r != 0) {
        udp_close_initialized_handle(udp);
        return r;
    }

    ACTON_STORE(self, self->_sock, udp);
    self->_ip_version = family == AF_INET ? 4LL : 6LL;
    char local_address[NET_ADDRSTRLEN];
    int local_port;
    udp_local_names(udp, local_address, sizeof(local_address), &local_port);
    ACTON_STORE(self, self->_local_address, actStrFromCStringCopy(local_address));
    self->_local_port = local_port;
    ACTON_STORE(self, self->_remote_address, ip_address);
    self->$class->_udp_connected(self);
    return 0;
}

$R netQ_UDPConnectionD__pin_affinityG_local (netQ_UDPConnection self, $Cont c$cont) {
    pin_actor_affinity();
    return $R_CONT(c$cont, B_None);
}

$R netQ_UDPConnectionD__connect4G_local (netQ_UDPConnection self, $Cont c$cont, B_str ip_address) {
    ip_address = actStrFlat(ip_address);
    log_debug("UDP connecting over IPv4 to %.*s", (int)ip_address->nbytes, (const char *)ip_address->bytes);
    int r = udp_connection_start(self, ip_address, AF_INET);
    if (r != 0) {
        char errmsg[1024] = "Error in UDP setup over IPv4: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        self->$class->_udp_failed(self, (int64_t)r, actStrFromCStringCopy(errmsg));
    }
    return $R_CONT(c$cont, B_None);
}

$R netQ_UDPConnectionD__connect6G_local (netQ_UDPConnection self, $Cont c$cont, B_str ip_address) {
    ip_address = actStrFlat(ip_address);
    log_debug("UDP connecting over IPv6 to %.*s", (int)ip_address->nbytes, (const char *)ip_address->bytes);
    int r = udp_connection_start(self, ip_address, AF_INET6);
    if (r != 0) {
        char errmsg[1024] = "Error in UDP setup over IPv6: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        self->$class->_udp_failed(self, (int64_t)r, actStrFromCStringCopy(errmsg));
    }
    return $R_CONT(c$cont, B_None);
}

$R netQ_UDPConnectionD_writeG_local (netQ_UDPConnection self, $Cont c$cont, B_bytes data) {
    uv_udp_t *udp = self->_sock;
    if (udp == NULL) {
        return $R_CONT(c$cont, B_None);
    }

    // The address connected to, which has no NUL in it
    char dest[NET_ADDRPORTSTRLEN];
    format_addr_port(dest, sizeof(dest), actStrToCString(self->_remote_address, &netQ_address_nul_error), self->port);
    uv_udp_send_t *req = (uv_udp_send_t *)malloc(sizeof(uv_udp_send_t));
    struct udp_send_req_state *state = udp_send_req_state_new(data, ($WORD)self, false, dest);
    if (req == NULL || state == NULL) {
        free(req);
        udp_send_req_state_free(state);
        $action2 f = ($action2)self->on_error;
        f->$class->__asyn__(f, self, actStrFromCString("Failed to allocate UDP send request"));
        return $R_CONT(c$cont, B_None);
    }
    req->data = state;
    uv_buf_t bufs[io_nbufs(state->len)];
    unsigned int nbufs = io_bufs(bufs, state->buf, state->len);
    int r = uv_udp_send(req, udp, bufs, nbufs, NULL, udp_send_cb);
    if (r != 0) {
        char errmsg[1024];
        snprintf(errmsg, sizeof(errmsg), "Failed to send UDP datagram to %s: ", dest);
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        $action2 f = ($action2)self->on_error;
        f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        udp_send_req_state_free(state);
        free(req);
        return $R_CONT(c$cont, B_None);
    }
    self->_bytes_out += data->nbytes;
    self->_datagrams_out += 1;
    return $R_CONT(c$cont, B_None);
}

$R netQ_UDPConnectionD_closeG_local (netQ_UDPConnection self, $Cont c$cont) {
    self->_state = self->STATE_CLOSED;
    udp_close_handle(&self->_sock);
    return $R_CONT(c$cont, B_None);
}

B_NoneType netQ_UDPConnectionD___resume__ (netQ_UDPConnection self) {
    self->_state = self->STATE_CLOSED;
    $action2 f = ($action2)self->on_error;
    f->$class->__asyn__(f, self, actStrFromCString("resume"));
    return B_None;
}

static int udp_set_recv_buffer_size(uv_udp_t *udp, int64_t size) {
    if (size <= 0 || size > INT_MAX) {
        return UV_EINVAL;
    }
    int value = (int)size;
    return uv_recv_buffer_size((uv_handle_t *)udp, &value);
}

$R netQ_UDPListenerD__initG_local (netQ_UDPListener self, $Cont c$cont) {
    pin_actor_affinity();

    bool any = self->address->nbytes == 0;
    struct sockaddr_storage bind_addr;
    int r = any ? make_unspecified_sockaddr(AF_INET6, self->port, &bind_addr)
                : make_sockaddr(self->address, self->port, &bind_addr);
    if (r != 0) {
        char errmsg[1024];
        invalid_address_message(errmsg, sizeof(errmsg), self->address);
        log_warn("%s", errmsg);
        $action2 f = ($action2)self->on_listen;
        f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        return $R_CONT(c$cont, B_None);
    }

    uv_udp_t *udp = (uv_udp_t *)acton_malloc_rescanned(sizeof(uv_udp_t));
    r = uv_udp_init_ex(get_uv_loop(), udp, bind_addr.ss_family);
    if (any && r == UV_EAFNOSUPPORT) {
        make_unspecified_sockaddr(AF_INET, self->port, &bind_addr);
        r = uv_udp_init_ex(get_uv_loop(), udp, AF_INET);
    }
    if (r != 0) {
        char errmsg[1024] = "Failed to initialize UDP listener: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        $action2 f = ($action2)self->on_listen;
        f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        return $R_CONT(c$cont, B_None);
    }

    r = udp_bind(udp, (const struct sockaddr *)&bind_addr, any);
    if (r != 0) {
        udp_close_initialized_handle(udp);
        char errmsg[1024] = "Error in UDP bind: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        $action2 f = ($action2)self->on_listen;
        f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        return $R_CONT(c$cont, B_None);
    }

    if (self->recv_buffer_size != 0) {
        r = udp_set_recv_buffer_size(udp, self->recv_buffer_size);
        if (r != 0) {
            udp_close_initialized_handle(udp);
            char errmsg[1024] = "Failed to set UDP receive buffer size: ";
            uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
            log_warn("%s", errmsg);
            $action2 f = ($action2)self->on_listen;
            f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
            return $R_CONT(c$cont, B_None);
        }
    }

    udp->data = self;
    r = uv_udp_recv_start(udp, alloc_buffer, udp_listener_on_receive);
    if (r != 0) {
        udp_close_initialized_handle(udp);
        char errmsg[1024] = "Failed to start reading from UDP listener: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        $action2 f = ($action2)self->on_listen;
        f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        return $R_CONT(c$cont, B_None);
    }

    ACTON_STORE(self, self->_sock, udp);
    char local_address[NET_ADDRSTRLEN];
    int local_port;
    udp_local_names(udp, local_address, sizeof(local_address), &local_port);
    ACTON_STORE(self, self->_local_address, actStrFromCStringCopy(local_address));
    self->_local_port = local_port;
    $action2 f = ($action2)self->on_listen;
    f->$class->__asyn__(f, self, B_None);
    return $R_CONT(c$cont, B_None);
}

// Sends a datagram to a parsed address, dest_name names it in errors
static void udp_listener_send_to(netQ_UDPListener self, uv_udp_t *udp, B_bytes data, const struct sockaddr *dest, const char *dest_name) {
    uv_udp_send_t *req = (uv_udp_send_t *)malloc(sizeof(uv_udp_send_t));
    struct udp_send_req_state *state = udp_send_req_state_new(data, ($WORD)self, true, dest_name);
    if (req == NULL || state == NULL) {
        free(req);
        udp_send_req_state_free(state);
        $action2 f = ($action2)self->on_error;
        f->$class->__asyn__(f, self, actStrFromCString("Failed to allocate UDP send request"));
        return;
    }
    req->data = state;
    uv_buf_t bufs[io_nbufs(state->len)];
    unsigned int nbufs = io_bufs(bufs, state->buf, state->len);
    int r = uv_udp_send(req, udp, bufs, nbufs, dest, udp_send_cb);
    if (r != 0) {
        char errmsg[1024];
        snprintf(errmsg, sizeof(errmsg), "Failed to send UDP datagram to %s: ", dest_name);
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        $action2 f = ($action2)self->on_error;
        f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        udp_send_req_state_free(state);
        free(req);
        return;
    }
    self->_bytes_out += data->nbytes;
    self->_datagrams_out += 1;
}

static void udp_listener_send_error(netQ_UDPListener self, const char *dest_name, const char *reason) {
    char errmsg[1024];
    snprintf(errmsg, sizeof(errmsg), "Failed to send UDP datagram to %s: %s", dest_name, reason);
    log_warn("%s", errmsg);
    $action2 f = ($action2)self->on_error;
    f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
}

// A datagram waiting for its destination host name to resolve. Like struct
// dns_cb_data it holds GC pointers but is referenced only from the libc
// request, so it is GC_malloc_uncollectable.
struct udp_resolve_state {
    netQ_UDPListener self;
    B_bytes data;
    int64_t port;
    char dest_name[NET_DESTSTRLEN];
};

static void udp_listener_on_resolve(uv_getaddrinfo_t *req, int status, struct addrinfo *res) {
    struct udp_resolve_state *state = (struct udp_resolve_state *)req->data;
    netQ_UDPListener self = state->self;
    uv_udp_t *udp = self->_sock;
    if (udp == NULL) {
        // The listener was closed while resolving
    } else if (status != 0 || res == NULL) {
        char reason[256];
        snprintf(reason, sizeof(reason), "unable to resolve host name: %s", uv_strerror(status != 0 ? status : UV_EAI_NONAME));
        udp_listener_send_error(self, state->dest_name, reason);
    } else {
        struct sockaddr_storage dest;
        memcpy(&dest, res->ai_addr, res->ai_addrlen);
        if (dest.ss_family == AF_INET) {
            ((struct sockaddr_in *)&dest)->sin_port = htons((uint16_t)state->port);
        } else {
            ((struct sockaddr_in6 *)&dest)->sin6_port = htons((uint16_t)state->port);
        }
        udp_listener_send_to(self, udp, state->data, (const struct sockaddr *)&dest, state->dest_name);
    }
    uv_freeaddrinfo(res);
    GC_free(state);
    free(req);
}

// Resolves a host name to an address of the listener socket's family, then
// sends the datagram there
static void udp_listener_resolve_and_send(netQ_UDPListener self, uv_udp_t *udp, B_bytes data, const char *host, int64_t port, const char *dest_name) {
    struct sockaddr_storage sockname;
    int namelen = sizeof(sockname);
    int r = uv_udp_getsockname(udp, (struct sockaddr *)&sockname, &namelen);
    if (r != 0) {
        udp_listener_send_error(self, dest_name, uv_strerror(r));
        return;
    }
    // libuv copies the name and hints, see net_lookup_address
    struct addrinfo hints = {0};
    hints.ai_family = sockname.ss_family;
    hints.ai_socktype = SOCK_DGRAM;
    hints.ai_protocol = IPPROTO_UDP;
#ifdef AI_V4MAPPED
    if (sockname.ss_family == AF_INET6) {
        hints.ai_flags = AI_V4MAPPED;
    }
#endif

    struct udp_resolve_state *state = (struct udp_resolve_state *)GC_malloc_uncollectable(sizeof(*state));
    // libc memory, see net_lookup_address
    uv_getaddrinfo_t *req = (uv_getaddrinfo_t *)malloc(sizeof(uv_getaddrinfo_t));
    if (state == NULL || req == NULL) {
        GC_free(state);
        free(req);
        udp_listener_send_error(self, dest_name, "out of memory");
        return;
    }
    state->self = self;
    state->data = data;
    state->port = port;
    snprintf(state->dest_name, sizeof(state->dest_name), "%s", dest_name);
    req->data = state;
    r = uv_getaddrinfo(get_uv_loop(), req, udp_listener_on_resolve, host, NULL, &hints);
    if (r != 0) {
        GC_free(state);
        free(req);
        char reason[256];
        snprintf(reason, sizeof(reason), "unable to resolve host name: %s", uv_strerror(r));
        udp_listener_send_error(self, dest_name, reason);
    }
}

// Whether s holds the byte c. Out of line, so that the cursor is not in the
// frame of the caller, which allocates.
static __attribute__((noinline)) bool str_has_byte(B_str s, int c) {
    act_chunks it;
    actStrChunks(&it, s);
    const unsigned char *p;
    int64_t n;
    while (actChunkNext(&it, &p, &n))
        if (memchr(p, c, n) != NULL)
            return true;
    return false;
}

$R netQ_UDPListenerD_sendG_local (netQ_UDPListener self, $Cont c$cont, B_bytes data, B_str address, int64_t port) {
    uv_udp_t *udp = self->_sock;
    if (udp == NULL) {
        return $R_CONT(c$cont, B_None);
    }

    char dest_name[NET_DESTSTRLEN];
    const char *addr = actStrToCString(address, NULL);
    if (addr == NULL) {
        // A str with a NUL in it is no address or host name. As a C string
        // its data ends at that NUL, which names the destination.
        unsigned char *copy = NULL;
        format_addr_port(dest_name, sizeof(dest_name), (const char *)actStrRead(address, &copy), port);
        free(copy);
        udp_listener_send_error(self, dest_name, "address contains a NUL byte");
        return $R_CONT(c$cont, B_None);
    }
    format_addr_port(dest_name, sizeof(dest_name), addr, port);

    struct sockaddr_storage dest;
    if (make_sockaddr(address, port, &dest) == 0) {
        // The socket is IPv6 when its bind address is (has a colon). Linux
        // takes an IPv4 destination on it as is, macOS refuses that
        // (EINVAL); both take it as an IPv4-mapped address.
        if (dest.ss_family == AF_INET && str_has_byte(self->address, ':')) {
            map_ipv4_to_ipv6(&dest);
        }
        udp_listener_send_to(self, udp, data, (const struct sockaddr *)&dest, dest_name);
    } else if (strchr(addr, ':') != NULL || strchr(addr, '%') != NULL) {
        // A malformed IPv6 address or zone is no host name
        udp_listener_send_error(self, dest_name, "invalid address");
    } else {
        udp_listener_resolve_and_send(self, udp, data, addr, port, dest_name);
    }
    return $R_CONT(c$cont, B_None);
}

$R netQ_UDPListenerD_set_recv_buffer_sizeG_local (netQ_UDPListener self, $Cont c$cont, int64_t size) {
    uv_udp_t *udp = self->_sock;
    if (udp == NULL) {
        return $R_CONT(c$cont, B_None);
    }
    int r = udp_set_recv_buffer_size(udp, size);
    if (r != 0) {
        char errmsg[1024] = "Failed to set UDP receive buffer size: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        $action2 f = ($action2)self->on_error;
        f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
    }
    return $R_CONT(c$cont, B_None);
}

$R netQ_UDPListenerD_get_recv_buffer_sizeG_local (netQ_UDPListener self, $Cont c$cont) {
    uv_udp_t *udp = self->_sock;
    int value = 0;
    if (udp == NULL || uv_recv_buffer_size((uv_handle_t *)udp, &value) != 0) {
        value = 0;
    }
    return $R_CONT(c$cont, toB_int(value));
}

$R netQ_UDPListenerD_closeG_local (netQ_UDPListener self, $Cont c$cont) {
    udp_close_handle(&self->_sock);
    return $R_CONT(c$cont, B_None);
}

B_NoneType netQ_UDPListenerD___resume__ (netQ_UDPListener self) {
    $action2 f = ($action2)self->on_listen;
    f->$class->__asyn__(f, self, actStrFromCString("resume"));
    return B_None;
}

// Closes a TCP handle, unless it is closing already
static void tcp_close_handle(uv_handle_t *handle) {
    if (uv_is_closing(handle) == 0) {
        io_close(handle);
    }
}

// Closes a TCP handle with a reset (RST) rather than an orderly shutdown,
// unless it is closing already
static void tcp_close_reset(uv_tcp_t *handle) {
    if (uv_is_closing((uv_handle_t *)handle) == 0) {
        io_close_reset(handle);
    }
}

// Local and remote address and port of a connected TCP handle
struct tcp_names {
    char local_address[NET_ADDRSTRLEN];
    int local_port;
    char remote_address[NET_ADDRSTRLEN];
    int remote_port;
    int family;
};

static void tcp_get_names(const uv_tcp_t *handle, struct tcp_names *names) {
    memset(names, 0, sizeof(*names));
    struct sockaddr_storage name;
    int namelen = sizeof(name);
    if (uv_tcp_getsockname(handle, (struct sockaddr *)&name, &namelen) == 0) {
        sockaddr_to_addr_port((struct sockaddr *)&name, names->local_address, sizeof(names->local_address), &names->local_port);
    }
    namelen = sizeof(name);
    if (uv_tcp_getpeername(handle, (struct sockaddr *)&name, &namelen) == 0) {
        sockaddr_to_addr_port((struct sockaddr *)&name, names->remote_address, sizeof(names->remote_address), &names->remote_port);
        names->family = name.ss_family == AF_INET6 ? 6 : 4;
    }
}

// Binds a TCP server handle. libuv makes an IPv6 socket dual-stack.
static int tcp_bind(uv_tcp_t *server, const struct sockaddr *addr) {
#ifdef __APPLE__
    const struct sockaddr_in6 *addr6 = (const struct sockaddr_in6 *)addr;
    if (addr->sa_family == AF_INET6 && is_unspecified_port_0(addr6)) {
        return tcp_bind_dual_stack_port_0(server, addr6);
    }
#endif
    return uv_tcp_bind(server, addr, 0);
}

// Binds and listens on a TCP server handle, errmsg is set on failure
static int tcp_listen(uv_tcp_t *server, B_str address, int64_t port, uv_connection_cb cb, const char *proto, char *errmsg, size_t errmsg_len) {
    bool any = address->nbytes == 0;
    struct sockaddr_storage addr;
    int r = any ? make_unspecified_sockaddr(AF_INET6, port, &addr)
                : make_sockaddr(address, port, &addr);
    if (r != 0) {
        invalid_address_message(errmsg, errmsg_len, address);
        return r;
    }
    r = tcp_bind(server, (const struct sockaddr *)&addr);
    if (any && r == UV_EAFNOSUPPORT) {
        make_unspecified_sockaddr(AF_INET, port, &addr);
        r = tcp_bind(server, (const struct sockaddr *)&addr);
    }
    if (r != 0) {
        snprintf(errmsg, errmsg_len, "Error in %s bind: %s", proto, uv_strerror(r));
        return r;
    }
    r = uv_listen((uv_stream_t *)server, 1024, cb);
    if (r != 0) {
        snprintf(errmsg, errmsg_len, "Error in %s listen: %s", proto, uv_strerror(r));
        return r;
    }
    return 0;
}

static void tcp_listener_names(const uv_tcp_t *server, char *addr, size_t addr_len, int *port) {
    addr[0] = '\0';
    *port = 0;
    struct sockaddr_storage name;
    int namelen = sizeof(name);
    if (uv_tcp_getsockname(server, (struct sockaddr *)&name, &namelen) == 0) {
        if (sockaddr_to_addr_port((struct sockaddr *)&name, addr, addr_len, port) != 0) {
            addr[0] = '\0';
        }
    }
}

void netQ_TCPConnection__on_receive(uv_stream_t *stream, ssize_t nread, const uv_buf_t *buf) {
    netQ_TCPConnection self = stream->data;
    if (self == NULL) {
        return;
    }

    if (nread > 0) {
        $action2 f = ($action2)self->on_receive;
        f->$class->__asyn__(f, self, actBytesFromCStringLengthCopy(buf->base, nread));
        self->_bytes_in += nread;
    } else if (nread < 0) {
        // End of stream or a read error, like a reset: the connection is over
        stream->data = NULL;
        tcp_close_handle((uv_handle_t *)stream);
        if (self->_sock == stream) {
            self->_sock = NULL;
            self->_state = self->STATE_CLOSED;
        }
        if (nread == UV_EOF) {
            if (self->on_remote_close) {
                $action f = ($action)self->on_remote_close;
                f->$class->__asyn__(f, self);
            }
        } else {
            char errmsg[1024] = "TCP read error: ";
            uv_strerror_r((int)nread, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
            log_debug("%s", errmsg);
            $action2 f = ($action2)self->on_error;
            f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        }
    }
}

$R netQ_TCPConnectionD__pin_affinityG_local (netQ_TCPConnection self, $Cont c$cont) {
    pin_actor_affinity();
    return $R_CONT(c$cont, B_None);
}

static void tcp_connection_on_connect(uv_connect_t *connect_req, int status, int64_t family) {
    struct io_request_data *data = connect_req->data;
    netQ_TCPConnection self = data->owner;
    uv_stream_t *socket = connect_req->handle;
    io_request_free(connect_req);

    // The attempt was abandoned and its socket closed, by close() or by
    // losing the Happy Eyeballs race
    if (status == UV_ECANCELED) {
        return;
    }
    if (status != 0) {
        char errmsg[1024];
        snprintf(errmsg, sizeof(errmsg), "Error in TCP connect over IPv%lld: ", (long long)family);
        uv_strerror_r(status, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        tcp_close_handle((uv_handle_t *)socket);
        self->$class->_tcp_failed(self, family, socket, (int64_t)status, actStrFromCStringCopy(errmsg));
        return;
    }
    if (family == 4) {
        self->$class->_connected4(self, socket);
    } else {
        self->$class->_connected6(self, socket);
    }
}

void on_connect4(uv_connect_t *connect_req, int status) {
    tcp_connection_on_connect(connect_req, status, 4);
}

void on_connect6(uv_connect_t *connect_req, int status) {
    tcp_connection_on_connect(connect_req, status, 6);
}

static void tcp_connection_connect(netQ_TCPConnection self, B_str ip_address, int64_t family) {
    ip_address = actStrFlat(ip_address);
    log_debug("TCP connecting over IPv%lld to %.*s", (long long)family, (int)ip_address->nbytes, (const char *)ip_address->bytes);
    void **sock = family == 4 ? &self->_sock4 : &self->_sock6;
    *sock = NULL;

    uv_tcp_t *socket = NULL;
    struct sockaddr_storage dest;
    int r = make_sockaddr(ip_address, self->port, &dest);
    if (r == 0) {
        socket = (uv_tcp_t *)acton_malloc_rescanned(sizeof(uv_tcp_t));
        r = uv_tcp_init(get_uv_loop(), socket);
        if (r != 0) {
            socket = NULL;
        }
    }
    if (r == 0) {
        ACTON_STORE(self, *sock, socket);
        uv_connect_t *connect_req = io_request_alloc(sizeof(*connect_req), self, socket, NULL);
        r = connect_req == NULL ? UV_ENOMEM :
            uv_tcp_connect(connect_req, socket, (const struct sockaddr *)&dest, family == 4 ? on_connect4 : on_connect6);
        if (r != 0)
            io_request_free(connect_req);
    }
    if (r != 0) {
        char errmsg[1024];
        snprintf(errmsg, sizeof(errmsg), "Error in TCP connect over IPv%lld: ", (long long)family);
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        if (socket != NULL) {
            tcp_close_handle((uv_handle_t *)socket);
        }
        self->$class->_tcp_failed(self, family, *sock, (int64_t)r, actStrFromCStringCopy(errmsg));
    }
}

$R netQ_TCPConnectionD__connect4G_local (netQ_TCPConnection self, $Cont c$cont, B_str ip_address) {
    tcp_connection_connect(self, ip_address, 4);
    return $R_CONT(c$cont, B_None);
}

$R netQ_TCPConnectionD__connect6G_local (netQ_TCPConnection self, $Cont c$cont, B_str ip_address) {
    tcp_connection_connect(self, ip_address, 6);
    return $R_CONT(c$cont, B_None);
}

static void tcp_close_attempt(void **sock) {
    uv_handle_t *socket = *sock;
    *sock = NULL;
    if (socket != NULL) {
        // A pending connect completes with UV_ECANCELED
        tcp_close_handle(socket);
    }
}

$R netQ_TCPConnectionD__close_attemptsG_local (netQ_TCPConnection self, $Cont c$cont) {
    tcp_close_attempt(&self->_sock4);
    tcp_close_attempt(&self->_sock6);
    return $R_CONT(c$cont, B_None);
}

$R netQ_TCPConnectionD__read_startG_local (netQ_TCPConnection self, $Cont c$cont) {
    uv_tcp_t* socket = self->_sock;
    struct tcp_names names;
    tcp_get_names(socket, &names);
    self->_ip_version = names.family;
    ACTON_STORE(self, self->_local_address, actStrFromCStringCopy(names.local_address));
    self->_local_port = names.local_port;
    ACTON_STORE(self, self->_remote_address, actStrFromCStringCopy(names.remote_address));
    self->_remote_port = names.remote_port;

    socket->data = self;
    int r = uv_read_start((uv_stream_t *)socket, alloc_buffer, netQ_TCPConnection__on_receive);
    if (r < 0) {
        char errmsg[1024] = "Failed to start reading from TCP client socket: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        $action2 f = ($action2)self->on_error;
        f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        return $R_CONT(c$cont, B_None);
    }

    return $R_CONT(c$cont, B_None);
}

// A write failed: close the connection and report the error, unless the
// connection was already closed
static void tcp_connection_write_failed(netQ_TCPConnection self, uv_stream_t *stream, int status) {
    char errmsg[1024] = "Failed to write to TCP socket: ";
    uv_strerror_r(status, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
    log_debug("%s", errmsg);
    if (self->_sock != stream) {
        return;
    }
    self->_sock = NULL;
    self->_state = self->STATE_CLOSED;
    stream->data = NULL;
    tcp_close_handle((uv_handle_t *)stream);
    $action2 f = ($action2)self->on_error;
    f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
}

static void tcp_connection_write_cb(uv_write_t *req, int status) {
    struct io_request_data *data = req->data;
    netQ_TCPConnection self = data->owner;
    uv_stream_t *stream = req->handle;
    io_request_free(req);
    // UV_ECANCELED: the connection was closed with the write still queued
    if (status < 0 && status != UV_ECANCELED) {
        tcp_connection_write_failed(self, stream, status);
    }
}

$R netQ_TCPConnectionD_writeG_local (netQ_TCPConnection self, $Cont c$cont, B_bytes data) {
    uv_stream_t *stream = self->_sock;
    // NULL when not connected, also after a restore
    if (stream == NULL)
        return $R_CONT(c$cont, B_None);

    B_bytes flat = actBytesFlat(data);
    int r = io_stream_write(stream, (char *)flat->bytes, flat->nbytes, self, tcp_connection_write_cb);
    if (r < 0) {
        tcp_connection_write_failed(self, stream, r);
        return $R_CONT(c$cont, B_None);
    }
    self->_bytes_out += data->nbytes;
    return $R_CONT(c$cont, B_None);
}

B_NoneType netQ_TCPConnectionD___resume__ (netQ_TCPConnection self) {
    self->_state = self->STATE_CLOSED;
    // No connection attempt is in progress, so a restored message about one
    // finds nothing to report
    self->_sock4_state = self->STATE_NONE;
    self->_sock6_state = self->STATE_NONE;
    $action2 f = ($action2)self->on_error;
    f->$class->__asyn__(f, self, actStrFromCString("resume"));
    return B_None;
}

struct close_cb_data {
    netQ_TCPConnection self;
    $action on_close;
};

static void after_shutdown(uv_shutdown_t* req, int status) {
    log_debug("TCP Shutdown complete, closing handle");
    if (status < 0 && status != UV_ECANCELED)
        log_warn("Error in TCP shutdown: %s", uv_strerror(status));
    tcp_close_handle((uv_handle_t*)req->handle);
    struct close_cb_data *cb_data = (struct close_cb_data *)req->data;
    $action on_close = ($action)cb_data->on_close;
    on_close->$class->__asyn__(on_close, cb_data->self);
}

$R netQ_TCPConnectionD__closeG_local (netQ_TCPConnection self, $Cont c$cont, $action on_close) {
    uv_stream_t *stream = self->_sock;
    self->_sock = NULL;
    // NULL when not connected, also after a restore
    if (stream == NULL) {
        on_close->$class->__asyn__(on_close, self);
        return $R_CONT(c$cont, B_None);
    }

    log_debug("Closing TCP connection");
    // No more on_receive or on_error once the connection is being closed
    uv_read_stop(stream);
    stream->data = NULL;
    struct close_cb_data *cb_data = (struct close_cb_data *)acton_malloc(sizeof(struct close_cb_data));
    cb_data->self = self;
    cb_data->on_close = on_close;
    uv_shutdown_t *req = (uv_shutdown_t *)acton_malloc_rescanned(sizeof(uv_shutdown_t));
    req->data = (void *)cb_data;
    int r = uv_shutdown(req, stream, after_shutdown);
    if (r < 0) {
        // Nothing to flush on a broken connection, for example one that
        // was reset
        log_debug("TCP shutdown failed, closing handle: %s", uv_strerror(r));
        tcp_close_handle((uv_handle_t *)stream);
        on_close->$class->__asyn__(on_close, self);
    }
    return $R_CONT(c$cont, B_None);
}

$R netQ_TCPConnectionD__abortG_local (netQ_TCPConnection self, $Cont c$cont) {
    uv_tcp_t *socket = self->_sock;
    self->_sock = NULL;
    if (socket != NULL) {
        log_debug("Resetting TCP connection");
        socket->data = NULL;
        tcp_close_reset(socket);
    }
    return $R_CONT(c$cont, B_None);
}

$R netQ_TCPConnectionD___cleanup__G_local (netQ_TCPConnection self, $Cont c$cont) {
    // An open connection refers to its actor through the loop, so this only
    // finds sockets of attempts or connections that no longer do
    tcp_close_attempt(&self->_sock4);
    tcp_close_attempt(&self->_sock6);
    tcp_close_attempt(&self->_sock);
    return $R_CONT(c$cont, B_None);
}

void on_new_connection(uv_stream_t *server, int status) {
    netQ_TCPListener self = (netQ_TCPListener)server->data;
    if (self == NULL) {
        return;
    }

    if (status != 0) {
        char errmsg[1024] = "Error on new TCP client connection: ";
        uv_strerror_r(status, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        $action2 f = ($action2)self->on_listen;
        f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        // NOTE: free() here if do manual memory management in I/O one day
        return;
    }

    uv_tcp_t *client = (uv_tcp_t*)acton_malloc_rescanned(sizeof(uv_tcp_t));
    uv_tcp_init(get_uv_loop(), client);
    int r = uv_accept(server, (uv_stream_t *)client);
    if (r != 0) {
        char errmsg[1024] = "Error in accepting TCP client connection: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        tcp_close_handle((uv_handle_t *)client);
        $action2 f = ($action2)self->on_listen;
        f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        // NOTE: free() here if do manual memory management in I/O one day
        return;
    }

    // The handle belongs to this loop, so the connection actor runs on this
    // worker thread
    self->$class->create_tcp_listen_connection(self, B_None, client, get_wtid());
    // NOTE: free() here if do manual memory management in I/O one day
}

$R netQ_TCPListenerD__initG_local (netQ_TCPListener self, $Cont c$cont) {
    pin_actor_affinity();

    uv_tcp_t *server = (uv_tcp_t *)acton_malloc_rescanned(sizeof(uv_tcp_t));
    uv_tcp_init(get_uv_loop(), server);
    server->data = (void *)self;
    char errmsg[1024];
    int r = tcp_listen(server, self->address, self->port, on_new_connection, "TCP", errmsg, sizeof(errmsg));
    if (r != 0) {
        log_warn("%s", errmsg);
        server->data = NULL;
        tcp_close_handle((uv_handle_t *)server);
        $action2 f = ($action2)self->on_listen;
        f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        return $R_CONT(c$cont, B_None);
    }

    ACTON_STORE(self, self->_stream, server);
    char local_address[NET_ADDRSTRLEN];
    int local_port;
    tcp_listener_names(server, local_address, sizeof(local_address), &local_port);
    ACTON_STORE(self, self->_local_address, actStrFromCStringCopy(local_address));
    self->_local_port = local_port;
    $action2 f = ($action2)self->on_listen;
    f->$class->__asyn__(f, self, B_None);
    return $R_CONT(c$cont, B_None);
}

static void tcp_listener_close(netQ_TCPListener self) {
    uv_tcp_t *server = self->_stream;
    self->_stream = NULL;
    if (server != NULL) {
        server->data = NULL;
        tcp_close_handle((uv_handle_t *)server);
    }
}

$R netQ_TCPListenerD_closeG_local (netQ_TCPListener self, $Cont c$cont) {
    tcp_listener_close(self);
    return $R_CONT(c$cont, B_None);
}

$R netQ_TCPListenerD___cleanup__G_local (netQ_TCPListener self, $Cont c$cont) {
    tcp_listener_close(self);
    return $R_CONT(c$cont, B_None);
}

B_NoneType netQ_TCPListenerD___resume__ (netQ_TCPListener self) {
    $action2 f = ($action2)self->on_listen;
    f->$class->__asyn__(f, self, actStrFromCString("resume"));
    return B_None;
}

$R netQ_TCPListenConnectionD__initG_local (netQ_TCPListenConnection self, $Cont c$cont) {
    uv_tcp_t *client_handle = self->server_client;
    // None when a --db restore came first: the connection stays closed and
    // is not pinned to a worker of the old process
    if (client_handle == NULL)
        return $R_CONT(c$cont, B_None);

    // The accepted handle belongs to the loop of the listener's worker thread.
    // This may run on another worker, so it must not use the loop; only the
    // actor's later messages run on the listener's worker.
    set_actor_affinity(self->worker_id);
    ACTON_STORE(self, self->client, client_handle);

    struct tcp_names names;
    tcp_get_names(client_handle, &names);
    ACTON_STORE(self, self->_local_address, actStrFromCStringCopy(names.local_address));
    self->_local_port = names.local_port;
    ACTON_STORE(self, self->_remote_address, actStrFromCStringCopy(names.remote_address));
    self->_remote_port = names.remote_port;

    return $R_CONT(c$cont, B_None);
}

void netQ_TCPListenConnection__on_receive(uv_stream_t *stream, ssize_t nread, const uv_buf_t *buf) {
    netQ_TCPListenConnection self = stream->data;
    if (self == NULL) {
        return;
    }

    if (nread > 0) {
        $action2 f = ($action2)self->on_receive;
        f->$class->__asyn__(f, self, actBytesFromCStringLengthCopy(buf->base, nread));
    } else if (nread < 0) {
        // End of stream or a read error, like a reset: the connection is over
        stream->data = NULL;
        tcp_close_handle((uv_handle_t *)stream);
        if (self->client == stream) {
            self->client = NULL;
        }
        if (nread == UV_EOF) {
            if (self->on_remote_close) {
                $action f = ($action)self->on_remote_close;
                f->$class->__asyn__(f, self);
            }
        } else {
            char errmsg[1024] = "TCP read error: ";
            uv_strerror_r((int)nread, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
            log_debug("%s", errmsg);
            if (self->on_error) {
                $action2 f = ($action2)self->on_error;
                f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
            }
        }
    }
}

$R netQ_TCPListenConnectionD__read_startG_local (netQ_TCPListenConnection self, $Cont c$cont) {
    uv_stream_t *client = self->client;
    if (client == NULL)
        return $R_CONT(c$cont, B_None);
    client->data = self;
    int r = uv_read_start(client, alloc_buffer, netQ_TCPListenConnection__on_receive);
    if (r < 0) {
        char errmsg[1024] = "Failed to start reading from TCP socket: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        $action2 f = ($action2)self->on_error;
        f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        return $R_CONT(c$cont, B_None);
    }

    return $R_CONT(c$cont, B_None);
}

// A write failed: close the connection and report the error, unless the
// connection was already closed
static void tcp_listen_conn_write_failed(netQ_TCPListenConnection self, uv_stream_t *stream, int status) {
    char errmsg[1024] = "Failed to write to TCP socket: ";
    uv_strerror_r(status, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
    log_debug("%s", errmsg);
    if (self->client != stream) {
        return;
    }
    self->client = NULL;
    stream->data = NULL;
    tcp_close_handle((uv_handle_t *)stream);
    if (self->on_error) {
        $action2 f = ($action2)self->on_error;
        f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
    }
}

static void tcp_listen_conn_write_cb(uv_write_t *req, int status) {
    struct io_request_data *data = req->data;
    netQ_TCPListenConnection self = data->owner;
    uv_stream_t *stream = req->handle;
    io_request_free(req);
    // UV_ECANCELED: the connection was closed with the write still queued
    if (status < 0 && status != UV_ECANCELED) {
        tcp_listen_conn_write_failed(self, stream, status);
    }
}

$R netQ_TCPListenConnectionD_writeG_local (netQ_TCPListenConnection self, $Cont c$cont, B_bytes data) {
    uv_stream_t *stream = self->client;
    // NULL once the connection is closed, also after a restore
    if (stream == NULL)
        return $R_CONT(c$cont, B_None);

    B_bytes flat = actBytesFlat(data);
    int r = io_stream_write(stream, (char *)flat->bytes, flat->nbytes, self, tcp_listen_conn_write_cb);
    if (r < 0) {
        tcp_listen_conn_write_failed(self, stream, r);
    }
    return $R_CONT(c$cont, B_None);
}

static void listen_conn_after_shutdown(uv_shutdown_t *req, int status) {
    log_debug("TCP listen connection shutdown complete, closing handle");
    if (status < 0 && status != UV_ECANCELED)
        log_warn("Error in TCP listen connection shutdown: %s", uv_strerror(status));
    tcp_close_handle((uv_handle_t *)req->handle);
}

static void tcp_listen_conn_close(netQ_TCPListenConnection self) {
    uv_stream_t *client = self->client;
    // NULL once the connection is closed, also after a restore
    if (client == NULL)
        return;

    self->client = NULL;
    uv_read_stop(client);
    client->data = NULL;
    if (uv_is_closing((uv_handle_t *)client))
        return;

    uv_shutdown_t *req = (uv_shutdown_t *)acton_malloc_rescanned(sizeof(uv_shutdown_t));
    int r = uv_shutdown(req, client, listen_conn_after_shutdown);
    if (r < 0) {
        log_debug("TCP listen connection shutdown failed, closing handle: %s", uv_strerror(r));
        tcp_close_handle((uv_handle_t *)client);
    }
}

$R netQ_TCPListenConnectionD_closeG_local (netQ_TCPListenConnection self, $Cont c$cont) {
    log_debug("Closing TCP connection, affinity=%" PRId64, self->$affinity);
    tcp_listen_conn_close(self);
    return $R_CONT(c$cont, B_None);
}

$R netQ_TCPListenConnectionD_abortG_local (netQ_TCPListenConnection self, $Cont c$cont) {
    uv_tcp_t *client = self->client;
    self->client = NULL;
    if (client != NULL) {
        log_debug("Resetting TCP listen connection");
        client->data = NULL;
        tcp_close_reset(client);
    }
    return $R_CONT(c$cont, B_None);
}

$R netQ_TCPListenConnectionD___cleanup__G_local (netQ_TCPListenConnection self, $Cont c$cont) {
    // Reading connections refer to their actor through the loop, so this
    // only finds connections dropped before cb_install()
    self->on_receive = NULL;
    self->on_error = NULL;
    self->on_remote_close = NULL;
    tcp_listen_conn_close(self);
    return $R_CONT(c$cont, B_None);
}

B_NoneType netQ_TCPListenConnectionD___resume__ (netQ_TCPListenConnection self) {
    // Restored before cb_install(), which then reports "resume"
    if (self->on_error == NULL) {
        self->_resume_pending = true;
        return B_None;
    }
    $action2 f = ($action2)self->on_error;
    f->$class->__asyn__(f, self, actStrFromCString("resume"));
    return B_None;
}

struct tls_listener_server_state;

struct tls_listener_conn {
    struct tls_listener_server_state *listener_state;
    tlsuv_stream_t *stream;
    struct tls_listener_stream_state *state;
    uv_timer_t *timer; // handshake timeout, NULL for none
    bool timed_out;
    char peer[NET_ADDRPORTSTRLEN];
    // In the listener's list of handshakes in progress
    struct tls_listener_conn *prev;
    struct tls_listener_conn *next;
};

struct tls_listener_server_state {
    _Atomic int refs;
    netQ_TLSListener actor;
    // Handshakes in progress, which closing the listener aborts. Only used
    // in the listener's loop.
    struct tls_listener_conn *handshakes;
};

// A TLS context with its own certificate and key, which every engine created
// from the context refers to. Shared by a listener and the connections it
// accepted, or owned by a client connection that brings its own CA or
// certificate.
struct tls_owner {
    _Atomic int refs;
    tls_context *tls;
    tlsuv_private_key_t key;
    tlsuv_certificate_t cert;
    // Listener settings for accepted streams
    int authmode;
    uint64_t handshake_timeout_ms;
    int alpn_count;
    char **alpn_protocols;
};

struct tls_listener_stream_state {
    struct tls_owner *owner;
    netQ_TLSListenConnection actor;
};

struct tls_client_state {
    netQ_TLSConnection actor;
    int64_t attempt;
    bool connected;
    bool has_cert;
    struct tls_owner *owner; // NULL for the default TLS context
    int alpn_count;
    char **alpn_protocols;
};

struct tls_write_req_state {
    char *buf;
};

static void tls_release_resources(tls_context *tls,
                                  tlsuv_private_key_t key,
                                  tlsuv_certificate_t cert);
static void tls_owner_release(struct tls_owner *owner);
static struct tls_listener_stream_state *tls_listener_stream_state_new(struct tls_owner *owner);
static void tls_listener_release_connection_owner(netQ_TLSListenConnection self);
static struct tls_listener_server_state *tls_listener_server_state_new(netQ_TLSListener actor);
static void tls_listener_server_state_retain(struct tls_listener_server_state *state);
static void tls_listener_server_state_release(struct tls_listener_server_state *state);
static void tls_listener_close_stream(tlsuv_stream_t *stream);
static void tls_listener_stream_detach_actor(tlsuv_stream_t *stream);
static struct tls_client_state *tls_client_state_new(netQ_TLSConnection actor);
static void tls_client_state_free(struct tls_client_state *state);
static struct tls_write_req_state *tls_write_req_state_new(char *data, size_t len);
static void tls_write_req_state_free(struct tls_write_req_state *state);

static void close_uv_socket(uv_os_sock_t sock) {
#ifdef _WIN32
    closesocket(sock);
#else
    close((int)sock);
#endif
}

static void uv_handle_free_on_close(uv_handle_t *handle) {
    free(handle);
}

static void tls_listener_server_on_close(uv_handle_t *server) {
    log_debug("TLS listener server handle closed: %p", server);
    struct tls_listener_server_state *state = (struct tls_listener_server_state *)server->data;
    server->data = NULL;
    tls_listener_server_state_release(state);
    free(server);
}

static void tls_listener_on_close(uv_handle_t *stream) {
    log_debug("TLS listener handle closed, stream: %p  stream->data: %p", stream, stream->data);
    struct tls_listener_stream_state *state = (struct tls_listener_stream_state *)stream->data;
    if (state != NULL) {
        netQ_TLSListenConnection self = state->actor;
        if (self != NULL) {
            self->server_stream = NULL;
            self->_stream = NULL;
            state->actor = NULL;
        }
        tls_owner_release(state->owner);
        free(state);
    }
    stream->data = NULL;
    free(stream);
}

static void tls_release_resources(tls_context *tls,
                                  tlsuv_private_key_t key,
                                  tlsuv_certificate_t cert) {
    if (tls != NULL && tls->set_own_cert != NULL) {
        tls->set_own_cert(tls, NULL, NULL);
    }
    if (cert != NULL && cert->free != NULL) {
        cert->free(cert);
    }
    if (key != NULL && key->free != NULL) {
        key->free(key);
    }
    if (tls != NULL && tls->free_ctx != NULL) {
        tls->free_ctx(tls);
    }
}

static struct tls_owner *tls_owner_new(tls_context *tls,
                                       tlsuv_private_key_t key,
                                       tlsuv_certificate_t cert) {
    struct tls_owner *owner = GC_malloc_uncollectable(sizeof(*owner));
    if (owner == NULL) {
        return NULL;
    }
    atomic_init(&owner->refs, 1);
    owner->tls = tls;
    owner->key = key;
    owner->cert = cert;
    owner->authmode = 0;
    owner->handshake_timeout_ms = 0;
    owner->alpn_count = 0;
    owner->alpn_protocols = NULL;
    return owner;
}

static void tls_alpn_free(int count, char **protocols) {
    if (protocols != NULL) {
        for (int i = 0; i < count; i++) {
            free(protocols[i]);
        }
        free(protocols);
    }
}

// Copies a list of ALPN protocol names into libc memory, which tlsuv keeps
// referring to. tlsuv takes the names as C strings, so a name with a NUL in it
// is UV_EINVAL, and their number as an int, so more than INT_MAX names is
// UV_E2BIG.
static int tls_alpn_new(B_list protocols, int *count, char ***out) {
    *count = 0;
    *out = NULL;
    if (protocols->length > INT_MAX) {
        return UV_E2BIG;
    }
    int n = (int)protocols->length;
    if (n == 0) {
        return 0;
    }
    char **alpn = calloc((size_t)n, sizeof(char *));
    if (alpn == NULL) {
        return UV_ENOMEM;
    }
    for (int i = 0; i < n; i++) {
        const char *name = actStrToCString(protocols->data[i], NULL);
        if (name == NULL) {
            tls_alpn_free(n, alpn);
            return UV_EINVAL;
        }
        alpn[i] = strdup(name);
        if (alpn[i] == NULL) {
            tls_alpn_free(n, alpn);
            return UV_ENOMEM;
        }
    }
    *count = n;
    *out = alpn;
    return 0;
}

static const char *tls_alpn_error(int r) {
    if (r == UV_EINVAL)
        return "ALPN protocol contains a NUL byte";
    if (r == UV_E2BIG)
        return "Too many ALPN protocols";
    return "Failed to allocate TLS ALPN protocol list";
}

// Creates a TLS context that trusts the CA certificates in ca_pem, or the
// system CA bundle without it, and presents cert_pem and key_pem if given;
// each is NULL or ca_len, cert_len or key_len bytes of PEM
static struct tls_owner *tls_owner_from_pem_data(const char *ca_pem, int64_t ca_len, const char *cert_pem, int64_t cert_len,
                                                 const char *key_pem, int64_t key_len, char *errmsg, size_t errmsg_len) {
    tls_context *tls = ca_pem != NULL
        ? default_tls_context(ca_pem, ca_len)
        : default_tls_context(NULL, 0);
    tlsuv_private_key_t key = NULL;
    tlsuv_certificate_t cert = NULL;
    if (tls == NULL) {
        snprintf(errmsg, errmsg_len, "Failed to initialize TLS context");
        return NULL;
    }

    if (ca_pem != NULL) {
        // The CA bundle is parsed again for every connection, check it once
        // here rather than fail every handshake
        tlsuv_certificate_t ca = NULL;
        int rc = tls->load_cert(&ca, ca_pem, ca_len);
        if (ca != NULL) {
            ca->free(ca);
        }
        if (rc < 0) {
            snprintf(errmsg, errmsg_len, "Failed to load TLS CA certificates: %s", tls->strerror(rc));
            tls_release_resources(tls, key, cert);
            return NULL;
        }
    }

    if (cert_pem != NULL || key_pem != NULL) {
        if (cert_pem == NULL || key_pem == NULL) {
            snprintf(errmsg, errmsg_len, "A TLS certificate needs both cert_pem and key_pem");
            tls_release_resources(tls, key, cert);
            return NULL;
        }
        int rc = tls->load_key(&key, key_pem, key_len);
        if (rc != 0) {
            snprintf(errmsg, errmsg_len, "Failed to load TLS key: %s", tls->strerror(rc));
            tls_release_resources(tls, key, cert);
            return NULL;
        }
        rc = tls->load_cert(&cert, cert_pem, cert_len);
        if (rc != 0) {
            snprintf(errmsg, errmsg_len, "Failed to load TLS cert: %s", tls->strerror(rc));
            tls_release_resources(tls, key, cert);
            return NULL;
        }
        rc = tls->set_own_cert(tls, key, cert);
        if (rc != 0) {
            snprintf(errmsg, errmsg_len, "Failed to set TLS certificate, does it match the key?");
            tls_release_resources(tls, key, cert);
            return NULL;
        }
    }

    struct tls_owner *owner = tls_owner_new(tls, key, cert);
    if (owner == NULL) {
        snprintf(errmsg, errmsg_len, "Failed to allocate TLS context owner");
        tls_release_resources(tls, key, cert);
    }
    return owner;
}

// tls_owner_from_pem_data of the PEM values, each None or a bytes. A node is
// read from a malloc'd copy, which the handler frees if a later copy cannot
// be made. The copies are assigned after the setjmp of $PUSH and read in the
// handler, thus volatile.
static struct tls_owner *tls_owner_from_pem(B_bytes ca_pem, B_bytes cert_pem, B_bytes key_pem, char *errmsg, size_t errmsg_len) {
    unsigned char *volatile ca_copy = NULL;
    unsigned char *volatile cert_copy = NULL;
    unsigned char *volatile key_copy = NULL;
    struct tls_owner *owner;
    struct JumpBuf frame;
    if ($PUSH(&frame)) {
        const char *ca = ca_pem != NULL ? (const char *)actBytesRead(ca_pem, &ca_copy) : NULL;
        const char *cert = cert_pem != NULL ? (const char *)actBytesRead(cert_pem, &cert_copy) : NULL;
        const char *key = key_pem != NULL ? (const char *)actBytesRead(key_pem, &key_copy) : NULL;
        owner = tls_owner_from_pem_data(ca, ca_pem != NULL ? ca_pem->nbytes : 0,
                                        cert, cert_pem != NULL ? cert_pem->nbytes : 0,
                                        key, key_pem != NULL ? key_pem->nbytes : 0, errmsg, errmsg_len);
        $DROP();
    } else {
        B_BaseException ex = $POP();
        free(ca_copy);
        free(cert_copy);
        free(key_copy);
        $RAISE(ex);
    }
    free(ca_copy);
    free(cert_copy);
    free(key_copy);
    return owner;
}

static void tls_owner_retain(struct tls_owner *owner) {
    if (owner != NULL) {
        atomic_fetch_add(&owner->refs, 1);
    }
}

static void tls_owner_release(struct tls_owner *owner) {
    if (owner == NULL) {
        return;
    }
    int prev = atomic_fetch_sub(&owner->refs, 1);
    if (prev == 1) {
        tls_release_resources(owner->tls, owner->key, owner->cert);
        tls_alpn_free(owner->alpn_count, owner->alpn_protocols);
        GC_free(owner);
    }
}

static struct tls_listener_stream_state *tls_listener_stream_state_new(struct tls_owner *owner) {
    struct tls_listener_stream_state *state = malloc(sizeof(*state));
    if (state == NULL) {
        return NULL;
    }
    state->owner = owner;
    state->actor = NULL;
    return state;
}

static struct tls_listener_server_state *tls_listener_server_state_new(netQ_TLSListener actor) {
    struct tls_listener_server_state *state = malloc(sizeof(*state));
    if (state == NULL) {
        return NULL;
    }
    atomic_init(&state->refs, 1);
    state->actor = actor;
    state->handshakes = NULL;
    return state;
}

static void tls_listener_add_handshake(struct tls_listener_conn *conn) {
    struct tls_listener_server_state *state = conn->listener_state;
    conn->prev = NULL;
    conn->next = state->handshakes;
    if (state->handshakes != NULL) {
        state->handshakes->prev = conn;
    }
    state->handshakes = conn;
}

static void tls_listener_remove_handshake(struct tls_listener_conn *conn) {
    struct tls_listener_server_state *state = conn->listener_state;
    if (conn->prev != NULL) {
        conn->prev->next = conn->next;
    } else if (state != NULL && state->handshakes == conn) {
        state->handshakes = conn->next;
    }
    if (conn->next != NULL) {
        conn->next->prev = conn->prev;
    }
    conn->prev = NULL;
    conn->next = NULL;
}

static void tls_listener_server_state_retain(struct tls_listener_server_state *state) {
    if (state != NULL) {
        atomic_fetch_add(&state->refs, 1);
    }
}

static void tls_listener_server_state_release(struct tls_listener_server_state *state) {
    if (state == NULL) {
        return;
    }
    int prev = atomic_fetch_sub(&state->refs, 1);
    if (prev == 1) {
        free(state);
    }
}

static struct tls_client_state *tls_client_state_new(netQ_TLSConnection actor) {
    struct tls_client_state *state = malloc(sizeof(*state));
    if (state == NULL) {
        return NULL;
    }
    state->actor = actor;
    state->attempt = actor->_attempt;
    state->connected = false;
    state->has_cert = false;
    state->owner = NULL;
    state->alpn_count = 0;
    state->alpn_protocols = NULL;
    return state;
}

// Frees the client state once its stream, and so the TLS engine that refers
// to the owner's context, is gone
static void tls_client_state_free(struct tls_client_state *state) {
    if (state == NULL) {
        return;
    }

    tls_alpn_free(state->alpn_count, state->alpn_protocols);
    tls_owner_release(state->owner);
    free(state);
}

static struct tls_write_req_state *tls_write_req_state_new(char *data, size_t len) {
    struct tls_write_req_state *state = malloc(sizeof(*state));
    if (state == NULL) {
        return NULL;
    }

    state->buf = malloc(len > 0 ? len : 1);
    if (state->buf == NULL) {
        free(state);
        return NULL;
    }
    if (len > 0) {
        memcpy(state->buf, data, len);
    }
    return state;
}

static void tls_write_req_state_free(struct tls_write_req_state *state) {
    if (state != NULL) {
        free(state->buf);
        free(state);
    }
}

static void tls_listener_release_actor_resources(netQ_TLSListener self) {
    struct tls_owner *owner = self->_tls_owner;
    self->_tls_owner = NULL;
    tls_owner_release(owner);
}

static void tls_listener_release_connection_owner(netQ_TLSListenConnection self) {
    struct tls_owner *owner = self->tls_owner;
    self->tls_owner = NULL;
    tls_owner_release(owner);
}

static bool tls_listener_stream_is_closing(tlsuv_stream_t *stream) {
    if (stream == NULL) {
        return false;
    }
    uv_handle_t *watcher = (uv_handle_t *)&stream->watcher;
    return uv_handle_get_type(watcher) != UV_UNKNOWN_HANDLE && uv_is_closing(watcher);
}

static void tls_listener_close_server(netQ_TLSListener self) {
    uv_tcp_t *server = self->_stream;
    self->_stream = NULL;

    if (server != NULL) {
        struct tls_listener_server_state *state = (struct tls_listener_server_state *)server->data;
        if (state != NULL) {
            state->actor = NULL;
            // Abort the handshakes in progress. Closing a stream completes its
            // handshake with an error later, see tls_listener_on_connect.
            struct tls_listener_conn *conn = state->handshakes;
            while (conn != NULL) {
                struct tls_listener_conn *next = conn->next;
                tls_listener_close_stream(conn->stream);
                conn = next;
            }
        }
        if (uv_is_closing((uv_handle_t *)server) == 0) {
            uv_close((uv_handle_t *)server, tls_listener_server_on_close);
        }
    }

    tls_listener_release_actor_resources(self);
}

static void tls_listener_close_stream(tlsuv_stream_t *stream) {
    if (stream == NULL) {
        return;
    }
    if (tls_listener_stream_is_closing(stream)) {
        return;
    }
    tlsuv_stream_read_stop(stream);
    tlsuv_stream_close(stream, tls_listener_on_close);
}

static const char *tls_alert_name(int alert) {
    switch (alert) {
    case 10: return "unexpected_message";
    case 20: return "bad_record_mac";
    case 22: return "record_overflow";
    case 40: return "handshake_failure";
    case 42: return "bad_certificate";
    case 43: return "unsupported_certificate";
    case 44: return "certificate_revoked";
    case 45: return "certificate_expired";
    case 46: return "certificate_unknown";
    case 47: return "illegal_parameter";
    case 48: return "unknown_ca";
    case 49: return "access_denied";
    case 50: return "decode_error";
    case 51: return "decrypt_error";
    case 70: return "protocol_version";
    case 71: return "insufficient_security";
    case 80: return "internal_error";
    case 86: return "inappropriate_fallback";
    case 90: return "user_canceled";
    case 109: return "missing_extension";
    case 110: return "unsupported_extension";
    case 112: return "unrecognized_name";
    case 116: return "certificate_required";
    case 120: return "no_application_protocol";
    default: return NULL;
    }
}

// Describes why a TLS handshake failed: an alert from the peer, or the
// reason we rejected the peer certificate, or else the TLS engine's error.
// is_server tells which end we are, has_cert whether we presented a
// certificate.
static void tls_describe_failure(tlsuv_stream_t *stream, bool is_server, bool has_cert, char *buf, size_t len) {
    tlsuv_engine_t engine = stream->tls_engine;
    const char *peer = is_server ? "client" : "server";
    if (engine == NULL) {
        snprintf(buf, len, "unable to set up TLS");
        return;
    }

    int alert = engine->peer_alert != NULL ? engine->peer_alert(engine) : -1;
    if (alert >= 0) {
        const char *name = tls_alert_name(alert);
        char alert_name[32];
        if (name == NULL) {
            snprintf(alert_name, sizeof(alert_name), "%d", alert);
            name = alert_name;
        }
        switch (alert) {
        case 116:
            snprintf(buf, len, "%s requires a client certificate (alert %s)", peer, name);
            break;
        case 48:
            snprintf(buf, len, "%s does not trust our certificate (alert %s)", peer, name);
            break;
        case 42: case 43: case 44: case 45: case 46:
            snprintf(buf, len, "%s rejected our certificate (alert %s)", peer, name);
            break;
        case 40:
            if (!is_server && !has_cert) {
                snprintf(buf, len, "%s rejected the handshake (alert %s), it may require a client certificate", peer, name);
            } else {
                snprintf(buf, len, "%s rejected the handshake (alert %s)", peer, name);
            }
            break;
        default:
            snprintf(buf, len, "%s sent alert %s", peer, name);
        }
        return;
    }

    long flags = engine->verify_result != NULL ? engine->verify_result(engine) : -1;
    if (flags > 0 && (flags & ~TLSUV_CERT_SKIP_VERIFY) != 0) {
        if (flags & TLSUV_CERT_MISSING) {
            snprintf(buf, len, "%s did not present a certificate", peer);
            return;
        }
        static const struct { long flag; const char *text; } reasons[] = {
            { TLSUV_CERT_NOT_TRUSTED, "is not trusted (unknown CA)" },
            { TLSUV_CERT_NAME_MISMATCH, "does not match the server name" },
            { TLSUV_CERT_EXPIRED, "has expired" },
            { TLSUV_CERT_FUTURE, "is not valid yet" },
            { TLSUV_CERT_REVOKED, "is revoked" },
            { TLSUV_CERT_KEY_USAGE, "does not allow this use" },
            { TLSUV_CERT_BAD_KEY, "uses an unacceptable key or signature algorithm" },
            { TLSUV_CERT_OTHER, "failed verification" },
        };
        size_t used = (size_t)snprintf(buf, len, "%s certificate", peer);
        const char *sep = " ";
        for (size_t i = 0; i < sizeof(reasons) / sizeof(reasons[0]) && used < len; i++) {
            if (flags & reasons[i].flag) {
                used += (size_t)snprintf(buf + used, len - used, "%s%s", sep, reasons[i].text);
                if (reasons[i].flag == TLSUV_CERT_NAME_MISMATCH && stream->host != NULL && used < len) {
                    used += (size_t)snprintf(buf + used, len - used, " %s", stream->host);
                }
                sep = ", ";
            }
        }
        return;
    }

    const char *err = tlsuv_stream_get_error(stream);
    snprintf(buf, len, "%s", err != NULL && err[0] != '\0' ? err : uv_strerror(UV_ECONNABORTED));
}

// Local and remote names of the TCP connection under a TLS stream
static void tls_stream_names(tlsuv_stream_t *stream, struct tcp_names *names) {
    memset(names, 0, sizeof(*names));
    uv_os_fd_t fd;
    if (uv_fileno((const uv_handle_t *)&stream->watcher, &fd) != 0) {
        return;
    }
    struct sockaddr_storage name;
    socklen_t namelen = sizeof(name);
    if (getsockname((uv_os_sock_t)fd, (struct sockaddr *)&name, &namelen) == 0) {
        sockaddr_to_addr_port((struct sockaddr *)&name, names->local_address, sizeof(names->local_address), &names->local_port);
    }
    namelen = sizeof(name);
    if (getpeername((uv_os_sock_t)fd, (struct sockaddr *)&name, &namelen) == 0) {
        sockaddr_to_addr_port((struct sockaddr *)&name, names->remote_address, sizeof(names->remote_address), &names->remote_port);
        names->family = name.ss_family == AF_INET6 ? 6 : 4;
    }
}

// The peer certificate chain (DER, leaf first) of a completed handshake
static B_list tls_peer_certificates(tlsuv_stream_t *stream) {
    B_list certs = B_listG_new(NULL, NULL);
    tlsuv_engine_t engine = stream->tls_engine;
    if (engine == NULL || engine->get_peer_cert == NULL) {
        return certs;
    }
    const unsigned char *der;
    size_t der_len;
    for (int i = 0; engine->get_peer_cert(engine, i, &der, &der_len) == 0; i++) {
        B_SequenceD_listG_witness->$class->append(B_SequenceD_listG_witness, certs, actBytesFromCStringLengthCopy((const char *)der, (int64_t)der_len));
    }
    return certs;
}

static int64_t tls_verify_result(tlsuv_stream_t *stream) {
    tlsuv_engine_t engine = stream->tls_engine;
    if (engine == NULL || engine->verify_result == NULL) {
        return -1;
    }
    return engine->verify_result(engine);
}

static B_str tls_alpn(tlsuv_stream_t *stream) {
    const char *alpn = tlsuv_stream_get_protocol(stream);
    return alpn != NULL ? actStrFromCStringCopy(alpn) : NULL;
}

static B_str tls_version(tlsuv_stream_t *stream) {
    tlsuv_engine_t engine = stream->tls_engine;
    const char *version = NULL;
    if (engine != NULL && engine->get_tls_version != NULL) {
        version = engine->get_tls_version(engine);
    }
    return actStrFromCStringCopy(version != NULL ? version : "");
}

static void tls_listener_close_conn_timer(struct tls_listener_conn *conn) {
    if (conn->timer != NULL) {
        uv_close((uv_handle_t *)conn->timer, uv_handle_free_on_close);
        conn->timer = NULL;
    }
}

static void tls_listener_handshake_timeout(uv_timer_t *timer) {
    struct tls_listener_conn *conn = (struct tls_listener_conn *)timer->data;
    conn->timed_out = true;
    // Completes the pending handshake with UV_ECANCELED, see
    // tls_listener_on_connect
    tls_listener_close_stream(conn->stream);
}

static void tls_listener_on_connect(uv_connect_t *creq, int status) {
    struct tls_listener_conn *conn = (struct tls_listener_conn *)creq->data;
    if (conn == NULL) {
        return;
    }

    struct tls_listener_server_state *listener_state = conn->listener_state;
    netQ_TLSListener listener = listener_state != NULL ? listener_state->actor : NULL;
    tlsuv_stream_t *stream = conn->stream;
    struct tls_listener_stream_state *state = conn->state;
    struct tls_owner *owner = state->owner;
    tls_listener_remove_handshake(conn);
    tls_listener_close_conn_timer(conn);

    if (listener == NULL) {
        tls_listener_close_stream(stream);
        tls_listener_server_state_release(listener_state);
        free(conn);
        free(creq);
        return;
    }

    if (status != 0) {
        char errmsg[1024];
        if (conn->timed_out) {
            snprintf(errmsg, sizeof(errmsg), "TLS handshake with client %s timed out", conn->peer);
        } else if (status == UV_ECONNABORTED) {
            char reason[768];
            tls_describe_failure(stream, true, true, reason, sizeof(reason));
            snprintf(errmsg, sizeof(errmsg), "TLS handshake with client %s failed: %s", conn->peer, reason);
        } else {
            snprintf(errmsg, sizeof(errmsg), "TLS handshake with client %s failed: %s", conn->peer, uv_strerror(status));
        }
        log_warn("%s", errmsg);
        if (listener->on_listen != NULL) {
            $action2 f = ($action2)listener->on_listen;
            f->$class->__asyn__(f, listener, actStrFromCStringCopy(errmsg));
        }
        tls_listener_close_stream(stream);
        tls_listener_server_state_release(listener_state);
        free(conn);
        free(creq);
        return;
    }

    if (listener->on_accept == NULL) {
        tls_listener_close_stream(stream);
        tls_listener_server_state_release(listener_state);
        free(conn);
        free(creq);
        return;
    }

    tls_owner_retain(owner);
    listener->$class->create_tls_listen_connection(listener, B_None, stream, owner, get_wtid());
    tls_listener_server_state_release(listener_state);
    free(conn);
    free(creq);
}

static void tls_listener_on_receive(uv_stream_t *stream, ssize_t nread, const uv_buf_t *buf) {
    struct tls_listener_stream_state *state = (struct tls_listener_stream_state *)((tlsuv_stream_t *)stream)->data;
    netQ_TLSListenConnection self = state != NULL ? state->actor : NULL;
    if (self == NULL) {
        return;
    }

    if (nread > 0) {
        if (stream->data && self->on_receive != NULL) {
            $action2 f = ($action2)self->on_receive;
            B_bytes data = actBytesFromCStringLengthCopy(buf->base, nread);
            f->$class->__asyn__(f, self, data);
        }
    } else if (nread == UV_EOF) {
        log_debug("TLS listen connection closed %p", stream);
        self->_stream = NULL;
        self->server_stream = NULL;
        tls_listener_stream_detach_actor((tlsuv_stream_t *)stream);
        tls_listener_close_stream((tlsuv_stream_t *)stream);
        if (self->on_remote_close) {
            $action f = ($action)self->on_remote_close;
            f->$class->__asyn__(f, self);
        }
    } else if (nread < 0) {
        char errmsg[1024] = "TLS listen read error: ";
        uv_strerror_r((int)nread, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_debug("%s", errmsg);
        self->_stream = NULL;
        self->server_stream = NULL;
        tls_listener_stream_detach_actor((tlsuv_stream_t *)stream);
        tls_listener_close_stream((tlsuv_stream_t *)stream);
        if (self->on_error != NULL) {
            $action2 on_error = ($action2)self->on_error;
            on_error->$class->__asyn__(on_error, self, actStrFromCStringCopy(errmsg));
        }
    }
}

static void tls_listener_write_cb(uv_write_t *wreq, int status) {
    struct tls_write_req_state *write_state = (struct tls_write_req_state *)wreq->data;
    // ECANCELED means the stream is already being torn down (tlsuv flushes
    // queued writes from its close path); reporting it or re-closing would
    // surface an error for a deliberate close.
    if (status < 0 && status != UV_ECANCELED) {
        char errmsg[1024] = "Failed to write to TLS listen socket: ";
        uv_strerror_r(status, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        struct tls_listener_stream_state *state = NULL;
        if (wreq->handle != NULL) {
            state = (struct tls_listener_stream_state *)((tlsuv_stream_t *)wreq->handle)->data;
        }
        netQ_TLSListenConnection self = state != NULL ? state->actor : NULL;
        if (self != NULL && self->on_error != NULL) {
            $action2 on_error = ($action2)self->on_error;
            on_error->$class->__asyn__(on_error, self, actStrFromCStringCopy(errmsg));
        }
        tls_listener_close_stream((tlsuv_stream_t *)wreq->handle);
    }
    tls_write_req_state_free(write_state);
    free(wreq);
}

static void on_new_tls_connection(uv_stream_t *server, int status) {
    struct tls_listener_server_state *listener_state = (struct tls_listener_server_state *)server->data;
    netQ_TLSListener self = listener_state != NULL ? listener_state->actor : NULL;
    if (self == NULL) {
        return;
    }

    if (status != 0) {
        char errmsg[1024] = "Error on new TLS client connection: ";
        uv_strerror_r(status, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        if (self->on_listen != NULL) {
            $action2 f = ($action2)self->on_listen;
            f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        }
        // No release here: this callback borrows the server handle's own
        // reference (server->data); only the retain below, taken for an
        // in-flight handshake, is ever paired with a release.
        return;
    }

    tls_listener_server_state_retain(listener_state);

    uv_tcp_t *client = (uv_tcp_t *)malloc(sizeof(uv_tcp_t));
    if (client == NULL) {
        if (self->on_listen != NULL) {
            $action2 f = ($action2)self->on_listen;
            f->$class->__asyn__(f, self, actStrFromCString("Failed to allocate TLS client handle"));
        }
        tls_listener_server_state_release(listener_state);
        return;
    }

    int r = uv_tcp_init(get_uv_loop(), client);
    if (r != 0) {
        char errmsg[1024] = "Failed to initialize TLS client handle: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        if (self->on_listen != NULL) {
            $action2 f = ($action2)self->on_listen;
            f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        }
        free(client);
        tls_listener_server_state_release(listener_state);
        return;
    }

    r = uv_accept(server, (uv_stream_t *)client);
    if (r != 0) {
        char errmsg[1024] = "Error in accepting TLS client connection: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        if (self->on_listen != NULL) {
            $action2 f = ($action2)self->on_listen;
            f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        }
        uv_close((uv_handle_t *)client, uv_handle_free_on_close);
        tls_listener_server_state_release(listener_state);
        return;
    }

    char peer[NET_ADDRPORTSTRLEN] = "?";
    struct tcp_names names;
    tcp_get_names(client, &names);
    if (names.remote_address[0] != '\0') {
        format_addr_port(peer, sizeof(peer), names.remote_address, names.remote_port);
    }

    uv_os_fd_t fd;
    r = uv_fileno((uv_handle_t *)client, &fd);
    if (r != 0) {
        char errmsg[1024] = "Error getting TLS client socket fd: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        if (self->on_listen != NULL) {
            $action2 f = ($action2)self->on_listen;
            f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        }
        uv_close((uv_handle_t *)client, uv_handle_free_on_close);
        tls_listener_server_state_release(listener_state);
        return;
    }

#ifdef _WIN32
    // NOTE: Windows socket duplication path is untested.
    SOCKET orig_sock = (SOCKET)fd;
    WSAPROTOCOL_INFOA dup_info;
    if (WSADuplicateSocket(orig_sock, GetCurrentProcessId(), &dup_info) != 0) {
        char errmsg[1024] = "Error duplicating TLS client socket: ";
        snprintf(errmsg + strlen(errmsg), sizeof(errmsg) - strlen(errmsg), "WSA error %d", WSAGetLastError());
        log_warn("%s", errmsg);
        if (self->on_listen != NULL) {
            $action2 f = ($action2)self->on_listen;
            f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        }
        uv_close((uv_handle_t *)client, uv_handle_free_on_close);
        tls_listener_server_state_release(listener_state);
        return;
    }
    SOCKET dup_sock = WSASocket(FROM_PROTOCOL_INFO, FROM_PROTOCOL_INFO, FROM_PROTOCOL_INFO,
                                &dup_info, 0, WSA_FLAG_OVERLAPPED);
    uv_close((uv_handle_t *)client, uv_handle_free_on_close);
    if (dup_sock == INVALID_SOCKET) {
        char errmsg[1024] = "Error duplicating TLS client socket: ";
        snprintf(errmsg + strlen(errmsg), sizeof(errmsg) - strlen(errmsg), "WSA error %d", WSAGetLastError());
        log_warn("%s", errmsg);
        if (self->on_listen != NULL) {
            $action2 f = ($action2)self->on_listen;
            f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        }
        tls_listener_server_state_release(listener_state);
        return;
    }
    uv_os_sock_t sock = (uv_os_sock_t)dup_sock;
#else
    int dup_fd = dup((int)fd);
    uv_close((uv_handle_t *)client, uv_handle_free_on_close);
    if (dup_fd < 0) {
        char errmsg[1024] = "Error duplicating TLS client socket: ";
        snprintf(errmsg + strlen(errmsg), sizeof(errmsg) - strlen(errmsg), "%s", strerror(errno));
        log_warn("%s", errmsg);
        if (self->on_listen != NULL) {
            $action2 f = ($action2)self->on_listen;
            f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        }
        tls_listener_server_state_release(listener_state);
        return;
    }
    uv_os_sock_t sock = (uv_os_sock_t)dup_fd;
#endif

    struct tls_owner *owner = self->_tls_owner;
    if (owner == NULL || owner->tls == NULL) {
        if (self->on_listen != NULL) {
            $action2 f = ($action2)self->on_listen;
            f->$class->__asyn__(f, self, actStrFromCString("TLS listener resources unavailable"));
        }
        close_uv_socket(sock);
        tls_listener_server_state_release(listener_state);
        return;
    }
    tls_owner_retain(owner);
    tls_context *tls = owner->tls;
    tlsuv_stream_t *stream = (tlsuv_stream_t *)malloc(sizeof(tlsuv_stream_t));
    if (stream == NULL) {
        if (self->on_listen != NULL) {
            $action2 f = ($action2)self->on_listen;
            f->$class->__asyn__(f, self, actStrFromCString("Failed to allocate TLS listener stream"));
        }
        tls_owner_release(owner);
        close_uv_socket(sock);
        tls_listener_server_state_release(listener_state);
        return;
    }
    struct tls_listener_stream_state *state = tls_listener_stream_state_new(owner);
    if (state == NULL) {
        if (self->on_listen != NULL) {
            $action2 f = ($action2)self->on_listen;
            f->$class->__asyn__(f, self, actStrFromCString("Failed to allocate TLS listener stream state"));
        }
        tls_owner_release(owner);
        free(stream);
        close_uv_socket(sock);
        tls_listener_server_state_release(listener_state);
        return;
    }
    r = tlsuv_stream_init(get_uv_loop(), stream, tls);
    if (r != 0) {
        char errmsg[1024] = "Failed to initialize TLS listener stream: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        if (self->on_listen != NULL) {
            $action2 f = ($action2)self->on_listen;
            f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        }
        free(state);
        tls_owner_release(owner);
        free(stream);
        close_uv_socket(sock);
        tls_listener_server_state_release(listener_state);
        return;
    }
    tlsuv_stream_set_server(stream, 1);
    stream->authmode = owner->authmode;
    if (owner->alpn_count > 0) {
        tlsuv_stream_set_protocols(stream, owner->alpn_count, (const char **)owner->alpn_protocols);
    }
    stream->data = state;

    struct tls_listener_conn *conn = (struct tls_listener_conn *)malloc(sizeof(*conn));
    if (conn == NULL) {
        if (self->on_listen != NULL) {
            $action2 f = ($action2)self->on_listen;
            f->$class->__asyn__(f, self, actStrFromCString("Failed to allocate TLS listener connect state"));
        }
        stream->data = NULL;
        free(state);
        tls_owner_release(owner);
        free(stream);
        close_uv_socket(sock);
        tls_listener_server_state_release(listener_state);
        return;
    }
    conn->listener_state = listener_state;
    conn->stream = stream;
    conn->state = state;
    conn->timer = NULL;
    conn->timed_out = false;
    snprintf(conn->peer, sizeof(conn->peer), "%s", peer);
    conn->prev = NULL;
    conn->next = NULL;

    uv_connect_t *connect_req = (uv_connect_t *)calloc(1, sizeof(uv_connect_t));
    if (connect_req == NULL) {
        if (self->on_listen != NULL) {
            $action2 f = ($action2)self->on_listen;
            f->$class->__asyn__(f, self, actStrFromCString("Failed to allocate TLS handshake request"));
        }
        free(conn);
        stream->data = NULL;
        free(state);
        tls_owner_release(owner);
        free(stream);
        close_uv_socket(sock);
        tls_listener_server_state_release(listener_state);
        return;
    }
    connect_req->data = conn;

    // Armed before the handshake starts, which may complete at once
    if (owner->handshake_timeout_ms > 0) {
        conn->timer = (uv_timer_t *)malloc(sizeof(uv_timer_t));
        if (conn->timer != NULL) {
            uv_timer_init(get_uv_loop(), conn->timer);
            conn->timer->data = conn;
            uv_timer_start(conn->timer, tls_listener_handshake_timeout, owner->handshake_timeout_ms, 0);
        } else {
            log_warn("Failed to allocate TLS handshake timer");
        }
    }

    tls_listener_add_handshake(conn);
    r = tlsuv_stream_open(connect_req, stream, sock, tls_listener_on_connect);
    if (r != 0) {
        char errmsg[1024] = "Failed to start TLS handshake: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        if (self->on_listen != NULL) {
            $action2 f = ($action2)self->on_listen;
            f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        }
        // tlsuv only adopts the fd once its poll watcher is initialized; on
        // failure the dup'd socket is still ours to close.
        close_uv_socket(sock);
        tls_listener_remove_handshake(conn);
        tls_listener_close_conn_timer(conn);
        tls_listener_close_stream(stream);
        tls_listener_server_state_release(listener_state);
        free(conn);
        free(connect_req);
        return;
    }
}

static void tls_listener_report_listen_error(netQ_TLSListener self, const char *errmsg) {
    log_warn("%s", errmsg);
    $action2 f = ($action2)self->on_listen;
    f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
}

$R netQ_TLSListenerD__initG_local (netQ_TLSListener self, $Cont c$cont) {
    pin_actor_affinity();

    char errmsg[1024];
    struct tls_owner *owner = tls_owner_from_pem(self->ca_pem, self->cert_pem, self->key_pem, errmsg, sizeof(errmsg));
    if (owner == NULL) {
        tls_listener_report_listen_error(self, errmsg);
        return $R_CONT(c$cont, B_None);
    }
    // 0=none, 1=optional, 2=require (mbedtls specific). With verify_tls=False
    // verify_peer decides alone, but still gets the verification result
    owner->authmode = !self->client_auth ? 0 : self->verify_tls ? 2 : 1;
    owner->handshake_timeout_ms = self->handshake_timeout > 0.0 ? (uint64_t)(self->handshake_timeout * 1000.0) : 0;
    if (owner->handshake_timeout_ms == 0 && self->handshake_timeout > 0.0) {
        owner->handshake_timeout_ms = 1;
    }
    int r = tls_alpn_new(self->protocols, &owner->alpn_count, &owner->alpn_protocols);
    if (r != 0) {
        tls_owner_release(owner);
        tls_listener_report_listen_error(self, tls_alpn_error(r));
        return $R_CONT(c$cont, B_None);
    }

    struct tls_listener_server_state *server_state = tls_listener_server_state_new(self);
    if (server_state == NULL) {
        tls_owner_release(owner);
        tls_listener_report_listen_error(self, "Failed to allocate TLS listener server state");
        return $R_CONT(c$cont, B_None);
    }

    uv_tcp_t *server = (uv_tcp_t *)malloc(sizeof(uv_tcp_t));
    if (server == NULL) {
        free(server_state);
        tls_owner_release(owner);
        tls_listener_report_listen_error(self, "Failed to allocate TLS listener server handle");
        return $R_CONT(c$cont, B_None);
    }

    r = uv_tcp_init(get_uv_loop(), server);
    if (r != 0) {
        snprintf(errmsg, sizeof(errmsg), "Failed to initialize TLS listener server handle: %s", uv_strerror(r));
        free(server_state);
        free(server);
        tls_owner_release(owner);
        tls_listener_report_listen_error(self, errmsg);
        return $R_CONT(c$cont, B_None);
    }
    server->data = (void *)server_state;

    r = tcp_listen(server, self->address, self->port, on_new_tls_connection, "TLS", errmsg, sizeof(errmsg));
    if (r != 0) {
        uv_close((uv_handle_t *)server, tls_listener_server_on_close);
        tls_owner_release(owner);
        tls_listener_report_listen_error(self, errmsg);
        return $R_CONT(c$cont, B_None);
    }

    ACTON_STORE(self, self->_tls_owner, owner);
    ACTON_STORE(self, self->_stream, server);
    char local_address[NET_ADDRSTRLEN];
    int local_port;
    tcp_listener_names(server, local_address, sizeof(local_address), &local_port);
    ACTON_STORE(self, self->_local_address, actStrFromCStringCopy(local_address));
    self->_local_port = local_port;
    $action2 f = ($action2)self->on_listen;
    f->$class->__asyn__(f, self, B_None);
    return $R_CONT(c$cont, B_None);
}

$R netQ_TLSListenerD_closeG_local (netQ_TLSListener self, $Cont c$cont) {
    self->on_listen = NULL;
    self->on_accept = NULL;
    tls_listener_close_server(self);
    return $R_CONT(c$cont, B_None);
}

$R netQ_TLSListenerD___cleanup__G_local (netQ_TLSListener self, $Cont c$cont) {
    self->on_listen = NULL;
    self->on_accept = NULL;
    tls_listener_close_server(self);
    return $R_CONT(c$cont, B_None);
}

B_NoneType netQ_TLSListenerD___resume__ (netQ_TLSListener self) {
    // on_listen is NULL once close()/__cleanup__ has run.
    if (self->on_listen != NULL) {
        $action2 f = ($action2)self->on_listen;
        f->$class->__asyn__(f, self, actStrFromCString("resume"));
    }
    return B_None;
}

$R netQ_TLSListenConnectionD__initG_local (netQ_TLSListenConnection self, $Cont c$cont) {
    tlsuv_stream_t *stream = self->server_stream;
    // None when a --db restore came first: the connection stays closed and
    // is not pinned to a worker of the old process
    if (stream == NULL)
        return $R_CONT(c$cont, B_None);

    set_actor_affinity(self->worker_id);
    struct tls_listener_stream_state *state = (struct tls_listener_stream_state *)stream->data;
    if (state != NULL) {
        state->actor = self;
        ACTON_STORE(self, self->_stream, stream);
        struct tcp_names names;
        tls_stream_names(stream, &names);
        ACTON_STORE(self, self->_local_address, actStrFromCStringCopy(names.local_address));
        self->_local_port = names.local_port;
        ACTON_STORE(self, self->_remote_address, actStrFromCStringCopy(names.remote_address));
        self->_remote_port = names.remote_port;
        ACTON_STORE(self, self->_peer_certificates, tls_peer_certificates(stream));
        self->_verify_result = tls_verify_result(stream);
        ACTON_STORE(self, self->_alpn, tls_alpn(stream));
        ACTON_STORE(self, self->_tls_version, tls_version(stream));
    } else {
        self->server_stream = NULL;
    }

    return $R_CONT(c$cont, B_None);
}

$R netQ_TLSListenConnectionD__read_startG_local (netQ_TLSListenConnection self, $Cont c$cont) {
    tlsuv_stream_t *stream = self->_stream;
    if (stream == NULL)
        return $R_CONT(c$cont, B_None);

    int r = tlsuv_stream_read_start(stream, alloc_buffer, tls_listener_on_receive);
    if (r < 0) {
        char errmsg[1024] = "Failed to start reading from TLS listen socket: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        if (self->on_error != NULL) {
            $action2 f = ($action2)self->on_error;
            f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        }
        return $R_CONT(c$cont, B_None);
    }

    return $R_CONT(c$cont, B_None);
}

// Write one piece of at most IO_MAX_BUF_LEN bytes. It is copied, since tlsuv
// can write it after this returns. Returns false, after reporting the error,
// if it was not written.
static bool tls_listen_write_piece(netQ_TLSListenConnection self, tlsuv_stream_t *stream, char *data, size_t len) {
    uv_write_t *wreq = (uv_write_t *)malloc(sizeof(uv_write_t));
    if (wreq == NULL) {
        if (self->on_error != NULL) {
            $action2 f = ($action2)self->on_error;
            f->$class->__asyn__(f, self, actStrFromCString("Failed to allocate TLS listen write request"));
        }
        return false;
    }

    struct tls_write_req_state *write_state = tls_write_req_state_new(data, len);
    if (write_state == NULL) {
        if (self->on_error != NULL) {
            $action2 f = ($action2)self->on_error;
            f->$class->__asyn__(f, self, actStrFromCString("Failed to allocate TLS listen write buffer"));
        }
        free(wreq);
        return false;
    }

    wreq->data = write_state;
    uv_buf_t buf = uv_buf_init(write_state->buf, (unsigned int)len);
    int r = tlsuv_stream_write(wreq, stream, &buf, tls_listener_write_cb);
    if (r < 0) {
        char errmsg[1024] = "Failed to write to TLS listen socket: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_warn("%s", errmsg);
        if (self->on_error != NULL) {
            $action2 f = ($action2)self->on_error;
            f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        }
        tls_write_req_state_free(write_state);
        free(wreq);
        return false;
    }
    return true;
}

$R netQ_TLSListenConnectionD_writeG_local (netQ_TLSListenConnection self, $Cont c$cont, B_bytes data) {
    tlsuv_stream_t *stream = self->_stream;
    if (stream == NULL)
        return $R_CONT(c$cont, B_None);

    // tlsuv's mbedtls engine fails a zero-length write, and there is nothing
    // to send
    if (data->nbytes == 0)
        return $R_CONT(c$cont, B_None);

    // Write the pieces in order and stop at the first one that is not written
    B_bytes flat = actBytesFlat(data);
    uv_buf_t bufs[io_nbufs(flat->nbytes)];
    unsigned int nbufs = io_bufs(bufs, (char *)flat->bytes, flat->nbytes);
    for (unsigned int i = 0; i < nbufs; i++) {
        if (!tls_listen_write_piece(self, stream, bufs[i].base, bufs[i].len))
            break;
    }
    return $R_CONT(c$cont, B_None);
}

// Detach the actor backref before an asynchronous close that leaves the
// actor without its stream: the close and pending-write callbacks run later,
// by which point nothing may be keeping the actor alive (the GC pointer lives
// in a libc struct the collector cannot see).
static void tls_listener_stream_detach_actor(tlsuv_stream_t *stream) {
    struct tls_listener_stream_state *state = (struct tls_listener_stream_state *)stream->data;
    if (state != NULL) {
        state->actor = NULL;
    }
}

$R netQ_TLSListenConnectionD_closeG_local (netQ_TLSListenConnection self, $Cont c$cont) {
    tlsuv_stream_t *stream = self->_stream;
    if (stream == NULL) {
        tls_listener_release_connection_owner(self);
        return $R_CONT(c$cont, B_None);
    }

    self->_stream = NULL;
    self->server_stream = NULL;
    tls_listener_stream_detach_actor(stream);
    tls_listener_close_stream(stream);
    tls_listener_release_connection_owner(self);
    return $R_CONT(c$cont, B_None);
}

$R netQ_TLSListenConnectionD___cleanup__G_local (netQ_TLSListenConnection self, $Cont c$cont) {
    tlsuv_stream_t *stream = self->_stream;
    self->_stream = NULL;
    self->server_stream = NULL;
    self->on_receive = NULL;
    self->on_error = NULL;
    self->on_remote_close = NULL;

    if (stream != NULL) {
        tls_listener_stream_detach_actor(stream);
        tls_listener_close_stream(stream);
    }
    tls_listener_release_connection_owner(self);
    return $R_CONT(c$cont, B_None);
}

B_NoneType netQ_TLSListenConnectionD___resume__ (netQ_TLSListenConnection self) {
    // Restored before cb_install(), which then reports "resume"
    if (self->on_error == NULL) {
        self->_resume_pending = true;
        return B_None;
    }
    $action2 f = ($action2)self->on_error;
    f->$class->__asyn__(f, self, actStrFromCString("resume"));
    return B_None;
}

//netQ_DNSCap netQ_TCPConnectionD__dnscap (netQ_TCPConnection self) {
//    netQ_DNSCap c = netQ_DNSCapG_new(void);
//    return c;
//}

static void tls_on_close(uv_handle_t* stream) {
    log_debug("TLS handle closed, stream: %p  stream->data: %p", stream, stream->data);
    struct tls_client_state *state = (struct tls_client_state *)stream->data;
    if (state != NULL) {
        if (state->actor != NULL) {
            state->actor->_stream = NULL;
            state->actor = NULL;
        }
        tls_client_state_free(state);
    }
    stream->data = NULL;
    free(stream);
}

static void tls_close(tlsuv_stream_t *stream) {
    if (stream == NULL) {
        return;
    }
    uv_handle_t *watcher = (uv_handle_t *)&stream->watcher;
    if (uv_handle_get_type(watcher) != UV_UNKNOWN_HANDLE && uv_is_closing(watcher)) {
        return;
    }

    log_debug("Closing TLS stream: %p  stream->data: %p", stream, stream->data);
    struct tls_client_state *state = (struct tls_client_state *)stream->data;
    netQ_TLSConnection self = state != NULL ? state->actor : NULL;
    if (self != NULL) {
        $action on_close = self->_on_close;
        self->_on_close = NULL;
        self->_stream = NULL;
        state->actor = NULL;
        if (on_close) {
            on_close->$class->__asyn__(on_close, self);
        }
    }
    tlsuv_stream_read_stop(stream);
    tlsuv_stream_close(stream, tls_on_close);
}

void tls_on_receive(uv_stream_t *stream, ssize_t nread, const uv_buf_t* buf) {
    struct tls_client_state *state = (struct tls_client_state *)((tlsuv_stream_t *)stream)->data;
    netQ_TLSConnection self = state != NULL ? state->actor : NULL;
    if (self == NULL) {
        return;
    }

    if (nread > 0) {
        if (stream->data && self->on_receive != NULL) {
            $action2 f = ($action2)self->on_receive;
            B_bytes data = actBytesFromCStringLengthCopy(buf->base, nread);
            f->$class->__asyn__(f, self, data);
            self->_bytes_in += nread;
        }
    } else if (nread == UV_EOF) {
        log_debug("TLS connection closed %p", stream);
        tls_close((tlsuv_stream_t *)stream);
        if (self->on_remote_close) {
            $action f = ($action)self->on_remote_close;
            f->$class->__asyn__(f, self);
        }
    }
    else if (nread < 0) {
        char errmsg[1024] = "TLS read error: ";
        if (nread == UV_ECONNABORTED) {
            // A TLS error rather than a socket error
            tls_describe_failure((tlsuv_stream_t *)stream, false, state->has_cert, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        } else {
            uv_strerror_r((int)nread, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        }
        log_debug("%s", errmsg);
        int64_t attempt = state->attempt;
        tls_close((tlsuv_stream_t *)stream);
        if (self->on_error != NULL) {
            self->$class->_tls_failed(self, attempt, -1LL, (int64_t)nread, actStrFromCStringCopy(errmsg));
        }
    }
}

void tls_write_cb(uv_write_t *wreq, int status) {
    struct tls_write_req_state *write_state = (struct tls_write_req_state *)wreq->data;
    // ECANCELED: queued write flushed by the stream's own close path.
    if (status < 0 && status != UV_ECANCELED) {
        log_debug("TLS write error %d: %s", status, uv_strerror(status));
        char errmsg[1024] = "Failed to write to TLS TCP socket: ";
        uv_strerror_r(status, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_debug("%s", errmsg);
        struct tls_client_state *state = NULL;
        if (wreq->handle != NULL) {
            state = (struct tls_client_state *)((tlsuv_stream_t *)wreq->handle)->data;
        }
        netQ_TLSConnection self = state != NULL ? state->actor : NULL;
        if (self != NULL && self->on_error != NULL) {
            self->$class->_tls_failed(self, state->attempt, -1LL, (int64_t)status, actStrFromCStringCopy(errmsg));
        }
        tls_close((tlsuv_stream_t *)wreq->handle);
    }
    tls_write_req_state_free(write_state);
    free(wreq);
}

$R netQ_TLSConnectionD__closeG_local (netQ_TLSConnection self, $Cont c$cont, $action on_close) {
    uv_stream_t *stream = self->_stream;
    // No stream after a failed connection attempt or a restore
    if (stream == NULL) {
        on_close->$class->__asyn__(on_close, self);
        return $R_CONT(c$cont, B_None);
    }

    ACTON_STORE(self, self->_on_close, on_close);

    log_debug("Closing TLS TCP connection");
    tls_close((tlsuv_stream_t *)stream);
    // TODO: implement on_error? but tlsuv_stream_close always returns 0 and in
    // the on_close callback the ->data is already NULL so how to find our actor
    // and real callback?
    return $R_CONT(c$cont, B_None);
}

$R netQ_TLSConnectionD__start_readingG_local (netQ_TLSConnection self, $Cont c$cont) {
    tlsuv_stream_t *stream = self->_stream;
    if (stream == NULL) {
        return $R_CONT(c$cont, actStrFromCString("TLS connection closed"));
    }
    int r = tlsuv_stream_read_start(stream, alloc_buffer, tls_on_receive);
    if (r < 0) {
        char errmsg[1024] = "Failed to start reading from TLS TCP socket: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_debug("%s", errmsg);
        self->_on_close = NULL;
        tls_close(stream);
        return $R_CONT(c$cont, actStrFromCStringCopy(errmsg));
    }
    return $R_CONT(c$cont, B_None);
}

$R netQ_TLSConnectionD__abandon_handshakeG_local (netQ_TLSConnection self, $Cont c$cont) {
    tlsuv_stream_t *stream = self->_stream;
    bool handshaking = false;
    if (stream != NULL) {
        // tlsuv creates the TLS engine once the TCP connection is up
        handshaking = stream->tls_engine != NULL;
        self->_on_close = NULL;
        tls_close(stream);
    }
    return $R_CONT(c$cont, toB_bool(handshaking));
}

// Write one piece of at most IO_MAX_BUF_LEN bytes. It is copied, since tlsuv
// can write it after this returns. Returns false, after reporting the error,
// if it was not written.
static bool tls_write_piece(netQ_TLSConnection self, tlsuv_stream_t *stream, char *data, size_t len) {
    uv_write_t *wreq = (uv_write_t *)malloc(sizeof(uv_write_t));
    if (wreq == NULL) {
        if (self->on_error != NULL) {
            $action2 f = ($action2)self->on_error;
            f->$class->__asyn__(f, self, actStrFromCString("Failed to allocate TLS write request"));
        }
        return false;
    }

    struct tls_write_req_state *write_state = tls_write_req_state_new(data, len);
    if (write_state == NULL) {
        if (self->on_error != NULL) {
            $action2 f = ($action2)self->on_error;
            f->$class->__asyn__(f, self, actStrFromCString("Failed to allocate TLS write buffer"));
        }
        free(wreq);
        return false;
    }

    wreq->data = write_state;
    uv_buf_t buf = uv_buf_init(write_state->buf, (unsigned int)len);
    int r = tlsuv_stream_write(wreq, stream, &buf, tls_write_cb);
    if (r < 0) {
        char errmsg[1024] = "Failed to write to TLS TCP socket: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_debug("%s", errmsg);
        if (self->on_error != NULL) {
            $action2 f = ($action2)self->on_error;
            f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        }
        tls_write_req_state_free(write_state);
        free(wreq);
        return false;
    }
    self->_bytes_out += len;
    return true;
}

$R netQ_TLSConnectionD_writeG_local (netQ_TLSConnection self, $Cont c$cont, B_bytes data) {
    tlsuv_stream_t *stream = self->_stream;
    // NULL when not connected, also after a restore
    if (stream == NULL)
        return $R_CONT(c$cont, B_None);

    // Writes before the handshake completed would reach into a TLS engine
    // that does not exist yet (tlsuv creates it during connect).
    struct tls_client_state *state = (struct tls_client_state *)stream->data;
    if (state == NULL || !state->connected) {
        if (self->on_error != NULL) {
            $action2 f = ($action2)self->on_error;
            f->$class->__asyn__(f, self, actStrFromCString("TLS connection not established"));
        }
        return $R_CONT(c$cont, B_None);
    }

    // tlsuv's mbedtls engine fails a zero-length write, and there is nothing
    // to send
    if (data->nbytes == 0)
        return $R_CONT(c$cont, B_None);

    // Write the pieces in order and stop at the first one that is not written
    B_bytes flat = actBytesFlat(data);
    uv_buf_t bufs[io_nbufs(flat->nbytes)];
    unsigned int nbufs = io_bufs(bufs, (char *)flat->bytes, flat->nbytes);
    for (unsigned int i = 0; i < nbufs; i++) {
        if (!tls_write_piece(self, stream, bufs[i].base, bufs[i].len))
            break;
    }
    return $R_CONT(c$cont, B_None);
}


static void tls_on_connect(uv_connect_t *creq, int status) {
    struct tls_client_state *state = (struct tls_client_state *)creq->data;
    netQ_TLSConnection self = state != NULL ? state->actor : NULL;
    tlsuv_stream_t *stream = (tlsuv_stream_t *)creq->handle;
    if (self == NULL) {
        tls_close(stream);
        free(creq);
        return;
    }

    if (status != 0) {
        char errmsg[1024];
        if (status == UV_ECONNABORTED) {
            // The TCP connection was up, the TLS handshake failed
            char reason[768];
            tls_describe_failure(stream, false, state->has_cert, reason, sizeof(reason));
            snprintf(errmsg, sizeof(errmsg), "TLS handshake failed: %s", reason);
        } else {
            snprintf(errmsg, sizeof(errmsg), "Error in TLS TCP connect: %s", uv_strerror(status));
        }
        log_debug("%s", errmsg);
        int64_t attempt = state->attempt;
        tls_close(stream);
        if (self->on_error != NULL) {
            self->$class->_tls_failed(self, attempt, -1LL, (int64_t)status, actStrFromCStringCopy(errmsg));
        }
        free(creq);
        return;
    }

    // With verify_peer, reading starts once it accepts the server, so that
    // nothing is received from a server it rejects
    int r = self->verify_peer == NULL ? tlsuv_stream_read_start(stream, alloc_buffer, tls_on_receive) : 0;
    if (r < 0) {
        char errmsg[1024] = "Failed to start reading from TLS TCP socket: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg)-strlen(errmsg));
        log_debug("%s", errmsg);
        int64_t attempt = state->attempt;
        tls_close(stream);
        if (self->on_error != NULL) {
            self->$class->_tls_failed(self, attempt, -1LL, (int64_t)r, actStrFromCStringCopy(errmsg));
        }
        free(creq);
        return;
    }

    state->connected = true;
    struct tcp_names names;
    tls_stream_names(stream, &names);
    ACTON_STORE(self, self->_local_address, actStrFromCStringCopy(names.local_address));
    self->_local_port = names.local_port;
    ACTON_STORE(self, self->_remote_address, actStrFromCStringCopy(names.remote_address));
    self->_remote_port = names.remote_port;
    ACTON_STORE(self, self->_peer_certificates, tls_peer_certificates(stream));
    self->_verify_result = tls_verify_result(stream);
    ACTON_STORE(self, self->_alpn, tls_alpn(stream));
    ACTON_STORE(self, self->_tls_version, tls_version(stream));
    if (self->on_connect != NULL) {
        self->$class->_tls_connected(self, state->attempt);
    } else {
        tls_close(stream);
    }
    free(creq);
}

void tlsuv_logger(int level, const char *file, unsigned int line, const char *msg) {
    // Map tlsuv log levels to our RTS log levels
    int log_level;
    if (level == 0) {        // NONE, used to say "we don't want logs"
        // not actually used for any log messages, so this should be unreachable
        return;
    } else if (level == 1) { // ERR
        log_level = LOG_ERROR;
    } else if (level == 2) { // WARN
        log_level = LOG_WARN;
    } else if (level == 3) { // INFO
        log_level = LOG_INFO;
    } else if (level == 4) { // DEBG
        log_level = LOG_DEBUG;
    } else if (level == 5) { // VERB
        log_level = LOG_DEBUG;
    } else if (level == 6) { // TRACE
        log_level = LOG_TRACE;
    }

    log_log(log_level, file, line, "%s", msg);
}

static void tls_client_report_error(netQ_TLSConnection self, int64_t err, const char *errmsg) {
    log_warn("%s", errmsg);
    if (self->on_error != NULL) {
        self->$class->_tls_failed(self, self->_attempt, -1LL, err, actStrFromCStringCopy(errmsg));
    }
}

$R netQ_TLSConnectionD__connect_tlsG_local (netQ_TLSConnection self, $Cont c$cont) {
    char errmsg[1024];
    // The address and server name go to tlsuv as C strings, which end at a NUL
    // byte. Both are converted before anything is set up, so that one with a
    // NUL in it is reported like a failed connect.
    const char *address = actStrToCString(self->address, NULL);
    if (address == NULL) {
        tls_client_report_error(self, UV_EINVAL, "Address contains a NUL byte");
        return $R_CONT(c$cont, B_None);
    }
    const char *server_name = NULL;
    if (self->server_name != NULL) {
        server_name = actStrToCString(self->server_name, NULL);
        if (server_name == NULL) {
            tls_client_report_error(self, UV_EINVAL, "Server name contains a NUL byte");
            return $R_CONT(c$cont, B_None);
        }
    }

    // A context of our own for a private CA or a client certificate, else
    // tlsuv's default context
    struct tls_owner *owner = NULL;
    if (self->ca_pem != NULL || self->cert_pem != NULL || self->key_pem != NULL) {
        owner = tls_owner_from_pem(self->ca_pem, self->cert_pem, self->key_pem, errmsg, sizeof(errmsg));
        if (owner == NULL) {
            tls_client_report_error(self, UV_EINVAL, errmsg);
            return $R_CONT(c$cont, B_None);
        }
    }

    uv_connect_t* connect_req = (uv_connect_t*)calloc(1, sizeof(uv_connect_t));
    if (connect_req == NULL) {
        tls_owner_release(owner);
        tls_client_report_error(self, UV_ENOMEM, "Failed to allocate TLS connect request");
        return $R_CONT(c$cont, B_None);
    }

    //tlsuv_set_debug(5, tlsuv_logger);
    tlsuv_stream_t *stream = (tlsuv_stream_t *)malloc(sizeof(tlsuv_stream_t));
    if (stream == NULL) {
        free(connect_req);
        tls_owner_release(owner);
        tls_client_report_error(self, UV_ENOMEM, "Failed to allocate TLS stream");
        return $R_CONT(c$cont, B_None);
    }
    struct tls_client_state *state = tls_client_state_new(self);
    if (state == NULL) {
        free(stream);
        free(connect_req);
        tls_owner_release(owner);
        tls_client_report_error(self, UV_ENOMEM, "Failed to allocate TLS client state");
        return $R_CONT(c$cont, B_None);
    }
    state->owner = owner;
    state->has_cert = self->cert_pem != NULL;
    connect_req->data = (void *)state;
    int r = tlsuv_stream_init(get_uv_loop(), stream, owner != NULL ? owner->tls : NULL);
    if (r != 0) {
        snprintf(errmsg, sizeof(errmsg), "Failed to initialize TLS stream: %s", uv_strerror(r));
        tls_client_state_free(state);
        free(stream);
        free(connect_req);
        tls_client_report_error(self, r, errmsg);
        return $R_CONT(c$cont, B_None);
    }

    // Default is to verify TLS certificate. Should we disable verification?
    if (self->verify_tls == false) {
        log_debug("TLS certificate verification disabled");
        // verify_peer then decides alone, but still gets the verification
        // result: 0=none, 1=optional, 2=require (mbedtls specific)
        stream->authmode = self->verify_peer != NULL ? 1 : 0;
    }

    r = tls_alpn_new(self->protocols, &state->alpn_count, &state->alpn_protocols);
    if (r != 0) {
        tls_client_state_free(state);
        free(stream);
        free(connect_req);
        tls_client_report_error(self, r, tls_alpn_error(r));
        return $R_CONT(c$cont, B_None);
    }
    if (state->alpn_count > 0) {
        tlsuv_stream_set_protocols(stream, state->alpn_count, (const char **)state->alpn_protocols);
    }
    stream->data = (void *)state;

    // _stream must be armed BEFORE the connect call: tlsuv may fail the
    // connect through its callback path, and tls_close run from the callback
    // resets _stream to NULL - assigning afterwards would re-arm a dangling
    // pointer to an already-torn-down stream.
    ACTON_STORE(self, self->_stream, stream);

    r = tlsuv_stream_connect(connect_req, stream, address, (int)self->port, tls_on_connect);
    if (r != 0) {
        snprintf(errmsg, sizeof(errmsg), "Failed to start TLS TCP connect: %s", uv_strerror(r));
        self->_stream = NULL;
        stream->data = NULL;
        state->actor = NULL;
        tls_client_state_free(state);
        tlsuv_stream_close(stream, tls_on_close);
        free(connect_req);
        tls_client_report_error(self, r, errmsg);
        return $R_CONT(c$cont, B_None);
    }

    // tlsuv_stream_connect sets the connect address as the name for SNI and
    // certificate verification, which the TLS engine takes only once TCP is
    // connected, so it can be replaced here
    if (server_name != NULL) {
        tlsuv_stream_set_hostname(stream, server_name[0] != '\0' ? server_name : NULL);
    }

    return $R_CONT(c$cont, B_None);
}

$R netQ_TLSConnectionD___cleanup__G_local (netQ_TLSConnection self, $Cont c$cont) {
    tlsuv_stream_t *stream = self->_stream;
    self->_stream = NULL;
    self->_on_close = NULL;
    self->on_connect = NULL;
    self->on_receive = NULL;
    self->on_error = NULL;
    self->on_remote_close = NULL;

    if (stream != NULL) {
        tls_close(stream);
    }
    return $R_CONT(c$cont, B_None);
}

B_NoneType netQ_TLSConnectionD___resume__ (netQ_TLSConnection self) {
    self->_state = self->STATE_CLOSED;
    // on_error is NULL once __cleanup__ has run
    if (self->on_error != NULL) {
        $action2 f = ($action2)self->on_error;
        f->$class->__asyn__(f, self, actStrFromCString("resume"));
    }
    return B_None;
}

$R netQ_TLSConnectionD__pin_affinityG_local (netQ_TLSConnection self, $Cont c$cont) {
    pin_actor_affinity();
    return $R_CONT(c$cont, B_None);
}
