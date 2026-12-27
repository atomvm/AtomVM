/*
 * This file is part of AtomVM.
 *
 * Copyright 2023 by Fred Dushin <fred@dushin.net>
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *    http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 *
 * SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
 */

#include <context.h>
#include <defaultatoms.h>
#include <dictionary.h>
#include <erl_nif.h>
#include <erl_nif_priv.h>
#include <globalcontext.h>
#include <inet.h>
#include <interop.h>
#include <list.h>
#include <mailbox.h>
#include <memory.h>
#include <nifs.h>
#include <otp_socket.h>
#include <port.h>
#include <posix_nifs.h>
#include <refc_binary.h>
#include <scheduler.h>
#include <smp.h>
#include <sys.h>
#include <term.h>
#include <utils.h>

// We use errno to report errors with both BSD Sockets and LWIP
#include <errno.h>

#if OTP_SOCKET_BSD
#include <fcntl.h>
#include <netinet/in.h>
#include <sys/socket.h>
#include <unistd.h>

#if HAVE_SIGNAL
#include <signal.h>
#endif
#elif OTP_SOCKET_LWIP
#include <lwip/tcp.h>
#include <lwip/udp.h>
#if LWIP_IGMP
#include "lwip/igmp.h"
#endif
#else
#error OTP Socket requires BSD Socket or lwIP
#endif

// #define ENABLE_TRACE
#include <trace.h>

#define TAG "otp_socket"

// Check some LWIP options
#if OTP_SOCKET_LWIP
#if !TCP_LISTEN_BACKLOG
#error TCP_LISTEN_BACKLOG is undefined
#endif
#endif

// To factorize parsing of erlang term options, we define few constants for lwIP.
#if OTP_SOCKET_LWIP
enum ShutdownHow
{
    SHUT_RD,
    SHUT_WR,
    SHUT_RDWR,
};

enum SocketProtocol
{
    IPPROTO_IP,
    IPPROTO_TCP,
    IPPROTO_UDP
};

enum SocketDomain
{
    PF_INET
};

enum SocketType
{
    SOCK_STREAM,
    SOCK_DGRAM
};
#endif

// Additional LWIP definitions
#if OTP_SOCKET_LWIP
enum SocketState
{
    // Bits
    SocketStateClosed = 0,
    SocketStateUDP = 1 << 1,
    SocketStateTCP = 1 << 2,
    SocketStateSelectingRead = 1 << 3,
    SocketStateConnected = 1 << 4,
    SocketStateListening = 1 << 5,
    SocketStateSelectingWrite = 1 << 6,

    // Actual states
    SocketStateUDPIdle = SocketStateUDP,
    SocketStateUDPSelectingRead = SocketStateUDP | SocketStateSelectingRead,
    SocketStateTCPNew = SocketStateTCP,
    SocketStateTCPConnected = SocketStateTCP | SocketStateConnected,
    SocketStateTCPSelectingRead = SocketStateTCPConnected | SocketStateSelectingRead,
    SocketStateTCPSelectingWrite = SocketStateTCPConnected | SocketStateSelectingWrite,
    SocketStateTCPSelectingReadWrite = SocketStateTCPConnected | SocketStateSelectingRead | SocketStateSelectingWrite,
    SocketStateTCPListening = SocketStateTCP | SocketStateListening,
    SocketStateTCPSelectingAccept = SocketStateTCPListening | SocketStateSelectingRead,
};

struct TCPAcceptedItem
{
    struct ListHead list_head;
    struct tcp_pcb *newpcb;
};

struct TCPReceivedItem
{
    struct ListHead list_head;
    struct pbuf *buf;
    err_t err;
};

struct UDPReceivedItem
{
    struct ListHead list_head;
    struct pbuf *buf;
    uint32_t addr;
    uint16_t port;
};

static err_t tcp_recv_cb(void *arg, struct tcp_pcb *tpcb, struct pbuf *p, err_t err);
static err_t tcp_sent_cb(void *arg, struct tcp_pcb *tpcb, u16_t len);
static err_t tcp_poll_cb(void *arg, struct tcp_pcb *tpcb);
static void udp_recv_cb(void *arg, struct udp_pcb *pcb, struct pbuf *p, const ip_addr_t *addr, u16_t port);
static void tcp_err_cb(void *arg, err_t err);

#endif

// A process selecting a socket in one direction. Like in resources.c, a socket
// has at most one owner per direction: selecting again in the same direction
// replaces the previous owner, while the other direction is left untouched.
struct SocketSelect
{
    int32_t process_id;
    ErlNifMonitor monitor;
    uint64_t ref_ticks;
};

#if OTP_SOCKET_BSD
struct SocketResource
{
    int fd;
    uint64_t socket_ref_ticks;
    struct SocketSelect read_select;
    struct SocketSelect write_select;
    int32_t owner_process_id;
    ErlNifMonitor owner_monitor;
    size_t buf_size;
#ifndef AVM_NO_SMP
    RWLock *socket_lock;
#endif
};
#elif OTP_SOCKET_LWIP
struct SocketResource
{
    enum SocketState socket_state;
    union
    {
        struct tcp_pcb *tcp_pcb;
        struct udp_pcb *udp_pcb;
    };
    uint64_t socket_ref_ticks;
    struct SocketSelect read_select;
    // Also used to trap the process waiting for a connect to complete.
    struct SocketSelect write_select;
    int32_t owner_process_id;
    ErlNifMonitor owner_monitor;
    bool linger_on;
    int linger_sec;
    size_t pos;
    struct ListHead received_list;
    // tcp_write failed with ERR_MEM although the send buffer had room (lwIP
    // is out of memory): the next write select is not answered right away
    // but when lwIP calls the sent or poll callback, see nif_socket_select.
    bool tcp_write_mem_err;
    // Entry in lwip_sockets, the list of the socket resources alive.
    struct ListHead lwip_sockets_head;
    size_t buf_size;
#ifndef AVM_NO_SMP
    RWLock *socket_lock;
#endif
};

// The socket resources alive, protected by the lwIP lock. Events queued by
// lwIP callbacks (tcp_sent_cb, tcp_poll_cb, tcp_err_cb) refer to a resource
// that may be destroyed before they are processed: their handlers check that
// it is still alive here before touching it.
static struct ListHead lwip_sockets;

// Must be called with the lwIP lock held.
static bool socket_lwip_is_alive(const struct SocketResource *rsrc_obj)
{
    struct ListHead *item;
    LIST_FOR_EACH (item, &lwip_sockets) {
        if (GET_LIST_ENTRY(item, struct SocketResource, lwip_sockets_head) == rsrc_obj) {
            return true;
        }
    }
    return false;
}

// A closed socket, or a TCP socket whose pcb is gone: freed by lwIP after an
// error (tcp_err_cb) or closed by a read_write shutdown.
static inline bool socket_lwip_is_closed(const struct SocketResource *rsrc_obj)
{
    return rsrc_obj->socket_state == SocketStateClosed
        || ((rsrc_obj->socket_state & SocketStateTCP) && rsrc_obj->tcp_pcb == NULL);
}

// Take a reference on a resource that a queued event handler is about to use
// after releasing the lwIP lock: the owner may terminate meanwhile, dropping
// its monitor's reference. Must be called with the lwIP lock held.
// Returns the global context to pass to socket_lwip_release, or NULL when the
// resource is already gone.
static GlobalContext *socket_lwip_hold(struct SocketResource *rsrc_obj)
{
    if (!socket_lwip_is_alive(rsrc_obj)) {
        return NULL;
    }
    struct RefcBinary *rsrc_refc = refc_binary_from_data(rsrc_obj);
    refc_binary_increment_refcount(rsrc_refc);
    return rsrc_refc->resource_type->global;
}

static void socket_lwip_release(GlobalContext *global, struct SocketResource *rsrc_obj)
{
    refc_binary_decrement_refcount(refc_binary_from_data(rsrc_obj), global);
}
#endif

static const char *const addr_atom = ATOM_STR("\x4", "addr");
static const char *const any_atom = ATOM_STR("\x3", "any");
static const char *const invalid_atom = ATOM_STR("\x7", "invalid");
static const char *const invalid_option_atom = ATOM_STR("\xE", "invalid_option");
static const char *const invalid_value_atom = ATOM_STR("\xD", "invalid_value");
static const char *const linger_atom = ATOM_STR("\x6", "linger");
static const char *const loopback_atom = ATOM_STR("\x8", "loopback");
static const char *const onoff_atom = ATOM_STR("\x5", "onoff");
static const char *const port_atom = ATOM_STR("\x4", "port");
static const char *const rcvbuf_atom = ATOM_STR("\x6", "rcvbuf");
static const char *const reuseaddr_atom = ATOM_STR("\x9", "reuseaddr");
static const char *const type_atom = ATOM_STR("\x4", "type");
static const char *const add_membership_atom = ATOM_STR("\xE", "add_membership");
static const char *const controlling_process_atom = ATOM_STR("\x13", "controlling_process");
static const char *const socket_option_atom = ATOM_STR("\xD", "socket_option");
static const char *const not_owner_atom = ATOM_STR("\x9", "not_owner");

#define CLOSED_FD 0

#define ADDR_ATOM globalcontext_make_atom(global, addr_atom)
#define CLOSE_INTERNAL_ATOM globalcontext_make_atom(global, close_internal_atom)
#define ACCEPT_ATOM globalcontext_make_atom(global, accept_atom)
#define RECV_ATOM globalcontext_make_atom(global, recv_atom)

enum otp_socket_shutdown_direction
{
    OtpSocketInvalidShutdownDirection = 0,
    OtpSocketReadShutdownDirection,
    OtpSocketWriteShutdownDirection,
    OtpSocketReadWriteShutdownDirection
};

static const AtomStringIntPair otp_socket_shutdown_direction_table[] = {
    { ATOM_STR("\x4", "read"), OtpSocketReadShutdownDirection },
    { ATOM_STR("\x5", "write"), OtpSocketWriteShutdownDirection },
    { ATOM_STR("\xA", "read_write"), OtpSocketReadWriteShutdownDirection },
    SELECT_INT_DEFAULT(OtpSocketInvalidShutdownDirection)
};

enum otp_socket_setopt_level
{
    OtpSocketInvalidSetoptLevel = 0,
    OtpSocketSetoptLevelSocket,
    OtpSocketSetoptLevelOTP,
    OtpSocketSetoptLevelIP
};

static const AtomStringIntPair otp_socket_setopt_level_table[] = {
    { ATOM_STR("\x6", "socket"), OtpSocketSetoptLevelSocket },
    { ATOM_STR("\x3", "otp"), OtpSocketSetoptLevelOTP },
    { ATOM_STR("\x2", "ip"), OtpSocketSetoptLevelIP },
    SELECT_INT_DEFAULT(OtpSocketInvalidSetoptLevel)
};

#define DEFAULT_BUFFER_SIZE 512

#if OTP_SOCKET_LWIP
// Interval of the lwIP tcp_poll callback, in units of 500 ms (TCP_SLOW_INTERVAL).
// The callback is the fallback wakeup of processes selecting for write.
#define SOCKET_TCP_POLL_INTERVAL 1
#endif

#ifndef MIN
#define MIN(A, B) (((A) < (B)) ? (A) : (B))
#endif

static ErlNifResourceType *socket_resource_type;

#define SOCKET_MAKE_SELECT_NOTIFICATION_SIZE (TUPLE_SIZE(4) + TERM_BOXED_REFERENCE_SHORT_SIZE + TUPLE_SIZE(2) + TERM_BOXED_REFERENCE_SHORT_SIZE + TERM_BOXED_REFERENCE_RESOURCE_SIZE)
static term socket_make_select_notification(struct SocketResource *rsrc_obj, Heap *heap, enum ErlNifSelectFlags direction);

//
// resource operations
//

#if OTP_SOCKET_LWIP
// Detach every callback (and the callback argument) from a TCP pcb that is
// about to be closed or aborted. lwIP keeps a closed pcb alive until the
// connection is fully shut down (e.g. in FIN_WAIT_1) and keeps calling its
// callbacks (poll, sent, err, ...) with the old argument, which would point to
// a socket resource that may already be gone.
// Must be called with the lwIP lock held.
static void socket_tcp_detach_callbacks(struct tcp_pcb *pcb, enum SocketState socket_state)
{
    tcp_arg(pcb, NULL);
    if ((socket_state & SocketStateTCPListening) == SocketStateTCPListening) {
        // lwIP only accepts the accept callback on listening pcbs and asserts
        // when recv, sent, poll or err are set on them.
        tcp_accept(pcb, NULL);
    } else {
        tcp_recv(pcb, NULL);
        tcp_sent(pcb, NULL);
        tcp_poll(pcb, NULL, 0);
        tcp_err(pcb, NULL);
    }
}
#endif

static void socket_dtor(ErlNifEnv *caller_env, void *obj)
{
    UNUSED(caller_env);

    struct SocketResource *rsrc_obj = (struct SocketResource *) obj;

    TRACE("socket_dtor called on resource=%p\n", (void *) rsrc_obj);
#if OTP_SOCKET_BSD
    if (rsrc_obj->fd != CLOSED_FD) {
        close(rsrc_obj->fd);
        rsrc_obj->fd = CLOSED_FD;
    }
#elif OTP_SOCKET_LWIP
    LWIP_BEGIN();
    list_remove(&rsrc_obj->lwip_sockets_head);
    if (rsrc_obj->socket_state & SocketStateUDP) {
        udp_remove(rsrc_obj->udp_pcb);
        rsrc_obj->udp_pcb = NULL;
    } else if ((rsrc_obj->socket_state & SocketStateTCP) && rsrc_obj->tcp_pcb != NULL) {
        // Try to nicely close the connection here
        // NOTE: we can't handle linger if the socket is gone.
        // The pcb is NULL if lwIP freed it (tcp_err_cb) or if it was closed
        // by a read_write shutdown.
        socket_tcp_detach_callbacks(rsrc_obj->tcp_pcb, rsrc_obj->socket_state);
        if (UNLIKELY(tcp_close(rsrc_obj->tcp_pcb) != ERR_OK)) {
            // The resource will be gone, there is not much we can do here.
            if (!(rsrc_obj->socket_state & SocketStateTCPListening)) {
                tcp_abort(rsrc_obj->tcp_pcb);
            }
        }
        rsrc_obj->tcp_pcb = NULL;
    }
    LWIP_END();
#endif
#ifndef AVM_NO_SMP
    if (LIKELY(rsrc_obj->socket_lock)) {
        smp_rwlock_destroy(rsrc_obj->socket_lock);
    }
#endif
}

static void socket_select_init(struct SocketSelect *select)
{
    select->process_id = INVALID_PROCESS_ID;
    select->monitor.ref_ticks = 0;
    select->monitor.resource_type = NULL;
    select->ref_ticks = 0;
}

static void socket_owner_init(struct SocketResource *rsrc_obj)
{
    rsrc_obj->owner_process_id = INVALID_PROCESS_ID;
    rsrc_obj->owner_monitor.ref_ticks = 0;
    rsrc_obj->owner_monitor.resource_type = NULL;
}

// Must be used for every socket resource, whatever way it was created, so that
// a new field cannot be left uninitialized on one of the creation paths.
static void socket_init_state(struct SocketResource *rsrc_obj)
{
    socket_select_init(&rsrc_obj->read_select);
    socket_select_init(&rsrc_obj->write_select);
    socket_owner_init(rsrc_obj);
}

static struct SocketSelect *socket_get_select(struct SocketResource *rsrc_obj, enum ErlNifSelectFlags direction)
{
    return (direction == ERL_NIF_SELECT_WRITE) ? &rsrc_obj->write_select : &rsrc_obj->read_select;
}

// Forget the owner of a direction, demonitoring it.
// If the monitor already fired, socket_down will balance the refcount.
static void socket_select_disown(ErlNifEnv *env, struct SocketResource *rsrc_obj, struct SocketSelect *select)
{
    if (select->process_id == INVALID_PROCESS_ID) {
        return;
    }
    // An owner can have no monitor (a process trapped waiting for a connect).
    if (select->monitor.resource_type != NULL) {
        // demonitor can fail if process is gone.
        if (LIKELY(enif_demonitor_process(env, rsrc_obj, &select->monitor) == 0)) {
            // decrement ref count as we are demonitoring
            refc_binary_decrement_refcount(refc_binary_from_data(rsrc_obj), env->global);
        }
        select->monitor.resource_type = NULL;
    }
    select->process_id = INVALID_PROCESS_ID;
}

static int socket_close_locked(ErlNifEnv *env, struct SocketResource *rsrc_obj, int32_t caller_process_id);

// Forget the owning process, demonitoring it.
static void socket_owner_disown(ErlNifEnv *env, struct SocketResource *rsrc_obj)
{
    if (rsrc_obj->owner_process_id == INVALID_PROCESS_ID) {
        return;
    }
    if (rsrc_obj->owner_monitor.resource_type != NULL) {
        if (LIKELY(enif_demonitor_process(env, rsrc_obj, &rsrc_obj->owner_monitor) == 0)) {
            // decrement ref count as we are demonitoring
            refc_binary_decrement_refcount(refc_binary_from_data(rsrc_obj), env->global);
        }
        rsrc_obj->owner_monitor.resource_type = NULL;
    }
    rsrc_obj->owner_process_id = INVALID_PROCESS_ID;
}

// Must be called with socket_lock held.
// Returns enif_monitor_process result: 0 on success, > 0 if the process is not alive, < 0 on error.
static int socket_owner_set(struct SocketResource *rsrc_obj, Context *ctx, int32_t new_owner_process_id)
{
    ErlNifEnv *env = erl_nif_env_from_context(ctx);
    ErlNifMonitor new_monitor;
    int monitor_res = enif_monitor_process(env, rsrc_obj, &new_owner_process_id, &new_monitor);
    if (UNLIKELY(monitor_res != 0)) {
        return monitor_res;
    }
    struct RefcBinary *rsrc_refc = refc_binary_from_data(rsrc_obj);
    // increment ref count so the resource doesn't go away while the new monitor is active
    refc_binary_increment_refcount(rsrc_refc);
    if (rsrc_obj->owner_monitor.resource_type != NULL) {
        if (LIKELY(enif_demonitor_process(env, rsrc_obj, &rsrc_obj->owner_monitor) == 0)) {
            refc_binary_decrement_refcount(rsrc_refc, ctx->global);
        }
    }
    rsrc_obj->owner_monitor = new_monitor;
    rsrc_obj->owner_process_id = new_owner_process_id;
    return 0;
}

// Tie the socket to the process that created it, as on the BEAM.
static int socket_owner_monitor(struct SocketResource *rsrc_obj, Context *ctx)
{
    if (UNLIKELY(socket_owner_set(rsrc_obj, ctx, ctx->process_id) != 0)) {
        rsrc_obj->owner_monitor.resource_type = NULL;
        rsrc_obj->owner_process_id = INVALID_PROCESS_ID;
        return -1;
    }
    return 0;
}

#if OTP_SOCKET_BSD
static void socket_stop(ErlNifEnv *caller_env, void *obj, ErlNifEvent event, int is_direct_call)
{
    UNUSED(event);
    UNUSED(is_direct_call);

    struct SocketResource *rsrc_obj = (struct SocketResource *) obj;

    socket_select_disown(caller_env, rsrc_obj, &rsrc_obj->read_select);
    socket_select_disown(caller_env, rsrc_obj, &rsrc_obj->write_select);

    TRACE("socket_stop called on fd=%i\n", rsrc_obj->fd);
}
#endif

static void socket_down(ErlNifEnv *caller_env, void *obj, ErlNifPid *pid, ErlNifMonitor *mon)
{
    struct SocketResource *rsrc_obj = (struct SocketResource *) obj;

#if OTP_SOCKET_BSD
    TRACE("socket_down called on process_id=%i fd=%i\n", (int) *pid, rsrc_obj->fd);
#else
    TRACE("socket_down called on process_id=%i\n", (int) *pid);
#endif

    struct RefcBinary *rsrc_refc = refc_binary_from_data(rsrc_obj);
    SMP_RWLOCK_WRLOCK(rsrc_obj->socket_lock);

    if (rsrc_obj->owner_process_id != INVALID_PROCESS_ID
        && rsrc_obj->owner_monitor.ref_ticks == mon->ref_ticks) {
        // The owning process exited: close the socket, as on the BEAM.
        rsrc_obj->owner_process_id = INVALID_PROCESS_ID;
        rsrc_obj->owner_monitor.resource_type = NULL;
        if (UNLIKELY(socket_close_locked(caller_env, rsrc_obj, *pid) < 0)) {
#if OTP_SOCKET_BSD
            if (rsrc_obj->fd != CLOSED_FD) {
                close(rsrc_obj->fd);
                rsrc_obj->fd = CLOSED_FD;
            }
#elif OTP_SOCKET_LWIP
            if ((rsrc_obj->socket_state & SocketStateTCP) && rsrc_obj->tcp_pcb != NULL) {
                LWIP_BEGIN();
                socket_tcp_detach_callbacks(rsrc_obj->tcp_pcb, rsrc_obj->socket_state);
                tcp_abort(rsrc_obj->tcp_pcb);
                rsrc_obj->tcp_pcb = NULL;
                rsrc_obj->socket_state = SocketStateClosed;
                LWIP_END();
            }
#endif
        }
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        refc_binary_decrement_refcount(rsrc_refc, caller_env->global);
        return;
    }

    // Only the direction owned by the dead process is cleared. The monitor
    // identifies it: if none matches, the owner was already replaced or
    // removed and only the reference held for the monitor is left to drop.
    enum ErlNifSelectFlags direction;
    if (rsrc_obj->read_select.process_id != INVALID_PROCESS_ID && rsrc_obj->read_select.monitor.ref_ticks == mon->ref_ticks) {
        direction = ERL_NIF_SELECT_READ;
    } else if (rsrc_obj->write_select.process_id != INVALID_PROCESS_ID && rsrc_obj->write_select.monitor.ref_ticks == mon->ref_ticks) {
        direction = ERL_NIF_SELECT_WRITE;
    } else {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        refc_binary_decrement_refcount(rsrc_refc, caller_env->global);
        return;
    }

    // Monitor fired, so make sure we don't try to demonitor it later
    // as it could crash trying to reacquire lock on process table.
    struct SocketSelect *select = socket_get_select(rsrc_obj, direction);
    select->process_id = INVALID_PROCESS_ID;
    select->monitor.resource_type = NULL;
    select->ref_ticks = 0;

#if OTP_SOCKET_BSD
    // enif_select can decrement ref count but it's at least 2 in this case (1 for monitor and 1 for select)
    enif_select(caller_env, rsrc_obj->fd, direction | ERL_NIF_SELECT_CANCEL, rsrc_obj, NULL, term_nil());
    if (rsrc_obj->read_select.process_id == INVALID_PROCESS_ID && rsrc_obj->write_select.process_id == INVALID_PROCESS_ID) {
        // No owner left on the other direction, release the select event.
        enif_select(caller_env, rsrc_obj->fd, ERL_NIF_SELECT_STOP, rsrc_obj, NULL, term_nil());
    }
#elif OTP_SOCKET_LWIP
    // The connection is not aborted: like on BSD sockets, it is up to the
    // other owner or to the resource destructor to close it.
    LWIP_BEGIN();
    rsrc_obj->socket_state &= (direction == ERL_NIF_SELECT_WRITE) ? ~SocketStateSelectingWrite : ~SocketStateSelectingRead;
    LWIP_END();
#endif

    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);

    // We're no longer monitoring so we can decrement ref count
    refc_binary_decrement_refcount(rsrc_refc, caller_env->global);
}

static const ErlNifResourceTypeInit SocketResourceTypeInit = {
    .members = 3,
    .dtor = socket_dtor,
#if OTP_SOCKET_BSD
    .stop = socket_stop,
#else
    .stop = NULL,
#endif
    .down = socket_down,
};

// Make a notification message, using SOCKET_MAKE_SELECT_NOTIFICATION_SIZE on heap
static term socket_make_select_notification(struct SocketResource *rsrc_obj, Heap *heap, enum ErlNifSelectFlags direction)
{
    term notification = term_alloc_tuple(4, heap);
    term_put_tuple_element(notification, 0, DOLLAR_SOCKET_ATOM);
    term socket_tuple = term_alloc_tuple(2, heap);
    term_put_tuple_element(socket_tuple, 0, term_from_resource(rsrc_obj, heap));
    term socket_ref;
    if (rsrc_obj->socket_ref_ticks == 0) {
        socket_ref = UNDEFINED_ATOM;
    } else {
        socket_ref = term_from_ref_ticks(rsrc_obj->socket_ref_ticks, heap);
    }
    term_put_tuple_element(socket_tuple, 1, socket_ref);
    term_put_tuple_element(notification, 1, socket_tuple);
    term_put_tuple_element(notification, 2, SELECT_ATOM);
    uint64_t select_ref_ticks = socket_get_select(rsrc_obj, direction)->ref_ticks;
    term select_ref;
    if (select_ref_ticks == 0) {
        select_ref = UNDEFINED_ATOM;
    } else {
        select_ref = term_from_ref_ticks(select_ref_ticks, heap);
    }
    term_put_tuple_element(notification, 3, select_ref);
    return notification;
}

// select emulation for lwIP that doesn't have select.
#if OTP_SOCKET_LWIP
static void select_event_send_notification_from_nif(struct SocketResource *rsrc_obj, Context *locked_ctx, enum ErlNifSelectFlags direction)
{
    BEGIN_WITH_STACK_HEAP(SOCKET_MAKE_SELECT_NOTIFICATION_SIZE, heap)
    term notification = socket_make_select_notification(rsrc_obj, &heap, direction);
    mailbox_send(locked_ctx, notification);
    END_WITH_STACK_HEAP(heap, locked_ctx->global)
}

static void select_event_send_notification_from_handler(struct SocketResource *rsrc_obj, int32_t process_id, enum ErlNifSelectFlags direction)
{
    struct RefcBinary *rsrc_refc = refc_binary_from_data(rsrc_obj);
    GlobalContext *global = rsrc_refc->resource_type->global;
    BEGIN_WITH_STACK_HEAP(SOCKET_MAKE_SELECT_NOTIFICATION_SIZE, heap)
    term notification = socket_make_select_notification(rsrc_obj, &heap, direction);
    globalcontext_send_message(global, process_id, notification);
    END_WITH_STACK_HEAP(heap, global)
}

// The pcb of a TCP socket is gone: freed by lwIP after an error (tcp_err_cb)
// or closed by a read_write shutdown. Forget it, make recv return closed once
// the data already received is consumed and take over the pending selects,
// as no lwIP callback will answer them: the caller sends the notifications
// to the owners returned here (INVALID_PROCESS_ID if none), outside of the
// lwIP lock.
// Must be called with the lwIP lock held, from task context.
static void socket_tcp_pcb_gone(struct SocketResource *rsrc_obj, int32_t *read_process_id, int32_t *write_process_id)
{
    rsrc_obj->tcp_pcb = NULL;
    rsrc_obj->tcp_write_mem_err = false;
    *read_process_id = INVALID_PROCESS_ID;
    *write_process_id = INVALID_PROCESS_ID;
    if (rsrc_obj->socket_state & SocketStateConnected) {
        // Same item as queued by tcp_recv_handler when the peer closes.
        struct TCPReceivedItem *closed_item = malloc(sizeof(struct TCPReceivedItem));
        if (LIKELY(closed_item != NULL)) {
            closed_item->buf = NULL;
            closed_item->err = ERR_OK;
            list_append(&rsrc_obj->received_list, &closed_item->list_head);
        }
    }
    if (rsrc_obj->socket_state & SocketStateSelectingRead) {
        rsrc_obj->socket_state &= ~SocketStateSelectingRead;
        *read_process_id = rsrc_obj->read_select.process_id;
    }
    if (rsrc_obj->socket_state & SocketStateSelectingWrite) {
        rsrc_obj->socket_state &= ~SocketStateSelectingWrite;
        *write_process_id = rsrc_obj->write_select.process_id;
    }
}
#endif

// register the socket_fd resource type
void otp_socket_init(GlobalContext *global)
{
    ErlNifEnv env;
    erl_nif_env_partial_init_from_globalcontext(&env, global);
    socket_resource_type = enif_init_resource_type(&env, "socket_fd", &SocketResourceTypeInit, ERL_NIF_RT_CREATE, NULL);
#if OTP_SOCKET_LWIP
    list_init(&lwip_sockets);
#endif
#if OTP_SOCKET_BSD && HAVE_SIGNAL
    // ignore pipe signals on shutdown
    signal(SIGPIPE, SIG_IGN);
#endif
}

//
// socket operations
//

static inline int get_domain(GlobalContext *global, term domain_term, bool *ok)
{
    *ok = true;

    int val = inet_atom_to_domain(domain_term, global);
    switch (val) {

        case InetDomain:
            return PF_INET;

        default:
            AVM_LOGW(TAG, "Unsupported domain.");
            *ok = false;
            return -1;
    }
}

static inline int get_type(GlobalContext *global, term type_term, bool *ok)
{
    *ok = true;

    int val = inet_atom_to_type(type_term, global);
    switch (val) {

        case InetStreamType:
            return SOCK_STREAM;

        case InetDgramType:
            return SOCK_DGRAM;

        default:
            AVM_LOGW(TAG, "Unsupported type.");
            *ok = false;
            return -1;
    }
}

static inline int get_protocol(GlobalContext *global, term protocol_term, bool *ok)
{
    *ok = true;

    int val = inet_atom_to_protocol(protocol_term, global);
    switch (val) {

        case InetIpProtocol:
            return IPPROTO_IP;

        case InetTcpProtocol:
            return IPPROTO_TCP;

        case InetUdpProtocol:
            return IPPROTO_UDP;

        default:
            AVM_LOGW(TAG, "Unsupported type.");
            *ok = false;
            return -1;
    }
}

/**
 * @brief Allocate memory on ctx and make and return an error tuple from immediate
 * term reason.
 * @param reason the reason, should be an immediate (atom or integer)
 * @param ctx the current context
 * @returns a term
 * @details This function is meant to be called from a nif that should return
 * its result directly, to allow for further processing of a possible out of
 * memory exception.
 */
static inline term make_error_tuple(term reason, Context *ctx)
{
    if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(2)) != MEMORY_GC_OK)) {
        AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term error_tuple = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(error_tuple, 0, ERROR_ATOM);
    term_put_tuple_element(error_tuple, 1, reason);
    return error_tuple;
}

#if OTP_SOCKET_BSD
/**
 * @brief Like make_error_tuple but using errno converted to an atom or an int
 */
static term make_errno_tuple(Context *ctx)
{
    return make_error_tuple(posix_errno_to_term(errno, ctx->global), ctx);
}
#elif OTP_SOCKET_LWIP
static term make_lwip_err_tuple(err_t err, Context *ctx)
{
    return make_error_tuple(term_from_int(err), ctx);
}
#endif

//
// open
//

static term nif_socket_open(Context *ctx, int argc, term argv[])
{
    TRACE("nif_socket_open\n");

    UNUSED(argc);

    GlobalContext *global = ctx->global;

    bool ok = false;
    int domain = get_domain(global, argv[0], &ok);
    if (!ok) {
        RAISE_ERROR(BADARG_ATOM);
    }
    int type = get_type(global, argv[1], &ok);
    if (!ok) {
        RAISE_ERROR(BADARG_ATOM);
    }
    int protocol = get_protocol(global, argv[2], &ok);
    if (!ok) {
        RAISE_ERROR(BADARG_ATOM);
    }

    struct SocketResource *rsrc_obj = enif_alloc_resource(socket_resource_type, sizeof(struct SocketResource));
    if (IS_NULL_PTR(rsrc_obj)) {
        AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.\n", __FILE__, __LINE__);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
#if OTP_SOCKET_LWIP
    // So that the destructor can run on the error paths below.
    rsrc_obj->socket_state = SocketStateClosed;
    rsrc_obj->tcp_pcb = NULL;
    rsrc_obj->tcp_write_mem_err = false;
    LWIP_BEGIN();
    list_append(&lwip_sockets, &rsrc_obj->lwip_sockets_head);
    LWIP_END();
#endif

#ifndef AVM_NO_SMP
    rsrc_obj->socket_lock = smp_rwlock_create();
    if (IS_NULL_PTR(rsrc_obj->socket_lock)) {
#if OTP_SOCKET_BSD
        rsrc_obj->fd = CLOSED_FD;
#endif
        enif_release_resource(rsrc_obj);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
#endif
#if OTP_SOCKET_BSD
    rsrc_obj->fd = socket(domain, type, protocol);
    if (UNLIKELY(rsrc_obj->fd == -1 || rsrc_obj->fd == CLOSED_FD)) {
        AVM_LOGE(TAG, "Failed to initialize socket.");
        rsrc_obj->fd = CLOSED_FD;
        enif_release_resource(rsrc_obj);
        return make_errno_tuple(ctx);
    } else {
        TRACE("nif_socket_open: Created socket fd=%i\n", rsrc_obj->fd);
        socket_init_state(rsrc_obj);

        // Every socket is non-blocking from the start: a TCP connect then
        // returns EINPROGRESS instead of holding the scheduler, and
        // socket:connect/2 waits for the socket to become writable.
        if (UNLIKELY(fcntl(rsrc_obj->fd, F_SETFL, O_NONBLOCK) != 0)) {
            int err = errno;
            AVM_LOGE(TAG, "Unable to configure fd=%d to be non blocking.", rsrc_obj->fd);
            close(rsrc_obj->fd);
            rsrc_obj->fd = CLOSED_FD;
            enif_release_resource(rsrc_obj);
            return make_error_tuple(posix_errno_to_term(err, ctx->global), ctx);
        }

#elif OTP_SOCKET_LWIP
    if (domain == PF_INET && type == SOCK_STREAM && protocol == IPPROTO_TCP) {
        LWIP_BEGIN();
        rsrc_obj->tcp_pcb = tcp_new();
        LWIP_END();
        rsrc_obj->socket_state = SocketStateTCPNew;
    } else if (domain == PF_INET && type == SOCK_DGRAM && protocol == IPPROTO_UDP) {
        LWIP_BEGIN();
        rsrc_obj->udp_pcb = udp_new();
        LWIP_END();
        rsrc_obj->socket_state = SocketStateUDPIdle;
    } else {
        rsrc_obj->socket_state = SocketStateClosed;
        enif_release_resource(rsrc_obj);
        RAISE_ERROR(BADARG_ATOM);
    }
    if (UNLIKELY(rsrc_obj->udp_pcb == NULL && rsrc_obj->tcp_pcb == NULL)) {
        rsrc_obj->socket_state = SocketStateClosed;
        enif_release_resource(rsrc_obj);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    } else {
        socket_init_state(rsrc_obj);
        rsrc_obj->linger_on = false;
        rsrc_obj->linger_sec = 0;
        rsrc_obj->pos = 0;
        list_init(&rsrc_obj->received_list);
        if (rsrc_obj->socket_state & SocketStateTCP) {
            LWIP_BEGIN();
            tcp_arg(rsrc_obj->tcp_pcb, rsrc_obj);
            tcp_err(rsrc_obj->tcp_pcb, tcp_err_cb);
            tcp_recv(rsrc_obj->tcp_pcb, tcp_recv_cb);
            tcp_sent(rsrc_obj->tcp_pcb, tcp_sent_cb);
            tcp_poll(rsrc_obj->tcp_pcb, tcp_poll_cb, SOCKET_TCP_POLL_INTERVAL);
            LWIP_END();
        } else {
            LWIP_BEGIN();
            udp_recv(rsrc_obj->udp_pcb, udp_recv_cb, rsrc_obj);
            LWIP_END();
        }
#endif
        rsrc_obj->buf_size = DEFAULT_BUFFER_SIZE;
        if (UNLIKELY(socket_owner_monitor(rsrc_obj, ctx) != 0)) {
            enif_release_resource(rsrc_obj);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }

        if (UNLIKELY(memory_ensure_free(ctx, TERM_BOXED_REFERENCE_RESOURCE_SIZE) != MEMORY_GC_OK)) {
            AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        term obj = term_from_resource(rsrc_obj, &ctx->heap);
        enif_release_resource(rsrc_obj); // decrement refcount after enif_alloc_resource

        size_t requested_size = TUPLE_SIZE(2) + TUPLE_SIZE(2) + TERM_BOXED_REFERENCE_SHORT_SIZE;
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, requested_size, 1, &obj, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }

        term socket_term = term_alloc_tuple(2, &ctx->heap);
        uint64_t ref_ticks = globalcontext_get_ref_ticks(global);
        rsrc_obj->socket_ref_ticks = ref_ticks;
        term ref = term_from_ref_ticks(ref_ticks, &ctx->heap);
        term_put_tuple_element(socket_term, 0, obj);
        term_put_tuple_element(socket_term, 1, ref);

        term result = term_alloc_tuple(2, &ctx->heap);
        term_put_tuple_element(result, 0, OK_ATOM);
        term_put_tuple_element(result, 1, socket_term);

        return result;
    }
}

bool term_to_otp_socket(term socket_term, struct SocketResource **rsrc_obj, Context *ctx)
{
    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), term_get_tuple_element(socket_term, 0), socket_resource_type, &rsrc_obj_ptr))) {
        return false;
    }
    *rsrc_obj = (struct SocketResource *) rsrc_obj_ptr;

    return true;
}

bool term_is_otp_socket(term socket_term)
{
    bool ret = term_is_tuple(socket_term)
        && term_get_tuple_arity(socket_term) == 2
        && term_is_resource_reference(term_get_tuple_element(socket_term, 0))
        && term_is_local_reference(term_get_tuple_element(socket_term, 1));

    TRACE("term is a socket: %i\n", ret);

    return ret;
}

//
// close
//

#define SOCKET_ABORT_NOTIFICATION_SIZE (TUPLE_SIZE(4) + 2 * TUPLE_SIZE(2) + 2 * TERM_BOXED_REFERENCE_SHORT_SIZE + TERM_BOXED_REFERENCE_RESOURCE_SIZE + 2)

// send a {'$socket', Socket, abort, {Ref | undefined, closed}} message to the pid
static void send_closed_notification(GlobalContext *global, int32_t selecting_process_id, struct SocketResource *rsrc_obj, enum ErlNifSelectFlags direction)
{
    BEGIN_WITH_STACK_HEAP(SOCKET_ABORT_NOTIFICATION_SIZE, heap)
    term socket_tuple = term_alloc_tuple(4, &heap);
    term_put_tuple_element(socket_tuple, 0, DOLLAR_SOCKET_ATOM);

    term resource_tuple = term_alloc_tuple(2, &heap);
    term_put_tuple_element(resource_tuple, 0, term_from_resource(rsrc_obj, &heap));
    uint64_t socket_ref_ticks = rsrc_obj->socket_ref_ticks;
    term socket_ref = (socket_ref_ticks == 0) ? UNDEFINED_ATOM : term_from_ref_ticks(socket_ref_ticks, &heap);
    term_put_tuple_element(resource_tuple, 1, socket_ref);
    term_put_tuple_element(socket_tuple, 1, resource_tuple);
    term_put_tuple_element(socket_tuple, 2, ABORT_ATOM);

    term error_tuple = term_alloc_tuple(2, &heap);
    uint64_t select_ref_ticks = socket_get_select(rsrc_obj, direction)->ref_ticks;
    term ref = (select_ref_ticks == 0) ? UNDEFINED_ATOM : term_from_ref_ticks(select_ref_ticks, &heap);
    term_put_tuple_element(error_tuple, 0, ref);
    term_put_tuple_element(error_tuple, 1, CLOSED_ATOM);
    term_put_tuple_element(socket_tuple, 3, error_tuple);

    TRACE("Sending abort notification to process %i, rsrc_obj = %p\n", (int) selecting_process_id, (void *) rsrc_obj);
    globalcontext_send_message(global, selecting_process_id, socket_tuple);
    END_WITH_STACK_HEAP(heap, global)
}

#if OTP_SOCKET_LWIP
static void finalize_close_hander(struct LWIPEvent *event)
{
    enif_release_resource(event->finalize_close.rsrc_obj); // release after enif_keep_resource in nif_socket_close
}
#endif

// Close a socket resource. Must be called with socket_lock held.
static int socket_close_locked(ErlNifEnv *env, struct SocketResource *rsrc_obj, int32_t caller_process_id)
{
#if OTP_SOCKET_BSD
    if (rsrc_obj->fd != CLOSED_FD) {
        // In POSIX with BSD sockets, if a file descriptor being monitored by
        // select() is closed in another thread, the result is unspecified.
        // select may continue.
        //
        // However, in Erlang, asynchronous sockets support closing from another
        // process, as documented in specification of the abort message.
        //
        // So we handle closing a socket while another process is selecting
        if (rsrc_obj->read_select.process_id != INVALID_PROCESS_ID || rsrc_obj->write_select.process_id != INVALID_PROCESS_ID) {
            // Save the owners as socket_stop may be called by enif_select.
            int32_t read_process_id = rsrc_obj->read_select.process_id;
            int32_t write_process_id = rsrc_obj->write_select.process_id;
            // Another process is selecting, therefore ref_count >= 2
            // 1. this caller's context
            // 2. select

            // Cancel each direction first: only a select that is still pending
            // needs to be told that the socket is gone. A select that already
            // fired has delivered its notification.
            bool read_pending = false;
            bool write_pending = false;
            if (read_process_id != INVALID_PROCESS_ID) {
                int cancel_res = enif_select(env, rsrc_obj->fd, ERL_NIF_SELECT_READ | ERL_NIF_SELECT_CANCEL, rsrc_obj, NULL, term_nil());
                read_pending = cancel_res > 0 && (cancel_res & ERL_NIF_SELECT_READ_CANCELLED);
            }
            if (write_process_id != INVALID_PROCESS_ID) {
                int cancel_res = enif_select(env, rsrc_obj->fd, ERL_NIF_SELECT_WRITE | ERL_NIF_SELECT_CANCEL, rsrc_obj, NULL, term_nil());
                write_pending = cancel_res > 0 && (cancel_res & ERL_NIF_SELECT_WRITE_CANCELLED);
            }

            // Stop selecting.
            int stop_res = enif_select(env, rsrc_obj->fd, ERL_NIF_SELECT_STOP, rsrc_obj, NULL, term_nil());
            if (UNLIKELY(stop_res < 0)) {
                return -1;
            }
            // If there are selecting processes who may be waiting on select,
            // send a closed notification to each of them, so that they can
            // break out of their receive statements.
            //
            // When using asynchronous API, the selecting process can be the
            // calling process. In this case we don't send any notification.
            if (read_pending && read_process_id != caller_process_id) {
                send_closed_notification(env->global, read_process_id, rsrc_obj, ERL_NIF_SELECT_READ);
            }
            if (write_pending && write_process_id != caller_process_id) {
                send_closed_notification(env->global, write_process_id, rsrc_obj, ERL_NIF_SELECT_WRITE);
            }

            // Now, ref_count >= 1 only.
        }

        // Eventually close the socket
        int res = close(rsrc_obj->fd);
        if (UNLIKELY(res != 0)) {
            AVM_LOGW(TAG, "Failed to close socket %i", res);
        }
        rsrc_obj->fd = CLOSED_FD;
    } else {
        TRACE("Double close on socket fd %i\n", rsrc_obj->fd);
    }
#elif OTP_SOCKET_LWIP
    // If the socket is being selected by other processes, send a closed
    // notification to the owner of each direction being selected.
    if ((rsrc_obj->socket_state & SocketStateSelectingRead)
        && rsrc_obj->read_select.process_id != INVALID_PROCESS_ID
        && rsrc_obj->read_select.process_id != caller_process_id) {
        send_closed_notification(env->global, rsrc_obj->read_select.process_id, rsrc_obj, ERL_NIF_SELECT_READ);
    }
    if ((rsrc_obj->socket_state & SocketStateSelectingWrite)
        && rsrc_obj->write_select.process_id != INVALID_PROCESS_ID
        && rsrc_obj->write_select.process_id != caller_process_id) {
        send_closed_notification(env->global, rsrc_obj->write_select.process_id, rsrc_obj, ERL_NIF_SELECT_WRITE);
    }
    if (rsrc_obj->socket_state == SocketStateClosed) {
        TRACE("Double close on pcb\n");
    } else {
        if (rsrc_obj->socket_state & SocketStateTCP) {
            err_t err = ERR_OK;
            LWIP_BEGIN();
            // The pcb is NULL if lwIP freed it (tcp_err_cb) or if it was
            // closed by a read_write shutdown.
            if (rsrc_obj->tcp_pcb != NULL) {
                socket_tcp_detach_callbacks(rsrc_obj->tcp_pcb, rsrc_obj->socket_state);
                err = tcp_close(rsrc_obj->tcp_pcb);
            }
            if (LIKELY(err == ERR_OK)) {
                // Under the lwIP lock: tcp_sent_handler reads the selecting
                // flag and the pcb under it, and tcp_close may have freed the
                // pcb already.
                rsrc_obj->tcp_pcb = NULL;
                rsrc_obj->socket_state = SocketStateClosed;
            }
            LWIP_END();
            if (UNLIKELY(err != ERR_OK)) {
                AVM_LOGW(TAG, "tcp_close failed with err=%d: %s:%i.\n", err, __FILE__, __LINE__);
                return -1;
            }
        } else if (rsrc_obj->socket_state & SocketStateUDP) {
            LWIP_BEGIN();
            udp_recv(rsrc_obj->udp_pcb, udp_recv_cb, NULL);
            udp_remove(rsrc_obj->udp_pcb);
            rsrc_obj->udp_pcb = NULL;
            rsrc_obj->socket_state = SocketStateClosed;
            LWIP_END();
        }
        // The resource should not go away until all callbacks are processed.
        enif_keep_resource(rsrc_obj);
        struct LWIPEvent event;
        event.handler = finalize_close_hander;
        event.finalize_close.rsrc_obj = rsrc_obj;
        otp_socket_lwip_enqueue(&event);
    }
#endif
    socket_owner_disown(env, rsrc_obj);
    return 0;
}

static term nif_socket_close(Context *ctx, int argc, term argv[])
{
    TRACE("nif_socket_close\n");
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_otp_socket);

    struct SocketResource *rsrc_obj;
    if (UNLIKELY(!term_to_otp_socket(argv[0], &rsrc_obj, ctx))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    SMP_RWLOCK_WRLOCK(rsrc_obj->socket_lock);
    int res = socket_close_locked(erl_nif_env_from_context(ctx), rsrc_obj, ctx->process_id);
    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
    if (UNLIKELY(res < 0)) {
#if OTP_SOCKET_BSD
        RAISE_ERROR(BADARG_ATOM);
#elif OTP_SOCKET_LWIP
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
#endif
    }

    return OK_ATOM;
}

//
// select
//

#if OTP_SOCKET_LWIP
static struct SocketResource *make_accepted_socket_resource(struct tcp_pcb *newpcb)
{
    struct SocketResource *conn_rsrc_obj = enif_alloc_resource(socket_resource_type, sizeof(struct SocketResource));
    if (IS_NULL_PTR(conn_rsrc_obj)) {
        return NULL;
    }
    // Called with the lwIP lock held.
    list_append(&lwip_sockets, &conn_rsrc_obj->lwip_sockets_head);
    conn_rsrc_obj->socket_state = SocketStateTCPConnected;
    conn_rsrc_obj->tcp_pcb = newpcb;
    conn_rsrc_obj->tcp_write_mem_err = false;
    socket_init_state(conn_rsrc_obj);
    conn_rsrc_obj->pos = 0;
    conn_rsrc_obj->linger_on = false;
    conn_rsrc_obj->linger_sec = 0;
    conn_rsrc_obj->buf_size = DEFAULT_BUFFER_SIZE;
#ifndef AVM_NO_SMP
    conn_rsrc_obj->socket_lock = smp_rwlock_create();
    if (IS_NULL_PTR(conn_rsrc_obj->socket_lock)) {
        enif_release_resource(conn_rsrc_obj);
        return NULL;
    }
#endif
    list_init(&conn_rsrc_obj->received_list);

    tcp_arg(newpcb, conn_rsrc_obj);
    tcp_err(newpcb, tcp_err_cb);
    tcp_recv(newpcb, tcp_recv_cb);
    tcp_sent(newpcb, tcp_sent_cb);
    tcp_poll(newpcb, tcp_poll_cb, SOCKET_TCP_POLL_INTERVAL);
    return conn_rsrc_obj;
}

static void tcp_accept_handler(struct LWIPEvent *event)
{
    struct SocketResource *rsrc_obj = event->tcp_accept.rsrc_obj;
    struct TCPAcceptedItem *new_item = malloc(sizeof(struct TCPAcceptedItem));
    list_append(&rsrc_obj->received_list, &new_item->list_head);
    new_item->newpcb = event->tcp_accept.newpcb;

    // Send notification if we are selecting.
    if (rsrc_obj->socket_state & SocketStateSelectingRead) {
        // Clear flag to avoid sending a message again.
        rsrc_obj->socket_state &= ~SocketStateSelectingRead;
        if (rsrc_obj->read_select.process_id != INVALID_PROCESS_ID) {
            select_event_send_notification_from_handler(rsrc_obj, rsrc_obj->read_select.process_id, ERL_NIF_SELECT_READ);
        } // otherwise, selecting process died but we can just wait for monitor to handle it
    }
}

static err_t tcp_accept_cb(void *arg, struct tcp_pcb *newpcb, err_t err)
{
    UNUSED(err);

    struct SocketResource *rsrc_obj = (struct SocketResource *) arg;
    if (rsrc_obj->read_select.process_id != INVALID_PROCESS_ID) {
        if (newpcb != NULL) {
            // Because data can come in, we need to immediately set the receive callback
            // However, we cannot allocate the resource because we can't call malloc from ISR.
            tcp_arg(newpcb, NULL);
            tcp_recv(newpcb, tcp_recv_cb);

            // Delay accepting
            tcp_backlog_delayed(newpcb);

            // Enqueue an event to further process accept
            struct LWIPEvent event;
            event.handler = tcp_accept_handler;
            event.tcp_accept.rsrc_obj = rsrc_obj;
            event.tcp_accept.newpcb = newpcb;
            otp_socket_lwip_enqueue(&event);
        } else {
            if (err == ERR_MEM) {
                AVM_LOGW(TAG, "Insufficient memory to accept connections, client will have to resend SYN.");
            }
        }
        return ERR_OK;
    } else {
        // Selecting process died
        if (newpcb != NULL) {
            if (rsrc_obj->socket_state & SocketStateTCPListening) {
                (void) tcp_close(newpcb);
            } else {
                tcp_abort(newpcb);
            }
        }
        return ERR_ABRT;
    }
}

static void tcp_recv_handler(struct LWIPEvent *event)
{
    struct tcp_pcb *tpcb = event->tcp_recv.tpcb;
    // The resource should have been set by now as make_resource was queued first
    struct SocketResource *rsrc_obj = tpcb->callback_arg;
    if (IS_NULL_PTR(rsrc_obj)) {
        TRACE("Unexpected null resource in tcp_recv_handler -- buf = %p\n", (void *) event->tcp_recv.buf);
    } else {
        struct TCPReceivedItem *new_item = malloc(sizeof(struct TCPReceivedItem));
        list_append(&rsrc_obj->received_list, &new_item->list_head);
        new_item->buf = event->tcp_recv.buf;
        new_item->err = event->tcp_recv.err;

        // Send notification if we are selecting.
        if (rsrc_obj->socket_state & SocketStateSelectingRead) {
            // Clear flag to avoid sending a message again.
            rsrc_obj->socket_state &= ~SocketStateSelectingRead;
            if (rsrc_obj->read_select.process_id != INVALID_PROCESS_ID) {
                select_event_send_notification_from_handler(rsrc_obj, rsrc_obj->read_select.process_id, ERL_NIF_SELECT_READ);
            } // otherwise, selecting process died but we can just wait for monitor to handle it
        }
    }
}

static err_t tcp_recv_cb(void *arg, struct tcp_pcb *tpcb, struct pbuf *p, err_t err)
{
    UNUSED(arg);

    // Enqueue an event to further process recv
    // The resource may or may not have been created, so we store tpcb instead.
    struct LWIPEvent event;
    event.handler = tcp_recv_handler;
    event.tcp_recv.tpcb = tpcb;
    event.tcp_recv.buf = p;
    event.tcp_recv.err = err;
    otp_socket_lwip_enqueue(&event);
    return ERR_OK;
}

// Returns true if the lwIP TCP send buffer has room for more data, i.e. a
// subsequent tcp_write/tcp_output is likely to succeed rather than return
// ERR_MEM.
// Must be called with the lwIP lock held.
static bool lwip_tcp_can_send(const struct SocketResource *rsrc_obj)
{
    return rsrc_obj->tcp_pcb != NULL && tcp_sndbuf(rsrc_obj->tcp_pcb) > 0 && tcp_sndqueuelen(rsrc_obj->tcp_pcb) < TCP_SND_QUEUELEN;
}

static void tcp_sent_handler(struct LWIPEvent *event)
{
    struct SocketResource *rsrc_obj = event->tcp_sent.rsrc_obj;

    // Send notification if we are selecting for write and the send buffer
    // has room again. The resource may have been destroyed since the event
    // was queued, and the state is read and updated under the lwIP lock, as
    // nif_socket_select does from another scheduler.
    int32_t process_id = INVALID_PROCESS_ID;
    GlobalContext *global = NULL;
    LWIP_BEGIN();
    if (socket_lwip_is_alive(rsrc_obj) && (rsrc_obj->socket_state & SocketStateSelectingWrite) && lwip_tcp_can_send(rsrc_obj)) {
        // Clear flag to avoid sending a message again.
        rsrc_obj->socket_state &= ~SocketStateSelectingWrite;
        rsrc_obj->tcp_write_mem_err = false;
        process_id = rsrc_obj->write_select.process_id;
        if (process_id != INVALID_PROCESS_ID) {
            // The owner could terminate after we release the lwIP lock.
            global = socket_lwip_hold(rsrc_obj);
        }
    }
    LWIP_END();
    if (global != NULL) {
        select_event_send_notification_from_handler(rsrc_obj, process_id, ERL_NIF_SELECT_WRITE);
        socket_lwip_release(global, rsrc_obj);
    } // otherwise, not selecting, or selecting process died but we can just wait for monitor to handle it
}

// The pcb of a connected socket was freed by lwIP (tcp_err_cb): make the
// socket closed for its users. Processed in task context, see tcp_err_cb.
static void tcp_err_handler(struct LWIPEvent *event)
{
    struct SocketResource *rsrc_obj = event->tcp_err.rsrc_obj;

    int32_t read_process_id = INVALID_PROCESS_ID;
    int32_t write_process_id = INVALID_PROCESS_ID;
    GlobalContext *global = NULL;
    LWIP_BEGIN();
    // The resource may have been destroyed since the event was queued.
    if (socket_lwip_is_alive(rsrc_obj)) {
        socket_tcp_pcb_gone(rsrc_obj, &read_process_id, &write_process_id);
        if (read_process_id != INVALID_PROCESS_ID || write_process_id != INVALID_PROCESS_ID) {
            // The owners could terminate after we release the lwIP lock.
            global = socket_lwip_hold(rsrc_obj);
        }
    }
    LWIP_END();
    // The owners get a select notification: their next recv or send on the
    // socket returns {error, closed}.
    if (global != NULL) {
        if (read_process_id != INVALID_PROCESS_ID) {
            select_event_send_notification_from_handler(rsrc_obj, read_process_id, ERL_NIF_SELECT_READ);
        }
        if (write_process_id != INVALID_PROCESS_ID) {
            select_event_send_notification_from_handler(rsrc_obj, write_process_id, ERL_NIF_SELECT_WRITE);
        }
        socket_lwip_release(global, rsrc_obj);
    }
}

// Called by lwIP when previously written data has been acknowledged by the
// peer, freeing up room in the send buffer.
static err_t tcp_sent_cb(void *arg, struct tcp_pcb *tpcb, u16_t len)
{
    UNUSED(tpcb);
    UNUSED(len);

    // Only post an event when a process is waiting for write-readiness: the
    // event queue is small and shared with the other socket events, and every
    // post can wake the scheduler.
    struct SocketResource *rsrc_obj = (struct SocketResource *) arg;
    if (LIKELY(rsrc_obj) && (rsrc_obj->socket_state & SocketStateSelectingWrite)) {
        struct LWIPEvent event;
        event.handler = tcp_sent_handler;
        event.tcp_sent.rsrc_obj = rsrc_obj;
        otp_socket_lwip_enqueue(&event);
    }
    return ERR_OK;
}

// Periodic poll callback, used as a fallback wakeup for write-readiness: some
// lwIP send failure paths (e.g. hitting TCP_SND_QUEUELEN without any bytes
// being freshly acknowledged) would otherwise never trigger tcp_sent_cb.
static err_t tcp_poll_cb(void *arg, struct tcp_pcb *tpcb)
{
    UNUSED(tpcb);

    struct SocketResource *rsrc_obj = (struct SocketResource *) arg;
    if (LIKELY(rsrc_obj) && (rsrc_obj->socket_state & SocketStateSelectingWrite)) {
        struct LWIPEvent event;
        event.handler = tcp_sent_handler;
        event.tcp_sent.rsrc_obj = rsrc_obj;
        otp_socket_lwip_enqueue(&event);
    }
    return ERR_OK;
}

static void udp_recv_handler(struct LWIPEvent *event)
{
    struct SocketResource *rsrc_obj = event->udp_recv.rsrc_obj;
    struct UDPReceivedItem *new_item = malloc(sizeof(struct UDPReceivedItem));
    list_append(&rsrc_obj->received_list, &new_item->list_head);
    new_item->buf = event->udp_recv.buf;
    new_item->addr = event->udp_recv.addr;
    new_item->port = event->udp_recv.port;

    // Send notification if we are selecting.
    if (rsrc_obj->socket_state & SocketStateSelectingRead) {
        // Clear flag to avoid sending a message again.
        rsrc_obj->socket_state &= ~SocketStateSelectingRead;
        if (rsrc_obj->read_select.process_id != INVALID_PROCESS_ID) {
            select_event_send_notification_from_handler(rsrc_obj, rsrc_obj->read_select.process_id, ERL_NIF_SELECT_READ);
        } // otherwise, selecting process died
    }
}

static void udp_recv_cb(void *arg, struct udp_pcb *pcb, struct pbuf *p, const ip_addr_t *addr, u16_t port)
{
    TRACE("udp_recv_cb\n");

    UNUSED(pcb);

    struct SocketResource *rsrc_obj = (struct SocketResource *) arg;
    if (LIKELY(rsrc_obj)) {
        struct LWIPEvent event;
        event.handler = udp_recv_handler;
        event.udp_recv.rsrc_obj = rsrc_obj;
        event.udp_recv.buf = p;
        // Convert IPv4 address as it may be invalid after this function returns
        // (lwIP documentation mentions it may be in pbuf but experience shows
        // it can be invalid even if p is not freed)
        event.udp_recv.addr = ntohl(ip_addr_get_ip4_u32(addr));
        event.udp_recv.port = port;
        otp_socket_lwip_enqueue(&event);
    } // Otherwise socket was closed.
}

// LwIP tcpip_try_callback uses queue.
static void tcpip_try_callback_handler(struct LWIPEvent *event)
{
    event->tcpip_try_callback.function(event->tcpip_try_callback.ctx);
}

int tcpip_try_callback(tcpip_callback_fn function, void *ctx)
{
    struct LWIPEvent event;
    event.handler = tcpip_try_callback_handler;
    event.tcpip_try_callback.function = function;
    event.tcpip_try_callback.ctx = ctx;
    otp_socket_lwip_enqueue(&event);
    return ERR_OK;
}

#endif

static term nif_socket_select(Context *ctx, int argc, term argv[], enum ErlNifSelectFlags direction)
{
    TRACE("nif_socket_select direction=%i\n", (int) direction);

    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_otp_socket);

    term select_ref_term = argv[1];
    if (select_ref_term != UNDEFINED_ATOM) {
        VALIDATE_VALUE(select_ref_term, term_is_local_reference);
        // Unlike the BEAM, AtomVM does not support a process alias as a select handle.
        if (UNLIKELY(term_is_process_reference(select_ref_term))) {
            RAISE_ERROR(BADARG_ATOM);
        }
    }
    struct SocketResource *rsrc_obj;
    if (UNLIKELY(!term_to_otp_socket(argv[0], &rsrc_obj, ctx))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    struct RefcBinary *rsrc_refc = refc_binary_from_data(rsrc_obj);
    SMP_RWLOCK_WRLOCK(rsrc_obj->socket_lock);

    ErlNifEnv *env = erl_nif_env_from_context(ctx);
#if OTP_SOCKET_LWIP
    if (direction == ERL_NIF_SELECT_WRITE && rsrc_obj->socket_state == SocketStateTCPNew) {
        // The write slot of a connecting socket holds the process trapped in
        // connect, which a write select would silently disown.
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        RAISE_ERROR(BADARG_ATOM);
    }
#endif
    // Only the requested direction is touched, the other one keeps its owner.
    // Another process selecting the same direction is replaced, not queued.
    struct SocketSelect *select = socket_get_select(rsrc_obj, direction);
    if (select->process_id != ctx->process_id) {
        socket_select_disown(env, rsrc_obj, select);
        // Monitor first as select is less likely to fail and it's less expensive to demonitor
        // if select fails than to stop select if monitor fails
        if (UNLIKELY(enif_monitor_process(env, rsrc_obj, &ctx->process_id, &select->monitor) != 0)) {
            SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
            RAISE_ERROR(NOPROC_ATOM);
        }
        // increment ref count so the resource doesn't go away until monitor is fired
        refc_binary_increment_refcount(rsrc_refc);
        select->process_id = ctx->process_id;
    }

    select->ref_ticks = (select_ref_term == UNDEFINED_ATOM) ? 0 : term_to_ref_ticks(select_ref_term);

#if OTP_SOCKET_BSD
    TRACE("rsrc_obj->fd=%i\n", (int) rsrc_obj->fd);

    // The socket may be closed here.
    if (rsrc_obj->fd == CLOSED_FD) {
        send_closed_notification(ctx->global, ctx->process_id, rsrc_obj, direction);
        // No event was armed, so drop the owner the caller was just given:
        // otherwise its monitor keeps this resource alive until the process
        // terminates.
        socket_select_disown(env, rsrc_obj, select);
        select->ref_ticks = 0;
    } else {
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, SOCKET_MAKE_SELECT_NOTIFICATION_SIZE, 2, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
            SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        term notification = socket_make_select_notification(rsrc_obj, &ctx->heap, direction);
        int select_result = (direction == ERL_NIF_SELECT_WRITE)
            ? enif_select_write(env, rsrc_obj->fd, rsrc_obj, &ctx->process_id, notification, NULL)
            : enif_select_read(env, rsrc_obj->fd, rsrc_obj, &ctx->process_id, notification, NULL);
        if (UNLIKELY(select_result < 0)) {
            socket_select_disown(env, rsrc_obj, select);
            SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
            RAISE_ERROR(BADARG_ATOM);
        }
    }

#elif OTP_SOCKET_LWIP
    LWIP_BEGIN();
    if (socket_lwip_is_closed(rsrc_obj)) {
        LWIP_END();
        // The socket is closed, or lwIP freed its pcb: as on BSD sockets,
        // let the caller know right away.
        send_closed_notification(ctx->global, ctx->process_id, rsrc_obj, direction);
        // No lwIP callback will ever answer this select, so drop the owner
        // the caller was just given.
        socket_select_disown(env, rsrc_obj, select);
        select->ref_ticks = 0;
    } else if (direction == ERL_NIF_SELECT_WRITE) {
        if ((rsrc_obj->socket_state & SocketStateTCPConnected) == SocketStateTCPConnected) {
            if (lwip_tcp_can_send(rsrc_obj) && !rsrc_obj->tcp_write_mem_err) {
                // Clear the flag, in case a previous write select was still
                // pending (replaced by this one), to avoid sending a second
                // notification from tcp_sent_handler.
                rsrc_obj->socket_state &= ~SocketStateSelectingWrite;
                // Send (or resend) notification
                select_event_send_notification_from_nif(rsrc_obj, ctx, ERL_NIF_SELECT_WRITE);
            } else {
                // Set flag to send it when the send buffer has room again:
                // from tcp_sent_cb, or from tcp_poll_cb when the last
                // tcp_write failed for lack of memory although the buffer
                // had room, so that the caller does not retry in a busy
                // loop until lwIP frees some.
                rsrc_obj->tcp_write_mem_err = false;
                rsrc_obj->socket_state |= SocketStateSelectingWrite;
            }
        } else if (rsrc_obj->socket_state & SocketStateUDP) {
            // UDP datagrams are never buffered by lwIP in a way that blocks
            // the caller, so writability is immediate.
            select_event_send_notification_from_nif(rsrc_obj, ctx, ERL_NIF_SELECT_WRITE);
        } else {
            socket_select_disown(env, rsrc_obj, select);
            LWIP_END();
            SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
            RAISE_ERROR(BADARG_ATOM);
        }
        LWIP_END();
    } else {
        switch (rsrc_obj->socket_state) {
            case SocketStateTCPListening: {
                if (!list_is_empty(&rsrc_obj->received_list)) {
                    // Send (or resend) notification
                    select_event_send_notification_from_nif(rsrc_obj, ctx, ERL_NIF_SELECT_READ);
                } else {
                    // Set flag to send it when a packet will arrive.
                    rsrc_obj->socket_state = SocketStateTCPSelectingAccept;
                }
            } break;
            case SocketStateTCPSelectingAccept:
                // noop
                break;
            case SocketStateTCPConnected:
            case SocketStateTCPSelectingWrite: {
                if (!list_is_empty(&rsrc_obj->received_list)) {
                    // Send (or resend) notification
                    select_event_send_notification_from_nif(rsrc_obj, ctx, ERL_NIF_SELECT_READ);
                } else {
                    // Set flag to send it when a packet will arrive, preserving
                    // a pending write select on the same socket.
                    rsrc_obj->socket_state |= SocketStateSelectingRead;
                }
            } break;
            case SocketStateTCPSelectingRead:
            case SocketStateTCPSelectingReadWrite:
                // noop
                break;
            case SocketStateUDPIdle: {
                if (!list_is_empty(&rsrc_obj->received_list)) {
                    // Send (or resend) notification
                    select_event_send_notification_from_nif(rsrc_obj, ctx, ERL_NIF_SELECT_READ);
                } else {
                    rsrc_obj->socket_state = SocketStateUDPSelectingRead;
                }
            } break;
            case SocketStateUDPSelectingRead:
                // noop
                break;
            default:
                socket_select_disown(env, rsrc_obj, select);
                LWIP_END();
                SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                RAISE_ERROR(BADARG_ATOM);
        }
        LWIP_END();
    }
#endif

    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
    return OK_ATOM;
}

static term nif_socket_select_read(Context *ctx, int argc, term argv[])
{
    return nif_socket_select(ctx, argc, argv, ERL_NIF_SELECT_READ);
}

static term nif_socket_select_write(Context *ctx, int argc, term argv[])
{
    return nif_socket_select(ctx, argc, argv, ERL_NIF_SELECT_WRITE);
}

// Stop selecting on a socket. When direction is ERL_NIF_SELECT_READ (resp.
// ERL_NIF_SELECT_WRITE) and another process is selecting for write (resp.
// read) on the same socket, only that direction is stopped, so that cleaning
// up after a failed read (resp. a send that timed out) does not disown the
// other process. Otherwise, or when direction is 0, both directions are
// stopped.
static term nif_socket_select_stop_internal(Context *ctx, term socket, enum ErlNifSelectFlags direction)
{
    VALIDATE_VALUE(socket, term_is_otp_socket);

    struct SocketResource *rsrc_obj;
    if (UNLIKELY(!term_to_otp_socket(socket, &rsrc_obj, ctx))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    ErlNifEnv *env = erl_nif_env_from_context(ctx);
    // Avoid the race condition with select object here.
    SMP_RWLOCK_WRLOCK(rsrc_obj->socket_lock);
#if OTP_SOCKET_BSD
    if (rsrc_obj->fd == CLOSED_FD) {
        // Closing the socket already stopped the select event. It can still
        // have owners, armed by a select on the already closed socket, which
        // no event will ever answer: drop them here.
        socket_select_disown(env, rsrc_obj, &rsrc_obj->read_select);
        socket_select_disown(env, rsrc_obj, &rsrc_obj->write_select);
        rsrc_obj->read_select.ref_ticks = 0;
        rsrc_obj->write_select.ref_ticks = 0;
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return OK_ATOM;
    }
#endif
    struct SocketSelect *other_select = NULL;
    if (direction == ERL_NIF_SELECT_READ) {
        other_select = &rsrc_obj->write_select;
    } else if (direction == ERL_NIF_SELECT_WRITE) {
        other_select = &rsrc_obj->read_select;
    }
    if (other_select != NULL && other_select->process_id != INVALID_PROCESS_ID) {
        // The other direction has an owner: stop the requested direction only.
        struct SocketSelect *select = socket_get_select(rsrc_obj, direction);
        socket_select_disown(env, rsrc_obj, select);
        select->ref_ticks = 0;
#if OTP_SOCKET_BSD
        if (UNLIKELY(enif_select(env, rsrc_obj->fd, direction | ERL_NIF_SELECT_CANCEL, rsrc_obj, NULL, term_nil()) < 0)) {
            SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
            RAISE_ERROR(BADARG_ATOM);
        }
#elif OTP_SOCKET_LWIP
        LWIP_BEGIN();
        rsrc_obj->socket_state &= (direction == ERL_NIF_SELECT_WRITE) ? ~SocketStateSelectingWrite : ~SocketStateSelectingRead;
        LWIP_END();
#endif
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return OK_ATOM;
    }

    // Stop both directions.
    socket_select_disown(env, rsrc_obj, &rsrc_obj->read_select);
    socket_select_disown(env, rsrc_obj, &rsrc_obj->write_select);
    rsrc_obj->read_select.ref_ticks = 0;
    rsrc_obj->write_select.ref_ticks = 0;
#if OTP_SOCKET_BSD
    if (UNLIKELY(enif_select(env, rsrc_obj->fd, ERL_NIF_SELECT_STOP, rsrc_obj, NULL, term_nil()) < 0)) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        RAISE_ERROR(BADARG_ATOM);
    }
#elif OTP_SOCKET_LWIP
    LWIP_BEGIN();
    rsrc_obj->socket_state &= ~(SocketStateSelectingRead | SocketStateSelectingWrite);
    LWIP_END();
#endif
    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);

    return OK_ATOM;
}

static term nif_socket_select_stop(Context *ctx, int argc, term argv[])
{
    TRACE("nif_socket_select_stop\n");
    UNUSED(argc);

    return nif_socket_select_stop_internal(ctx, argv[0], 0);
}

static term nif_socket_select_read_stop(Context *ctx, int argc, term argv[])
{
    TRACE("nif_socket_select_read_stop\n");
    UNUSED(argc);

    return nif_socket_select_stop_internal(ctx, argv[0], ERL_NIF_SELECT_READ);
}

static term nif_socket_select_write_stop(Context *ctx, int argc, term argv[])
{
    TRACE("nif_socket_select_write_stop\n");
    UNUSED(argc);

    return nif_socket_select_stop_internal(ctx, argv[0], ERL_NIF_SELECT_WRITE);
}

//
// getopt
//

static term nif_socket_getopt(Context *ctx, int argc, term argv[])
{
    TRACE("nif_socket_getopt\n");
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_otp_socket);

    GlobalContext *global = ctx->global;

    struct SocketResource *rsrc_obj;
    if (UNLIKELY(!term_to_otp_socket(argv[0], &rsrc_obj, ctx))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    SMP_RWLOCK_RDLOCK(rsrc_obj->socket_lock);

#if OTP_SOCKET_BSD
    if (rsrc_obj->fd == 0) {
#elif OTP_SOCKET_LWIP
    if (socket_lwip_is_closed(rsrc_obj)) {
#endif
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(CLOSED_ATOM, ctx);
    }
    term level_tuple = argv[1];

    term level = term_get_tuple_element(level_tuple, 0);
    int level_val = interop_atom_term_select_int(otp_socket_setopt_level_table, level, global);
    switch (level_val) {
        case OtpSocketSetoptLevelSocket: {
            term opt = term_get_tuple_element(level_tuple, 1);
            if (globalcontext_is_term_equal_to_atom_string(global, opt, type_atom)) {
                enum inet_type type;
#if OTP_SOCKET_BSD
                int option_value;
                socklen_t option_len = sizeof(option_value);
                int res = getsockopt(rsrc_obj->fd, SOL_SOCKET, SO_TYPE, &option_value, &option_len);
                if (UNLIKELY(res != 0)) {
                    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                    return make_errno_tuple(ctx);
                } else {
                    switch (option_value) {
                        case SOCK_STREAM:
                            type = InetStreamType;
                            break;
                        case SOCK_DGRAM:
                            type = InetDgramType;
                            break;
                        default:
                            SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                            RAISE_ERROR(BADARG_ATOM);
                    }
                }
#elif OTP_SOCKET_LWIP
                LWIP_BEGIN();
                if (rsrc_obj->socket_state & SocketStateTCP) {
                    type = InetStreamType;
                } else {
                    type = InetDgramType;
                }
                LWIP_END();
#endif
                if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 1, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                    AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
                    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }
                term result = term_alloc_tuple(2, &ctx->heap);
                term_put_tuple_element(result, 0, OK_ATOM);
                term_put_tuple_element(result, 1, inet_type_to_atom(type, global));
                SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                return result;
            } else {
                SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                RAISE_ERROR(BADARG_ATOM);
            }
        }
        case OtpSocketSetoptLevelOTP: {
            term opt = term_get_tuple_element(level_tuple, 1);
            if (globalcontext_is_term_equal_to_atom_string(global, opt, controlling_process_atom)) {
                if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(2)) != MEMORY_GC_OK)) {
                    AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
                    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }
                term result = term_alloc_tuple(2, &ctx->heap);
                term_put_tuple_element(result, 0, OK_ATOM);
                term_put_tuple_element(result, 1, term_from_local_process_id(rsrc_obj->owner_process_id));
                SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                return result;
            }
            SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
            RAISE_ERROR(BADARG_ATOM);
        }
        default: {
            AVM_LOGE(TAG, "socket:getopt: Unsupported level");
            SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
            RAISE_ERROR(BADARG_ATOM);
        }
    }
}

//
// setopt
//

static term nif_socket_setopt(Context *ctx, int argc, term argv[])
{
    TRACE("nif_socket_setopt\n");
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_otp_socket);

    GlobalContext *global = ctx->global;

    struct SocketResource *rsrc_obj;
    if (UNLIKELY(!term_to_otp_socket(argv[0], &rsrc_obj, ctx))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    SMP_RWLOCK_WRLOCK(rsrc_obj->socket_lock);

#if OTP_SOCKET_BSD
    if (rsrc_obj->fd == 0) {
#elif OTP_SOCKET_LWIP
    if (socket_lwip_is_closed(rsrc_obj)) {
#endif
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(CLOSED_ATOM, ctx);
    }
    term level_tuple = argv[1];
    term value = argv[2];

    term level = term_get_tuple_element(level_tuple, 0);
    int level_val = interop_atom_term_select_int(otp_socket_setopt_level_table, level, global);
    switch (level_val) {

        case OtpSocketSetoptLevelSocket: {

            term opt = term_get_tuple_element(level_tuple, 1);
            if (globalcontext_is_term_equal_to_atom_string(global, opt, reuseaddr_atom)) {
                int option_value = (value == TRUE_ATOM);
#if OTP_SOCKET_BSD
                int res = setsockopt(rsrc_obj->fd, SOL_SOCKET, SO_REUSEADDR, &option_value, sizeof(int));
                SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                if (UNLIKELY(res != 0)) {
                    return make_errno_tuple(ctx);
                } else {
                    return OK_ATOM;
                }
#elif OTP_SOCKET_LWIP
                LWIP_BEGIN();
                if (rsrc_obj->socket_state & SocketStateTCP) {
                    // The pcb can be gone since the check above (tcp_err_cb).
                    if (rsrc_obj->tcp_pcb != NULL) {
                        if (option_value) {
                            ip_set_option(rsrc_obj->tcp_pcb, SOF_REUSEADDR);
                        } else {
                            ip_reset_option(rsrc_obj->tcp_pcb, SOF_REUSEADDR);
                        }
                    }
                } else {
                    if (option_value) {
                        ip_set_option(rsrc_obj->udp_pcb, SOF_REUSEADDR);
                    } else {
                        ip_reset_option(rsrc_obj->udp_pcb, SOF_REUSEADDR);
                    }
                }
                LWIP_END();
                SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                return OK_ATOM;
#endif
            } else if (globalcontext_is_term_equal_to_atom_string(global, opt, linger_atom)) {
                term onoff = interop_kv_get_value(value, onoff_atom, global);
                term linger = interop_kv_get_value(value, linger_atom, global);
                VALIDATE_VALUE(linger, term_is_integer);

#if OTP_SOCKET_BSD
                struct linger sl;
                sl.l_onoff = (onoff == TRUE_ATOM);
                sl.l_linger = term_to_int(linger);
                int res = setsockopt(rsrc_obj->fd, SOL_SOCKET, SO_LINGER, &sl, sizeof(sl));
                SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                if (UNLIKELY(res != 0)) {
                    return make_errno_tuple(ctx);
                } else {
                    return OK_ATOM;
                }
#elif OTP_SOCKET_LWIP
                rsrc_obj->linger_on = (onoff == TRUE_ATOM);
                rsrc_obj->linger_sec = term_to_int(linger);
                SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                return OK_ATOM;
#endif
                // TODO add more as needed
                // int flag = 1;
                // int res = setsockopt(fd, IPPROTO_TCP, TCP_NODELAY, (char *) &flag, sizeof(int));
                // if (UNLIKELY(res != 0)) {
                //     AVM_LOGW(TAG, "Failed to set TCP_NODELAY.");
                // }
            } else {
                SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                RAISE_ERROR(BADARG_ATOM);
            }

            case OtpSocketSetoptLevelOTP: {
                term opt = term_get_tuple_element(level_tuple, 1);
                if (globalcontext_is_term_equal_to_atom_string(global, opt, controlling_process_atom)) {
                    // socket:setopt(Socket, {otp, controlling_process}, Pid)
                    if (UNLIKELY(ctx->process_id != rsrc_obj->owner_process_id)) {
                        if (UNLIKELY(memory_ensure_free(ctx, 2 * TUPLE_SIZE(2)) != MEMORY_GC_OK)) {
                            SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                        }
                        term reason = term_alloc_tuple(2, &ctx->heap);
                        term_put_tuple_element(reason, 0, globalcontext_make_atom(global, invalid_atom));
                        term_put_tuple_element(reason, 1, globalcontext_make_atom(global, not_owner_atom));
                        term error_tuple = term_alloc_tuple(2, &ctx->heap);
                        term_put_tuple_element(error_tuple, 0, ERROR_ATOM);
                        term_put_tuple_element(error_tuple, 1, reason);
                        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                        return error_tuple;
                    }
                    if (UNLIKELY(!term_is_local_pid(value))) {
                        if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(3) + 2 * TUPLE_SIZE(2), argc, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                            SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                        }
                        term socket_option = term_alloc_tuple(3, &ctx->heap);
                        term_put_tuple_element(socket_option, 0, globalcontext_make_atom(global, socket_option_atom));
                        term_put_tuple_element(socket_option, 1, argv[1]);
                        term_put_tuple_element(socket_option, 2, argv[2]);
                        term reason = term_alloc_tuple(2, &ctx->heap);
                        term_put_tuple_element(reason, 0, globalcontext_make_atom(global, invalid_atom));
                        term_put_tuple_element(reason, 1, socket_option);
                        term error_tuple = term_alloc_tuple(2, &ctx->heap);
                        term_put_tuple_element(error_tuple, 0, ERROR_ATOM);
                        term_put_tuple_element(error_tuple, 1, reason);
                        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                        return error_tuple;
                    }
                    int monitor_res = socket_owner_set(rsrc_obj, ctx, term_to_local_process_id(value));
                    if (UNLIKELY(monitor_res > 0)) {
                        (void) socket_close_locked(erl_nif_env_from_context(ctx), rsrc_obj, ctx->process_id);
                        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                        return OK_ATOM;
                    }
                    if (UNLIKELY(monitor_res < 0)) {
                        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                        return make_error_tuple(BADARG_ATOM, ctx);
                    }
                    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                    return OK_ATOM;
                } else if (globalcontext_is_term_equal_to_atom_string(global, opt, rcvbuf_atom)) {
                    // socket:setopt(Socket, {otp, rcvbuf}, BufSize :: non_neg_integer())

                    // TODO support the atom `default` as a value to roll back to the default buffer size
                    if (UNLIKELY(!term_is_integer(value))) {
                        TRACE("socket:setopt: otp rcvbuf value must be an integer\n");
                        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                        return make_error_tuple(globalcontext_make_atom(global, invalid_value_atom), ctx);
                    }

                    avm_int_t buf_size = term_to_int(value);
                    if (UNLIKELY(buf_size < 0)) {
                        TRACE("socket:setopt: otp rcvbuf value may not be negative\n");
                        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                        return make_error_tuple(globalcontext_make_atom(global, invalid_value_atom), ctx);
                    }

                    rsrc_obj->buf_size = (size_t) buf_size;

                    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                    return OK_ATOM;
                } else {
                    TRACE("socket:setopt: Unsupported otp option");
                    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                    return make_error_tuple(globalcontext_make_atom(global, invalid_option_atom), ctx);
                }
            }

            case OtpSocketSetoptLevelIP: {
                term opt = term_get_tuple_element(level_tuple, 1);
                if (globalcontext_is_term_equal_to_atom_string(global, opt, add_membership_atom)) {
                    // socket:setopt(Socket, {ip, add_membership_atom}, Req :: ip_mreq())

                    if (UNLIKELY(!term_is_map(value))) {
                        TRACE("socket:setopt: ip add_membership_atom value must be a map\n");
                        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                        return make_error_tuple(globalcontext_make_atom(global, invalid_value_atom), ctx);
                    }

                    term multiaddr = interop_kv_get_value(value, ATOM_STR("\x9", "multiaddr"), global);
                    if (UNLIKELY(!term_is_tuple(multiaddr) || term_get_tuple_arity(multiaddr) != 4)) {
                        TRACE("socket:setopt: ip add_membership_atom multiaddr value must be an IP addr\n");
                        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                        return make_error_tuple(globalcontext_make_atom(global, invalid_value_atom), ctx);
                    }

                    term interface = interop_kv_get_value(value, ATOM_STR("\x9", "interface"), global);
                    if (UNLIKELY(!term_is_tuple(interface) || term_get_tuple_arity(interface) != 4)) {
                        TRACE("socket:setopt: ip add_membership_atom interface value must be an IP addr\n");
                        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                        return make_error_tuple(globalcontext_make_atom(global, invalid_value_atom), ctx);
                    }

#if OTP_SOCKET_BSD
                    struct ip_mreq option_value;
                    option_value.imr_multiaddr.s_addr = htonl(inet_addr4_to_uint32(multiaddr));
                    option_value.imr_interface.s_addr = htonl(inet_addr4_to_uint32(interface));

                    int res = setsockopt(rsrc_obj->fd, IPPROTO_IP, IP_ADD_MEMBERSHIP, &option_value, sizeof(option_value));

                    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                    if (UNLIKELY(res != 0)) {
                        return make_errno_tuple(ctx);
                    } else {
                        return OK_ATOM;
                    }
#elif OTP_SOCKET_LWIP
#if LWIP_IGMP
                    ip_addr_t interface_addr;
                    ip_addr_set_ip4_u32(&interface_addr, htonl(inet_addr4_to_uint32(interface)));
                    ip_addr_t multicast_addr;
                    ip_addr_set_ip4_u32(&multicast_addr, htonl(inet_addr4_to_uint32(multiaddr)));
                    int res = igmp_joingroup(&interface_addr, &multicast_addr);
                    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                    if (UNLIKELY(res != 0)) {
                        return make_lwip_err_tuple(res, ctx);
                    } else {
                        return OK_ATOM;
                    }
#else
                    TRACE("socket:setopt: Unsupported ip option (LWIP_IGMP is not enabled)\n");
                    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                    RAISE_ERROR(BADARG_ATOM);
                    make_lwip_err_tuple
#endif
#else
                TRACE("socket:setopt: Unsupported ip option");
                SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                RAISE_ERROR(BADARG_ATOM);
#endif

                } else {
                    TRACE("socket:setopt: Unsupported ip option");
                    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                    return make_error_tuple(globalcontext_make_atom(global, invalid_option_atom), ctx);
                }
            }

            default: {
                TRACE("socket:setopt: Unsupported level\n");
                SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
                RAISE_ERROR(BADARG_ATOM);
            }
        }
    }
}

//
// sockname
//

static term nif_socket_sockname(Context *ctx, int argc, term argv[])
{
    TRACE("nif_socket_sockname\n");
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_otp_socket);

    GlobalContext *global = ctx->global;

    struct SocketResource *rsrc_obj;
    if (UNLIKELY(!term_to_otp_socket(argv[0], &rsrc_obj, ctx))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    SMP_RWLOCK_RDLOCK(rsrc_obj->socket_lock);

#if OTP_SOCKET_BSD
    if (rsrc_obj->fd == 0) {
#elif OTP_SOCKET_LWIP
    if (socket_lwip_is_closed(rsrc_obj)) {
#endif
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EBADF, global), ctx);
    }

#if OTP_SOCKET_BSD
    struct sockaddr_in addr;
    socklen_t addrlen = sizeof(addr);
    int res = getsockname(rsrc_obj->fd, (struct sockaddr *) &addr, &addrlen);

    if (UNLIKELY(res != 0)) {
        AVM_LOGE(TAG, "Unable to getsockname: fd=%i res=%i.", rsrc_obj->fd, res);
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_errno_tuple(ctx);
    }
    uint32_t ip4_u32 = ntohl(addr.sin_addr.s_addr);
    uint16_t port_u16 = ntohs(addr.sin_port);
#elif OTP_SOCKET_LWIP
    uint32_t ip4_u32;
    uint16_t port_u16;
    LWIP_BEGIN();
    if (rsrc_obj->socket_state & SocketStateTCP) {
        // The pcb can be gone since the check above (tcp_err_cb).
        if (rsrc_obj->tcp_pcb == NULL) {
            LWIP_END();
            SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
            return make_error_tuple(CLOSED_ATOM, ctx);
        }
        ip4_u32 = ntohl(ip_addr_get_ip4_u32(&rsrc_obj->tcp_pcb->local_ip));
        port_u16 = rsrc_obj->tcp_pcb->local_port;
    } else {
        ip4_u32 = ntohl(ip_addr_get_ip4_u32(&rsrc_obj->udp_pcb->local_ip));
        port_u16 = rsrc_obj->udp_pcb->local_port;
    }
    LWIP_END();
#endif
    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);

    // {ok, #{addr => {a,b,c,d}, port => integer()}}
    if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(2) + term_map_size_in_terms(2) + TUPLE_SIZE(4)) != MEMORY_GC_OK)) {
        AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    } else {
        term address = inet_make_addr4(ip4_u32, &ctx->heap);
        term port_number = term_from_int(port_u16);

        term map = term_alloc_map(2, &ctx->heap);
        term_set_map_assoc(map, 0, ADDR_ATOM, address);
        term_set_map_assoc(map, 1, PORT_ATOM, port_number);
        term return_value = port_create_tuple2(ctx, OK_ATOM, map);

        return return_value;
    }
}

//
// peername
//

static term nif_socket_peername(Context *ctx, int argc, term argv[])
{
    TRACE("nif_socket_peername\n");
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_otp_socket);

    GlobalContext *global = ctx->global;

    struct SocketResource *rsrc_obj;
    if (UNLIKELY(!term_to_otp_socket(argv[0], &rsrc_obj, ctx))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    SMP_RWLOCK_RDLOCK(rsrc_obj->socket_lock);
#if OTP_SOCKET_BSD
    if (rsrc_obj->fd == 0) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EBADF, global), ctx);
    }
#elif OTP_SOCKET_LWIP
    if (socket_lwip_is_closed(rsrc_obj)) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EBADF, global), ctx);
    }
    if (rsrc_obj->socket_state & SocketStateUDP) {
        // TODO: handle "connected" UDP sockets
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EOPNOTSUPP, global), ctx);
    }
    if ((rsrc_obj->socket_state & SocketStateTCPListening) == SocketStateTCPListening) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(ENOTCONN, global), ctx);
    }
#endif

#if OTP_SOCKET_BSD
    struct sockaddr_in addr;
    socklen_t addrlen = sizeof(addr);
    int res = getpeername(rsrc_obj->fd, (struct sockaddr *) &addr, &addrlen);

    if (UNLIKELY(res != 0)) {
        AVM_LOGE(TAG, "Unable to getpeername: fd=%i res=%i.", rsrc_obj->fd, res);
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_errno_tuple(ctx);
    }
    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
    uint32_t ip4_u32 = ntohl(addr.sin_addr.s_addr);
    uint16_t port_u16 = ntohs(addr.sin_port);
#elif OTP_SOCKET_LWIP
    // TODO: support peername for "connected" UDP sockets
    LWIP_BEGIN();
    // The pcb can be gone since the check above (tcp_err_cb).
    if (rsrc_obj->tcp_pcb == NULL) {
        LWIP_END();
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(CLOSED_ATOM, ctx);
    }
    uint32_t ip4_u32 = ntohl(ip_addr_get_ip4_u32(&rsrc_obj->tcp_pcb->remote_ip));
    uint16_t port_u16 = rsrc_obj->tcp_pcb->remote_port;
    LWIP_END();
    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
#endif

    // {ok, #{addr => {a,b,c,d}, port => integer()}}
    if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(2) + term_map_size_in_terms(2) + TUPLE_SIZE(4)) != MEMORY_GC_OK)) {
        AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.\n", __FILE__, __LINE__);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    } else {
        term address = inet_make_addr4(ip4_u32, &ctx->heap);
        term port_number = term_from_int(port_u16);

        term map = term_alloc_map(2, &ctx->heap);
        term_set_map_assoc(map, 0, ADDR_ATOM, address);
        term_set_map_assoc(map, 1, PORT_ATOM, port_number);
        term return_value = port_create_tuple2(ctx, OK_ATOM, map);

        return return_value;
    }
}

//
// bind
//

static term nif_socket_bind(Context *ctx, int argc, term argv[])
{
    TRACE("nif_socket_bind\n");
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_otp_socket);

    GlobalContext *global = ctx->global;

    struct SocketResource *rsrc_obj;
    if (UNLIKELY(!term_to_otp_socket(argv[0], &rsrc_obj, ctx))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    SMP_RWLOCK_RDLOCK(rsrc_obj->socket_lock);
#if OTP_SOCKET_BSD
    TRACE("rsrc_obj->fd=%i\n", (int) rsrc_obj->fd);
    if (rsrc_obj->fd == 0) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EBADF, global), ctx);
    }
#elif OTP_SOCKET_LWIP
    if (socket_lwip_is_closed(rsrc_obj)) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EBADF, global), ctx);
    }
#endif

    term sockaddr = argv[1];

#if OTP_SOCKET_BSD
    struct sockaddr_in serveraddr;
    memset(&serveraddr, 0, sizeof(serveraddr));
    serveraddr.sin_family = AF_INET;
#elif OTP_SOCKET_LWIP
    ip_addr_t ip_addr;
#endif

    uint16_t port_u16 = 0;

    if (globalcontext_is_term_equal_to_atom_string(global, sockaddr, any_atom)) {
#if OTP_SOCKET_BSD
        serveraddr.sin_addr.s_addr = htonl(INADDR_ANY);
#elif OTP_SOCKET_LWIP
        ip_addr_set_any(false, &ip_addr);
#endif
    } else if (globalcontext_is_term_equal_to_atom_string(global, sockaddr, loopback_atom)) {
#if OTP_SOCKET_BSD
        serveraddr.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
#elif OTP_SOCKET_LWIP
        ip_addr_set_loopback(false, &ip_addr);
#endif
    } else if (term_is_map(sockaddr)) {
        term port = interop_kv_get_value_default(sockaddr, port_atom, term_from_int(0), global);
        port_u16 = term_to_int(port);
        term addr = interop_kv_get_value(sockaddr, addr_atom, global);
        if (globalcontext_is_term_equal_to_atom_string(global, addr, any_atom)) {
#if OTP_SOCKET_BSD
            serveraddr.sin_addr.s_addr = htonl(INADDR_ANY);
#elif OTP_SOCKET_LWIP
            ip_addr_set_any(false, &ip_addr);
#endif
        } else if (globalcontext_is_term_equal_to_atom_string(global, addr, loopback_atom)) {
#if OTP_SOCKET_BSD
            serveraddr.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
#elif OTP_SOCKET_LWIP
            ip_addr_set_loopback(false, &ip_addr);
#endif
        } else {
#if OTP_SOCKET_BSD
            serveraddr.sin_addr.s_addr = htonl(inet_addr4_to_uint32(addr));
#elif OTP_SOCKET_LWIP
            ip_addr_set_ip4_u32(&ip_addr, htonl(inet_addr4_to_uint32(addr)));
#endif
        }
    }

#if OTP_SOCKET_BSD
    serveraddr.sin_port = htons(port_u16);
    socklen_t address_len = sizeof(serveraddr);
    int res = bind(rsrc_obj->fd, (struct sockaddr *) &serveraddr, address_len);
    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
    if (UNLIKELY(res != 0)) {
        AVM_LOGE(TAG, "Unable to bind socket: res=%i.", res);
        return make_errno_tuple(ctx);
    } else {
        return OK_ATOM;
    }
#elif OTP_SOCKET_LWIP
    err_t res;
    if (rsrc_obj->socket_state & SocketStateTCP) {
        res = tcp_bind(rsrc_obj->tcp_pcb, &ip_addr, port_u16);
    } else {
        res = udp_bind(rsrc_obj->udp_pcb, &ip_addr, port_u16);
    }
    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
    if (UNLIKELY(res != ERR_OK)) {
        AVM_LOGE(TAG, "Unable to bind socket: res=%i.", res);
        return make_lwip_err_tuple(res, ctx);
    } else {
        return OK_ATOM;
    }
#endif
}

//
// listen
//

static term nif_socket_listen(Context *ctx, int argc, term argv[])
{
    TRACE("nif_socket_listen\n");
    UNUSED(argc);

    GlobalContext *global = ctx->global;

    VALIDATE_VALUE(argv[0], term_is_otp_socket);
    VALIDATE_VALUE(argv[1], term_is_integer);

    struct SocketResource *rsrc_obj;
    if (UNLIKELY(!term_to_otp_socket(argv[0], &rsrc_obj, ctx))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    SMP_RWLOCK_RDLOCK(rsrc_obj->socket_lock);
#if OTP_SOCKET_BSD
    if (rsrc_obj->fd == 0) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EBADF, global), ctx);
    }
#elif OTP_SOCKET_LWIP
    if (socket_lwip_is_closed(rsrc_obj)) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EBADF, global), ctx);
    }
    if (rsrc_obj->socket_state & SocketStateUDP) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EPROTOTYPE, global), ctx);
    }
#endif

    int backlog = term_to_int(argv[1]);

#if OTP_SOCKET_BSD
    int res = listen(rsrc_obj->fd, backlog);
    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
    if (UNLIKELY(res != 0)) {
        AVM_LOGE(TAG, "Unable to listen on socket: res=%i.", res);
        return make_errno_tuple(ctx);
    } else {
        return OK_ATOM;
    }
#elif OTP_SOCKET_LWIP
    uint8_t backlog_u8;
    if (backlog > 255) {
        // POSIX says: "Implementations may impose a limit on backlog and silently reduce the specified value"
        backlog_u8 = 255;
    }
    if (backlog < 0) {
        // POSIX says: "If listen() is called with a backlog argument value that is less than 0, the function behaves as if it had been called with a backlog argument value of 0."
        backlog_u8 = 0;
    } else {
        backlog_u8 = backlog;
    }
    err_t err;
    struct tcp_pcb *new_pcb = tcp_listen_with_backlog_and_err(rsrc_obj->tcp_pcb, backlog_u8, &err);
    if (new_pcb == NULL) {
        return make_lwip_err_tuple(err, ctx);
    }
    // Define accept callback
    tcp_accept(new_pcb, tcp_accept_cb);
    rsrc_obj->tcp_pcb = new_pcb;
    rsrc_obj->socket_state = SocketStateTCPListening;
    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
    return OK_ATOM;
#endif
}

//
// accept
//

#if OTP_SOCKET_LWIP
static term make_accepted_socket_term(Context *ctx, struct SocketResource *conn_rsrc_obj)
{
    if (UNLIKELY(memory_ensure_free(ctx, TERM_BOXED_REFERENCE_RESOURCE_SIZE + TUPLE_SIZE(2) + TERM_BOXED_REFERENCE_SHORT_SIZE) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term obj = term_from_resource(conn_rsrc_obj, &ctx->heap);
    enif_release_resource(conn_rsrc_obj); // decrement refcount after enif_allocate_resource in make_accepted_socket_resource

    term socket_term = term_alloc_tuple(2, &ctx->heap);
    uint64_t ref_ticks = globalcontext_get_ref_ticks(ctx->global);
    conn_rsrc_obj->socket_ref_ticks = ref_ticks;
    term ref = term_from_ref_ticks(ref_ticks, &ctx->heap);
    term_put_tuple_element(socket_term, 0, obj);
    term_put_tuple_element(socket_term, 1, ref);
    return socket_term;
}
#endif

static term nif_socket_accept(Context *ctx, int argc, term argv[])
{
    TRACE("nif_socket_accept\n");
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_otp_socket);

    GlobalContext *global = ctx->global;

    struct SocketResource *rsrc_obj;
    if (UNLIKELY(!term_to_otp_socket(argv[0], &rsrc_obj, ctx))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    SMP_RWLOCK_RDLOCK(rsrc_obj->socket_lock);
#if OTP_SOCKET_BSD
    if (rsrc_obj->fd == 0) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EBADF, global), ctx);
    }
#elif OTP_SOCKET_LWIP
    if (rsrc_obj->socket_state == SocketStateClosed) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EBADF, global), ctx);
    }
    if (rsrc_obj->socket_state & SocketStateUDP) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EOPNOTSUPP, global), ctx);
    }
    // Only listening is allowed
    if ((rsrc_obj->socket_state & SocketStateTCPListening) != SocketStateTCPListening) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EINVAL, global), ctx);
    }
#endif

#if OTP_SOCKET_BSD
    struct sockaddr_in clientaddr;
    socklen_t clientlen = sizeof(clientaddr);
    if (UNLIKELY(fcntl(rsrc_obj->fd, F_SETFL, O_NONBLOCK) != 0)) {
        AVM_LOGE(TAG, "Unable to configure fd=%d to be non blocking.", rsrc_obj->fd);
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_errno_tuple(ctx);
    }
    int fd = accept(rsrc_obj->fd, (struct sockaddr *) &clientaddr, &clientlen);
    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
    if (UNLIKELY(fd == -1 || fd == CLOSED_FD)) {
        int err = errno;
        if (err != EAGAIN) {
            AVM_LOGI(TAG, "Unable to accept on socket %i.  errno=%i", rsrc_obj->fd, (int) err);
        }
        term reason = (err == ECONNABORTED) ? CLOSED_ATOM : posix_errno_to_term(err, global);
        return make_error_tuple(reason, ctx);
    } else {
        if (UNLIKELY(fcntl(fd, F_SETFL, O_NONBLOCK) != 0)) {
            AVM_LOGE(TAG, "Unable to configure fd=%d to be non blocking.", fd);
            close(fd);
            return make_errno_tuple(ctx);
        }
        struct SocketResource *conn_rsrc_obj = enif_alloc_resource(socket_resource_type, sizeof(struct SocketResource));
        conn_rsrc_obj->fd = fd;
        socket_init_state(conn_rsrc_obj);
        conn_rsrc_obj->buf_size = DEFAULT_BUFFER_SIZE;
#ifndef AVM_NO_SMP
        conn_rsrc_obj->socket_lock = smp_rwlock_create();
        if (IS_NULL_PTR(conn_rsrc_obj->socket_lock)) {
            enif_release_resource(conn_rsrc_obj);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
#endif
        if (UNLIKELY(socket_owner_monitor(conn_rsrc_obj, ctx) != 0)) {
            enif_release_resource(conn_rsrc_obj);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        TRACE("nif_socket_accept: Created socket on accept fd=%i\n", rsrc_obj->fd);

        if (UNLIKELY(memory_ensure_free(ctx, TERM_BOXED_REFERENCE_RESOURCE_SIZE) != MEMORY_GC_OK)) {
            AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        term new_resource = term_from_resource(conn_rsrc_obj, &ctx->heap);
        enif_release_resource(conn_rsrc_obj); // decrement refcount after enif_alloc_resource

        size_t requested_size = TUPLE_SIZE(2) + TUPLE_SIZE(2) + TERM_BOXED_REFERENCE_SHORT_SIZE;
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, requested_size, 1, &new_resource, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }

        term socket_term = term_alloc_tuple(2, &ctx->heap);
        uint64_t ref_ticks = globalcontext_get_ref_ticks(global);
        conn_rsrc_obj->socket_ref_ticks = ref_ticks;
        term ref = term_from_ref_ticks(ref_ticks, &ctx->heap);
        term_put_tuple_element(socket_term, 0, new_resource);
        term_put_tuple_element(socket_term, 1, ref);

        term result = term_alloc_tuple(2, &ctx->heap);
        term_put_tuple_element(result, 0, OK_ATOM);
        term_put_tuple_element(result, 1, socket_term);

        return result;
    }
#elif OTP_SOCKET_LWIP
    term result;
    LWIP_BEGIN();
    if (!list_is_empty(&rsrc_obj->received_list)) {
        struct TCPAcceptedItem *first_item = CONTAINER_OF(list_first(&rsrc_obj->received_list), struct TCPAcceptedItem, list_head);
        struct SocketResource *new_resource = make_accepted_socket_resource(first_item->newpcb);
        if (IS_NULL_PTR(new_resource)) {
            AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
            LWIP_END();
            SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        if (UNLIKELY(socket_owner_monitor(new_resource, ctx) != 0)) {
            tcp_backlog_accepted(first_item->newpcb);
            list_remove(&first_item->list_head);
            free(first_item);
            LWIP_END();
            SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
            enif_release_resource(new_resource);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        size_t requested_size = TERM_BOXED_REFERENCE_RESOURCE_SIZE + TUPLE_SIZE(2) + TUPLE_SIZE(2) + TERM_BOXED_REFERENCE_SHORT_SIZE;
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, requested_size, 1, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
            socket_owner_disown(erl_nif_env_from_context(ctx), new_resource);
            tcp_backlog_accepted(first_item->newpcb);
            list_remove(&first_item->list_head);
            free(first_item);
            LWIP_END();
            SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
            enif_release_resource(new_resource);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }

        tcp_backlog_accepted(first_item->newpcb);
        list_remove(&first_item->list_head);
        free(first_item);

        term socket_term = make_accepted_socket_term(ctx, new_resource);
        result = term_alloc_tuple(2, &ctx->heap);
        term_put_tuple_element(result, 0, OK_ATOM);
        term_put_tuple_element(result, 1, socket_term);
    } else {
        // return EAGAIN
        LWIP_END();
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EAGAIN, global), ctx);
    }
    LWIP_END();
    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
    return result;
#endif
}

//
// recv/recvfrom
//
#if OTP_SOCKET_LWIP
static size_t copy_pbuf_data(struct pbuf *src, size_t offset, size_t count, uint8_t *dst)
{
    size_t copied = 0;
    while (count > 0 && src != NULL) {
        if (offset > src->len) {
            offset -= src->len;
            src = src->next;
            continue;
        }
        size_t chunk_count = MIN(count, src->len - offset);
        memcpy(dst, ((const uint8_t *) src->payload) + offset, chunk_count);
        count -= chunk_count;
        copied += chunk_count;
        dst += chunk_count;
        src = src->next;
    }
    return copied;
}
#endif

static ssize_t do_socket_recv(struct SocketResource *rsrc_obj, uint8_t *buf, size_t len, int flags, term *from, Heap *heap)
{
#if OTP_SOCKET_BSD
    //
    // receive data on the socket
    //
    struct sockaddr_in addr;
    socklen_t addrlen = sizeof(addr);
    ssize_t res;
    if (from) {
        struct RefcBinary *rsrc_refc = refc_binary_from_data(rsrc_obj);
        GlobalContext *global = rsrc_refc->resource_type->global;

        res = recvfrom(rsrc_obj->fd, buf, len, flags, (struct sockaddr *) &addr, &addrlen);

        term address = inet_make_addr4(ntohl(addr.sin_addr.s_addr), heap);
        term port_number = term_from_int(ntohs(addr.sin_port));

        term map = term_alloc_map(3, heap);
        term_set_map_assoc(map, 0, ADDR_ATOM, address);
        term_set_map_assoc(map, 1, FAMILY_ATOM, INET_ATOM);
        term_set_map_assoc(map, 2, PORT_ATOM, port_number);
        *from = map;
    } else {
        res = recv(rsrc_obj->fd, buf, len, flags);
    }
    if (res == 0) {
        return SocketClosed;
    }
    if (res < 0) {
        if (errno == EAGAIN || errno == EWOULDBLOCK) {
            return SocketWouldBlock;
        }
        return SocketOtherError;
    }
    return res;
#elif OTP_SOCKET_LWIP
    UNUSED(flags);

    uint32_t ip4_u32;
    uint16_t port_u16;

    size_t remaining = len;
    uint8_t *ptr = buf;
    bool closed = false;
    err_t err = ERR_OK;
    // Use lwIP lock
    LWIP_BEGIN();
    if (rsrc_obj->socket_state & SocketStateTCP) {
        size_t pos = rsrc_obj->pos;
        struct ListHead *item;
        struct ListHead *tmp;
        MUTABLE_LIST_FOR_EACH (item, tmp, &rsrc_obj->received_list) {
            struct TCPReceivedItem *received_item = GET_LIST_ENTRY(item, struct TCPReceivedItem, list_head);
            if (received_item->buf == NULL || received_item->err != ERR_OK) {
                closed = received_item->buf == NULL;
                err = received_item->err;
                break;
            }
            if (pos < received_item->buf->tot_len) {
                size_t copied = copy_pbuf_data(received_item->buf, pos, remaining, ptr);
                ptr += copied;
                remaining -= copied;
                // The pcb is gone after a connection error or a read_write
                // shutdown: there is no window to update.
                if (rsrc_obj->tcp_pcb != NULL) {
                    tcp_recved(rsrc_obj->tcp_pcb, copied);
                }
                if (copied + pos == received_item->buf->tot_len) {
                    // all data was copied.
                    list_remove(item);
                    pbuf_free(received_item->buf);
                    pos = 0;
                } else {
                    pos = pos + copied;
                }
                if (remaining == 0) {
                    break;
                }
            } else {
                pos -= received_item->buf->tot_len;
            }
        }
        rsrc_obj->pos = pos;
        if (from) {
            if (rsrc_obj->tcp_pcb != NULL) {
                ip4_u32 = ntohl(ip_addr_get_ip4_u32(&rsrc_obj->tcp_pcb->remote_ip));
                port_u16 = rsrc_obj->tcp_pcb->remote_port;
            } else {
                // Gone: freed by lwIP after an error, or shut down.
                ip4_u32 = 0;
                port_u16 = 0;
            }
        }
    } else {
        struct UDPReceivedItem *first_item = CONTAINER_OF(list_first(&rsrc_obj->received_list), struct UDPReceivedItem, list_head);
        size_t copied = copy_pbuf_data(first_item->buf, 0, remaining, ptr);
        remaining -= copied;
        if (from) {
            ip4_u32 = first_item->addr;
            port_u16 = first_item->port;
        }
        list_remove(&first_item->list_head);
        pbuf_free(first_item->buf);
        free(first_item);
    }
    LWIP_END();
    if (remaining < len) {
        if (from) {
            struct RefcBinary *rsrc_refc = refc_binary_from_data(rsrc_obj);
            GlobalContext *global = rsrc_refc->resource_type->global;

            term address = inet_make_addr4(ip4_u32, heap);
            term port_number = term_from_int(port_u16);

            term map = term_alloc_map(2, heap);
            term_set_map_assoc(map, 0, ADDR_ATOM, address);
            term_set_map_assoc(map, 1, PORT_ATOM, port_number);

            *from = map;
        }

        return len - remaining;
    }
    if (closed) {
        return SocketClosed;
    }
    return err == ERR_OK ? SocketWouldBlock : SocketOtherError;
#endif
}

ssize_t socket_recv(struct SocketResource *rsrc_obj, uint8_t *buf, size_t len, int flags, term *from, Heap *heap)
{
    ssize_t result = do_socket_recv(rsrc_obj, buf, len, flags, from, heap);
    return result;
}

#if OTP_SOCKET_BSD
static term nif_socket_recv_with_peek(Context *ctx, term resource_term, struct SocketResource *rsrc_obj, size_t len, bool is_recvfrom)
{
    TRACE("nif_socket_recv_with_peek\n");

    GlobalContext *global = ctx->global;

    int flags = MSG_WAITALL;
    ssize_t res = recvfrom(rsrc_obj->fd, NULL, rsrc_obj->buf_size, MSG_PEEK | flags, NULL, NULL);
    TRACE("%li bytes available.\n", (long int) res);
    if (res < 0) {
        if (errno == EAGAIN) {
            return make_error_tuple(TIMEOUT_ATOM, ctx);
        } else if (errno == ECONNRESET) {
            TRACE("Peer closed connection.\n");
            return make_error_tuple(CLOSED_ATOM, ctx);
        }
        AVM_LOGI(TAG, "Unable to receive data on fd %i.  errno=%i", rsrc_obj->fd, errno);
        return make_errno_tuple(ctx);
    } else if (res == 0) {
        TRACE("Peer closed socket %i.\n", rsrc_obj->fd);
        return make_error_tuple(CLOSED_ATOM, ctx);
    } else {
        // user-supplied len has higher precedence than the default buffer size, but we also
        // want the configured default buffer size to be a lower bound on anything we peek
        ssize_t buffer_size = MIN(len == 0 ? (ssize_t) rsrc_obj->buf_size : (ssize_t) len, res);

        // {ok, Data :: binary()}
        // {ok, {Source :: #{addr => Address :: {0..255, 0..255, 0..255, 0..255}, family => inet, port => Port :: non_neg_integer()}, Data :: binary()}}
        size_t ensure_packet_avail = term_binary_data_size_in_terms(buffer_size) + BINARY_HEADER_SIZE;
        size_t requested_size = TUPLE_SIZE(2) + ensure_packet_avail + (is_recvfrom ? (TUPLE_SIZE(2) + INET_ADDR4_TUPLE_SIZE + TERM_MAP_SIZE(3)) : 0);

        // Because resource is locked, we must ensure it's not garbage collected
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, requested_size, 1, &resource_term, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.\n", __FILE__, __LINE__);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }

        term data = term_create_uninitialized_binary(buffer_size, &ctx->heap, global);
        uint8_t *buffer = (uint8_t *) term_binary_data(data);

        //
        // receive data on the socket
        //
        term map = term_invalid_term();
        res = socket_recv(rsrc_obj, buffer, buffer_size, flags, is_recvfrom ? &map : NULL, &ctx->heap);

        if (UNLIKELY(res < 0)) {
            AVM_LOGI(TAG, "Unable to receive data on fd %i.  errno=%i", rsrc_obj->fd, errno);
            return make_errno_tuple(ctx);
        }

        TRACE("otp_socket.recv_handler: received data on fd: %i available=%lu, read=%lu\n", rsrc_obj->fd, (unsigned long) res, (unsigned long) buffer_size);

        term payload;
        if (is_recvfrom) {
            term tuple = port_heap_create_tuple2(&ctx->heap, map, data);
            payload = port_heap_create_ok_tuple(&ctx->heap, tuple);
        } else {
            payload = port_heap_create_ok_tuple(&ctx->heap, data);
        }

        return payload;
    }
}

static term nif_socket_recv_without_peek(Context *ctx, term resource_term, struct SocketResource *rsrc_obj, size_t len, bool is_recvfrom)
{
    TRACE("nif_socket_recv_without_peek\n");

    GlobalContext *global = ctx->global;

    size_t buffer_size = len == 0 ? rsrc_obj->buf_size : len;
    uint8_t *buffer = (uint8_t *) malloc(buffer_size);

    if (IS_NULL_PTR(buffer)) {
        AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);

    } else {
        term roots[2];
        roots[0] = resource_term;
        roots[1] = term_invalid_term();
        if (is_recvfrom) {
            // Because resource is locked, we must ensure it's not garbage collected
            if (UNLIKELY(memory_ensure_free_with_roots(ctx, INET_ADDR4_TUPLE_SIZE + TERM_MAP_SIZE(3), 1, roots, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                free(buffer);
                AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
        }

        ssize_t res = socket_recv(rsrc_obj, buffer, buffer_size, 0, is_recvfrom ? &roots[1] : NULL, &ctx->heap);

        if (res < 0) {
            int err = errno;
            free(buffer);
            if (err == ECONNRESET) {
                TRACE("Peer closed connection.\n");
                return make_error_tuple(CLOSED_ATOM, ctx);
            } else if (err == EAGAIN) {
                return make_error_tuple(TIMEOUT_ATOM, ctx);
            } else {
                TRACE("Unable to read data on socket %i.  errno=%i\n", rsrc_obj->fd, errno);
            }

            return make_errno_tuple(ctx);
        }

        if (res == 0) {
            TRACE("Peer closed socket %i.\n", rsrc_obj->fd);
            free(buffer);
            return make_error_tuple(CLOSED_ATOM, ctx);
        }

        size_t len = (size_t) res;
        TRACE("otp_socket.recv_handler: received data on fd: %i len=%lu\n", rsrc_obj->fd, (unsigned long) len);

        // {ok, Data :: binary()}
        // {ok, {Source :: #{addr => Address :: {0..255, 0..255, 0..255, 0..255}, family => inet, port => Port :: non_neg_integer()}, Data :: binary()}}
        size_t ensure_packet_avail = term_binary_data_size_in_terms(len) + BINARY_HEADER_SIZE;
        size_t requested_size = TUPLE_SIZE(2) + ensure_packet_avail + (is_recvfrom ? TUPLE_SIZE(2) : 0);

        // Because resource is locked, we must ensure it's not garbage collected
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, requested_size, is_recvfrom ? 2 : 1, roots, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            free(buffer);
            AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }

        term data = term_from_literal_binary(buffer, len, &ctx->heap, global);

        term payload;
        if (is_recvfrom) {
            term tuple = port_heap_create_tuple2(&ctx->heap, roots[1], data);
            payload = port_heap_create_ok_tuple(&ctx->heap, tuple);
        } else {
            payload = port_heap_create_ok_tuple(&ctx->heap, data);
        }

        free(buffer);
        return payload;
    }
}

#elif OTP_SOCKET_LWIP

static term nif_socket_recv_lwip(Context *ctx, term resource_term, struct SocketResource *rsrc_obj, size_t len, bool is_recvfrom)
{
    TRACE("nif_socket_recv_lwip\n");

    GlobalContext *global = ctx->global;

    size_t buffer_size = 0;
    bool closed = false;
    err_t err = ERR_OK;
    // Use lwIP lock
    LWIP_BEGIN();
    if (rsrc_obj->socket_state & SocketStateTCP) {
        // TCP: we return up to len bytes or all available (if len == 0)
        struct ListHead *item;
        LIST_FOR_EACH (item, &rsrc_obj->received_list) {
            struct TCPReceivedItem *received_item = GET_LIST_ENTRY(item, struct TCPReceivedItem, list_head);
            if (received_item->buf == NULL || received_item->err != ERR_OK) {
                closed = received_item->buf == NULL;
                err = received_item->err;
                break;
            } else {
                buffer_size += received_item->buf->tot_len;
                if (len > 0 && buffer_size >= len) {
                    buffer_size = len;
                    break;
                }
            }
        }
    } else {
        // UDP: we return the first message and truncate it to len if len != 0
        if (!list_is_empty(&rsrc_obj->received_list)) {
            struct UDPReceivedItem *first_item = CONTAINER_OF(list_first(&rsrc_obj->received_list), struct UDPReceivedItem, list_head);
            buffer_size = first_item->buf->tot_len;
            if (len > 0 && buffer_size > len) {
                buffer_size = len;
            }
        }
    }
    LWIP_END();

    // If we have no data, return EAGAIN or closed or the error.
    if (buffer_size == 0) {
        if (closed) {
            return make_error_tuple(CLOSED_ATOM, ctx);
        }
        if (err != ERR_OK) {
            return make_error_tuple(term_from_int(err), ctx);
        }
        return make_error_tuple(posix_errno_to_term(EAGAIN, global), ctx);
    }

    size_t ensure_packet_avail = term_binary_heap_size(buffer_size);
    size_t requested_size = TERM_BOXED_REFERENCE_SHORT_SIZE + 2 * TUPLE_SIZE(2) + ensure_packet_avail + (is_recvfrom ? (TUPLE_SIZE(2) + INET_ADDR4_TUPLE_SIZE + TERM_MAP_SIZE(2)) : 0);
    // Because resource is locked, we must ensure it's not garbage collected
    if (UNLIKELY(memory_ensure_free_with_roots(ctx, requested_size, 1, &resource_term, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.\n", __FILE__, __LINE__);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    term data = term_create_uninitialized_binary(buffer_size, &ctx->heap, global);
    uint8_t *ptr = (uint8_t *) term_binary_data(data);
    size_t remaining = buffer_size;

    term map = term_invalid_term();

    ssize_t result = socket_recv(rsrc_obj, ptr, remaining, 0, is_recvfrom ? &map : NULL, &ctx->heap);
    UNUSED(result);

    term payload;

    if (is_recvfrom) {
        term tuple = port_heap_create_tuple2(&ctx->heap, map, data);
        payload = port_heap_create_ok_tuple(&ctx->heap, tuple);
    } else {
        payload = port_heap_create_ok_tuple(&ctx->heap, data);
    }

    return payload;
}
#endif

static term nif_socket_recv_internal(Context *ctx, term argv[], bool is_recvfrom)
{
    VALIDATE_VALUE(argv[0], term_is_otp_socket);
    VALIDATE_VALUE(argv[1], term_is_integer);
    avm_int_t len = term_to_int(argv[1]);
    // We raise badarg but return error tuples for POSIX errors
    if (UNLIKELY(len < 0)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    struct SocketResource *rsrc_obj;
    if (UNLIKELY(!term_to_otp_socket(argv[0], &rsrc_obj, ctx))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    SMP_RWLOCK_RDLOCK(rsrc_obj->socket_lock);
#if OTP_SOCKET_BSD
    if (rsrc_obj->fd == 0) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EBADF, ctx->global), ctx);
    }
#elif OTP_SOCKET_LWIP
    if (rsrc_obj->socket_state == SocketStateClosed) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EBADF, ctx->global), ctx);
    }
    if (rsrc_obj->socket_state & SocketStateListening) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EOPNOTSUPP, ctx->global), ctx);
    }
#endif

    term result;
#if OTP_SOCKET_BSD
    if (otp_socket_platform_supports_peek()) {
        result = nif_socket_recv_with_peek(ctx, argv[0], rsrc_obj, len, is_recvfrom);
    } else {
        result = nif_socket_recv_without_peek(ctx, argv[0], rsrc_obj, len, is_recvfrom);
    }
#elif OTP_SOCKET_LWIP
    result = nif_socket_recv_lwip(ctx, argv[0], rsrc_obj, len, is_recvfrom);
#endif
    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
    return result;
}

static term nif_socket_recv(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    TRACE("nif_socket_recv\n");
    return nif_socket_recv_internal(ctx, argv, false);
}

static term nif_socket_recvfrom(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    TRACE("nif_socket_recvfrom\n");
    return nif_socket_recv_internal(ctx, argv, true);
}

//
// send/sendto
//
// Sends buf on the socket and returns the number of bytes accepted by the
// stack, or a negative SocketErrors value. For SocketOtherError, error_code
// is set to the errno (BSD sockets) or to the lwIP error.
static ssize_t do_socket_send(struct SocketResource *rsrc_obj, const uint8_t *buf, size_t len, term dest, int *error_code)
{
    ssize_t sent_data = -1;
#if OTP_SOCKET_BSD
    if (!term_is_invalid_term(dest)) {
        struct RefcBinary *rsrc_refc = refc_binary_from_data(rsrc_obj);
        GlobalContext *global = rsrc_refc->resource_type->global;

        struct sockaddr_in destaddr;
        memset(&destaddr, 0, sizeof(destaddr));
        destaddr.sin_family = AF_INET;

        term port = interop_kv_get_value_default(dest, port_atom, term_from_int(0), global);
        destaddr.sin_port = htons(term_to_int(port));
        term addr = interop_kv_get_value(dest, addr_atom, global);
        if (globalcontext_is_term_equal_to_atom_string(global, addr, loopback_atom)) {
            destaddr.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
        } else {
            destaddr.sin_addr.s_addr = htonl(inet_addr4_to_uint32(addr));
        }

        sent_data = sendto(rsrc_obj->fd, buf, len, 0, (struct sockaddr *) &destaddr, sizeof(destaddr));

    } else {
        sent_data = send(rsrc_obj->fd, buf, len, 0);
    }
    if (sent_data < 0) {
        int err = errno;
        if (err == EAGAIN || err == EWOULDBLOCK) {
            return SocketWouldBlock;
        }
        if (err == EBADF || err == ECONNRESET) {
            return SocketClosed;
        }
        *error_code = err;
        return SocketOtherError;
    }
    return sent_data;
#elif OTP_SOCKET_LWIP
    err_t err;
    ip_addr_t ip_addr;
    uint16_t port_u16;
    if (!term_is_invalid_term(dest)) {
        struct RefcBinary *rsrc_refc = refc_binary_from_data(rsrc_obj);
        GlobalContext *global = rsrc_refc->resource_type->global;

        term port_term = interop_kv_get_value_default(dest, port_atom, term_from_int(0), global);
        avm_int_t port_number = term_to_int(port_term);
        if (port_number < 0 || port_number > 65535) {
            *error_code = ERR_VAL;
            return SocketOtherError;
        }
        port_u16 = (uint16_t) port_number;
        term addr = interop_kv_get_value(dest, addr_atom, global);
        if (globalcontext_is_term_equal_to_atom_string(global, addr, loopback_atom)) {
            ip_addr_set_loopback(false, &ip_addr);
        } else {
            ip_addr_set_ip4_u32(&ip_addr, htonl(inet_addr4_to_uint32(addr)));
        }
    }

    LWIP_BEGIN();
    if (rsrc_obj->socket_state & SocketStateUDP) {
        struct pbuf *p = pbuf_alloc(PBUF_TRANSPORT, len, PBUF_RAM);
        uint8_t *bytes = (uint8_t *) p->payload;
        memcpy(bytes, buf, len);
        if (!term_is_invalid_term(dest)) {
            err = udp_sendto(rsrc_obj->udp_pcb, p, &ip_addr, port_u16);
        } else {
            err = udp_send(rsrc_obj->udp_pcb, p);
        }
        if (err == ERR_OK) {
            sent_data = len;
        }
        pbuf_free(p);
    } else if (rsrc_obj->tcp_pcb == NULL) {
        // Gone: freed by lwIP after an error, or closed by a read_write
        // shutdown.
        LWIP_END();
        return SocketClosed;
    } else {
        // If the socket is connection-mode, dest_addr shall be ignored.
        // Because we are copying, we cannot really send tcp_sndbuf(rsrc_obj->tcp_pcb) at once.
        // tcp_write fails with ERR_MEM when the data exceeds the send buffer, so
        // cap the write at the available space, consistently with
        // lwip_tcp_can_send: a partial write is returned as {ok, Rest}.
        size_t buflen = MIN(len, TCP_MSS);
        if (len > 0) {
            size_t sndbuf = tcp_sndbuf(rsrc_obj->tcp_pcb);
            if (sndbuf == 0) {
                LWIP_END();
                return SocketWouldBlock;
            }
            buflen = MIN(buflen, sndbuf);
        }
        int flags = TCP_WRITE_FLAG_COPY;
        if (buflen < len) {
            flags |= TCP_WRITE_FLAG_MORE;
        }
        err = tcp_write(rsrc_obj->tcp_pcb, buf, buflen, flags);
        if (err == ERR_MEM) {
            // Transient, the caller can retry: the send buffer or queue is
            // full, or lwIP is out of memory (pbuf, segment) although the
            // buffer has room. In the latter case, a write select is not
            // answered right away, but when lwIP calls the sent or poll
            // callback, see nif_socket_select.
            rsrc_obj->tcp_write_mem_err = lwip_tcp_can_send(rsrc_obj);
            LWIP_END();
            return SocketWouldBlock;
        }
        if (err == ERR_OK) {
            rsrc_obj->tcp_write_mem_err = false;
            err = tcp_output(rsrc_obj->tcp_pcb);
            if (err == ERR_OK) {
                sent_data = buflen;
            }
        }
    }
    LWIP_END();
    if (err == ERR_CLSD) {
        return SocketClosed;
    }
    if (err != ERR_OK) {
        *error_code = err;
        return SocketOtherError;
    }
    return sent_data;
#endif
}

ssize_t socket_send(struct SocketResource *rsrc_obj, const uint8_t *buf, size_t len, term dest)
{
    int error_code = 0;
    SMP_RWLOCK_RDLOCK(rsrc_obj->socket_lock);
    ssize_t result = do_socket_send(rsrc_obj, buf, len, dest, &error_code);
    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
    return result;
}

static term nif_socket_send_internal(Context *ctx, int argc, term argv[], bool is_sendto)
{
    TRACE("nif_socket_send_internal\n");
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_otp_socket);
    VALIDATE_VALUE(argv[1], term_is_binary);

    GlobalContext *global = ctx->global;

    struct SocketResource *rsrc_obj;
    if (UNLIKELY(!term_to_otp_socket(argv[0], &rsrc_obj, ctx))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    SMP_RWLOCK_RDLOCK(rsrc_obj->socket_lock);
    // As in OTP, sending on a socket that was closed is reported as closed,
    // like sending on a connection closed by the peer.
#if OTP_SOCKET_BSD
    if (rsrc_obj->fd == 0) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(CLOSED_ATOM, ctx);
    }
#elif OTP_SOCKET_LWIP
    if (rsrc_obj->socket_state == SocketStateClosed) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(CLOSED_ATOM, ctx);
    }
    if (rsrc_obj->socket_state & SocketStateListening) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EOPNOTSUPP, global), ctx);
    }
#endif

    term data = argv[1];
    term dest = term_invalid_term();
    if (is_sendto) {
        dest = argv[2];
    }

    const uint8_t *buf = (const uint8_t *) term_binary_data(data);
    size_t len = term_binary_size(data);

    int error_code = 0;
    ssize_t sent_data = do_socket_send(rsrc_obj, buf, len, dest, &error_code);
    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);

    // {ok, RestData} | {error, Reason}

    // Transient send backpressure (lwIP ERR_MEM / BSD EAGAIN|EWOULDBLOCK) is
    // reported as {error, eagain} so callers can retry rather than mistaking it
    // for a closed connection.
    if (sent_data == SocketWouldBlock) {
        return make_error_tuple(posix_errno_to_term(EAGAIN, global), ctx);
    }

    size_t rest_len = len - sent_data;
    if (rest_len == 0) {
        return OK_ATOM;
    } else if (sent_data > 0) {

        size_t requested_size = term_sub_binary_heap_size(data, rest_len);
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2) + requested_size, 1, &data, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }

        term rest = term_maybe_create_sub_binary(data, sent_data, rest_len, &ctx->heap, global);
        return port_create_tuple2(ctx, OK_ATOM, rest);

    } else if (sent_data == 0) {
        // do_socket_send only returns 0 for a closed connection (SocketClosed:
        // lwIP ERR_CLSD, BSD EBADF|ECONNRESET); an empty payload already
        // returned ok above via the rest_len == 0 check. Report it as such.
        return make_error_tuple(CLOSED_ATOM, ctx);
    } else {
        // SocketOtherError: report the actual error, as in OTP. A transient
        // condition (e.g. ENOBUFS, EINTR) is not a closed connection.
        TRACE("Unable to send data: res=%zi error=%i.\n", sent_data, error_code);
#if OTP_SOCKET_BSD
        return make_error_tuple(posix_errno_to_term(error_code, global), ctx);
#elif OTP_SOCKET_LWIP
        return make_lwip_err_tuple((err_t) error_code, ctx);
#endif
    }
}

static term nif_socket_send(Context *ctx, int argc, term argv[])
{
    TRACE("nif_socket_send\n");
    return nif_socket_send_internal(ctx, argc, argv, false);
}

static term nif_socket_sendto(Context *ctx, int argc, term argv[])
{
    TRACE("nif_socket_sendto\n");
    return nif_socket_send_internal(ctx, argc, argv, true);
}

//
// connect
//

#if OTP_SOCKET_LWIP
static void trap_answer_ok(struct LWIPEvent *event)
{
    Context *target_ctx = globalcontext_get_process_lock(event->trap_answer_ok.global, event->trap_answer_ok.target_pid);
    if (target_ctx) {
        mailbox_send_term_signal(target_ctx, TrapAnswerSignal, OK_ATOM);
        globalcontext_get_process_unlock(event->trap_answer_ok.global, target_ctx);
    }
}

static void trap_answer_closed(struct LWIPEvent *event)
{
    BEGIN_WITH_STACK_HEAP(TUPLE_SIZE(2), heap);
    {
        term result = term_alloc_tuple(2, &heap);
        term_put_tuple_element(result, 0, ERROR_ATOM);
        // TODO: We may want to interpret err
        term_put_tuple_element(result, 1, CLOSED_ATOM);
        Context *target_ctx = globalcontext_get_process_lock(event->trap_answer_closed.global, event->trap_answer_closed.target_pid);
        if (target_ctx) {
            mailbox_send_term_signal(target_ctx, TrapAnswerSignal, result);
            globalcontext_get_process_unlock(event->trap_answer_closed.global, target_ctx);
        }
    }
    END_WITH_STACK_HEAP(heap, event->trap_answer_closed.global);
}

static err_t tcp_connected_cb(void *arg, struct tcp_pcb *tpcb, err_t err)
{
    UNUSED(tpcb);

    struct SocketResource *rsrc_obj = (struct SocketResource *) arg;
    struct RefcBinary *rsrc_refc = refc_binary_from_data(rsrc_obj);
    GlobalContext *global = rsrc_refc->resource_type->global;
    // The process waiting for the connect to complete is trapped on the write slot.
    int32_t target_pid = rsrc_obj->write_select.process_id;
    rsrc_obj->write_select.process_id = INVALID_PROCESS_ID;
    rsrc_obj->socket_state = SocketStateTCPConnected;
    if (target_pid != INVALID_PROCESS_ID) {
        if (err == ERR_OK) {
            struct LWIPEvent event;
            event.handler = trap_answer_ok;
            event.trap_answer_ok.global = global;
            event.trap_answer_ok.target_pid = target_pid;
            otp_socket_lwip_enqueue(&event);
        } else {
            struct LWIPEvent event;
            event.handler = trap_answer_closed;
            event.trap_answer_closed.global = global;
            event.trap_answer_closed.target_pid = target_pid;
            otp_socket_lwip_enqueue(&event);
        }
    } // else: sender died
    return ERR_OK;
}

static void tcp_err_cb(void *arg, err_t err)
{
    UNUSED(err);

    struct SocketResource *rsrc_obj = (struct SocketResource *) arg;
    if (UNLIKELY(rsrc_obj == NULL)) {
        // Socket was closed.
        return;
    }
    struct RefcBinary *rsrc_refc = refc_binary_from_data(rsrc_obj);
    GlobalContext *global = rsrc_refc->resource_type->global;
    // lwIP has freed the pcb when it calls this callback.
    rsrc_obj->tcp_pcb = NULL;
    // Only a process trapped waiting for a connect is answered here: once
    // connected the write slot belongs to a process selecting for write, which
    // is not trapped but notified by tcp_err_handler.
    int32_t target_pid = INVALID_PROCESS_ID;
    if (rsrc_obj->socket_state == SocketStateTCPNew) {
        target_pid = rsrc_obj->write_select.process_id;
        rsrc_obj->write_select.process_id = INVALID_PROCESS_ID;
    }
    // Keep the selecting flags for tcp_err_handler.
    rsrc_obj->socket_state = SocketStateTCPConnected | (rsrc_obj->socket_state & (SocketStateSelectingRead | SocketStateSelectingWrite));
    if (target_pid != INVALID_PROCESS_ID) {
        struct LWIPEvent event;
        event.handler = trap_answer_closed;
        event.trap_answer_closed.global = global;
        event.trap_answer_closed.target_pid = target_pid;
        otp_socket_lwip_enqueue(&event);
    } // else: sender died
    // Make the socket closed for its users, in task context.
    struct LWIPEvent event;
    event.handler = tcp_err_handler;
    event.tcp_err.rsrc_obj = rsrc_obj;
    otp_socket_lwip_enqueue(&event);
}
#endif

static term nif_socket_connect(Context *ctx, int argc, term argv[])
{
    TRACE("nif_socket_connect\n");
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_otp_socket);
    VALIDATE_VALUE(argv[1], term_is_map);

    GlobalContext *global = ctx->global;

    struct SocketResource *rsrc_obj;
    if (UNLIKELY(!term_to_otp_socket(argv[0], &rsrc_obj, ctx))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    SMP_RWLOCK_RDLOCK(rsrc_obj->socket_lock);
    term sockaddr = argv[1];
    term port = interop_kv_get_value_default(sockaddr, port_atom, term_from_int(0), global);
    term addr = interop_kv_get_value(sockaddr, addr_atom, global);
    if (term_is_invalid_term(addr)) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        RAISE_ERROR(BADARG_ATOM);
    }
    avm_int_t port_number = term_to_int(port);
    if (port_number < 0 || port_number > 65535) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        RAISE_ERROR(BADARG_ATOM);
    }

#if OTP_SOCKET_BSD
    if (rsrc_obj->fd == 0) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EBADF, global), ctx);
    }
#elif OTP_SOCKET_LWIP
    if (socket_lwip_is_closed(rsrc_obj)) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EBADF, global), ctx);
    }
    if (((rsrc_obj->socket_state & SocketStateTCPListening) == SocketStateTCPListening)
        || ((rsrc_obj->socket_state & SocketStateTCPConnected) == SocketStateTCPConnected)) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EOPNOTSUPP, global), ctx);
    }
#endif

#if OTP_SOCKET_BSD
    struct sockaddr_in address;
    memset(&address, 0, sizeof(struct sockaddr_in));
    address.sin_family = AF_INET;

    address.sin_port = htons(port_number);

    if (globalcontext_is_term_equal_to_atom_string(global, addr, loopback_atom)) {
        address.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
    } else {
        // TODO more validation on addr tuple
        address.sin_addr.s_addr = htonl(inet_addr4_to_uint32(addr));
    }

    // The fd is non-blocking since nif_socket_open: a peer that never
    // answers gives EINPROGRESS, and socket:connect/2 waits for the socket to
    // become writable (wait_write/2), then reads the outcome
    // (nif_connect_result/1).
    socklen_t addr_len = sizeof(struct sockaddr_in);
    int res = connect(rsrc_obj->fd, (const struct sockaddr *) &address, addr_len);
    if (res == -1) {
        int err = errno;
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        if (err == EINPROGRESS) {
            return UNDEFINED_ATOM;
        }
        return make_error_tuple(posix_errno_to_term(err, global), ctx);
    } else if (res == 0) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return OK_ATOM;
    } else {
        // won't happen according to connect(2)
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return UNDEFINED_ATOM;
    }
#elif OTP_SOCKET_LWIP
    ip_addr_t ip_addr;
    ip_addr_set_ip4_u32(&ip_addr, htonl(inet_addr4_to_uint32(addr)));
    err_t err;
    LWIP_BEGIN();
    if (rsrc_obj->socket_state & SocketStateUDP) {
        err = udp_connect(rsrc_obj->udp_pcb, &ip_addr, port_number);
    } else {
        err = tcp_connect(rsrc_obj->tcp_pcb, &ip_addr, port_number, tcp_connected_cb);
    }
    LWIP_END();

    if (UNLIKELY(err != ERR_OK)) {
        if (err == ERR_USE || err == ERR_RTE) {
            return make_error_tuple(CLOSED_ATOM, ctx);
        }
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    if (rsrc_obj->socket_state & SocketStateUDP) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return OK_ATOM;
    } else {
        rsrc_obj->write_select.process_id = ctx->process_id;
        // Trap caller waiting for completion
        context_update_flags(ctx, ~NoFlags, Trap);
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return term_invalid_term();
    }
#endif
}

#if OTP_SOCKET_BSD
// The outcome of a connect that was in progress, once the socket is writable.
static term nif_socket_connect_result(Context *ctx, int argc, term argv[])
{
    TRACE("nif_socket_connect_result\n");
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_otp_socket);

    struct SocketResource *rsrc_obj;
    if (UNLIKELY(!term_to_otp_socket(argv[0], &rsrc_obj, ctx))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    SMP_RWLOCK_RDLOCK(rsrc_obj->socket_lock);
    if (rsrc_obj->fd == CLOSED_FD) {
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(CLOSED_ATOM, ctx);
    }
    int err = 0;
    socklen_t len = sizeof(err);
    int res = getsockopt(rsrc_obj->fd, SOL_SOCKET, SO_ERROR, &err, &len);
    int getsockopt_errno = errno;
    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
    if (UNLIKELY(res != 0)) {
        return make_error_tuple(posix_errno_to_term(getsockopt_errno, ctx->global), ctx);
    }
    if (err != 0) {
        return make_error_tuple(posix_errno_to_term(err, ctx->global), ctx);
    }
    return OK_ATOM;
}
#endif

//
// shutdown
//

static term nif_socket_shutdown(Context *ctx, int argc, term argv[])
{
    TRACE("nif_socket_shutdown\n");
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_otp_socket);
    VALIDATE_VALUE(argv[1], term_is_atom);

    GlobalContext *global = ctx->global;

    struct SocketResource *rsrc_obj;
    if (UNLIKELY(!term_to_otp_socket(argv[0], &rsrc_obj, ctx))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    SMP_RWLOCK_RDLOCK(rsrc_obj->socket_lock);
    int how;
    int val = interop_atom_term_select_int(otp_socket_shutdown_direction_table, argv[1], global);
    switch (val) {

        case OtpSocketReadShutdownDirection:
            how = SHUT_RD;
            break;

        case OtpSocketWriteShutdownDirection:
            how = SHUT_WR;
            break;

        case OtpSocketReadWriteShutdownDirection:
            how = SHUT_RDWR;
            break;

        default:
            SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
            RAISE_ERROR(BADARG_ATOM);
    }

#if OTP_SOCKET_BSD
    if (rsrc_obj->fd == 0) {
#elif OTP_SOCKET_LWIP
    if (socket_lwip_is_closed(rsrc_obj)) {
#endif
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_error_tuple(posix_errno_to_term(EBADF, global), ctx);
    }

    term result = OK_ATOM;

#if OTP_SOCKET_BSD
    int res = shutdown(rsrc_obj->fd, how);
    if (res < 0) {
        AVM_LOGE(TAG, "Unable to shut down socket: res=%i errno=%i", res, errno);
        SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
        return make_errno_tuple(ctx);
    }
#elif OTP_SOCKET_LWIP
    int32_t read_process_id = INVALID_PROCESS_ID;
    int32_t write_process_id = INVALID_PROCESS_ID;
    LWIP_BEGIN();
    if (rsrc_obj->socket_state & SocketStateTCP) {
        if ((rsrc_obj->socket_state & SocketStateConnected) == 0 || rsrc_obj->tcp_pcb == NULL) {
            // Not connected (yet), listening, or gone: as on BSD sockets.
            LWIP_END();
            SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
            return make_error_tuple(posix_errno_to_term(ENOTCONN, global), ctx);
        }
        struct tcp_pcb *pcb = rsrc_obj->tcp_pcb;
        if (how == SHUT_RDWR) {
            // tcp_shutdown(pcb, 1, 1) is tcp_close: depending on the state,
            // lwIP frees the pcb right away (e.g. with unread data, sending a
            // reset) or keeps it (e.g. in FIN_WAIT) with its callbacks
            // running. Either way it is no longer ours: detach the callbacks
            // and forget it first, which also makes recv return closed and
            // wakes up the processes selecting on the socket. Should the
            // close fail with ERR_MEM, lwIP completes it later by itself.
            socket_tcp_detach_callbacks(pcb, rsrc_obj->socket_state);
            socket_tcp_pcb_gone(rsrc_obj, &read_process_id, &write_process_id);
        }
        err_t res = tcp_shutdown(pcb, how != SHUT_WR, how != SHUT_RD);
        if (res != ERR_OK) {
            AVM_LOGE(TAG, "Unable to shut down socket: res=%i", res);
            result = make_lwip_err_tuple(res, ctx);
        }
    }
    LWIP_END();
    if (read_process_id != INVALID_PROCESS_ID) {
        select_event_send_notification_from_handler(rsrc_obj, read_process_id, ERL_NIF_SELECT_READ);
    }
    if (write_process_id != INVALID_PROCESS_ID) {
        select_event_send_notification_from_handler(rsrc_obj, write_process_id, ERL_NIF_SELECT_WRITE);
    }
#endif
    SMP_RWLOCK_UNLOCK(rsrc_obj->socket_lock);
    return result;
}

//
// Nifs
//

static const struct Nif socket_open_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_open
};
static const struct Nif socket_close_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_close
};
static const struct Nif socket_select_stop_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_select_stop
};
static const struct Nif socket_select_read_stop_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_select_read_stop
};
static const struct Nif socket_select_write_stop_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_select_write_stop
};
static const struct Nif socket_getopt_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_getopt
};
static const struct Nif socket_setopt_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_setopt
};
static const struct Nif socket_bind_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_bind
};
static const struct Nif socket_listen_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_listen
};
static const struct Nif socket_sockname_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_sockname
};
static const struct Nif socket_peername_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_peername
};
static const struct Nif socket_select_read_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_select_read
};
static const struct Nif socket_select_write_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_select_write
};
static const struct Nif socket_accept_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_accept
};
static const struct Nif socket_recv_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_recv
};
static const struct Nif socket_recvfrom_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_recvfrom
};
static const struct Nif socket_send_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_send
};
static const struct Nif socket_sendto_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_sendto
};
static const struct Nif socket_connect_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_connect
};
#if OTP_SOCKET_BSD
static const struct Nif socket_connect_result_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_connect_result
};
#endif
static const struct Nif socket_shutdown_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_socket_shutdown
};

const struct Nif *otp_socket_nif_get_nif(const char *nifname)
{
    if (strncmp("socket:", nifname, 7) == 0) {
        const char *rest = nifname + 7;

        if (strcmp("open/3", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_open_nif;
        }
        if (strcmp("close/1", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_close_nif;
        }
        if (strcmp("nif_select_stop/1", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_select_stop_nif;
        }
        if (strcmp("nif_select_read_stop/1", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_select_read_stop_nif;
        }
        if (strcmp("nif_select_write_stop/1", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_select_write_stop_nif;
        }
        if (strcmp("getopt/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_getopt_nif;
        }
        if (strcmp("setopt/3", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_setopt_nif;
        }
        if (strcmp("bind/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_bind_nif;
        }
        if (strcmp("listen/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_listen_nif;
        }
        if (strcmp("sockname/1", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_sockname_nif;
        }
        if (strcmp("peername/1", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_peername_nif;
        }
        if (strcmp("nif_select_read/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_select_read_nif;
        }
        if (strcmp("nif_select_write/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_select_write_nif;
        }
        if (strcmp("nif_accept/1", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_accept_nif;
        }
        if (strcmp("nif_recv/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_recv_nif;
        }
        if (strcmp("nif_recvfrom/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_recvfrom_nif;
        }
        if (strcmp("nif_send/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_send_nif;
        }
        if (strcmp("nif_sendto/3", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_sendto_nif;
        }
        if (strcmp("nif_connect/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_connect_nif;
        }
#if OTP_SOCKET_BSD
        if (strcmp("nif_connect_result/1", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_connect_result_nif;
        }
#endif
        if (strcmp("shutdown/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &socket_shutdown_nif;
        }
    }
    return NULL;
}
