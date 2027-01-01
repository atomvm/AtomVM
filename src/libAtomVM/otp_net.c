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
#include <globalcontext.h>
#include <inet.h>
#include <interop.h>
#include <nifs.h>
#include <otp_net.h>
#include <port.h>
#include <posix_nifs.h>
#include <term.h>

#if defined(ESP_PLATFORM) && defined(AVM_TASK_DRIVER_ENABLED)
#define OTP_NET_ASYNC_DNS
#include <lwip/dns.h>
#include <lwip/tcpip.h>
#include <mailbox.h>
#include <pthread.h>
#endif

#include <errno.h>
#include <netdb.h>
#include <netinet/in.h>
#include <sys/socket.h>
#include <unistd.h>

// #define ENABLE_TRACE
#include <trace.h>

#define UNKNOWN_TABLE_VALUE -1

static const AtomStringIntPair protocol_table[] = {
    { ATOM_STR("\x3", "tcp"), IPPROTO_TCP },
    { ATOM_STR("\x3", "udp"), IPPROTO_UDP },
    SELECT_INT_DEFAULT(UNKNOWN_TABLE_VALUE)
};

static const AtomStringIntPair type_table[] = {
    { ATOM_STR("\x5", "dgram"), SOCK_DGRAM },
    { ATOM_STR("\x6", "stream"), SOCK_STREAM },
    SELECT_INT_DEFAULT(UNKNOWN_TABLE_VALUE)
};

//
// utilities
//

static inline term make_error_tuple(term reason, Context *ctx)
{
    term error_tuple = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(error_tuple, 0, ERROR_ATOM);
    term_put_tuple_element(error_tuple, 1, reason);
    return error_tuple;
}

static term eai_errno_to_term(int err, GlobalContext *glb)
{
    switch (err) {
        case EAI_AGAIN:
            return globalcontext_make_atom(glb, ATOM_STR("\x8", "eaiagain"));
        case EAI_BADFLAGS:
            return globalcontext_make_atom(glb, ATOM_STR("\xB", "eaibadflags"));
        case EAI_FAIL:
            return globalcontext_make_atom(glb, ATOM_STR("\x7", "eaifail"));
        case EAI_FAMILY:
            return globalcontext_make_atom(glb, ATOM_STR("\x9", "eaifamily"));
        case EAI_MEMORY:
            return globalcontext_make_atom(glb, ATOM_STR("\x9", "eaimemory"));
        case EAI_NONAME:
            return globalcontext_make_atom(glb, ATOM_STR("\x9", "eainoname"));
        case EAI_SERVICE:
            return globalcontext_make_atom(glb, ATOM_STR("\xA", "eaiservice"));
        case EAI_SOCKTYPE:
            return globalcontext_make_atom(glb, ATOM_STR("\xB", "eaisocktype"));
#ifdef HAVE_EXTENDED_EAI_ERRNO
        case EAI_BADHINTS:
            return globalcontext_make_atom(glb, ATOM_STR("\xB", "eaibadhints"));
#ifdef HAVE_EAI_OVERFLOW
        case EAI_OVERFLOW:
            return globalcontext_make_atom(glb, ATOM_STR("\xB", "eaioverflow"));
#endif
        case EAI_PROTOCOL:
            return globalcontext_make_atom(glb, ATOM_STR("\xB", "eaiprotocol"));
        case EAI_SYSTEM:
            return globalcontext_make_atom(glb, ATOM_STR("\x9", "eaisystem"));
#endif
    }
    return term_from_int(err);
}

/**
 * @brief Make a getaddrino result item as part of the iteration
 * @param keys pointer to a term to store the keys of the map. If it's
 *             invalid_term, a non-shared map will be created and the keys term
 *             will be updated. Otherwise, it's used to create a shared map
 * @param ai_protocol protocol field of the addrinfo
 * @param ai_socktype socktype field of the addrinfo
 * @param inner_addr IP address  that will be stored in both address and addr
 *             entries of the map
 * @param global the global context
 * @return the getaddrinfo result item term
 * @param heap the heap to create terms in, should have sufficient free space
 * @details This function is called in a loop to create optimized maps that
 * share keys.
 */
static term make_getaddrinfo_result(term *keys, int ai_protocol, int ai_socktype, term inner_addr, GlobalContext *global, Heap *heap)
{
    term result_map;
    if (term_is_invalid_term(*keys)) {
        result_map = term_alloc_map(5, heap);
    } else {
        result_map = term_alloc_map_maybe_shared(5, *keys, heap);
    }

    // in the current implementation, this will always be `inet`
    term family_atom = globalcontext_make_atom(global, ATOM_STR("\x6", "family"));
    term family = globalcontext_make_atom(global, ATOM_STR("\x4", "inet"));
    term_set_map_assoc(result_map, 0, family_atom, family);

    term protocol_atom = globalcontext_make_atom(global, ATOM_STR("\x8", "protocol"));
    term protocol = interop_atom_term_select_atom(protocol_table, ai_protocol, global);
    term_set_map_assoc(result_map, 1, protocol_atom, term_is_invalid_term(protocol) ? UNDEFINED_ATOM : protocol);

    term type_atom = globalcontext_make_atom(global, ATOM_STR("\x4", "type"));
    term type = interop_atom_term_select_atom(type_table, ai_socktype, global);
    term_set_map_assoc(result_map, 2, type_atom, term_is_invalid_term(type) ? UNDEFINED_ATOM : type);

    // embed the inner_addr, but reference it from both address and addr
    // for compatibility with OTP
    term address_atom = globalcontext_make_atom(global, ATOM_STR("\x7", "address"));
    term_set_map_assoc(result_map, 3, address_atom, inner_addr);

    term addr_atom = globalcontext_make_atom(global, ATOM_STR("\x4", "addr"));
    term_set_map_assoc(result_map, 4, addr_atom, inner_addr);

    if (term_is_invalid_term(*keys)) {
        *keys = term_get_map_keys(result_map);
    }

    return result_map;
}

// Size, in terms, of what make_getaddrinfo_ok builds for host_info
static size_t getaddrinfo_ok_size(const struct addrinfo *host_info)
{
    // {ok, [#{
    //      family => Family :: atom()
    //      protocol => Protocol :: atom()
    //      type -> Type :: atom()
    //      address, addr =>
    //          #{
    //              addr => Address :: {0..255, 0..255, 0..255, 0..255},
    //              port => 0..65535,
    //              family => inet
    //          }
    // }]}
    // Note.  We might over-allocate for some more esoteric calls

    // Determine the number of entries, if we have ai_protocol or ai_socktype as unspec, return two
    size_t nb_results = 0;
    size_t requested_size = TUPLE_SIZE(2); // {ok, _}
    for (const struct addrinfo *p = host_info; p != NULL; p = p->ai_next) {
        // Each list item is:
        // 1 CONS
        // 1 IPv4 address
        // 1 map with 5 items (family, protocol, type, address, addr)
        // 1 map with 3 items (addr, port, family)
        requested_size += CONS_SIZE + INET_ADDR4_TUPLE_SIZE;
        // First result: regular maps
        // Subsequent results: shared maps
        if (nb_results) {
            requested_size += TERM_MAP_SHARED_SIZE(5) + TERM_MAP_SHARED_SIZE(3);
        } else {
            requested_size += TERM_MAP_SIZE(5) + TERM_MAP_SIZE(3);
        }
        nb_results++;
        // If protocol or socktype are unspecified (what esp-idf returns), add
        // another entry so we'll have tcp and udp
        if (p->ai_protocol == 0 || p->ai_socktype == 0) {
            nb_results++;
            // We only need cons and shared maps here as the IP address will be shared
            requested_size += CONS_SIZE + TERM_MAP_SHARED_SIZE(5) + TERM_MAP_SHARED_SIZE(3);
        }
    }
    return requested_size;
}

/**
 * @brief Make the `{ok, [addrinfo()]}` result of getaddrinfo
 * @param host_info the resolved addresses
 * @param port port stored in every address
 * @param last_address if not NULL, set to the IPv4 tuple of the last address
 * @param global the global context
 * @param heap heap with at least getaddrinfo_ok_size(host_info) free terms
 * @return the result term
 */
static term make_getaddrinfo_ok(const struct addrinfo *host_info, avm_uint_t port, term *last_address, GlobalContext *global, Heap *heap)
{
    term infos = term_nil();
    term result_keys = term_invalid_term();
    term addrinfo_keys = term_invalid_term();
    term family_atom = globalcontext_make_atom(global, ATOM_STR("\x6", "family"));
    term inet_atom = globalcontext_make_atom(global, ATOM_STR("\x4", "inet"));
    for (const struct addrinfo *p = host_info; p != NULL; p = p->ai_next) {
        term addrinfo_map;
        if (term_is_invalid_term(addrinfo_keys)) {
            addrinfo_map = term_alloc_map(3, heap);
        } else {
            addrinfo_map = term_alloc_map_maybe_shared(3, addrinfo_keys, heap);
        }
        // The inner addr contains a family, port, and addr
        term addr_atom = globalcontext_make_atom(global, ATOM_STR("\x4", "addr"));
        term_set_map_assoc(addrinfo_map, 0, family_atom, inet_atom);
        term_set_map_assoc(addrinfo_map, 1, PORT_ATOM, term_from_int(port));
        term address = inet_make_addr4(ntohl(((struct sockaddr_in *) p->ai_addr)->sin_addr.s_addr), heap);
        if (last_address != NULL) {
            *last_address = address;
        }
        term_set_map_assoc(addrinfo_map, 2, addr_atom, address);

        if (term_is_invalid_term(addrinfo_keys)) {
            addrinfo_keys = term_get_map_keys(addrinfo_map);
        }

        if (p->ai_protocol != 0 && p->ai_socktype != 0) {
            term result_map = make_getaddrinfo_result(&result_keys, p->ai_protocol, p->ai_socktype, addrinfo_map, global, heap);
            infos = term_list_prepend(result_map, infos, heap);
        } else {
            term tcp_map = make_getaddrinfo_result(&result_keys, IPPROTO_TCP, SOCK_STREAM, addrinfo_map, global, heap);
            infos = term_list_prepend(tcp_map, infos, heap);
            term udp_map = make_getaddrinfo_result(&result_keys, IPPROTO_UDP, SOCK_DGRAM, addrinfo_map, global, heap);
            infos = term_list_prepend(udp_map, infos, heap);
        }
    }

    term ret = term_alloc_tuple(2, heap);
    term_put_tuple_element(ret, 0, OK_ATOM);
    term_put_tuple_element(ret, 1, infos);
    return ret;
}

#ifdef OTP_NET_ASYNC_DNS
// lwIP's getaddrinfo() blocks its caller until the DNS server answers or every
// retry times out, which takes several seconds. Called from a nif, it stops a
// scheduler for that long, and the whole VM if it is the only one.
//
// Instead, start the query in the lwIP thread and trap the calling process
// until the answer comes. The lwIP thread must not use the atom table, so the
// nif builds the results beforehand, with a placeholder address that the lwIP
// thread overwrites.
//
// An answer may come after the VM that asked is gone (a lookup abandoned by a
// killed process still runs its retries). ESP32 runs one VM at a time: the
// requests keep the generation of the VM that made them, and an answer is
// only sent while that VM is still the active one.
static pthread_mutex_t resolve_mutex = PTHREAD_MUTEX_INITIALIZER;
static GlobalContext *active_global = NULL;
static uint32_t active_generation = 0;

struct ResolveRequest
{
    uint32_t generation;
    int32_t process_id;
    Heap heap;
    term ok_result;
    term address;
    term error_result;
    term again_atom;
    char *host;
};

static void resolve_request_free(struct ResolveRequest *request)
{
    free(request->host);
    free(request);
}

// Runs in the lwIP thread
static void resolve_done(const char *name, const ip_addr_t *ipaddr, void *callback_arg)
{
    UNUSED(name);
    struct ResolveRequest *request = callback_arg;

    term result = request->error_result;
    if (ipaddr != NULL) {
        uint32_t addr = ntohl(ip_addr_get_ip4_u32(ipaddr));
        for (int i = 0; i < 4; i++) {
            term_put_tuple_element(request->address, i, term_from_int11((addr >> (24 - 8 * i)) & 0xFF));
        }
        result = request->ok_result;
    }
    // globalcontext_send_message_from_task only takes trylocks, so holding the
    // mutex while sending cannot deadlock with a scheduler
    pthread_mutex_lock(&resolve_mutex);
    if (active_global != NULL && request->generation == active_generation) {
        globalcontext_send_message_from_task(active_global, request->process_id, TrapAnswerSignal, result);
    }
    pthread_mutex_unlock(&resolve_mutex);

    // The heap holds no binaries nor resources (its mso list is empty), so it
    // can go without the global context
    memory_destroy_heap_fragment(request->heap.root);
    resolve_request_free(request);
}

// Runs in the lwIP thread
static void resolve_start(void *callback_arg)
{
    struct ResolveRequest *request = callback_arg;

    ip_addr_t addr;
    err_t err = dns_gethostbyname_addrtype(request->host, &addr, resolve_done, request, LWIP_DNS_ADDRTYPE_IPV4);
    if (err == ERR_OK) {
        // An IP address, or a name in the cache
        resolve_done(request->host, &addr, request);
    } else if (err != ERR_INPROGRESS) {
        if (err == ERR_MEM) {
            // lwIP has room for a few queries at a time: try again later
            term_put_tuple_element(request->error_result, 1, request->again_atom);
        }
        resolve_done(request->host, NULL, request);
    }
}

// Takes ownership of host
static term resolve_async(Context *ctx, char *host, avm_uint_t port)
{
    GlobalContext *global = ctx->global;

    struct sockaddr_in placeholder;
    memset(&placeholder, 0, sizeof(placeholder));
    placeholder.sin_family = AF_INET;
    // As with lwIP's getaddrinfo(), without hints: no protocol nor socktype
    struct addrinfo host_info;
    memset(&host_info, 0, sizeof(host_info));
    host_info.ai_family = AF_INET;
    host_info.ai_addr = (struct sockaddr *) &placeholder;

    struct ResolveRequest *request = malloc(sizeof(struct ResolveRequest));
    if (IS_NULL_PTR(request)) {
        free(host);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    pthread_mutex_lock(&resolve_mutex);
    request->generation = active_generation;
    pthread_mutex_unlock(&resolve_mutex);
    request->process_id = ctx->process_id;
    request->host = host;
    if (UNLIKELY(memory_init_heap(&request->heap, getaddrinfo_ok_size(&host_info) + TUPLE_SIZE(2)) != MEMORY_GC_OK)) {
        resolve_request_free(request);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    request->ok_result = make_getaddrinfo_ok(&host_info, port, &request->address, global, &request->heap);
    request->error_result = term_alloc_tuple(2, &request->heap);
    term_put_tuple_element(request->error_result, 0, ERROR_ATOM);
    term_put_tuple_element(request->error_result, 1, eai_errno_to_term(EAI_FAIL, global));
    request->again_atom = eai_errno_to_term(EAI_AGAIN, global);

    // Trap before starting: the answer may come before tcpip_callback returns
    context_update_flags(ctx, ~NoFlags, Trap);
    if (UNLIKELY(tcpip_callback(resolve_start, request) != ERR_OK)) {
        context_update_flags(ctx, ~Trap, NoFlags);
        memory_destroy_heap(&request->heap, global);
        resolve_request_free(request);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    return term_invalid_term();
}
#endif

//
// net:getaddrinfo/1
//

static term nif_net_getaddrinfo(Context *ctx, int argc, term argv[])
{
    TRACE("nif_net_getaddrinfo\n");
    UNUSED(argc);

    GlobalContext *global = ctx->global;

    term host = argv[0];
    term service = argv[1];

    if (host == UNDEFINED_ATOM && service == UNDEFINED_ATOM) {
        TRACE("Host and Service params may not both be undefined\n");
        RAISE_ERROR(BADARG_ATOM);
    }

    char *host_str = NULL;
    if (host != UNDEFINED_ATOM) {
        int ok;
        host_str = interop_term_to_string(host, &ok);
        if (!ok) {
            RAISE_ERROR(BADARG_ATOM);
        }
        TRACE("Host: %s\n", host_str);
    }

    char *service_str = NULL;
    if (service != UNDEFINED_ATOM) {
        int ok;
        service_str = interop_term_to_string(service, &ok);
        if (!ok) {
            free(host_str);
            RAISE_ERROR(BADARG_ATOM);
        }
        TRACE("Service: %s\n", service_str);
    }

    avm_uint_t port = 0;
#ifdef HAVE_SERVBYNAME
    if (!IS_NULL_PTR(service_str)) {
        struct servent *svt = getservbyname(service_str, NULL);
        if (!IS_NULL_PTR(svt)) {
            port = ntohs(svt->s_port);
        }
    }
#endif
    TRACE("port: %zu\n", port);

#ifdef OTP_NET_ASYNC_DNS
    // Without a host there is no query, so getaddrinfo() does not block
    if (host_str != NULL) {
        free(service_str);
        return resolve_async(ctx, host_str, port);
    }
#endif

    // for now, we are only supporting IPv4 addresses
    struct addrinfo hints;
    memset(&hints, 0, sizeof(hints));
    hints.ai_family = PF_INET;

    struct addrinfo *host_info;
    int err = getaddrinfo(host_str, service_str, &hints, &host_info);

    // some implementations do not support service filters
    if (err == EAI_SERVICE) {
        fprintf(stderr, "WARNING: EAI_SERVICE unsupported on this platform.\n");
        err = getaddrinfo(host_str, NULL, &hints, &host_info);
    }

    free(host_str);
    free(service_str);

    if (err != 0 && err != EAI_SERVICE) {
        if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(2)) != MEMORY_GC_OK)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        return make_error_tuple(eai_errno_to_term(err, global), ctx);
    }
    TRACE("getaddrinfo succeeded\n");

    size_t num_addrinfos = 0;
    for (struct addrinfo *p = host_info; p != NULL; p = p->ai_next) {
        num_addrinfos++;
    }
    TRACE("num_addrinfos: %zu\n", num_addrinfos);

    if (num_addrinfos == 0) {
        return term_nil();
    }

    size_t requested_size = getaddrinfo_ok_size(host_info);
    if (UNLIKELY(memory_ensure_free(ctx, requested_size) != MEMORY_GC_OK)) {
        freeaddrinfo(host_info);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    term ret = make_getaddrinfo_ok(host_info, port, NULL, global, &ctx->heap);
    freeaddrinfo(host_info);

#ifdef ENABLE_TRACE
    fprintf(stdout, "host info: ");
    term_display(stdout, ret, ctx);
    fprintf(stdout, "\n");
#endif

    return ret;
}

//
// net:gethostname/0
//
#ifdef HAVE_GETHOSTNAME
static term nif_net_gethostname(Context *ctx, int argc, term argv[])
{
    TRACE("nif_net_gethostname\n");
    UNUSED(argc);
    UNUSED(argv);

    char buf[256];
    int r = gethostname(buf, sizeof(buf));
    if (UNLIKELY(r != 0)) {
        if (UNLIKELY(memory_ensure_free_opt(ctx, TUPLE_SIZE(2), MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        return make_error_tuple(posix_errno_to_term(errno, ctx->global), ctx);
    }
    size_t len = strlen(buf);
    if (UNLIKELY(memory_ensure_free_opt(ctx, TUPLE_SIZE(2) + LIST_SIZE(len, 1), MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    term result = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(result, 0, OK_ATOM);
    term_put_tuple_element(result, 1, interop_bytes_to_list(buf, len, &ctx->heap));

    return result;
}
#endif

//
// Nifs
//

static const struct Nif net_getaddrinfo_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_net_getaddrinfo
};
#ifdef HAVE_GETHOSTNAME
static const struct Nif net_gethostname_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_net_gethostname
};
#endif

//
// Entrypoints
//

const struct Nif *otp_net_nif_get_nif(const char *nifname)
{
    if (strncmp("net:", nifname, 4) == 0) {
        const char *rest = nifname + 4;
        if (strcmp("getaddrinfo_nif/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &net_getaddrinfo_nif;
        }
#ifdef HAVE_GETHOSTNAME
        if (strcmp("gethostname/0", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &net_gethostname_nif;
        }
#endif
    }
    return NULL;
}

void otp_net_init(GlobalContext *global)
{
#ifdef OTP_NET_ASYNC_DNS
    pthread_mutex_lock(&resolve_mutex);
    active_global = global;
    active_generation++;
    pthread_mutex_unlock(&resolve_mutex);
#else
    UNUSED(global);
#endif
}

void otp_net_destroy(GlobalContext *global)
{
#ifdef OTP_NET_ASYNC_DNS
    pthread_mutex_lock(&resolve_mutex);
    if (active_global == global) {
        active_global = NULL;
    }
    pthread_mutex_unlock(&resolve_mutex);
#else
    UNUSED(global);
#endif
}
