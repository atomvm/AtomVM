/*
 * This file is part of AtomVM.
 *
 * Copyright 2023 by Paul Guyot <pguyot@kallisys.net>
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
#include <erl_nif.h>
#include <erl_nif_priv.h>
#include <globalcontext.h>
#include <inet.h>
#include <interop.h>
#include <nifs.h>
#include <otp_socket.h>
#include <otp_ssl.h>
#include <port.h>
#include <refc_binary.h>
#include <smp.h>
#include <term.h>
#include <term_typedef.h>

#include <errno.h>
#include <string.h>

#include <mbedtls/ctr_drbg.h>
#include <mbedtls/entropy.h>
#include <mbedtls/platform_util.h>
#include <mbedtls/ssl.h>
#include <mbedtls/version.h>

#if defined(HAVE_PSA_CRYPTO)
#include <psa/crypto.h>
#endif

// #define ENABLE_TRACE
#include <trace.h>

#define TAG "otp_ssl"

#ifndef MBEDTLS_PRIVATE
#define MBEDTLS_PRIVATE(member) member
#endif

// Default read buffer if mbedtls_ssl_get_max_in_record_payload fails
#define DEFAULT_READ_BUFFER_FALLBACK 512

#if defined(MBEDTLS_DEBUG_C) && defined(ENABLE_TRACE)

#include <mbedtls/debug.h>

static void mbedtls_debug_cb(void *ctx, int level, const char *filename, int line, const char *msg)
{
    UNUSED(ctx);
    UNUSED(level);

    TRACE("%s:%d: %s", filename, line, msg);
}

#endif

//
// Resources
//

struct EntropyContextResource
{
    mbedtls_entropy_context context;
};

struct CtrDrbgResource
{
    mbedtls_ctr_drbg_context context;
#ifndef AVM_NO_SMP
    Mutex *mutex;
#endif
};

struct SSLContextResource
{
    mbedtls_ssl_context context;
};

struct SSLConfigResource
{
    mbedtls_ssl_config config;
#ifdef ATOMVM_SERVER_TLS
    // Certificate/key pairs that were set with mbedtls_ssl_conf_own_cert and
    // held alive for the lifetime of this config (mbedTLS stores plain
    // pointers to them).  Freed with the config.
    struct SSLConfigHeldCertPk *held_cert_pk;
    // CA chain set with mbedtls_ssl_conf_ca_chain, held alive likewise.
    struct X509CertResource *ca_cert;
#endif
};

#ifdef ATOMVM_SERVER_TLS
struct SSLConfigHeldCertPk
{
    struct X509CertResource *cert;
    struct PKContextResource *pk;
    struct SSLConfigHeldCertPk *next;
};
#endif // ATOMVM_SERVER_TLS

#ifdef ATOMVM_SERVER_TLS
struct X509CertResource
{
    mbedtls_x509_crt cert;
};

struct PKContextResource
{
    mbedtls_pk_context pk;
};

static void x509cert_dtor(ErlNifEnv *caller_env, void *obj)
{
    TRACE("%s\n", __func__);
    UNUSED(caller_env);

    struct X509CertResource *rsrc_obj = (struct X509CertResource *) obj;
    mbedtls_x509_crt_free(&rsrc_obj->cert);
}

static void pkcontext_dtor(ErlNifEnv *caller_env, void *obj)
{
    TRACE("%s\n", __func__);
    UNUSED(caller_env);

    struct PKContextResource *rsrc_obj = (struct PKContextResource *) obj;
    mbedtls_pk_free(&rsrc_obj->pk);
}
#endif // ATOMVM_SERVER_TLS

static void entropycontext_dtor(ErlNifEnv *caller_env, void *obj)
{
    UNUSED(caller_env);

    struct EntropyContextResource *rsrc_obj = (struct EntropyContextResource *) obj;
    mbedtls_entropy_free(&rsrc_obj->context);
}

static void ctrdrbg_dtor(ErlNifEnv *caller_env, void *obj)
{
    TRACE("%s\n", __func__);
    UNUSED(caller_env);

    struct CtrDrbgResource *rsrc_obj = (struct CtrDrbgResource *) obj;
    mbedtls_entropy_context *entropy_context = rsrc_obj->context.MBEDTLS_PRIVATE(p_entropy);
    // Release the drbg first
    mbedtls_ctr_drbg_free(&rsrc_obj->context);
#ifndef AVM_NO_SMP
    if (rsrc_obj->mutex) {
        smp_mutex_destroy(rsrc_obj->mutex);
    }
#endif
    // Eventually release the entropy
    if (entropy_context) {
        struct EntropyContextResource *entropy_obj = CONTAINER_OF(entropy_context, struct EntropyContextResource, context);
        struct RefcBinary *entropy_refc = refc_binary_from_data(entropy_obj);
        refc_binary_decrement_refcount(entropy_refc, caller_env->global);
    }
}

static void sslcontext_dtor(ErlNifEnv *caller_env, void *obj)
{
    TRACE("%s\n", __func__);
    UNUSED(caller_env);

    struct SSLContextResource *rsrc_obj = (struct SSLContextResource *) obj;
    const mbedtls_ssl_config *config = rsrc_obj->context.MBEDTLS_PRIVATE(conf);
    // Free the context first
    mbedtls_ssl_free(&rsrc_obj->context);
    // Eventually release the config
    if (config) {
        struct SSLConfigResource *config_obj = CONTAINER_OF(config, struct SSLConfigResource, config);
        struct RefcBinary *config_refc = refc_binary_from_data(config_obj);
        refc_binary_decrement_refcount(config_refc, caller_env->global);
    }
}

static void sslconfig_dtor(ErlNifEnv *caller_env, void *obj)
{
    TRACE("%s\n", __func__);
    UNUSED(caller_env);

    struct SSLConfigResource *rsrc_obj = (struct SSLConfigResource *) obj;
    const mbedtls_ctr_drbg_context *ctr_drbg_context = rsrc_obj->config.MBEDTLS_PRIVATE(p_rng);
    mbedtls_ssl_config_free(&rsrc_obj->config);

    // Eventually release the ctrdrbg
    if (ctr_drbg_context) {
        struct CtrDrbgResource *rng_obj = CONTAINER_OF(ctr_drbg_context, struct CtrDrbgResource, context);
        struct RefcBinary *config_refc = refc_binary_from_data(rng_obj);
        refc_binary_decrement_refcount(config_refc, caller_env->global);
    }
#ifdef ATOMVM_SERVER_TLS
    // Eventually release the certificate/key pairs and the CA chain that
    // mbedTLS keeps referenced through raw pointers.
    struct SSLConfigHeldCertPk *held = rsrc_obj->held_cert_pk;
    while (held) {
        struct SSLConfigHeldCertPk *next = held->next;
        refc_binary_decrement_refcount(refc_binary_from_data(held->cert), caller_env->global);
        refc_binary_decrement_refcount(refc_binary_from_data(held->pk), caller_env->global);
        free(held);
        held = next;
    }
    if (rsrc_obj->ca_cert) {
        refc_binary_decrement_refcount(refc_binary_from_data(rsrc_obj->ca_cert), caller_env->global);
    }
#endif // ATOMVM_SERVER_TLS
}

static const ErlNifResourceTypeInit EntropyContextResourceTypeInit = {
    .members = 1,
    .dtor = entropycontext_dtor,
};
static const ErlNifResourceTypeInit CtrDrbgResourceTypeInit = {
    .members = 1,
    .dtor = ctrdrbg_dtor,
};
static const ErlNifResourceTypeInit SSLContextResourceTypeInit = {
    .members = 1,
    .dtor = sslcontext_dtor,
};
static const ErlNifResourceTypeInit SSLConfigResourceTypeInit = {
    .members = 1,
    .dtor = sslconfig_dtor,
};

#ifdef ATOMVM_SERVER_TLS
static const ErlNifResourceTypeInit X509CertResourceTypeInit = {
    .members = 1,
    .dtor = x509cert_dtor,
};

static const ErlNifResourceTypeInit PKContextResourceTypeInit = {
    .members = 1,
    .dtor = pkcontext_dtor,
};
#endif // ATOMVM_SERVER_TLS

static ErlNifResourceType *entropycontext_resource_type;
static ErlNifResourceType *ctrdrbg_resource_type;
static ErlNifResourceType *sslcontext_resource_type;
static ErlNifResourceType *sslconfig_resource_type;
#ifdef ATOMVM_SERVER_TLS
static ErlNifResourceType *x509cert_resource_type;
static ErlNifResourceType *pkcontext_resource_type;
#endif // ATOMVM_SERVER_TLS

//
// Interface with sockets
//
int mbedtls_ssl_send_cb(void *ctx, const unsigned char *buf, size_t len)
{
    TRACE("%s\n", __func__);
    ssize_t res = socket_send((struct SocketResource *) ctx, buf, len, term_invalid_term());
    if (res == SocketWouldBlock) {
        return MBEDTLS_ERR_SSL_WANT_WRITE;
    }
    return res;
}

int mbedtls_ssl_recv_cb(void *ctx, unsigned char *buf, size_t len)
{
    TRACE("%s\n", __func__);
    ssize_t res = socket_recv((struct SocketResource *) ctx, buf, len, 0, NULL, NULL);
    if (res == SocketWouldBlock) {
        return MBEDTLS_ERR_SSL_WANT_READ;
    }
    if (res == SocketOtherError) {
#if OTP_SOCKET_BSD
        if (errno == ECONNRESET) {
            // The peer reset the connection: report it as a closed
            // connection, like a clean EOF.
            return MBEDTLS_ERR_SSL_CONN_EOF;
        }
#endif
    }
    return res;
}

//
// Interop
//

#define UNKNOWN_TABLE_VALUE -1

static const AtomStringIntPair endpoint_table[] = {
    { ATOM_STR("\x6", "client"), MBEDTLS_SSL_IS_CLIENT },
    { ATOM_STR("\x6", "server"), MBEDTLS_SSL_IS_SERVER },
    SELECT_INT_DEFAULT(UNKNOWN_TABLE_VALUE)
};

static const AtomStringIntPair authmode_table[] = {
    { ATOM_STR("\x4", "none"), MBEDTLS_SSL_VERIFY_NONE },
    { ATOM_STR("\x8", "optional"), MBEDTLS_SSL_VERIFY_OPTIONAL },
    { ATOM_STR("\x8", "required"), MBEDTLS_SSL_VERIFY_REQUIRED },
    SELECT_INT_DEFAULT(UNKNOWN_TABLE_VALUE)
};

//
// Nifs
//

static term nif_ssl_entropy_init(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);
    UNUSED(argv);

    struct EntropyContextResource *rsrc_obj = enif_alloc_resource(entropycontext_resource_type, sizeof(struct EntropyContextResource));
    if (IS_NULL_PTR(rsrc_obj)) {
        AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.\n", __FILE__, __LINE__);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    if (UNLIKELY(memory_ensure_free(ctx, TERM_BOXED_REFERENCE_RESOURCE_SIZE) != MEMORY_GC_OK)) {
        enif_release_resource(rsrc_obj);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term obj = term_from_resource(rsrc_obj, &ctx->heap);
    enif_release_resource(rsrc_obj); // decrement refcount after enif_alloc_resource

    mbedtls_entropy_init(&rsrc_obj->context);

    return obj;
}

static term nif_ssl_ctr_drbg_init(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);
    UNUSED(argv);

    struct CtrDrbgResource *rsrc_obj = enif_alloc_resource(ctrdrbg_resource_type, sizeof(struct CtrDrbgResource));
    if (IS_NULL_PTR(rsrc_obj)) {
        AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.\n", __FILE__, __LINE__);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    mbedtls_ctr_drbg_init(&rsrc_obj->context);
#ifndef AVM_NO_SMP
    rsrc_obj->mutex = smp_mutex_create();
    if (IS_NULL_PTR(rsrc_obj->mutex)) {
        enif_release_resource(rsrc_obj);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
#endif
    if (UNLIKELY(memory_ensure_free(ctx, TERM_BOXED_REFERENCE_RESOURCE_SIZE) != MEMORY_GC_OK)) {
        enif_release_resource(rsrc_obj);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term obj = term_from_resource(rsrc_obj, &ctx->heap);
    enif_release_resource(rsrc_obj); // decrement refcount after enif_alloc_resource

    return obj;
}

static term nif_ssl_ctr_drbg_seed(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);

    VALIDATE_VALUE(argv[2], term_is_binary);

    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], ctrdrbg_resource_type, &rsrc_obj_ptr))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct CtrDrbgResource *ctrdrbg_obj = (struct CtrDrbgResource *) rsrc_obj_ptr;

    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[1], entropycontext_resource_type, &rsrc_obj_ptr))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct EntropyContextResource *entropy_obj = (struct EntropyContextResource *) rsrc_obj_ptr;

    int err = mbedtls_ctr_drbg_seed(&ctrdrbg_obj->context, mbedtls_entropy_func, &entropy_obj->context, (const unsigned char *) term_binary_data(argv[2]), term_binary_size(argv[2]));
    if (UNLIKELY(err)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    struct RefcBinary *entropy_refc = refc_binary_from_data(entropy_obj);
    refc_binary_increment_refcount(entropy_refc);

    return OK_ATOM;
}

static term nif_ssl_init(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);
    UNUSED(argv);

    struct SSLContextResource *rsrc_obj = enif_alloc_resource(sslcontext_resource_type, sizeof(struct SSLContextResource));
    if (IS_NULL_PTR(rsrc_obj)) {
        AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.\n", __FILE__, __LINE__);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    if (UNLIKELY(memory_ensure_free(ctx, TERM_BOXED_REFERENCE_RESOURCE_SIZE) != MEMORY_GC_OK)) {
        enif_release_resource(rsrc_obj);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term obj = term_from_resource(rsrc_obj, &ctx->heap);
    enif_release_resource(rsrc_obj); // decrement refcount after enif_alloc_resource

    mbedtls_ssl_init(&rsrc_obj->context);

#if defined(HAVE_PSA_CRYPTO)
    psa_status_t status = psa_crypto_init();
    if (UNLIKELY(status != PSA_SUCCESS)) {
        AVM_LOGW(TAG, "Failed to initialize PSA %s:%i.\n", __FILE__, __LINE__);
        RAISE_ERROR(BADARG_ATOM);
    }
#endif

    return obj;
}

static term nif_ssl_set_bio(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);
    VALIDATE_VALUE(argv[1], term_is_otp_socket);

    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], sslcontext_resource_type, &rsrc_obj_ptr))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct SSLContextResource *rsrc_obj = (struct SSLContextResource *) rsrc_obj_ptr;

    struct SocketResource *socket_resource;
    if (UNLIKELY(!term_to_otp_socket(argv[1], &socket_resource, ctx))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    mbedtls_ssl_set_bio(&rsrc_obj->context, socket_resource, mbedtls_ssl_send_cb, mbedtls_ssl_recv_cb, NULL);

    return OK_ATOM;
}

static term nif_ssl_config_init(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);
    UNUSED(argv);

    struct SSLConfigResource *rsrc_obj = enif_alloc_resource(sslconfig_resource_type, sizeof(struct SSLConfigResource));
    if (IS_NULL_PTR(rsrc_obj)) {
        AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.\n", __FILE__, __LINE__);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    if (UNLIKELY(memory_ensure_free(ctx, TERM_BOXED_REFERENCE_RESOURCE_SIZE) != MEMORY_GC_OK)) {
        enif_release_resource(rsrc_obj);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term obj = term_from_resource(rsrc_obj, &ctx->heap);
    enif_release_resource(rsrc_obj); // decrement refcount after enif_alloc_resource

    mbedtls_ssl_config_init(&rsrc_obj->config);

#ifdef ATOMVM_SERVER_TLS
    // enif_alloc_resource does not zero the resource, so the certificate
    // and key references must be initialized to NULL.
    rsrc_obj->held_cert_pk = NULL;
    rsrc_obj->ca_cert = NULL;
#endif

#if defined(MBEDTLS_DEBUG_C) && defined(ENABLE_TRACE)
    mbedtls_ssl_conf_dbg(&rsrc_obj->config, mbedtls_debug_cb, NULL);
#endif

    return obj;
}

static term nif_ssl_config_defaults(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);
    VALIDATE_VALUE(argv[1], term_is_atom);
    VALIDATE_VALUE(argv[2], term_is_atom);

    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], sslconfig_resource_type, &rsrc_obj_ptr))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct SSLConfigResource *rsrc_obj = (struct SSLConfigResource *) rsrc_obj_ptr;

    int endpoint = interop_atom_term_select_int(endpoint_table, argv[1], ctx->global);
    if (UNLIKELY(endpoint == UNKNOWN_TABLE_VALUE)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    enum inet_type transport_type = inet_atom_to_type(argv[2], ctx->global);
    if (UNLIKELY(transport_type != InetStreamType && transport_type != InetDgramType)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    int transport = transport_type == InetStreamType ? MBEDTLS_SSL_TRANSPORT_STREAM : MBEDTLS_SSL_TRANSPORT_DATAGRAM;

    int err = mbedtls_ssl_config_defaults(&rsrc_obj->config, endpoint, transport, MBEDTLS_SSL_PRESET_DEFAULT);
    if (UNLIKELY(err != 0)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    return OK_ATOM;
}

static term nif_ssl_set_hostname(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);

    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], sslcontext_resource_type, &rsrc_obj_ptr))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct SSLContextResource *rsrc_obj = (struct SSLContextResource *) rsrc_obj_ptr;

    int ok;
    char *host_str = interop_term_to_string(argv[1], &ok);
    if (!ok) {
        RAISE_ERROR(BADARG_ATOM);
    }

    int err = mbedtls_ssl_set_hostname(&rsrc_obj->context, host_str);
    free(host_str);

    if (UNLIKELY(err == MBEDTLS_ERR_SSL_ALLOC_FAILED)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    if (UNLIKELY(err)) { // MBEDTLS_ERR_SSL_BAD_INPUT_DATA or any undocumented error
        RAISE_ERROR(BADARG_ATOM);
    }

    return OK_ATOM;
}

#if defined(ATOMVM_SERVER_TLS) && defined(MBEDTLS_X509_CRT_PARSE_C)
static int ssl_verify_peer(void *data, mbedtls_x509_crt *crt, int depth, uint32_t *flags)
{
    UNUSED(data);
    UNUSED(crt);
    UNUSED(depth);

    // With MBEDTLS_SSL_VERIFY_OPTIONAL, mbedTLS only records that a
    // certificate failed to verify instead of failing the handshake.  Fail it
    // like the OTP ssl module does: optional mode ignores two error codes, so
    // return another one when the certificate does not verify.
    return *flags != 0 ? MBEDTLS_ERR_X509_FATAL_ERROR : 0;
}
#endif

static term nif_ssl_conf_authmode(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);

    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], sslconfig_resource_type, &rsrc_obj_ptr))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct SSLConfigResource *rsrc_obj = (struct SSLConfigResource *) rsrc_obj_ptr;

    int authmode = interop_atom_term_select_int(authmode_table, argv[1], ctx->global);
    if (UNLIKELY(authmode == UNKNOWN_TABLE_VALUE)) {
        RAISE_ERROR(BADARG_ATOM);
    }

    mbedtls_ssl_conf_authmode(&rsrc_obj->config, authmode);
#if defined(ATOMVM_SERVER_TLS) && defined(MBEDTLS_X509_CRT_PARSE_C)
    mbedtls_ssl_conf_verify(&rsrc_obj->config, authmode == MBEDTLS_SSL_VERIFY_OPTIONAL ? ssl_verify_peer : NULL, NULL);
#endif

    // MBEDTLS_SSL_VERIFY_NONE and MBEDTLS_SSL_VERIFY_OPTIONAL do not work with TLS 1.3
    // https://github.com/Mbed-TLS/mbedtls/issues/7075
    // Fixed in 3.6.1 https://github.com/Mbed-TLS/mbedtls/releases/tag/mbedtls-3.6.1
    // "Fixed by adding support for optional/none with TLS 1.3 as well."
    if (authmode != MBEDTLS_SSL_VERIFY_REQUIRED) {
#if MBEDTLS_VERSION_NUMBER >= 0x03020000 && MBEDTLS_VERSION_NUMBER < 0x03060100
        mbedtls_ssl_conf_max_tls_version(&rsrc_obj->config, MBEDTLS_SSL_VERSION_TLS1_2);
#elif MBEDTLS_VERSION_NUMBER < 0x03020000
        mbedtls_ssl_conf_max_version(&rsrc_obj->config, MBEDTLS_SSL_MAJOR_VERSION_3, MBEDTLS_SSL_MINOR_VERSION_3);
#endif
    }

    return OK_ATOM;
}

static int ssl_ctr_drbg_random(void *p_rng, unsigned char *output, size_t output_len)
{
#ifndef AVM_NO_SMP
    struct CtrDrbgResource *rsrc_obj = CONTAINER_OF(p_rng, struct CtrDrbgResource, context);
    smp_mutex_lock(rsrc_obj->mutex);
    int res = mbedtls_ctr_drbg_random(p_rng, output, output_len);
    smp_mutex_unlock(rsrc_obj->mutex);
    return res;
#else
    return mbedtls_ctr_drbg_random(p_rng, output, output_len);
#endif
}

static term nif_ssl_conf_rng(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);

    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], sslconfig_resource_type, &rsrc_obj_ptr))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct SSLConfigResource *conf_obj = (struct SSLConfigResource *) rsrc_obj_ptr;

    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[1], ctrdrbg_resource_type, &rsrc_obj_ptr))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct CtrDrbgResource *ctr_drbg_obj = (struct CtrDrbgResource *) rsrc_obj_ptr;

    struct RefcBinary *ctr_drbg_refc = refc_binary_from_data(ctr_drbg_obj);
    refc_binary_increment_refcount(ctr_drbg_refc);

    mbedtls_ssl_conf_rng(&conf_obj->config, ssl_ctr_drbg_random, &ctr_drbg_obj->context);

    return OK_ATOM;
}

static term nif_ssl_setup(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);

    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], sslcontext_resource_type, &rsrc_obj_ptr))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct SSLContextResource *context_rsrc = (struct SSLContextResource *) rsrc_obj_ptr;

    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[1], sslconfig_resource_type, &rsrc_obj_ptr))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct SSLConfigResource *config_rsrc = (struct SSLConfigResource *) rsrc_obj_ptr;

    int err = mbedtls_ssl_setup(&context_rsrc->context, &config_rsrc->config);
    if (UNLIKELY(err == MBEDTLS_ERR_SSL_ALLOC_FAILED)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    if (UNLIKELY(err)) { // Any undocumented error
        RAISE_ERROR(BADARG_ATOM);
    }

    struct RefcBinary *config_refc = refc_binary_from_data(config_rsrc);
    refc_binary_increment_refcount(config_refc);

    return OK_ATOM;
}

static term make_err_result(int err, Context *ctx)
{
    switch (err) {
        case 0:
            return OK_ATOM;
        case MBEDTLS_ERR_SSL_WANT_READ:
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x9", "want_read"));
        case MBEDTLS_ERR_SSL_WANT_WRITE:
            return globalcontext_make_atom(ctx->global, ATOM_STR("\xA", "want_write"));
        case MBEDTLS_ERR_SSL_CONN_EOF:
            // The peer closed the TCP connection without a close_notify;
            // report it as 'closed', like a clean close.
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x6", "closed"));
#ifdef MBEDTLS_ERR_SSL_PEER_CLOSE_NOTIFY
        case MBEDTLS_ERR_SSL_PEER_CLOSE_NOTIFY:
            // mbedTLS 3.6+ reports a clean close (close_notify received)
            // with this error code; report it as 'closed' so ssl:recv/2
            // ends instead of surfacing a raw mbedTLS error.
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x6", "closed"));
#endif
#if MBEDTLS_VERSION_NUMBER >= 0x020B0000
        case MBEDTLS_ERR_SSL_ASYNC_IN_PROGRESS:
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x11", "async_in_progress"));
#if MBEDTLS_VERSION_NUMBER >= 0x020E0000
        case MBEDTLS_ERR_SSL_CRYPTO_IN_PROGRESS:
            return globalcontext_make_atom(ctx->global, ATOM_STR("\x12", "crypto_in_progress"));
#endif
#endif
        default: {
            if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(2)) != MEMORY_GC_OK)) {
                AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
            term error_tuple = term_alloc_tuple(2, &ctx->heap);
            term_put_tuple_element(error_tuple, 0, ERROR_ATOM);
            term_put_tuple_element(error_tuple, 1, term_from_int(err));
            return error_tuple;
        }
    }
}

static term nif_ssl_handshake_step(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);

    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], sslcontext_resource_type, &rsrc_obj_ptr))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct SSLContextResource *context_rsrc = (struct SSLContextResource *) rsrc_obj_ptr;

    int err = mbedtls_ssl_handshake_step(&context_rsrc->context);

#if MBEDTLS_VERSION_NUMBER >= 0x03020000
    if (err == 0 && mbedtls_ssl_is_handshake_over(&context_rsrc->context)) {
        return globalcontext_make_atom(ctx->global, ATOM_STR("\x4", "done"));
    }
#else
    if (err == 0 && context_rsrc->context.state >= MBEDTLS_SSL_HANDSHAKE_OVER) {
        return globalcontext_make_atom(ctx->global, ATOM_STR("\x4", "done"));
    }
#endif
    return make_err_result(err, ctx);
}

static term nif_ssl_close_notify(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);

    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], sslcontext_resource_type, &rsrc_obj_ptr))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct SSLContextResource *context_rsrc = (struct SSLContextResource *) rsrc_obj_ptr;

    int err = mbedtls_ssl_close_notify(&context_rsrc->context);
    return make_err_result(err, ctx);
}

static term nif_ssl_write(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);
    VALIDATE_VALUE(argv[1], term_is_binary);

    term data = argv[1];

    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], sslcontext_resource_type, &rsrc_obj_ptr))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct SSLContextResource *context_rsrc = (struct SSLContextResource *) rsrc_obj_ptr;

    const uint8_t *buffer = (const uint8_t *) term_binary_data(data);
    size_t len = term_binary_size(data);

    int res = mbedtls_ssl_write(&context_rsrc->context, buffer, len);

    if (res == (int) len) {
        return OK_ATOM;
    }
    if (LIKELY(res >= 0)) { // ensure we don't return OK if res is 0
        size_t rest_len = len - res;
        size_t requested_size = term_sub_binary_heap_size(data, rest_len);
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2) + requested_size, 1, &data, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }

        term rest = term_maybe_create_sub_binary(data, res, rest_len, &ctx->heap, ctx->global);
        return port_create_tuple2(ctx, OK_ATOM, rest);
    }

    return make_err_result(res, ctx);
}

static term nif_ssl_read(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);
    VALIDATE_VALUE(argv[1], term_is_integer);

    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], sslcontext_resource_type, &rsrc_obj_ptr))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct SSLContextResource *context_rsrc = (struct SSLContextResource *) rsrc_obj_ptr;

    avm_int_t len = term_to_int(argv[1]);
    if (len < 0) {
        RAISE_ERROR(BADARG_ATOM);
    }
#if MBEDTLS_VERSION_NUMBER >= 0x03000000
    if (len == 0) {
        len = mbedtls_ssl_get_max_in_record_payload(&context_rsrc->context);
    }
#endif
    if (len <= 0) {
        len = DEFAULT_READ_BUFFER_FALLBACK;
    }
    size_t ensure_packet_avail = term_binary_data_size_in_terms(len) + BINARY_HEADER_SIZE;
    size_t requested_size = TUPLE_SIZE(2) + ensure_packet_avail;

    if (UNLIKELY(memory_ensure_free(ctx, requested_size) != MEMORY_GC_OK)) {
        AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    term data = term_create_uninitialized_binary(len, &ctx->heap, ctx->global);
    uint8_t *buffer = (uint8_t *) term_binary_data(data);

    int res = mbedtls_ssl_read(&context_rsrc->context, buffer, len);

    if (res == 0) {
        // mbedTLS reports a clean close (close_notify received) as 0 bytes.
        // Surface it as 'closed' so ssl:recv/2 ends instead of looping on an
        // empty binary.
        return globalcontext_make_atom(ctx->global, ATOM_STR("\x6", "closed"));
    }

    if (res == len) {
        return port_create_tuple2(ctx, OK_ATOM, data);
    }

    if (res >= 0 && res < len) {
        size_t requested_size = term_sub_binary_heap_size(data, res);
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2) + requested_size, 1, &data, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.", __FILE__, __LINE__);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }

        term rest = term_maybe_create_sub_binary(data, 0, res, &ctx->heap, ctx->global);
        return port_create_tuple2(ctx, OK_ATOM, rest);
    }

    return make_err_result(res, ctx);
}

#ifdef ATOMVM_SERVER_TLS
/**
 * @brief Create an error tuple {error, Reason} instead of raising an exception.
 */
static term make_error_tuple(Context *ctx, term reason)
{
    if (UNLIKELY(memory_ensure_free(ctx, TUPLE_SIZE(2)) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term error_tuple = term_alloc_tuple(2, &ctx->heap);
    term_put_tuple_element(error_tuple, 0, ERROR_ATOM);
    term_put_tuple_element(error_tuple, 1, reason);
    return error_tuple;
}

static term nif_ssl_x509_crt_init(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);
    UNUSED(argv);

    struct X509CertResource *rsrc_obj = enif_alloc_resource(x509cert_resource_type, sizeof(struct X509CertResource));
    if (IS_NULL_PTR(rsrc_obj)) {
        AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.\n", __FILE__, __LINE__);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    // The destructor frees the certificate: initialize it before the
    // resource can be released.
    mbedtls_x509_crt_init(&rsrc_obj->cert);

    if (UNLIKELY(memory_ensure_free(ctx, TERM_BOXED_REFERENCE_RESOURCE_SIZE) != MEMORY_GC_OK)) {
        enif_release_resource(rsrc_obj);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term obj = term_from_resource(rsrc_obj, &ctx->heap);
    enif_release_resource(rsrc_obj);

    return obj;
}

/**
 * @brief Parse a (chain of) X.509 certificate(s) from a PEM or DER binary.
 *
 * The file contents must be read by the Erlang side (atomvm:posix_read/2 or
 * atomvm:read_priv/2) and passed as a binary; files are never read from C.
 * Per the mbedTLS documentation, PEM-encoded input must be terminated by a
 * NUL byte, so a copy with the terminator is passed in that case.
 */
static term nif_ssl_x509_crt_parse(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);
    VALIDATE_VALUE(argv[1], term_is_binary);

    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], x509cert_resource_type, &rsrc_obj_ptr))) {
        return make_error_tuple(ctx, BADARG_ATOM);
    }
    struct X509CertResource *cert_obj = (struct X509CertResource *) rsrc_obj_ptr;

    const unsigned char *data = (const unsigned char *) term_binary_data(argv[1]);
    size_t len = term_binary_size(argv[1]);

    int err;
    if (len >= 11 && memcmp(data, "-----BEGIN ", 11) == 0) {
        unsigned char *nul_terminated = malloc(len + 1);
        if (IS_NULL_PTR(nul_terminated)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        memcpy(nul_terminated, data, len);
        nul_terminated[len] = 0;
        err = mbedtls_x509_crt_parse(&cert_obj->cert, nul_terminated, len + 1);
        free(nul_terminated);
    } else {
        err = mbedtls_x509_crt_parse(&cert_obj->cert, data, len);
    }
    if (UNLIKELY(err)) {
        return make_error_tuple(ctx, term_from_int(err));
    }

    return OK_ATOM;
}

static term nif_ssl_pk_init(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);
    UNUSED(argv);

    struct PKContextResource *rsrc_obj = enif_alloc_resource(pkcontext_resource_type, sizeof(struct PKContextResource));
    if (IS_NULL_PTR(rsrc_obj)) {
        AVM_LOGW(TAG, "Failed to allocate memory: %s:%i.\n", __FILE__, __LINE__);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    // The destructor frees the key: initialize the context before the
    // resource can be released.
    mbedtls_pk_init(&rsrc_obj->pk);

    if (UNLIKELY(memory_ensure_free(ctx, TERM_BOXED_REFERENCE_RESOURCE_SIZE) != MEMORY_GC_OK)) {
        enif_release_resource(rsrc_obj);
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    term obj = term_from_resource(rsrc_obj, &ctx->heap);
    enif_release_resource(rsrc_obj);

    return obj;
}

// mbedtls_pk_parse_key takes the RNG callbacks only since mbedTLS 3.0.
static int ssl_pk_parse_key(
    mbedtls_pk_context *pk,
    const unsigned char *key,
    size_t keylen,
    const unsigned char *pwd,
    size_t pwdlen)
{
#if MBEDTLS_VERSION_NUMBER >= 0x03000000
    return mbedtls_pk_parse_key(pk, key, keylen, pwd, pwdlen, NULL, NULL);
#else
    return mbedtls_pk_parse_key(pk, key, keylen, pwd, pwdlen);
#endif
}

/**
 * @brief Parse a private key from a PEM or DER binary, with an optional password.
 *
 * The file contents must be read by the Erlang side (atomvm:posix_read/2 or
 * atomvm:read_priv/2) and passed as a binary; files are never read from C.
 * Per the mbedTLS documentation, PEM-encoded input must be terminated by a
 * NUL byte, so a copy with the terminator is passed in that case.
 */
static term nif_ssl_pk_parse_key(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);
    VALIDATE_VALUE(argv[1], term_is_binary);
    VALIDATE_VALUE(argv[2], term_is_binary);

    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], pkcontext_resource_type, &rsrc_obj_ptr))) {
        return make_error_tuple(ctx, BADARG_ATOM);
    }
    struct PKContextResource *pk_obj = (struct PKContextResource *) rsrc_obj_ptr;

    const unsigned char *data = (const unsigned char *) term_binary_data(argv[1]);
    size_t len = term_binary_size(argv[1]);
    const unsigned char *password = (const unsigned char *) term_binary_data(argv[2]);
    size_t password_len = term_binary_size(argv[2]);

    int err;
    if (len >= 11 && memcmp(data, "-----BEGIN ", 11) == 0) {
        unsigned char *nul_terminated = malloc(len + 1);
        if (IS_NULL_PTR(nul_terminated)) {
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        memcpy(nul_terminated, data, len);
        nul_terminated[len] = 0;
        err = ssl_pk_parse_key(&pk_obj->pk, nul_terminated, len + 1, password, password_len);
        // Do not leave a copy of the private key in memory.
        mbedtls_platform_zeroize(nul_terminated, len + 1);
        free(nul_terminated);
    } else {
        err = ssl_pk_parse_key(&pk_obj->pk, data, len, password, password_len);
    }
    if (UNLIKELY(err)) {
        return make_error_tuple(ctx, term_from_int(err));
    }

    return OK_ATOM;
}

/**
 * @brief Set the certificate and private key of the server config.
 *
 * mbedTLS keeps raw pointers to the certificate and key, so the resources
 * are retained (refcount incremented) until the config is freed.
 */
static term nif_ssl_conf_own_cert(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);

    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], sslconfig_resource_type, &rsrc_obj_ptr))) {
        return make_error_tuple(ctx, BADARG_ATOM);
    }
    struct SSLConfigResource *conf_obj = (struct SSLConfigResource *) rsrc_obj_ptr;

    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[1], x509cert_resource_type, &rsrc_obj_ptr))) {
        return make_error_tuple(ctx, BADARG_ATOM);
    }
    struct X509CertResource *cert_obj = (struct X509CertResource *) rsrc_obj_ptr;

    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[2], pkcontext_resource_type, &rsrc_obj_ptr))) {
        return make_error_tuple(ctx, BADARG_ATOM);
    }
    struct PKContextResource *pk_obj = (struct PKContextResource *) rsrc_obj_ptr;

    // mbedTLS holds raw pointers to the certificate and key, so the record
    // that keeps them alive for the lifetime of the config is allocated
    // before the config starts referencing them.
    struct SSLConfigHeldCertPk *held = malloc(sizeof(struct SSLConfigHeldCertPk));
    if (IS_NULL_PTR(held)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    int err = mbedtls_ssl_conf_own_cert(&conf_obj->config, &cert_obj->cert, &pk_obj->pk);
    if (UNLIKELY(err)) {
        free(held);
        return make_error_tuple(ctx, term_from_int(err));
    }

    held->cert = cert_obj;
    held->pk = pk_obj;
    held->next = conf_obj->held_cert_pk;
    conf_obj->held_cert_pk = held;
    refc_binary_increment_refcount(refc_binary_from_data(cert_obj));
    refc_binary_increment_refcount(refc_binary_from_data(pk_obj));

    return OK_ATOM;
}

/**
 * @brief Set the CA certificate chain used to verify client certificates.
 *
 * The certificate resource is retained until the config is freed, as mbedTLS
 * stores a raw pointer to it.  Only the last configured chain is kept.
 */
static term nif_ssl_conf_ca_chain(Context *ctx, int argc, term argv[])
{
    TRACE("%s\n", __func__);
    UNUSED(argc);

    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], sslconfig_resource_type, &rsrc_obj_ptr))) {
        return make_error_tuple(ctx, BADARG_ATOM);
    }
    struct SSLConfigResource *conf_obj = (struct SSLConfigResource *) rsrc_obj_ptr;

    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[1], x509cert_resource_type, &rsrc_obj_ptr))) {
        return make_error_tuple(ctx, BADARG_ATOM);
    }
    struct X509CertResource *ca_obj = (struct X509CertResource *) rsrc_obj_ptr;

    mbedtls_ssl_conf_ca_chain(&conf_obj->config, &ca_obj->cert, NULL);

    // Keep the CA chain alive for the lifetime of the config, replacing any
    // previously configured chain.
    if (conf_obj->ca_cert) {
        refc_binary_decrement_refcount(refc_binary_from_data(conf_obj->ca_cert), ctx->global);
    }
    refc_binary_increment_refcount(refc_binary_from_data(ca_obj));
    conf_obj->ca_cert = ca_obj;

    return OK_ATOM;
}
#endif // ATOMVM_SERVER_TLS

static const struct Nif ssl_entropy_init_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_entropy_init
};
static const struct Nif ssl_ctr_drbg_init_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_ctr_drbg_init
};
static const struct Nif ssl_ctr_drbg_seed_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_ctr_drbg_seed
};
static const struct Nif ssl_init_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_init
};
static const struct Nif ssl_set_bio_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_set_bio
};
static const struct Nif ssl_config_init_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_config_init
};
static const struct Nif ssl_config_defaults_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_config_defaults
};
static const struct Nif ssl_conf_authmode_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_conf_authmode
};
static const struct Nif ssl_conf_rng_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_conf_rng
};
static const struct Nif ssl_set_hostname_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_set_hostname
};
static const struct Nif ssl_setup_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_setup
};
static const struct Nif ssl_handshake_step_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_handshake_step
};
static const struct Nif ssl_close_notify_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_close_notify
};
static const struct Nif ssl_write_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_write
};
static const struct Nif ssl_read_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_read
};

//
// Entrypoints
//

#ifdef ATOMVM_SERVER_TLS
static const struct Nif ssl_x509_crt_init_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_x509_crt_init
};
static const struct Nif ssl_x509_crt_parse_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_x509_crt_parse
};
static const struct Nif ssl_pk_init_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_pk_init
};
static const struct Nif ssl_pk_parse_key_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_pk_parse_key
};
static const struct Nif ssl_conf_own_cert_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_conf_own_cert
};
static const struct Nif ssl_conf_ca_chain_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_ssl_conf_ca_chain
};
#endif // ATOMVM_SERVER_TLS

const struct Nif *otp_ssl_nif_get_nif(const char *nifname)
{
    if (strncmp("ssl:", nifname, 4) == 0) {
        const char *rest = nifname + 4;
        if (strcmp("nif_entropy_init/0", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_entropy_init_nif;
        }
        if (strcmp("nif_ctr_drbg_init/0", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_ctr_drbg_init_nif;
        }
        if (strcmp("nif_ctr_drbg_seed/3", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_ctr_drbg_seed_nif;
        }
        if (strcmp("nif_init/0", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_init_nif;
        }
        if (strcmp("nif_set_bio/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_set_bio_nif;
        }
        if (strcmp("nif_config_init/0", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_config_init_nif;
        }
        if (strcmp("nif_config_defaults/3", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_config_defaults_nif;
        }
        if (strcmp("nif_conf_authmode/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_conf_authmode_nif;
        }
        if (strcmp("nif_conf_rng/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_conf_rng_nif;
        }
        if (strcmp("nif_set_hostname/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_set_hostname_nif;
        }
        if (strcmp("nif_setup/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_setup_nif;
        }
        if (strcmp("nif_handshake_step/1", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_handshake_step_nif;
        }
        if (strcmp("nif_close_notify/1", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_close_notify_nif;
        }
        if (strcmp("nif_write/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_write_nif;
        }
        if (strcmp("nif_read/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_read_nif;
        }
#ifdef ATOMVM_SERVER_TLS
        if (strcmp("nif_x509_crt_init/0", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_x509_crt_init_nif;
        }
        if (strcmp("nif_x509_crt_parse/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_x509_crt_parse_nif;
        }
        if (strcmp("nif_pk_init/0", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_pk_init_nif;
        }
        if (strcmp("nif_pk_parse_key/3", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_pk_parse_key_nif;
        }
        if (strcmp("nif_conf_own_cert/3", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_conf_own_cert_nif;
        }
        if (strcmp("nif_conf_ca_chain/2", rest) == 0) {
            TRACE("Resolved platform nif %s ...\n", nifname);
            return &ssl_conf_ca_chain_nif;
        }
#endif // ATOMVM_SERVER_TLS
    }
    return NULL;
}

void otp_ssl_init(GlobalContext *global)
{
    ErlNifEnv env;
    erl_nif_env_partial_init_from_globalcontext(&env, global);
    entropycontext_resource_type = enif_init_resource_type(&env, "entropycontext", &EntropyContextResourceTypeInit, ERL_NIF_RT_CREATE, NULL);
    ctrdrbg_resource_type = enif_init_resource_type(&env, "ctr_drbg", &CtrDrbgResourceTypeInit, ERL_NIF_RT_CREATE, NULL);
    sslcontext_resource_type = enif_init_resource_type(&env, "sslcontext", &SSLContextResourceTypeInit, ERL_NIF_RT_CREATE, NULL);
    sslconfig_resource_type = enif_init_resource_type(&env, "sslconfig", &SSLConfigResourceTypeInit, ERL_NIF_RT_CREATE, NULL);
#ifdef ATOMVM_SERVER_TLS
    x509cert_resource_type = enif_init_resource_type(&env, "x509cert", &X509CertResourceTypeInit, ERL_NIF_RT_CREATE, NULL);
    pkcontext_resource_type = enif_init_resource_type(&env, "pkcontext", &PKContextResourceTypeInit, ERL_NIF_RT_CREATE, NULL);
#endif // ATOMVM_SERVER_TLS

#if defined(MBEDTLS_DEBUG_C) && defined(ENABLE_TRACE)
    mbedtls_debug_set_threshold(5);
#endif
}
