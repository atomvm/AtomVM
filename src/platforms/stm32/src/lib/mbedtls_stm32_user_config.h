/*
 * This file is part of AtomVM.
 *
 * Copyright 2026 Paul Guyot <pguyot@kallisys.net>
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

/* No include guard on purpose: with mbedTLS >= 4 this file is read twice
 * per translation unit (once from the TF-PSA-Crypto build_info.h, before
 * mbedtls_config.h, and once from the mbedTLS build_info.h, after it).
 * The second read is what makes the #undef directives below stick. */

#define MBEDTLS_PLATFORM_MS_TIME_ALT

#undef MBEDTLS_HAVE_TIME_DATE
#undef MBEDTLS_TIMING_C

#if (defined(MBEDTLS_VERSION_NUMBER) && MBEDTLS_VERSION_NUMBER < 0x04000000) \
    || (!defined(MBEDTLS_VERSION_NUMBER) && !defined(TF_PSA_CRYPTO_VERSION_NUMBER))
/* mbedTLS 3.x: PSA is unused on STM32 (sign/mac/streaming NIFs stay
 * disabled); entropy comes from sys_mbedtls_* (CTR_DRBG seeded by
 * mbedtls_hardware_poll over the TRNG). */
#define MBEDTLS_NO_PLATFORM_ENTROPY

#undef MBEDTLS_PSA_CRYPTO_C
#undef MBEDTLS_PSA_CRYPTO_STORAGE_C
#undef MBEDTLS_PSA_ITS_FILE_C
#undef MBEDTLS_PSA_CRYPTO_CLIENT
#undef MBEDTLS_PSA_INJECT_ENTROPY
#undef MBEDTLS_LMS_C
#else
/* mbedTLS >= 4 / TF-PSA-Crypto: PSA always stays enabled (it is the only
 * crypto path); entropy comes from the STM32 TRNG through the
 * mbedtls_platform_get_entropy() callback implemented in sys.c. TF-PSA
 * persistent storage (file ITS) is not available on bare metal. */
#define MBEDTLS_PSA_DRIVER_GET_ENTROPY
#define MBEDTLS_PLATFORM_ZEROIZE_ALT
#undef MBEDTLS_PSA_BUILTIN_GET_ENTROPY
#undef MBEDTLS_PSA_CRYPTO_STORAGE_C
#undef MBEDTLS_PSA_ITS_FILE_C
#undef MBEDTLS_LMS_C
/* Only the algorithms used by the STM32-enabled NIFs are kept (hash,
 * symmetric one-shot ciphers, PBKDF2-HMAC, random). The PSA-only NIFs
 * (sign/verify, MAC, AEAD, streaming crypto, key generation) are
 * disabled on STM32 via HAVE_PSA_CRYPTO, as on mbedTLS 3.x, so their
 * drivers are trimmed out here to fit the flash budget. Note: in
 * TF-PSA-Crypto the PSA_WANT_ALG_* symbols are the primary knobs; the
 * legacy MBEDTLS_*_C symbols are derived from them. */
#undef PSA_WANT_ALG_RSA_OAEP
#undef PSA_WANT_ALG_RSA_PKCS1V15_CRYPT
#undef PSA_WANT_ALG_RSA_PKCS1V15_SIGN
#undef PSA_WANT_ALG_RSA_PSS
#undef PSA_WANT_ALG_FFDH
#undef PSA_WANT_ALG_JPAKE
#undef PSA_WANT_ALG_TLS12_ECJPAKE_TO_PMS
#undef PSA_WANT_ALG_TLS12_PRF
#undef PSA_WANT_ALG_TLS12_PSK_TO_MS
#undef PSA_WANT_ALG_PBKDF2_AES_CMAC_PRF_128
#undef PSA_WANT_ALG_SHAKE128
#undef PSA_WANT_ALG_SHAKE256
#undef PSA_WANT_ALG_CCM
#undef PSA_WANT_ALG_CCM_STAR_NO_TAG
#undef PSA_WANT_ALG_GCM
#undef PSA_WANT_ALG_CHACHA20_POLY1305
#undef PSA_WANT_ALG_CMAC
#undef PSA_WANT_ALG_ECDH
#undef PSA_WANT_ALG_ECDSA
#undef PSA_WANT_ALG_DETERMINISTIC_ECDSA
#undef PSA_WANT_ALG_HKDF
#undef PSA_WANT_ALG_HKDF_EXTRACT
#undef PSA_WANT_ALG_HKDF_EXPAND
/* SHA3/RIPEMD160 hashing was never available on STM32 (mbedTLS 3.x
 * one-shot table); keep it that way to preserve flash headroom. */
#undef PSA_WANT_ALG_SHA3_224
#undef PSA_WANT_ALG_SHA3_256
#undef PSA_WANT_ALG_SHA3_384
#undef PSA_WANT_ALG_SHA3_512
#undef PSA_WANT_ALG_RIPEMD160
#endif

#undef MBEDTLS_FS_IO

#undef MBEDTLS_NET_C
#undef MBEDTLS_SSL_TLS_C
#undef MBEDTLS_SSL_CLI_C
#undef MBEDTLS_SSL_SRV_C
#undef MBEDTLS_SSL_SERVER_NAME_INDICATION
#undef MBEDTLS_SSL_DTLS_HELLO_VERIFY
#undef MBEDTLS_SSL_DTLS_ANTI_REPLAY
#undef MBEDTLS_SSL_DTLS_CONNECTION_ID
#undef MBEDTLS_SSL_PROTO_DTLS
#undef MBEDTLS_SSL_PROTO_TLS1_2
#undef MBEDTLS_SSL_PROTO_TLS1_3
#undef MBEDTLS_SSL_TLS1_3_COMPATIBILITY_MODE
#undef MBEDTLS_SSL_CONTEXT_SERIALIZATION
#undef MBEDTLS_SSL_KEEP_PEER_CERTIFICATE
#undef MBEDTLS_SSL_RENEGOTIATION
#undef MBEDTLS_SSL_TICKET_C
#undef MBEDTLS_SSL_COOKIE_C
#undef MBEDTLS_SSL_CACHE_C
#undef MBEDTLS_X509_USE_C
#undef MBEDTLS_X509_RSASSA_PSS_SUPPORT
#undef MBEDTLS_X509_CREATE_C
#undef MBEDTLS_X509_CRT_PARSE_C
#undef MBEDTLS_X509_CRL_PARSE_C
#undef MBEDTLS_X509_CSR_PARSE_C
#undef MBEDTLS_X509_CRT_WRITE_C
#undef MBEDTLS_X509_CSR_WRITE_C
#undef MBEDTLS_PKCS7_C

#undef MBEDTLS_SELF_TEST
