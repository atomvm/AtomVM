/*
 * This file is part of AtomVM.
 *
 * Copyright 2026 Peter M <petermm@gmail.com>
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

#include <float.h>
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "float_utils.h"
#include "unlocalized.h"

#define TEST_ASSERT(cond)                                                         \
    do {                                                                          \
        if (!(cond)) {                                                            \
            fprintf(stderr, "Assertion failed (%s:%d): %s\n", __FILE__, __LINE__, \
                #cond);                                                           \
            abort();                                                              \
        }                                                                         \
    } while (0)

#ifdef FLOAT_UTILS_ENABLE_DOUBLE_API

static uint64_t double_to_u64(double d)
{
    uint64_t u;
    memcpy(&u, &d, sizeof(u));
    return u;
}

static double u64_to_double(uint64_t u)
{
    double d;
    memcpy(&d, &u, sizeof(d));
    return d;
}

static void check_double_roundtrip(double v)
{
    char buf[DOUBLE_WRITE_TO_ASCII_BUF_LEN];
    int len = double_write_to_ascii_buf(v, FloatFormatShort, 0, buf);
    TEST_ASSERT(len > 0 && len < DOUBLE_WRITE_TO_ASCII_BUF_LEN);
    TEST_ASSERT((int) strlen(buf) == len);
    TEST_ASSERT(unlocalized_validate_bare_float_format(buf, (size_t) len));

    double parsed = 0.0;
    TEST_ASSERT(unlocalized_strtod(buf, (size_t) len, &parsed) == 0);
    TEST_ASSERT(double_to_u64(parsed) == double_to_u64(v));
}

static void check_double_exact(double v, const char *expected)
{
    char buf[DOUBLE_WRITE_TO_ASCII_BUF_LEN];
    int len = double_write_to_ascii_buf(v, FloatFormatShort, 0, buf);
    TEST_ASSERT(len > 0 && len < DOUBLE_WRITE_TO_ASCII_BUF_LEN);
    TEST_ASSERT((int) strlen(buf) == len);
    TEST_ASSERT(strcmp(buf, expected) == 0);
}

static uint64_t xorshift64(uint64_t *state)
{
    uint64_t x = *state;
    x ^= x << 13;
    x ^= x >> 7;
    x ^= x << 17;
    *state = x;
    return x;
}

static void test_double_short(void)
{
    static const struct
    {
        uint64_t bits;
        const char *expected;
    } exact_vectors[] = {
        { UINT64_C(0x0000000000000000), "0.0" },
        { UINT64_C(0x8000000000000000), "-0.0" },
        { UINT64_C(0x0000000000000001), "5.0e-324" },
        { UINT64_C(0x000fffffffffffff), "2.225073858507201e-308" },
        { UINT64_C(0x0010000000000000), "2.2250738585072014e-308" },
        { UINT64_C(0x7fefffffffffffff), "1.7976931348623157e308" },
        { UINT64_C(0x4340000000000000), "9.007199254740992e15" },
        { UINT64_C(0x433fffffffffffff), "9007199254740991.0" },
        { UINT64_C(0x4340000000000001), "9.007199254740994e15" },
        { UINT64_C(0x44b52d02c7e14af6), "1.0e23" },
        { UINT64_C(0x091d05244fe5066a), "9.0e-265" },
        { UINT64_C(0x5a09a3b3a7cbee39), "5.423717798060526e125" },
        { UINT64_C(0x042abf967a02295c), "1.372371880954233e-288" },
        { UINT64_C(0x438dd632f2d1235d), "2.6874523632352758e17" },
        { UINT64_C(0x3f1a36e2eb1c432d), "0.0001" },
        { UINT64_C(0x3ee4f8b588e368f1), "1.0e-5" },
        { UINT64_C(0x40a3880000000000), "2.5e3" },
        { UINT64_C(0x3ff0000000000000), "1.0" },
        { UINT64_C(0x432fffffffffffff), "4503599627370495.5" },
        { UINT64_C(0x4330000000000000), "4503599627370496.0" },
        { UINT64_C(0x7fe0000000000000), "8.98846567431158e307" }
    };

    for (size_t i = 0; i < sizeof(exact_vectors) / sizeof(exact_vectors[0]); i++) {
        double v = u64_to_double(exact_vectors[i].bits);
        check_double_roundtrip(v);
#ifndef AVM_FLOAT_USE_LIBC
        check_double_exact(v, exact_vectors[i].expected);
#endif
    }

#ifdef AVM_FLOAT_USE_LIBC
    char buf[DOUBLE_WRITE_TO_ASCII_BUF_LEN];
    int len = double_write_to_ascii_buf(u64_to_double(UINT64_C(0x4340000000000000)),
        FloatFormatShort, 0, buf);
    TEST_ASSERT(len > 0 && strchr(buf, 'e') != NULL);
    check_double_exact(0.0, "0.0");
    check_double_exact(-0.0, "-0.0");
#endif

    /* Subnormal boundaries and exact powers of 2 across full exponent range. */
    for (int i = 0; i < 52; i++) {
        uint64_t sub = UINT64_C(1) << i;
        check_double_roundtrip(u64_to_double(sub));
        check_double_roundtrip(u64_to_double(sub | UINT64_C(0x8000000000000000)));
        check_double_roundtrip(u64_to_double(sub | UINT64_C(0x0005555555555555)));
    }
    for (int exp = 1; exp < 2047; exp++) {
        uint64_t pow2 = ((uint64_t) exp) << 52;
        check_double_roundtrip(u64_to_double(pow2));
        check_double_roundtrip(u64_to_double(pow2 | 1));
        check_double_roundtrip(u64_to_double(pow2 | UINT64_C(0x000fffffffffffff)));
    }

    /* Compact-table exact-multiple stress zone (exp_bits in [1075, 1110]). */
    uint64_t rng = UINT64_C(0x123456789abcdef0);
    for (int exp = 1075; exp <= 1110; exp++) {
        for (int j = 0; j < 100; j++) {
            uint64_t frac = xorshift64(&rng) & UINT64_C(0x000fffffffffffff);
            check_double_roundtrip(u64_to_double((((uint64_t) exp) << 52) | frac));
        }
    }

    /* 20,000 pseudo-random finite doubles (uniform over 64-bit IEEE bit patterns). */
    for (int i = 0; i < 20000; i++) {
        uint64_t bits = xorshift64(&rng);
        if ((bits & UINT64_C(0x7ff0000000000000)) == UINT64_C(0x7ff0000000000000)) {
            bits &= UINT64_C(0xffefffffffffffff);
        }
        check_double_roundtrip(u64_to_double(bits));
    }
}

#else /* FLOAT_UTILS_ENABLE_FLOAT_API */

static uint32_t float_to_u32(float f)
{
    uint32_t u;
    memcpy(&u, &f, sizeof(u));
    return u;
}

static float u32_to_float(uint32_t u)
{
    float f;
    memcpy(&f, &u, sizeof(f));
    return f;
}

static void check_float_roundtrip(float v)
{
    char buf[DOUBLE_WRITE_TO_ASCII_BUF_LEN];
    int len = float_write_to_ascii_buf(v, FloatFormatShort, 0, buf);
    TEST_ASSERT(len > 0 && len < DOUBLE_WRITE_TO_ASCII_BUF_LEN);
    TEST_ASSERT((int) strlen(buf) == len);
    TEST_ASSERT(unlocalized_validate_bare_float_format(buf, (size_t) len));

    float parsed = 0.0f;
    TEST_ASSERT(unlocalized_strtof(buf, (size_t) len, &parsed) == 0);
    TEST_ASSERT(float_to_u32(parsed) == float_to_u32(v));
}

static void test_float_short(void)
{
    check_float_roundtrip(0.0f);
    check_float_roundtrip(-0.0f);
    check_float_roundtrip(3.14f);
    check_float_roundtrip(-1.5f);
    check_float_roundtrip(FLT_MIN);
    check_float_roundtrip(FLT_MAX);
    check_float_roundtrip(u32_to_float(UINT32_C(0x00000001)));
    check_float_roundtrip(u32_to_float(UINT32_C(0x007fffff)));
}

#endif /* FLOAT_UTILS_ENABLE_DOUBLE_API */

int main(void)
{
#ifdef FLOAT_UTILS_ENABLE_DOUBLE_API
    test_double_short();
#else
    test_float_short();
#endif
    return 0;
}
