/*
 * This file is part of AtomVM.
 *
 * Copyright 2026 Davide Bettio <davide@uninstall.it>
 * Copyright 2026 Peter M <petermm@gmail.com>
 *
 * Shortest float formatting uses Russ Cox's unrounded scaling (uscale)
 * algorithm: https://research.swtch.com/fp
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

#include "float_utils.h"

#include <assert.h>
#include <float.h>
#include <math.h>
#include <stdbool.h>
#include <stdint.h>
#include <string.h>

#include "unlocalized.h"
#include "utils.h"

#ifdef FLOAT_UTILS_ENABLE_DOUBLE_API
_Static_assert(sizeof(double) == sizeof(uint64_t), "double must be 64 bits");
_Static_assert(DBL_MANT_DIG == 53, "double must be IEEE 754 binary64");
#endif

#if defined(__GNUC__) || defined(__clang__)
#define FP_NOINLINE __attribute__((noinline))
#define FP_FORCE_INLINE __attribute__((always_inline)) inline
#elif defined(_MSC_VER)
#define FP_NOINLINE __declspec(noinline)
#define FP_FORCE_INLINE __forceinline
#else
#define FP_NOINLINE
#define FP_FORCE_INLINE inline
#endif

#if defined(_MSC_VER) && defined(_M_X64) && !defined(AVM_FLOAT_USE_LIBC) && defined(FLOAT_UTILS_ENABLE_DOUBLE_API)
#include <intrin.h>
#endif

#if defined(FLOAT_UTILS_ENABLE_DOUBLE_API) && defined(AVM_FLOAT_USE_LIBC)
static inline uint64_t cast_u64(double d)
{
    uint64_t u;
    memcpy(&u, &d, sizeof(u));
    return u;
}
#endif

#if defined(FLOAT_UTILS_ENABLE_FLOAT_API) || (defined(FLOAT_UTILS_ENABLE_DOUBLE_API) && defined(AVM_FLOAT_USE_LIBC))
/*
 * Post-process %g output to match Erlang/OTP short format:
 *  - Ensure decimal point with at least one fractional digit
 *  - Normalize exponent: lowercase 'e', remove '+', remove leading zeros
 */
static int fixup_g_format(char *buf, int len)
{
    /* Find 'e' or 'E' */
    char *e_pos = NULL;
    for (int i = 0; i < len; i++) {
        if (buf[i] == 'e' || buf[i] == 'E') {
            e_pos = buf + i;
            break;
        }
    }

    if (e_pos) {
        /* Normalize to lowercase */
        *e_pos = 'e';

        /* Ensure decimal point exists before 'e' */
        if (!memchr(buf, '.', e_pos - buf)) {
            int e_len = len - (e_pos - buf);
            memmove(e_pos + 2, e_pos, e_len + 1);
            e_pos[0] = '.';
            e_pos[1] = '0';
            len += 2;
            e_pos += 2;
        }

        /* Remove '+' from positive exponent: "e+10" -> "e10" */
        if (e_pos[1] == '+') {
            int tail = len - (e_pos + 2 - buf);
            memmove(e_pos + 1, e_pos + 2, tail + 1);
            len--;
        }

        /* Remove leading zeros from exponent: "e-05" -> "e-5", "e02" -> "e2" */
        char *exp_start = e_pos + 1;
        if (*exp_start == '-') {
            exp_start++;
        }
        char *first_nonzero = exp_start;
        while (*first_nonzero == '0' && first_nonzero[1] != '\0') {
            first_nonzero++;
        }
        if (first_nonzero > exp_start) {
            int shift = first_nonzero - exp_start;
            int tail = len - (first_nonzero - buf);
            memmove(exp_start, first_nonzero, tail + 1);
            len -= shift;
        }
    } else {
        /* No exponent - ensure decimal point exists */
        if (!memchr(buf, '.', len)) {
            buf[len++] = '.';
            buf[len++] = '0';
            buf[len] = '\0';
        }
    }

    return len;
}
#endif /* FLOAT_UTILS_ENABLE_FLOAT_API || AVM_FLOAT_USE_LIBC */

#ifdef FLOAT_UTILS_ENABLE_DOUBLE_API

#ifdef AVM_FLOAT_USE_LIBC

#define D64_SIGN UINT64_C(0x8000000000000000)
/* 2^53: threshold for forcing scientific notation in short format */
#define TWO_POW_53 9007199254740992.0

static int dtoa_short_snprintf(double v, char *dst)
{
    uint64_t u64 = cast_u64(v);
    char *s2 = dst;
    assert(dst);

    if ((u64 & D64_SIGN) != 0) {
        *s2++ = '-';
        v = -v;
        u64 = cast_u64(v);
    }
    if (!u64) {
        *s2++ = '0';
        *s2++ = '.';
        *s2++ = '0';
        *s2 = '\0';
        return (int) (s2 - dst);
    }

    const char *fmt = (v >= TWO_POW_53) ? "%.16e" : "%.17g";
    int fb_len = unlocalized_snprintf(s2, 64, fmt, v);
    if (fb_len < 0 || fb_len >= 64) {
        return -1;
    }
    fb_len = fixup_g_format(s2, fb_len);
    return fb_len + (int) (s2 - dst);
}

#else /* !AVM_FLOAT_USE_LIBC — uscale shortest formatting */

#include "float_utils_pow10.h"

/* ------------------------------------------------------------------ */
/*  64x64 -> 128 bit multiplication & small helpers                   */
/* ------------------------------------------------------------------ */

#if defined(AVM_FLOAT_SHORT_FAST) || defined(__SIZEOF_INT128__) || (defined(_MSC_VER) && defined(_M_X64))
#define FP_MUL64_ATTR inline
#else
#define FP_MUL64_ATTR FP_NOINLINE
#endif

#ifdef AVM_FLOAT_SHORT_FAST
#define FP_STICKY_THRESH 1
#else
/*
 * The compact S=27 factorized pow10 approximation has 0 <= eps < 2.52 ULPs
 * at bit 0 of the 128-bit multiplier, so exact multiples yield
 * (mid - mid2) <= 3, while continued-fraction analysis across all 617
 * exponents guarantees every non-exact IEEE-754 double has (mid - mid2) >= 11.
 */
#define FP_STICKY_THRESH 3
#endif

static FP_MUL64_ATTR void fp_mul64(uint64_t a, uint64_t b, uint64_t *hip, uint64_t *lop)
{
#if defined(__SIZEOF_INT128__)
    __extension__ typedef unsigned __int128 fp_uint128_t;
    fp_uint128_t p = (fp_uint128_t) a * (fp_uint128_t) b;
    *lop = (uint64_t) p;
    *hip = (uint64_t) (p >> 64);
#elif defined(_MSC_VER) && defined(_M_X64)
    *lop = _umul128(a, b, hip);
#else
    uint64_t a0 = (uint32_t) a;
    uint64_t a1 = a >> 32;
    uint64_t b0 = (uint32_t) b;
    uint64_t b1 = b >> 32;
    uint64_t w0 = a0 * b0;
    uint64_t t = a1 * b0 + (w0 >> 32);
    uint64_t w1 = (uint32_t) t;
    uint64_t w2 = t >> 32;
    w1 += a0 * b1;
    *hip = a1 * b1 + w2 + (w1 >> 32);
    *lop = (w1 << 32) | (uint32_t) w0;
#endif
}

static inline int fp_clz64(uint64_t x)
{
#if defined(__GNUC__) || defined(__clang__)
    return __builtin_clzll(x);
#elif defined(_MSC_VER) && defined(_M_X64)
    unsigned long i;
    _BitScanReverse64(&i, x);
    return 63 - (int) i;
#else
    int n = 0;
    if ((x >> 32) == 0) {
        n += 32;
        x <<= 32;
    }
    if ((x >> 48) == 0) {
        n += 16;
        x <<= 16;
    }
    if ((x >> 56) == 0) {
        n += 8;
        x <<= 8;
    }
    if ((x >> 60) == 0) {
        n += 4;
        x <<= 4;
    }
    if ((x >> 62) == 0) {
        n += 2;
        x <<= 2;
    }
    if ((x >> 63) == 0) {
        n += 1;
    }
    return n;
#endif
}

#ifdef AVM_FLOAT_SHORT_FAST
static inline int fp_bits_len64(uint64_t x)
{
    return 64 - fp_clz64(x);
}

static inline uint64_t fp_rotr64(uint64_t x, int s)
{
    return (x >> s) | (x << (64 - s));
}

/* 10**d for d in [0, 17] (shortest binary64 has at most 17 digits). */
static const uint64_t fp_uint64_pow10[] = {
    UINT64_C(1), UINT64_C(10), UINT64_C(100), UINT64_C(1000), UINT64_C(10000), UINT64_C(100000),
    UINT64_C(1000000), UINT64_C(10000000), UINT64_C(100000000), UINT64_C(1000000000),
    UINT64_C(10000000000), UINT64_C(100000000000), UINT64_C(1000000000000),
    UINT64_C(10000000000000), UINT64_C(100000000000000), UINT64_C(1000000000000000),
    UINT64_C(10000000000000000), UINT64_C(100000000000000000)
};
#endif

/* floor(log10(2**x)) */
static inline int fp_log10_pow2(int x)
{
    return (int) (((int64_t) x * 78913) >> 18);
}

/* floor(log2(10**x)) */
static inline int fp_log2_pow10(int x)
{
    return (int) (((int64_t) x * 108853) >> 15);
}

/* floor(log10(3/4 * 2**e)) */
static inline int fp_skewed(int e)
{
    return (int) (((int64_t) e * 631305 - 261663) >> 21);
}

/* ------------------------------------------------------------------ */
/*  Unrounded scaling core                                            */
/* ------------------------------------------------------------------ */

/* u represents a value with two bits below the binary point. */
typedef uint64_t fp_unrounded;

static inline uint64_t fp_ufloor(fp_unrounded u)
{
    return u >> 2;
}

static inline uint64_t fp_uceil(fp_unrounded u)
{
    return (u + 3) >> 2;
}

static inline fp_unrounded fp_unudge(fp_unrounded u, int d)
{
    return u + (fp_unrounded) d;
}

static inline uint64_t fp_uround(fp_unrounded u)
{
    return (u + 1 + ((u >> 2) & 1)) >> 2;
}

#ifdef AVM_FLOAT_SHORT_FAST

static inline fp_unrounded fp_uscale_from_prod(
    uint64_t hi, uint64_t mid, uint64_t x, uint64_t pm_lo, int s)
{
    uint64_t sticky = 1;

    if (UNLIKELY((hi & ((UINT64_C(1) << s) - 1)) == 0)) {
        uint64_t mid2, low2;
        fp_mul64(x, pm_lo, &mid2, &low2);
        (void) low2;
        sticky = (mid - mid2 > FP_STICKY_THRESH);
        hi -= (mid < mid2);
    }
    return (hi >> s) | sticky;
}

static inline fp_unrounded fp_uscale_raw(uint64_t x, uint64_t pm_hi, uint64_t pm_lo, int s)
{
    uint64_t hi, mid;

    fp_mul64(x, pm_hi, &hi, &mid);
    return fp_uscale_from_prod(hi, mid, x, pm_lo, s);
}

static inline void fp_pow10_factor(int p, uint64_t *pm_hi, uint64_t *pm_lo)
{
    int idx = p - FP_POW10_MIN;
    *pm_hi = fp_pow10[idx][0];
    *pm_lo = fp_pow10[idx][1];
}

static inline void fp_prescale(
    int e, int p, int lp, uint64_t *pm_hi, uint64_t *pm_lo, int *s)
{
    fp_pow10_factor(p, pm_hi, pm_lo);
    *s = -(e + lp + 3);
}

#else /* !AVM_FLOAT_SHORT_FAST */

static inline fp_unrounded fp_uscale_raw(uint64_t x, uint64_t pm_hi, uint64_t pm_lo, int s)
{
    uint64_t hi, mid;
    uint64_t sticky = 1;

    fp_mul64(x, pm_hi, &hi, &mid);
    if (UNLIKELY((hi & ((UINT64_C(1) << s) - 1)) == 0)) {
        uint64_t mid2, low2;
        fp_mul64(x, pm_lo, &mid2, &low2);
        (void) low2;
        sticky = (mid - mid2 > FP_STICKY_THRESH);
        hi -= (mid < mid2);
    }
    return (hi >> s) | sticky;
}

static FP_NOINLINE void fp_pow10_factor(int p, uint64_t *pm_hi, uint64_t *pm_lo)
{
    unsigned u = (unsigned) (p + FP_POW10_COARSE_OFFSET);
    unsigned q = (u * 2428U) >> 16; /* exact u / 27 for u in [0, 675] */
    unsigned r = u - q * FP_POW10_COARSE_STEP;
    uint64_t res_hi = fp_pow10_coarse[q][0];
    uint64_t res_lo = fp_pow10_coarse[q][1];

    if (r != 0) {
        uint64_t f5 = 1;
        for (unsigned i = 0; i < r; i++) {
            f5 += f5 << 2;
        }
        uint64_t p0_hi, w0, w2, p1_lo;
        fp_mul64(res_lo, f5, &p0_hi, &w0);
        fp_mul64(res_hi, f5, &w2, &p1_lo);
        uint64_t w1 = p1_lo + p0_hi;
        w2 += (w1 < p1_lo);
        int lz = fp_clz64(w2);
        int sh = 64 - lz;
        res_hi = (w2 << lz) | (w1 >> sh);
        res_lo = (w1 << lz) | (w0 >> sh);
        if ((w0 << lz) != 0) {
            res_lo++;
            res_hi += (res_lo == 0);
        }
    }
    *pm_lo = UINT64_C(0) - res_lo;
    *pm_hi = res_hi + (res_lo != 0);
}

static inline void fp_prescale(
    int e, int p, int lp, uint64_t *pm_hi, uint64_t *pm_lo, int *s)
{
    fp_pow10_factor(p, pm_hi, pm_lo);
    *s = -(e + lp + 3);
}

#endif /* AVM_FLOAT_SHORT_FAST */

static inline uint64_t fp_double_to_bits(double f)
{
    uint64_t bits;

    memcpy(&bits, &f, sizeof(bits));
#ifdef DOUBLE_MIDDLE_ENDIAN
    bits = (bits << 32) | (bits >> 32);
#endif
    return bits;
}

static inline double fp_bits_to_double(uint64_t bits)
{
    double f;

#ifdef DOUBLE_MIDDLE_ENDIAN
    bits = (bits << 32) | (bits >> 32);
#endif
    memcpy(&f, &bits, sizeof(f));
    return f;
}

static inline void fp_unpack64_bits(uint64_t b, uint64_t *mp, int *ep)
{
    uint64_t m = (b & ((UINT64_C(1) << 52) - 1)) << 11;
    int e = (int) ((b >> 52) & 0x7ff) - 1086;

    if (e == -1086) {
        e = -1085;
        int s = fp_clz64(m);
        m <<= s;
        e -= s;
    } else {
        m |= UINT64_C(1) << 63;
    }

    *mp = m;
    *ep = e;
}

/* ------------------------------------------------------------------ */
/*  Shortest decimal computation & ASCII formatting                   */
/* ------------------------------------------------------------------ */

typedef struct
{
    uint64_t d;
    int p;
} FpDecimal;

static inline uint64_t fp_div10(uint64_t x)
{
    uint64_t hi, lo;

    fp_mul64(x, UINT64_C(0xcccccccccccccccd), &hi, &lo);
    (void) lo;
    return hi >> 3;
}

static const char fp_i2a[] = "00010203040506070809"
                             "10111213141516171819"
                             "20212223242526272829"
                             "30313233343536373839"
                             "40414243444546474849"
                             "50515253545556575859"
                             "60616263646566676869"
                             "70717273747576777879"
                             "80818283848586878889"
                             "90919293949596979899";

#ifdef AVM_FLOAT_SHORT_FAST

static inline uint64_t fp_div1e8(uint64_t x)
{
    uint64_t hi, lo;

    fp_mul64(x, UINT64_C(0xabcc77118461cefd), &hi, &lo);
    (void) lo;
    return hi >> 26;
}

static inline FpDecimal fp_trim_zeros(uint64_t x, int p)
{
    const uint64_t max_uint64 = ~UINT64_C(0);
    const uint64_t div1e8m = UINT64_C(0xc767074b22e90e21);
    const uint64_t div1e4m = UINT64_C(0xd288ce703afb7e91);
    const uint64_t div1e2m = UINT64_C(0x8f5c28f5c28f5c29);
    const uint64_t div1e1m = UINT64_C(0xcccccccccccccccd);
    const uint64_t div1e8le = max_uint64 / 100000000;
    const uint64_t div1e4le = max_uint64 / 10000;
    const uint64_t div1e2le = max_uint64 / 100;
    const uint64_t div1e1le = max_uint64 / 10;
    uint64_t d;
    FpDecimal r;

    if ((d = fp_rotr64(x * div1e1m, 1)) <= div1e1le) {
        x = d;
        p++;
    } else {
        r.d = x;
        r.p = p;
        return r;
    }

    if ((d = fp_rotr64(x * div1e8m, 8)) <= div1e8le) {
        x = d;
        p += 8;
    }
    if ((d = fp_rotr64(x * div1e4m, 4)) <= div1e4le) {
        x = d;
        p += 4;
    }
    if ((d = fp_rotr64(x * div1e2m, 2)) <= div1e2le) {
        x = d;
        p += 2;
    }
    if ((d = fp_rotr64(x * div1e1m, 1)) <= div1e1le) {
        x = d;
        p += 1;
    }

    r.d = x;
    r.p = p;
    return r;
}

/*
 * Cold path for fp_short(): subnormals and exact powers of two (~0.05% of inputs).
 */
static FP_NOINLINE FpDecimal fp_short_slow(uint64_t bits)
{
    uint64_t m, min, max, dmin, dmax, d;
    int e, p, b, odd, lp, s;
    uint64_t pm_hi, pm_lo;
    FpDecimal res;

    fp_unpack64_bits(bits, &m, &e);

    b = 11;
    if (UNLIKELY(m == (UINT64_C(1) << 63) && e > -1085)) {
        p = -fp_skewed(e + b);
        min = m - (UINT64_C(1) << (b - 2));
    } else {
        if (UNLIKELY(e < -1085)) {
            b = 11 + (-1085 - e);
        }
        p = -fp_log10_pow2(e + b);
        min = m - (UINT64_C(1) << (b - 1));
    }
    max = m + (UINT64_C(1) << (b - 1));
    odd = (int) ((m >> b) & 1);

    lp = fp_log2_pow10(p);
    fp_prescale(e, p, lp, &pm_hi, &pm_lo, &s);

    dmin = fp_uceil(fp_unudge(fp_uscale_raw(min, pm_hi, pm_lo, s), +odd));
    dmax = fp_ufloor(fp_unudge(fp_uscale_raw(max, pm_hi, pm_lo, s), -odd));

    d = fp_div10(dmax);
    if (d * 10 >= dmin) {
        return fp_trim_zeros(d, -(p - 1));
    }

    d = dmin;
    if (d < dmax) {
        d = fp_uround(fp_uscale_raw(m, pm_hi, pm_lo, s));
    }
    res.d = d;
    res.p = -p;
    return res;
}

/*
 * Fast path for normal, non-power-of-two doubles (~99.95% of inputs).
 */
static inline FpDecimal fp_short(uint64_t bits)
{
    uint64_t frac = bits & ((UINT64_C(1) << 52) - 1);
    int exp_bits = (int) ((bits >> 52) & 0x7ff);
    uint64_t m, dmin, dmax, d;
    int e, p, odd, lp, s;
    uint64_t pm_hi, pm_lo;
    uint64_t prod_hi, prod_lo, delta_hi, delta_lo;
    uint64_t min_hi, min_lo, max_hi, max_lo;
    FpDecimal res;

    if (UNLIKELY(exp_bits == 0 || frac == 0)) {
        return fp_short_slow(bits);
    }

    m = (UINT64_C(1) << 63) | (frac << 11);
    e = exp_bits - 1086;
    p = -fp_log10_pow2(e + 11);
    odd = (int) (frac & 1);
    lp = fp_log2_pow10(p);
    fp_prescale(e, p, lp, &pm_hi, &pm_lo, &s);

    fp_mul64(m, pm_hi, &prod_hi, &prod_lo);
    delta_hi = pm_hi >> 54;
    delta_lo = pm_hi << 10;
    min_lo = prod_lo - delta_lo;
    min_hi = prod_hi - delta_hi - (prod_lo < delta_lo);
    max_lo = prod_lo + delta_lo;
    max_hi = prod_hi + delta_hi + (max_lo < prod_lo);

    dmin = fp_uceil(fp_unudge(
        fp_uscale_from_prod(min_hi, min_lo, m - (UINT64_C(1) << 10), pm_lo, s), +odd));
    dmax = fp_ufloor(fp_unudge(
        fp_uscale_from_prod(max_hi, max_lo, m + (UINT64_C(1) << 10), pm_lo, s), -odd));

    d = fp_div10(dmax);
    if (d * 10 >= dmin) {
        return fp_trim_zeros(d, -(p - 1));
    }
    {
        uint64_t u = fp_uscale_from_prod(prod_hi, prod_lo, m, pm_lo, s);
        uint64_t dmid = fp_uround(u);
        d = (dmin < dmax) ? dmid : dmin;
    }
    res.d = d;
    res.p = -p;
    return res;
}

/*
 * Fast path for exact integers in [1, 2**53) (common in JSON and Erlang terms).
 * Returns r.d != 0 if handled (caller rejects +/-0.0 earlier).
 */
static inline FpDecimal fp_small_int(uint64_t bits)
{
    unsigned exp_bits = (unsigned) ((bits >> 52) & 0x7ff);
    FpDecimal r = { 0, 0 };

    if (exp_bits < 1023 || exp_bits > 1075) {
        return r;
    }

    int k = 1075 - (int) exp_bits;
    uint64_t frac = bits & UINT64_C(0x000fffffffffffff);
    uint64_t m2 = (UINT64_C(1) << 52) | frac;
    if ((m2 & ((UINT64_C(1) << k) - 1)) != 0) {
        return r;
    }

    m2 >>= k;
    int p = 0;
    for (;;) {
        uint64_t q = fp_div10(m2);
        if (m2 - q * 10 != 0) {
            break;
        }
        m2 = q;
        p++;
    }
    r.d = m2;
    r.p = p;
    return r;
}

static inline int fp_count_digits(uint64_t d)
{
    int nd = fp_log10_pow2(fp_bits_len64(d));
    return nd + (d >= fp_uint64_pow10[nd]);
}

static inline void fp_write_8digits(char *dst, uint32_t v)
{
    uint32_t hi = (uint32_t) (((uint64_t) v * UINT64_C(109951163)) >> 40);
    uint32_t lo = v - hi * 10000U;
    uint32_t h1 = (hi * 5243U) >> 19;
    uint32_t h0 = hi - h1 * 100U;
    uint32_t l1 = (lo * 5243U) >> 19;
    uint32_t l0 = lo - l1 * 100U;

    memcpy(dst + 0, fp_i2a + h1 * 2U, 2);
    memcpy(dst + 2, fp_i2a + h0 * 2U, 2);
    memcpy(dst + 4, fp_i2a + l1 * 2U, 2);
    memcpy(dst + 6, fp_i2a + l0 * 2U, 2);
}

/* Format exactly nd digits of d (no leading zeros) into dst. */
static inline void fp_format_digits(char *dst, uint64_t d, int nd)
{
    int i = nd;

    /*
     * A shortest double representation has at most 17 digits, so at
     * most two 8-digit chunks are needed.
     */
    if (nd > 8) {
        uint64_t q = fp_div1e8(d);
        uint32_t r = (uint32_t) (d - q * UINT64_C(100000000));

        fp_write_8digits(dst + nd - 8, r);
        nd -= 8;
        d = q;
        if (nd > 8) {
            /* 17 digits: d is in [100000000, 999999999]. */
            uint32_t d32 = (uint32_t) d;
            uint32_t top = (uint32_t) fp_div1e8(d32);

            dst[0] = (char) ('0' + top);
            fp_write_8digits(dst + 1, d32 - top * 100000000U);
            return;
        }
        i = nd;
    }

    uint32_t x = (uint32_t) d;
    if (nd == 8) {
        fp_write_8digits(dst, x);
        return;
    }
    if (i >= 4) {
        uint32_t q = (uint32_t) (((uint64_t) x * UINT64_C(109951163)) >> 40);
        uint32_t c = x - q * 10000U;
        uint32_t hi = (c * 5243U) >> 19;
        uint32_t lo = c - hi * 100U;

        memcpy(dst + i - 4, fp_i2a + hi * 2U, 2);
        memcpy(dst + i - 2, fp_i2a + lo * 2U, 2);
        x = q;
        i -= 4;
    }
    if (i >= 2) {
        uint32_t q = (x * 5243U) >> 19;
        uint32_t c = x - q * 100U;

        memcpy(dst + i - 2, fp_i2a + c * 2U, 2);
        x = q;
        i -= 2;
    }
    if (i == 1) {
        dst[0] = (char) ('0' + x);
    }
}

static FP_FORCE_INLINE int fp_format_exponent(char *dst, int p)
{
    int neg = (p < 0);
    int ap = neg ? -p : p;
    int len = neg;

    dst[0] = '-';
    if (ap >= 100) {
        int q = (ap * 5243) >> 19;

        dst[len++] = (char) ('0' + q);
        memcpy(dst + len, fp_i2a + (ap - q * 100) * 2, 2);
        len += 2;
    } else {
        int ge10 = (ap >= 10);
        const char *pair = fp_i2a + ap * 2;

        dst[len] = pair[1 - ge10];
        dst[len + 1] = pair[1];
        len += 1 + ge10;
    }
    return len;
}

#else /* !AVM_FLOAT_SHORT_FAST — compact shortest formatter */

/*
 * Single unified shortest decimal solver covering normals, powers of 2, and
 * subnormals without separate fast/slow paths.
 */
static FpDecimal fp_short(uint64_t bits)
{
    uint64_t m, min, max, dmin, dmax, d;
    int e, p, b, odd, lp, s;
    uint64_t pm_hi, pm_lo;
    FpDecimal res;

    fp_unpack64_bits(bits, &m, &e);

    b = 11;
    if (UNLIKELY(m == (UINT64_C(1) << 63) && e > -1085)) {
        p = -fp_skewed(e + b);
        min = m - (UINT64_C(1) << (b - 2));
    } else {
        if (UNLIKELY(e < -1085)) {
            b = 11 + (-1085 - e);
        }
        p = -fp_log10_pow2(e + b);
        min = m - (UINT64_C(1) << (b - 1));
    }
    max = m + (UINT64_C(1) << (b - 1));
    odd = (int) ((m >> b) & 1);

    lp = fp_log2_pow10(p);
    fp_prescale(e, p, lp, &pm_hi, &pm_lo, &s);

    dmin = fp_uceil(fp_unudge(fp_uscale_raw(min, pm_hi, pm_lo, s), +odd));
    dmax = fp_ufloor(fp_unudge(fp_uscale_raw(max, pm_hi, pm_lo, s), -odd));

    d = fp_div10(dmax);
    if (d * 10 >= dmin) {
        int p_out = -(p - 1);
        for (;;) {
            uint64_t q = fp_div10(d);
            if (d - q * 10 != 0) {
                break;
            }
            d = q;
            p_out++;
        }
        res.d = d;
        res.p = p_out;
        return res;
    }

    d = dmin;
    if (d < dmax) {
        d = fp_uround(fp_uscale_raw(m, pm_hi, pm_lo, s));
    }
    res.d = d;
    res.p = -p;
    return res;
}

static int fp_format_digits_rev(char *rev, uint64_t d)
{
    int nd = 0;

    while (d >= 100) {
        /* Exact floor(d / 100) for d <= 15534100272597517099 (binary64 shortest has d < 10^17). */
        uint64_t hi, lo;
        fp_mul64(d, UINT64_C(0xa3d70a3d70a3d70b), &hi, &lo);
        (void) lo;
        uint64_t q = hi >> 6;
        unsigned rem = (unsigned) (d - q * 100);
        rev[nd++] = fp_i2a[rem * 2 + 1];
        rev[nd++] = fp_i2a[rem * 2];
        d = q;
    }
    if (d >= 10) {
        unsigned rem = (unsigned) d;
        rev[nd++] = fp_i2a[rem * 2 + 1];
        rev[nd++] = fp_i2a[rem * 2];
    } else {
        rev[nd++] = (char) ('0' + d);
    }
    return nd;
}

static int fp_format_exponent(char *dst, int p)
{
    char tmp[INT32_WRITE_TO_ASCII_BUF_LEN];
    char *end = tmp + sizeof(tmp);
    size_t exp_len = int32_write_to_ascii_buf(p, 10, end);
    memcpy(dst, end - exp_len, exp_len);
    return (int) exp_len;
}

#endif /* AVM_FLOAT_SHORT_FAST */

static int dtoa_uscale(double f, char *buf)
{
    assert(buf);

    uint64_t bits = fp_double_to_bits(f);
    uint64_t abs_bits = bits & UINT64_C(0x7fffffffffffffff);

    if (UNLIKELY(abs_bits == 0 || abs_bits >= UINT64_C(0x7ff0000000000000))) {
        if (abs_bits == 0) {
            if (bits >> 63) {
                memcpy(buf, "-0.0", 5);
                return 4;
            }
            memcpy(buf, "0.0", 4);
            return 3;
        }
        buf[0] = '\0';
        return -1;
    }

    int sign = (int) (bits >> 63);

#ifdef AVM_FLOAT_SHORT_FAST
    FpDecimal dec = fp_small_int(bits);
    if (dec.d == 0) {
        dec = fp_short(bits);
    }
    uint64_t d = dec.d;
    int p = dec.p;
    int nd = fp_count_digits(d);
#else
    char rev[20];
    FpDecimal dec = fp_short(bits);
    uint64_t d = dec.d;
    int p = dec.p;
    int nd = fp_format_digits_rev(rev, d);
#endif
    int sci_exp = p + nd - 1;
    int use_scientific;

    if (nd == 1) {
        use_scientific = !(-4 <= p && p <= 2);
    } else if (sci_exp >= 10) {
        use_scientific = !(-(nd + 2) <= p && p <= 2);
    } else {
        use_scientific = !(-(nd + 2) <= p && p <= 1);
    }

    if (!use_scientific) {
        if ((d >= (UINT64_C(1) << 53) && p == 0)
            || (d > ((UINT64_C(1) << 52) / 5) && p == 1)
            || (d > ((UINT64_C(1) << 51) / 25) && p == 2)) {
            use_scientific = 1;
        }
    }

    buf[0] = '-';
    buf += sign;

    int n;
    if (UNLIKELY(use_scientific && nd == 1)) {
        buf[0] = (char) ('0' + d);
        buf[1] = '.';
        buf[2] = '0';
        buf[3] = 'e';
        n = 4 + fp_format_exponent(buf + 4, sci_exp);
        buf[n] = '\0';
        return n + sign;
    }

    int digit_off;
    if (use_scientific || (p < 0 && nd + p > 0)) {
        digit_off = 1;
    } else if (p >= 0) {
        digit_off = 0;
    } else {
        /* zeros = -(nd + p) is always in [0, 3] for fixed format. */
        buf[0] = '0';
        buf[1] = '.';
        buf[2] = '0';
        buf[3] = '0';
        buf[4] = '0';
        digit_off = 2 - (nd + p);
    }

#ifdef AVM_FLOAT_SHORT_FAST
    fp_format_digits(buf + digit_off, d, nd);
#else
    for (int i = 0; i < nd; i++) {
        buf[digit_off + i] = rev[nd - 1 - i];
    }
#endif

    if (use_scientific) {
        /*
         * Digits were written at buf[1..nd]; move the first digit into
         * place and overwrite buf[1] with the decimal point.
         */
        buf[0] = buf[1];
        buf[1] = '.';
        n = nd + 1;
        buf[n++] = 'e';
        n += fp_format_exponent(buf + n, sci_exp);
    } else if (p >= 0) {
        /* p is at most 2 in fixed format. */
        n = nd;
        buf[n] = '0';
        buf[n + 1] = '0';
        n += p;
        buf[n++] = '.';
        buf[n++] = '0';
    } else {
        int whole = nd + p;

        if (whole > 0) {
            /* Shift the whole digits left instead of calling memmove(). */
#if defined(__clang__)
#pragma clang loop vectorize(disable) unroll(disable)
#endif
            for (int k = 0; k < whole; k++) {
                buf[k] = buf[k + 1];
            }
            buf[whole] = '.';
            n = nd + 1;
        } else {
            n = digit_off + nd;
        }
    }

    buf[n] = '\0';
    return n + sign;
}

/* ------------------------------------------------------------------ */
/*  Exact ASCII to double parser (uscale + base-10^9 fallback)        */
/* ------------------------------------------------------------------ */

#define FP_DEC_BASE UINT32_C(1000000000)
#define FP_DEC_MAX_LIMBS 90

static FP_NOINLINE int fp_parse_decimal_exact(
    const char *buf, size_t len, int sign, int exp10, double *result)
{
    uint8_t digs[256];
    int nd = 0;
    int dp10 = 0;
    bool seen_dot = false;
    bool seen_nz = false;

    size_t pos = 0;
    if (buf[pos] == '+' || buf[pos] == '-') {
        pos++;
    }
    while (pos < len) {
        char c = buf[pos++];
        if (c == '.') {
            seen_dot = true;
            continue;
        }
        if (c == 'e' || c == 'E') {
            break;
        }
        uint8_t dig = (uint8_t) (c - '0');
        if (!seen_nz) {
            if (dig == 0) {
                if (seen_dot) {
                    dp10--;
                }
                continue;
            }
            seen_nz = true;
        }
        if (!seen_dot) {
            dp10++;
        }
        digs[nd++] = dig;
    }
    while (nd > 0 && digs[nd - 1] == 0) {
        nd--;
    }
    dp10 += exp10;

    /* Pack into base-10^9 limbs aligned to the decimal point. */
    uint32_t limbs[FP_DEC_MAX_LIMBS];
    int dp9 = (dp10 + 9008) / 9 - 1000;
    int lead = dp10 - (dp9 - 1) * 9; /* 1..9 */
    int n = 0;
    int di = 0;
    {
        uint32_t acc = 0;
        int i = 0;
        for (; i < lead && di < nd; i++) {
            acc = acc * 10U + digs[di++];
        }
        for (; i < lead; i++) {
            acc *= 10U;
        }
        limbs[n++] = acc;
    }
    while (di < nd) {
        uint32_t acc = 0;
        int i = 0;
        for (; i < 9 && di < nd; i++) {
            acc = acc * 10U + digs[di++];
        }
        for (; i < 9; i++) {
            acc *= 10U;
        }
        limbs[n++] = acc;
    }
    while (n > 0 && limbs[n - 1] == 0) {
        n--;
    }

    bool trunc = false;
    int bin_exp = 0; /* value = limbs_val * 2^bin_exp */

    /* Right-shift until integer part < 2^53 (never undershoots 2^52). */
    for (;;) {
        int k = 0;
        if (dp9 >= 4) {
            k = 29;
        } else if (dp9 == 3) {
            k = 7;
        } else if (dp9 == 2) {
            uint64_t iv = (uint64_t) limbs[0] * FP_DEC_BASE + (n > 1 ? limbs[1] : 0);
            if (iv < (UINT64_C(1) << 53)) {
                break;
            }
            k = (64 - fp_clz64(iv)) - 53;
        } else {
            break;
        }
        uint64_t rem = 0;
        uint64_t mask = (UINT64_C(1) << k) - 1;
        int out = 0;
        for (int i = 0; i < n; i++) {
            uint64_t v = rem * FP_DEC_BASE + limbs[i];
            uint32_t q = (uint32_t) (v >> k);
            rem = v & mask;
            if (out == 0 && q == 0) {
                dp9--;
            } else {
                limbs[out++] = q;
            }
        }
        while (rem != 0 && out < FP_DEC_MAX_LIMBS) {
            uint64_t v = rem * FP_DEC_BASE;
            uint32_t q = (uint32_t) (v >> k);
            rem = v & mask;
            if (out == 0 && q == 0) {
                dp9--;
            } else {
                limbs[out++] = q;
            }
        }
        if (rem != 0) {
            trunc = true;
        }
        n = out;
        while (n > 0 && limbs[n - 1] == 0) {
            n--;
        }
        bin_exp += k;
    }

    /* Left-shift until integer part >= 2^52 OR bin_exp reaches -1074 (subnormal). */
    while (bin_exp > -1074) {
        int rem_exp = bin_exp + 1074;
        int k = 0;
        if (dp9 <= 0) {
            k = 29;
        } else if (dp9 == 1) {
            k = 22;
        } else {
            uint64_t iv = (uint64_t) limbs[0] * FP_DEC_BASE + (n > 1 ? limbs[1] : 0);
            if (iv >= (UINT64_C(1) << 52)) {
                break;
            }
            int bl = 64 - fp_clz64(iv);
            k = (bl < 52) ? (52 - bl) : 1;
        }
        if (k > rem_exp) {
            k = rem_exp;
        }
        uint64_t carry = 0;
        for (int i = n - 1; i >= 0; i--) {
            uint64_t v = ((uint64_t) limbs[i] << k) + carry;
            carry = v / FP_DEC_BASE;
            limbs[i] = (uint32_t) (v - carry * FP_DEC_BASE);
        }
        if (carry != 0) {
            if (n < FP_DEC_MAX_LIMBS) {
                memmove(&limbs[1], &limbs[0], (size_t) n * sizeof(uint32_t));
                n++;
            } else {
                if (limbs[n - 1] != 0) {
                    trunc = true;
                }
                memmove(&limbs[1], &limbs[0], (size_t) (n - 1) * sizeof(uint32_t));
            }
            limbs[0] = (uint32_t) carry;
            dp9++;
        }
        while (n > 0 && limbs[n - 1] == 0) {
            n--;
        }
        bin_exp -= k;
    }

    /* Extract integer part m (0 <= m < 2^53) and round to nearest-even. */
    uint64_t m = 0;
    if (dp9 == 2) {
        m = (uint64_t) limbs[0] * FP_DEC_BASE + (n > 1 ? limbs[1] : 0);
    } else if (dp9 == 1) {
        m = limbs[0];
    }

    uint32_t frac0 = (dp9 >= 0 && dp9 < n) ? limbs[dp9] : 0;
    bool has_tail = trunc;
    for (int i = (dp9 < 0 ? 0 : dp9 + 1); i < n; i++) {
        if (limbs[i] != 0) {
            has_tail = true;
            break;
        }
    }

    int round_up = 0;
    if (dp9 < 0) {
        round_up = 0;
    } else if (frac0 > (FP_DEC_BASE / 2)) {
        round_up = 1;
    } else if (frac0 == (FP_DEC_BASE / 2)) {
        if (has_tail || (m & 1)) {
            round_up = 1;
        }
    }
    m += (uint64_t) round_up;

    uint64_t bits;
    if (m == 0) {
        bits = 0;
    } else if (m < (UINT64_C(1) << 52)) {
        bits = m;
    } else {
        int ieee_exp;
        if (m == (UINT64_C(1) << 53)) {
            m >>= 1;
            bin_exp++;
        }
        ieee_exp = bin_exp + 1075;
        if (ieee_exp >= 2047) {
            return -1;
        }
        bits = ((uint64_t) ieee_exp << 52) | (m & ((UINT64_C(1) << 52) - 1));
    }
    if (sign) {
        bits |= UINT64_C(1) << 63;
    }
    *result = fp_bits_to_double(bits);
    return 0;
}

int double_parse_ascii_buf(const char buf[], size_t len, double *result)
{
    if (UNLIKELY(len == 0 || len >= 256)) {
        return -1;
    }

    size_t pos = 0;
    int sign = 0;
    if (buf[pos] == '-') {
        sign = 1;
        pos++;
    } else if (buf[pos] == '+') {
        pos++;
    }

    /* Integer part: >= 1 digit. */
    if (UNLIKELY(pos >= len || (unsigned) (buf[pos] - '0') > 9U)) {
        return -1;
    }
    uint64_t d = 0;
    int nd = 0;
    int p = 0;
    bool truncated = false;
    while (pos < len) {
        unsigned dig = (unsigned) (buf[pos] - '0');
        if (dig > 9U) {
            break;
        }
        pos++;
        if (nd < 19) {
            if (d != 0 || dig != 0) {
                d = d * 10 + dig;
                nd++;
            }
        } else {
            p++;
            if (dig != 0) {
                truncated = true;
            }
        }
    }

    /* Mandatory '.'. */
    if (UNLIKELY(pos >= len || buf[pos] != '.')) {
        return -1;
    }
    pos++;

    /* Fractional part: >= 1 digit. */
    if (UNLIKELY(pos >= len || (unsigned) (buf[pos] - '0') > 9U)) {
        return -1;
    }
    while (pos < len) {
        unsigned dig = (unsigned) (buf[pos] - '0');
        if (dig > 9U) {
            break;
        }
        pos++;
        if (nd < 19) {
            p--;
            if (d != 0 || dig != 0) {
                d = d * 10 + dig;
                nd++;
            }
        } else if (dig != 0) {
            truncated = true;
        }
    }

    /* Optional exponent. */
    int exp_val = 0;
    if (pos < len && (buf[pos] == 'e' || buf[pos] == 'E')) {
        pos++;
        int exp_neg = 0;
        if (pos < len && (buf[pos] == '+' || buf[pos] == '-')) {
            exp_neg = (buf[pos] == '-');
            pos++;
        }
        if (UNLIKELY(pos >= len || (unsigned) (buf[pos] - '0') > 9U)) {
            return -1;
        }
        while (pos < len) {
            unsigned dig = (unsigned) (buf[pos] - '0');
            if (dig > 9U) {
                break;
            }
            pos++;
            if (exp_val < 100000) {
                exp_val = exp_val * 10 + (int) dig;
            }
        }
        if (exp_neg) {
            exp_val = -exp_val;
        }
    }

    if (UNLIKELY(pos != len)) {
        return -1;
    }

    if (d == 0) {
        *result = fp_bits_to_double(sign ? (UINT64_C(1) << 63) : 0);
        return 0;
    }

    p += exp_val;

    /* Quick exact overflow / underflow check; guarantees p is in [-342, 308]. */
    int dec_exp = p + nd;
    if (UNLIKELY(dec_exp > 309)) {
        return -1;
    }
    if (UNLIKELY(dec_exp <= -324)) {
        *result = fp_bits_to_double(sign ? (UINT64_C(1) << 63) : 0);
        return 0;
    }

    int lz = fp_clz64(d);
    uint64_t x = d << lz;
    int lp = fp_log2_pow10(p);
    uint64_t pm_hi, pm_lo;
    fp_pow10_factor(p, &pm_hi, &pm_lo);

    uint64_t hi, mid;
    fp_mul64(x, pm_hi, &hi, &mid);

    uint64_t hi_err = truncated ? 17 : 1;
    uint64_t msb = UINT64_C(1) << 63;
    if (LIKELY(hi > msb || hi + hi_err < msb)) {
        int b = (int) (hi >> 63);
        int exp2 = lp - lz + 63 + b;
        int shift = 10 + b;
        int ieee_exp;

        if (exp2 >= -1022) {
            ieee_exp = exp2 + 1023;
        } else {
            ieee_exp = 0;
            shift += (-1022 - exp2);
        }

        if (shift >= 10 && shift <= 63) {
            uint64_t half = UINT64_C(1) << (shift - 1);
            uint64_t lo_v = hi - 1;
            uint64_t hi_v = hi + hi_err;
            if (LIKELY(hi_v >= hi && hi_v <= ~half)) {
                uint64_t q_lo = (lo_v + half) >> shift;
                uint64_t q_hi = (hi_v + half) >> shift;
                if (LIKELY(q_lo == q_hi)) {
                    uint64_t m = q_lo;
                    if (ieee_exp == 0) {
                        uint64_t bits = m | (sign ? msb : 0);
                        *result = fp_bits_to_double(bits);
                        return 0;
                    }
                    if (m == (UINT64_C(1) << 53)) {
                        m >>= 1;
                        ieee_exp++;
                    }
                    if (UNLIKELY(ieee_exp >= 2047)) {
                        return -1;
                    }
                    uint64_t bits = ((uint64_t) ieee_exp << 52) | (m & ((UINT64_C(1) << 52) - 1));
                    if (sign) {
                        bits |= msb;
                    }
                    *result = fp_bits_to_double(bits);
                    return 0;
                }
            }
        } else if (shift > 64) {
            *result = fp_bits_to_double(sign ? msb : 0);
            return 0;
        }
    }

    return fp_parse_decimal_exact(buf, len, sign, exp_val, result);
}

#endif /* AVM_FLOAT_USE_LIBC */

#endif /* FLOAT_UTILS_ENABLE_DOUBLE_API */

/* ------------------------------------------------------------------ */
/*  Public API                                                        */
/* ------------------------------------------------------------------ */

static void strip_trailing_zeros(char *buf, size_t *len)
{
    char *dot = memchr(buf, '.', *len);
    if (!dot) {
        return;
    }

    /* Find 'e'/'E' if present — don't strip into the exponent. */
    char *exp_start = NULL;
    for (char *p = dot; p < buf + *len; p++) {
        if (*p == 'e' || *p == 'E') {
            exp_start = p;
            break;
        }
    }

    char *strip_end = exp_start ? exp_start : buf + *len;
    char *p = strip_end - 1;

    /* Strip trailing zeros, but keep at least one digit after '.' */
    while (p > dot + 1 && *p == '0') {
        p--;
    }
    p++;

    if (exp_start && p < exp_start) {
        size_t exp_len = (buf + *len) - exp_start;
        memmove(p, exp_start, exp_len);
        *len = (p - buf) + exp_len;
    } else if (!exp_start) {
        *len = p - buf;
    }
    buf[*len] = '\0';
}

#ifdef FLOAT_UTILS_ENABLE_DOUBLE_API
int double_write_to_ascii_buf(double value, float_format_t format, int precision, char *buf)
{
    int ret;

    switch (format) {
        case FloatFormatShort:
#ifdef AVM_FLOAT_USE_LIBC
            return dtoa_short_snprintf(value, buf);
#else
            return dtoa_uscale(value, buf);
#endif

        case FloatFormatScientific:
            ret = unlocalized_snprintf(
                buf, DOUBLE_WRITE_TO_ASCII_BUF_LEN, "%.*e", precision, value);
            break;

        case FloatFormatDecimals:
            ret = unlocalized_snprintf(
                buf, DOUBLE_WRITE_TO_ASCII_BUF_LEN, "%.*f", precision, value);
            break;

        case FloatFormatDecimalsCompact:
            ret = unlocalized_snprintf(
                buf, DOUBLE_WRITE_TO_ASCII_BUF_LEN, "%.*f", precision, value);
            if (ret > 0 && ret < DOUBLE_WRITE_TO_ASCII_BUF_LEN) {
                size_t slen = ret;
                strip_trailing_zeros(buf, &slen);
                ret = slen;
            }
            break;

        default:
            buf[0] = '\0';
            return -1;
    }

    if (ret < 0 || ret >= DOUBLE_WRITE_TO_ASCII_BUF_LEN) {
        return -1;
    }
    return ret;
}
#endif /* FLOAT_UTILS_ENABLE_DOUBLE_API */

/* ------------------------------------------------------------------ */
/*  32-bit float support (best-effort short via snprintf)             */
/* ------------------------------------------------------------------ */

#ifdef FLOAT_UTILS_ENABLE_FLOAT_API

#define F32_SIGN UINT32_C(0x80000000)

static inline uint32_t cast_u32(float f)
{
    uint32_t u;
    memcpy(&u, &f, sizeof(u));
    return u;
}

static int ftoa_short(float value, char *buf)
{
    char *s = buf;
    uint32_t u32 = cast_u32(value);

    /* Handle sign */
    if (u32 & F32_SIGN) {
        *s++ = '-';
        value = -value;
        u32 = cast_u32(value);
    }

    /* Handle zero */
    if (!u32) {
        *s++ = '0';
        *s++ = '.';
        *s++ = '0';
        *s = '\0';
        return s - buf;
    }

    /* Best-effort: 9 significant digits is FLT_DECIMAL_DIG */
    int slen = unlocalized_snprintf(
        s, DOUBLE_WRITE_TO_ASCII_BUF_LEN - (s - buf), "%.9g", (double) value);
    if (slen < 0 || slen >= DOUBLE_WRITE_TO_ASCII_BUF_LEN - (s - buf)) {
        return -1;
    }

    slen = fixup_g_format(s, slen);
    return (s - buf) + slen;
}

int float_write_to_ascii_buf(float value, float_format_t format, int precision, char *buf)
{
    int ret;

    switch (format) {
        case FloatFormatShort:
            return ftoa_short(value, buf);

        case FloatFormatScientific:
            ret = unlocalized_snprintf(
                buf, DOUBLE_WRITE_TO_ASCII_BUF_LEN, "%.*e", precision, (double) value);
            break;

        case FloatFormatDecimals:
            ret = unlocalized_snprintf(
                buf, DOUBLE_WRITE_TO_ASCII_BUF_LEN, "%.*f", precision, (double) value);
            break;

        case FloatFormatDecimalsCompact:
            ret = unlocalized_snprintf(
                buf, DOUBLE_WRITE_TO_ASCII_BUF_LEN, "%.*f", precision, (double) value);
            if (ret > 0 && ret < DOUBLE_WRITE_TO_ASCII_BUF_LEN) {
                size_t slen = ret;
                strip_trailing_zeros(buf, &slen);
                ret = slen;
            }
            break;

        default:
            buf[0] = '\0';
            return -1;
    }

    if (ret < 0 || ret >= DOUBLE_WRITE_TO_ASCII_BUF_LEN) {
        return -1;
    }
    return ret;
}

#endif /* FLOAT_UTILS_ENABLE_FLOAT_API */
