#include <stdint.h>
#include <stddef.h>

#if defined(__x86_64__) || defined(_M_X64)
#include <immintrin.h>

static int hasp_avx2_enabled = 0;

__attribute__((constructor))
static void hasp_detect_cpu(void) {
#if defined(__GNUC__) || defined(__clang__)
  __builtin_cpu_init();
  hasp_avx2_enabled = __builtin_cpu_supports("avx2") ? 1 : 0;
#endif
}

__attribute__((target("avx2")))
static intptr_t scan_until1_avx2(const uint8_t *base, intptr_t i, intptr_t end, uint8_t c0) {
  const __m256i v0 = _mm256_set1_epi8((char)c0);
  while (i + 32 <= end) {
    __m256i v = _mm256_loadu_si256((const __m256i *)(base + i));
    uint32_t m = (uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(v, v0));
    if (m != 0) return i + __builtin_ctz(m);
    i += 32;
  }
  const __m128i s0 = _mm_set1_epi8((char)c0);
  if (i + 16 <= end) {
    __m128i v = _mm_loadu_si128((const __m128i *)(base + i));
    uint32_t m = (uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, s0));
    if (m != 0) return i + __builtin_ctz(m);
    i += 16;
  }
  while (i < end) {
    if (base[i] == c0) return i;
    i++;
  }
  return i;
}

__attribute__((target("avx2")))
static intptr_t scan_until2_avx2(const uint8_t *base, intptr_t i, intptr_t end, uint8_t c0, uint8_t c1) {
  const __m256i v0 = _mm256_set1_epi8((char)c0);
  const __m256i v1 = _mm256_set1_epi8((char)c1);
  while (i + 32 <= end) {
    __m256i v = _mm256_loadu_si256((const __m256i *)(base + i));
    __m256i eq = _mm256_or_si256(_mm256_cmpeq_epi8(v, v0), _mm256_cmpeq_epi8(v, v1));
    uint32_t m = (uint32_t)_mm256_movemask_epi8(eq);
    if (m != 0) return i + __builtin_ctz(m);
    i += 32;
  }
  const __m128i s0 = _mm_set1_epi8((char)c0);
  const __m128i s1 = _mm_set1_epi8((char)c1);
  if (i + 16 <= end) {
    __m128i v = _mm_loadu_si128((const __m128i *)(base + i));
    __m128i eq = _mm_or_si128(_mm_cmpeq_epi8(v, s0), _mm_cmpeq_epi8(v, s1));
    uint32_t m = (uint32_t)_mm_movemask_epi8(eq);
    if (m != 0) return i + __builtin_ctz(m);
    i += 16;
  }
  while (i < end) {
    uint8_t b = base[i];
    if (b == c0 || b == c1) return i;
    i++;
  }
  return i;
}

__attribute__((target("avx2")))
static intptr_t scan_until3_avx2(const uint8_t *base, intptr_t i, intptr_t end, uint8_t c0, uint8_t c1, uint8_t c2) {
  const __m256i v0 = _mm256_set1_epi8((char)c0);
  const __m256i v1 = _mm256_set1_epi8((char)c1);
  const __m256i v2 = _mm256_set1_epi8((char)c2);
  while (i + 32 <= end) {
    __m256i v = _mm256_loadu_si256((const __m256i *)(base + i));
    __m256i eq = _mm256_or_si256(
        _mm256_or_si256(_mm256_cmpeq_epi8(v, v0), _mm256_cmpeq_epi8(v, v1)),
        _mm256_cmpeq_epi8(v, v2));
    uint32_t m = (uint32_t)_mm256_movemask_epi8(eq);
    if (m != 0) return i + __builtin_ctz(m);
    i += 32;
  }
  const __m128i s0 = _mm_set1_epi8((char)c0);
  const __m128i s1 = _mm_set1_epi8((char)c1);
  const __m128i s2 = _mm_set1_epi8((char)c2);
  if (i + 16 <= end) {
    __m128i v = _mm_loadu_si128((const __m128i *)(base + i));
    __m128i eq = _mm_or_si128(
        _mm_or_si128(_mm_cmpeq_epi8(v, s0), _mm_cmpeq_epi8(v, s1)),
        _mm_cmpeq_epi8(v, s2));
    uint32_t m = (uint32_t)_mm_movemask_epi8(eq);
    if (m != 0) return i + __builtin_ctz(m);
    i += 16;
  }
  while (i < end) {
    uint8_t b = base[i];
    if (b == c0 || b == c1 || b == c2) return i;
    i++;
  }
  return i;
}

__attribute__((target("avx2")))
static intptr_t scan_until4_avx2(const uint8_t *base, intptr_t i, intptr_t end, uint8_t c0, uint8_t c1, uint8_t c2, uint8_t c3) {
  const __m256i v0 = _mm256_set1_epi8((char)c0);
  const __m256i v1 = _mm256_set1_epi8((char)c1);
  const __m256i v2 = _mm256_set1_epi8((char)c2);
  const __m256i v3 = _mm256_set1_epi8((char)c3);
  while (i + 32 <= end) {
    __m256i v = _mm256_loadu_si256((const __m256i *)(base + i));
    __m256i eq = _mm256_or_si256(
        _mm256_or_si256(_mm256_cmpeq_epi8(v, v0), _mm256_cmpeq_epi8(v, v1)),
        _mm256_or_si256(_mm256_cmpeq_epi8(v, v2), _mm256_cmpeq_epi8(v, v3)));
    uint32_t m = (uint32_t)_mm256_movemask_epi8(eq);
    if (m != 0) return i + __builtin_ctz(m);
    i += 32;
  }
  const __m128i s0 = _mm_set1_epi8((char)c0);
  const __m128i s1 = _mm_set1_epi8((char)c1);
  const __m128i s2 = _mm_set1_epi8((char)c2);
  const __m128i s3 = _mm_set1_epi8((char)c3);
  if (i + 16 <= end) {
    __m128i v = _mm_loadu_si128((const __m128i *)(base + i));
    __m128i eq = _mm_or_si128(
        _mm_or_si128(_mm_cmpeq_epi8(v, s0), _mm_cmpeq_epi8(v, s1)),
        _mm_or_si128(_mm_cmpeq_epi8(v, s2), _mm_cmpeq_epi8(v, s3)));
    uint32_t m = (uint32_t)_mm_movemask_epi8(eq);
    if (m != 0) return i + __builtin_ctz(m);
    i += 16;
  }
  while (i < end) {
    uint8_t b = base[i];
    if (b == c0 || b == c1 || b == c2 || b == c3) return i;
    i++;
  }
  return i;
}

__attribute__((target("avx2")))
static intptr_t scan_while_ascii_lut_avx2(const uint8_t *base, intptr_t i, intptr_t end, const uint8_t *lo16) {
  const __m128i lo128 = _mm_loadu_si128((const __m128i *)lo16);
  const __m256i lo_lut = _mm256_broadcastsi128_si256(lo128);
  const __m128i hi128 = _mm_setr_epi8(1, 2, 4, 8, 16, 32, 64, (char)128, 0, 0, 0, 0, 0, 0, 0, 0);
  const __m256i hi_lut = _mm256_broadcastsi128_si256(hi128);
  const __m256i mask0f = _mm256_set1_epi8(0x0F);
  const __m256i zero = _mm256_setzero_si256();
  while (i + 32 <= end) {
    __m256i v = _mm256_loadu_si256((const __m256i *)(base + i));
    __m256i lo = _mm256_shuffle_epi8(lo_lut, _mm256_and_si256(v, mask0f));
    __m256i hi = _mm256_shuffle_epi8(hi_lut, _mm256_and_si256(_mm256_srli_epi16(v, 4), mask0f));
    __m256i hit = _mm256_and_si256(lo, hi);
    uint32_t m = (uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(hit, zero));
    if (m != 0) return i + __builtin_ctz(m);
    i += 32;
  }
  while (i < end) {
    uint8_t b = base[i];
    if (b >= 128 || !(lo16[b & 0x0F] & (uint8_t)(1u << (b >> 4)))) return i;
    i++;
  }
  return i;
}

static intptr_t scan_until1_sse2(const uint8_t *base, intptr_t i, intptr_t end, uint8_t c0) {
  const __m128i s0 = _mm_set1_epi8((char)c0);
  while (i + 16 <= end) {
    __m128i v = _mm_loadu_si128((const __m128i *)(base + i));
    uint32_t m = (uint32_t)_mm_movemask_epi8(_mm_cmpeq_epi8(v, s0));
    if (m != 0) return i + __builtin_ctz(m);
    i += 16;
  }
  while (i < end) {
    if (base[i] == c0) return i;
    i++;
  }
  return i;
}

static intptr_t scan_until2_sse2(const uint8_t *base, intptr_t i, intptr_t end, uint8_t c0, uint8_t c1) {
  const __m128i s0 = _mm_set1_epi8((char)c0);
  const __m128i s1 = _mm_set1_epi8((char)c1);
  while (i + 16 <= end) {
    __m128i v = _mm_loadu_si128((const __m128i *)(base + i));
    __m128i eq = _mm_or_si128(_mm_cmpeq_epi8(v, s0), _mm_cmpeq_epi8(v, s1));
    uint32_t m = (uint32_t)_mm_movemask_epi8(eq);
    if (m != 0) return i + __builtin_ctz(m);
    i += 16;
  }
  while (i < end) {
    uint8_t b = base[i];
    if (b == c0 || b == c1) return i;
    i++;
  }
  return i;
}

static intptr_t scan_until3_sse2(const uint8_t *base, intptr_t i, intptr_t end, uint8_t c0, uint8_t c1, uint8_t c2) {
  const __m128i s0 = _mm_set1_epi8((char)c0);
  const __m128i s1 = _mm_set1_epi8((char)c1);
  const __m128i s2 = _mm_set1_epi8((char)c2);
  while (i + 16 <= end) {
    __m128i v = _mm_loadu_si128((const __m128i *)(base + i));
    __m128i eq = _mm_or_si128(
        _mm_or_si128(_mm_cmpeq_epi8(v, s0), _mm_cmpeq_epi8(v, s1)),
        _mm_cmpeq_epi8(v, s2));
    uint32_t m = (uint32_t)_mm_movemask_epi8(eq);
    if (m != 0) return i + __builtin_ctz(m);
    i += 16;
  }
  while (i < end) {
    uint8_t b = base[i];
    if (b == c0 || b == c1 || b == c2) return i;
    i++;
  }
  return i;
}

static intptr_t scan_until4_sse2(const uint8_t *base, intptr_t i, intptr_t end, uint8_t c0, uint8_t c1, uint8_t c2, uint8_t c3) {
  const __m128i s0 = _mm_set1_epi8((char)c0);
  const __m128i s1 = _mm_set1_epi8((char)c1);
  const __m128i s2 = _mm_set1_epi8((char)c2);
  const __m128i s3 = _mm_set1_epi8((char)c3);
  while (i + 16 <= end) {
    __m128i v = _mm_loadu_si128((const __m128i *)(base + i));
    __m128i eq = _mm_or_si128(
        _mm_or_si128(_mm_cmpeq_epi8(v, s0), _mm_cmpeq_epi8(v, s1)),
        _mm_or_si128(_mm_cmpeq_epi8(v, s2), _mm_cmpeq_epi8(v, s3)));
    uint32_t m = (uint32_t)_mm_movemask_epi8(eq);
    if (m != 0) return i + __builtin_ctz(m);
    i += 16;
  }
  while (i < end) {
    uint8_t b = base[i];
    if (b == c0 || b == c1 || b == c2 || b == c3) return i;
    i++;
  }
  return i;
}
#endif

intptr_t hasp_scan_until1(const uint8_t *base, intptr_t i, intptr_t end, intptr_t c0) {
#if defined(__x86_64__) || defined(_M_X64)
  if (__builtin_expect(hasp_avx2_enabled, 1))
    return scan_until1_avx2(base, i, end, (uint8_t)c0);
  return scan_until1_sse2(base, i, end, (uint8_t)c0);
#else
  while (i < end) {
    if (base[i] == (uint8_t)c0) return i;
    i++;
  }
  return i;
#endif
}

intptr_t hasp_scan_until2(const uint8_t *base, intptr_t i, intptr_t end, intptr_t c0, intptr_t c1) {
#if defined(__x86_64__) || defined(_M_X64)
  if (__builtin_expect(hasp_avx2_enabled, 1))
    return scan_until2_avx2(base, i, end, (uint8_t)c0, (uint8_t)c1);
  return scan_until2_sse2(base, i, end, (uint8_t)c0, (uint8_t)c1);
#else
  while (i < end) {
    uint8_t b = base[i];
    if (b == (uint8_t)c0 || b == (uint8_t)c1) return i;
    i++;
  }
  return i;
#endif
}

intptr_t hasp_scan_until3(const uint8_t *base, intptr_t i, intptr_t end, intptr_t c0, intptr_t c1, intptr_t c2) {
#if defined(__x86_64__) || defined(_M_X64)
  if (__builtin_expect(hasp_avx2_enabled, 1))
    return scan_until3_avx2(base, i, end, (uint8_t)c0, (uint8_t)c1, (uint8_t)c2);
  return scan_until3_sse2(base, i, end, (uint8_t)c0, (uint8_t)c1, (uint8_t)c2);
#else
  while (i < end) {
    uint8_t b = base[i];
    if (b == (uint8_t)c0 || b == (uint8_t)c1 || b == (uint8_t)c2) return i;
    i++;
  }
  return i;
#endif
}

intptr_t hasp_scan_until4(const uint8_t *base, intptr_t i, intptr_t end, intptr_t c0, intptr_t c1, intptr_t c2, intptr_t c3) {
#if defined(__x86_64__) || defined(_M_X64)
  if (__builtin_expect(hasp_avx2_enabled, 1))
    return scan_until4_avx2(base, i, end, (uint8_t)c0, (uint8_t)c1, (uint8_t)c2, (uint8_t)c3);
  return scan_until4_sse2(base, i, end, (uint8_t)c0, (uint8_t)c1, (uint8_t)c2, (uint8_t)c3);
#else
  while (i < end) {
    uint8_t b = base[i];
    if (b == (uint8_t)c0 || b == (uint8_t)c1 || b == (uint8_t)c2 || b == (uint8_t)c3) return i;
    i++;
  }
  return i;
#endif
}

intptr_t hasp_scan_while_ascii_lut(const uint8_t *base, intptr_t i, intptr_t end, const uint8_t *lo16) {
#if defined(__x86_64__) || defined(_M_X64)
  if (__builtin_expect(hasp_avx2_enabled, 1))
    return scan_while_ascii_lut_avx2(base, i, end, lo16);
#endif
  while (i < end) {
    uint8_t b = base[i];
    if (b >= 128 || !(lo16[b & 0x0F] & (uint8_t)(1u << (b >> 4)))) return i;
    i++;
  }
  return i;
}
