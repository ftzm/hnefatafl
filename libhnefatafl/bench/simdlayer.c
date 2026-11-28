/*
 * Exp4b: layer logical-op chains — scalar 2x u64 vs explicit __m128i.
 * Hypothesis: SIMD helps only for long pure-logical chains whose result is
 * NOT immediately bit-scanned (which needs a GPR, forcing a movq back).
 */
#include "layer.h"
#include "types.h"
#include <immintrin.h>
#include <stdio.h>
#include <x86intrin.h>

#define CLOBBER() __asm__ volatile("" ::: "memory")
#define USE(v) __asm__ volatile("" : : "r"(v))

static layer A, B, C, D, E;

// a pure-logical chain of 8 ops, scalar
static inline layer chain_scalar(layer a, layer b, layer c, layer d, layer e) {
  layer r = LAYER_OR(a, b);
  r = LAYER_AND(r, LAYER_NOT(c));
  r = LAYER_XOR(r, d);
  r = LAYER_AND(r, e);
  r = LAYER_OR(r, LAYER_AND(a, c));
  return r;
}

static inline layer chain_simd(layer a, layer b, layer c, layer d, layer e) {
  __m128i va = _mm_loadu_si128((const __m128i *)&a);
  __m128i vb = _mm_loadu_si128((const __m128i *)&b);
  __m128i vc = _mm_loadu_si128((const __m128i *)&c);
  __m128i vd = _mm_loadu_si128((const __m128i *)&d);
  __m128i ve = _mm_loadu_si128((const __m128i *)&e);
  __m128i r = _mm_or_si128(va, vb);
  r = _mm_andnot_si128(vc, r); // r & ~c
  r = _mm_xor_si128(r, vd);
  r = _mm_and_si128(r, ve);
  r = _mm_or_si128(r, _mm_and_si128(va, vc));
  layer out;
  _mm_storeu_si128((__m128i *)&out, r);
  return out;
}

int main(void) {
  A = (layer){{0x1234567, 0xabcdef}};
  B = (layer){{0x7654321, 0xfedcba}};
  C = (layer){{0x0f0f0f0, 0x101010}};
  D = (layer){{0xdeadbee, 0x0bad01}};
  E = (layer){{0x3ffffff, 0x0ffffff}};

  const int N = 50000000;
  double sc = 1e30, si = 1e30;
  volatile u64 sink = 0;

  for (int round = 0; round < 15; round++) {
    u64 t0, t1;

    // scalar, result stored (not scanned)
    t0 = __rdtsc();
    for (int i = 0; i < N; i++) {
      CLOBBER();
      layer r = chain_scalar(A, B, C, D, E);
      USE(r._[0]);
      USE(r._[1]);
    }
    t1 = __rdtsc();
    double a = (double)(t1 - t0) / N;

    t0 = __rdtsc();
    for (int i = 0; i < N; i++) {
      CLOBBER();
      layer r = chain_simd(A, B, C, D, E);
      USE(r._[0]);
      USE(r._[1]);
    }
    t1 = __rdtsc();
    double b = (double)(t1 - t0) / N;

    // realistic: chain result immediately popcounted (needs GPR)
    if (a < sc) sc = a;
    if (b < si) si = b;
  }
  USE(sink);

  printf("=== Exp4b layer 8-op chain (cyc/call, best-of-15) ===\n");
  printf("  scalar 2x u64 : %5.2f\n", sc);
  printf("  __m128i SIMD  : %5.2f\n", si);
  return 0;
}
