/*
 * Exp1: file-ray (vertical slide) destination generation.
 *
 * Compares techniques for producing the set of empty squares reachable by
 * vertical (file-wise) sliding for a set of movers, which is the hard axis
 * the rotated board exists to serve.
 *
 *   A  = current engine: rotate -> rank slide on rotated layer via
 *        subtraction (leftward) + PEXT (rightward). Requires the maintained
 *        _r layer. (leftward/rightward_moves_layer_no_center from move.h)
 *   B  = hyperbola quintessence per file, 128-bit, no rotation, no PEXT.
 *   C  = PEXT gather per file, no rotation (fast-PEXT dependent).
 *   D  = Kogge-Stone occluded flood fill, 128-bit shifts, no rotation,
 *        no PEXT (fully portable).
 *
 * All are reduced to a common DOMAIN (excludes throne + the rotated-center
 * row that A's _no_center path skips) so the destination sets are identical,
 * then validated against a naive reference before timing.
 */
#include "board.h"
#include "constants.h"
#include "io.h"
#include "layer.h"
#include "move.h"
#include "move_legacy.h"
#include "types.h"
#include "ubench.h"
#include "util.h"
#include <stdio.h>
#include <stdlib.h>
#include <x86intrin.h>

typedef unsigned __int128 u128;

static inline u128 to128(layer l) { return ((u128)l._[1] << 64) | l._[0]; }
static inline layer from128(u128 x) {
  return (layer){{(u64)x, (u64)(x >> 64)}};
}

static u128 BOARD_MASK;     // bits 0..120
static u128 FILE_MASK[11];  // per-file 128-bit masks
static layer DOMAIN;        // common comparable destination domain
static u128 DOMAIN128;

static int clz128(u128 x) {
  u64 hi = (u64)(x >> 64);
  if (hi)
    return __builtin_clzll(hi);
  u64 lo = (u64)x;
  return lo ? 64 + __builtin_clzll(lo) : 128;
}

// ---- naive reference: empties vertically reachable --------------------------
static layer ref_vslide(layer occ, layer movers) {
  u128 o = to128(occ);
  u128 res = 0;
  for (int s = 0; s < 121; s++) {
    if (!(to128(movers) & ((u128)1 << s)))
      continue;
    int f = s % 11, r = s / 11;
    for (int rr = r + 1; rr <= 10; rr++) {
      int idx = rr * 11 + f;
      if (o & ((u128)1 << idx))
        break;
      res |= (u128)1 << idx;
    }
    for (int rr = r - 1; rr >= 0; rr--) {
      int idx = rr * 11 + f;
      if (o & ((u128)1 << idx))
        break;
      res |= (u128)1 << idx;
    }
  }
  return from128(res & ~to128(occ) & BOARD_MASK);
}

// ---- A: current engine path (needs rotated layer) ---------------------------
// Copied verbatim from move.c (static inline there) so A is byte-identical to
// the shipping technique, including the word-boundary carryover for the
// straddling center row. Requires corners present in occ as blockers.
static inline layer bench_leftward_moves_layer(layer movers, layer occ) {
  layer output = EMPTY_LAYER;
  u64 carryover;
  {
    u64 blockers = occ._[0] | file_mask_0._[0];
    u64 shifted_movers = movers._[0] << 1;
    u64 subtraction = blockers - shifted_movers;
    u64 dests = subtraction & ~(blockers | throne._[0]);
    u64 boundary_bit = dests | (movers._[0] & ((u64)1 << 63));
    carryover = (boundary_bit >> 63);
    output._[0] = dests;
  }
  {
    u64 blockers = occ._[1] | file_mask_0._[1];
    u64 shifted_movers = (movers._[1] << 1) | carryover;
    u64 subtraction = blockers - shifted_movers;
    u64 dests = subtraction & ~blockers;
    output._[1] = dests;
  }
  return output;
}
static inline layer bench_rightward_moves_layer(layer movers, layer occ) {
  layer output = EMPTY_LAYER;
  u64 carryover;
  {
    u64 blockers = occ._[1] | file_mask_10._[1];
    u64 extracted_movers = _pext_u64(movers._[1], blockers);
    u64 deposit_mask = 1 | (blockers << 1);
    u64 deposited_movers = _pdep_u64(extracted_movers, deposit_mask);
    u64 dests = movers._[1] - deposited_movers;
    carryover = (dests | movers._[1]) << 63;
    output._[1] = dests;
  }
  {
    u64 blockers = occ._[0] | file_mask_10._[0];
    carryover &= ~blockers;
    u64 combined_movers = carryover | movers._[0];
    u64 combined_blockers = carryover | blockers;
    u64 extracted_movers = _pext_u64(combined_movers, combined_blockers) >> 1;
    u64 deposited_movers = _pdep_u64(extracted_movers, blockers << 1);
    u64 dests = (movers._[0] - deposited_movers) & ~throne._[0];
    output._[0] = dests;
  }
  return output;
}
static layer methodA(layer occ_r, layer movers_r) {
  layer l = bench_leftward_moves_layer(movers_r, occ_r);
  layer r = bench_rightward_moves_layer(movers_r, occ_r);
  return LAYER_OR(l, r);
}

// ---- B: hyperbola quintessence per file, 128-bit ----------------------------
static layer methodB(layer occ, layer movers) {
  u128 o = to128(occ) & BOARD_MASK;
  u128 mv = to128(movers);
  u128 res = 0;
  for (int f = 0; f < 11; f++) {
    u128 M = FILE_MASK[f];
    u128 om = o & M;
    u128 t = mv & M;
    while (t) {
      u128 r = t & (~t + 1); // lowest set bit
      t &= t - 1;
      u128 up = ((om - (r << 1)) ^ om) & M; // ray incl blocker, toward MSB
      u128 below = (r - 1) & M;
      u128 bl = om & below;
      u128 down;
      if (bl) {
        int hb = 127 - clz128(bl);
        down = below & ~(((u128)1 << (hb + 1)) - 1);
      } else {
        down = below;
      }
      res |= up | down;
    }
  }
  return from128(res & ~o & BOARD_MASK);
}

// ---- C: PEXT gather per file ------------------------------------------------
static layer methodC(layer occ, layer movers) {
  layer dests = EMPTY_LAYER;
  for (int f = 0; f < 11; f++) {
    u128 M = FILE_MASK[f];
    u64 mlo = (u64)M, mhi = (u64)(M >> 64);
    int k0 = __builtin_popcountll(mlo);
    u64 o0 = _pext_u64(occ._[0], mlo);
    u64 o1 = _pext_u64(occ._[1], mhi);
    u32 line_occ = (u32)(o0 | (o1 << k0));
    u64 v0 = _pext_u64(movers._[0], mlo);
    u64 v1 = _pext_u64(movers._[1], mhi);
    u32 line_mov = (u32)(v0 | (v1 << k0));
    u32 reach = 0;
    u32 t = line_mov;
    while (t) {
      int rr = __builtin_ctz(t);
      t &= t - 1;
      for (int j = rr + 1; j < 11; j++) {
        if (line_occ & (1u << j))
          break;
        reach |= 1u << j;
      }
      for (int j = rr - 1; j >= 0; j--) {
        if (line_occ & (1u << j))
          break;
        reach |= 1u << j;
      }
    }
    reach &= ~line_occ;
    u64 rlo = reach & ((1u << k0) - 1);
    u64 rhi = reach >> k0;
    dests._[0] |= _pdep_u64(rlo, mlo);
    dests._[1] |= _pdep_u64(rhi, mhi);
  }
  return dests;
}

// ---- D: Kogge-Stone occluded fill, no rotation ------------------------------
static inline u128 ks_fill_up(u128 g, u128 empty) {
  g |= empty & (g << 11);
  empty &= (empty << 11);
  g |= empty & (g << 22);
  empty &= (empty << 22);
  g |= empty & (g << 44);
  empty &= (empty << 44);
  g |= empty & (g << 88);
  return g;
}
static inline u128 ks_fill_down(u128 g, u128 empty) {
  g |= empty & (g >> 11);
  empty &= (empty >> 11);
  g |= empty & (g >> 22);
  empty &= (empty >> 22);
  g |= empty & (g >> 44);
  empty &= (empty >> 44);
  g |= empty & (g >> 88);
  return g;
}
static layer methodD(layer occ, layer movers) {
  u128 o = to128(occ) & BOARD_MASK;
  u128 empty = ~o & BOARD_MASK;
  u128 mv = to128(movers);
  u128 up = ks_fill_up(mv, empty);
  u128 down = ks_fill_down(mv, empty);
  return from128((up | down) & ~o & BOARD_MASK);
}

// ---- globals init -----------------------------------------------------------
static void init_globals(void) {
  BOARD_MASK = (((u128)1 << 121) - 1);
  for (int f = 0; f < 11; f++) {
    u128 m = 0;
    for (int r = 0; r < 11; r++)
      m |= (u128)1 << (r * 11 + f);
    FILE_MASK[f] = m;
  }
  // DOMAIN excludes throne (60) and the rotated-center-row squares that A
  // (the _no_center path) does not emit, mapped back to normal space.
  // A excludes the throne as a destination; match that for all methods.
  u128 exclude = (u128)1 << 60;
  DOMAIN128 = ~exclude & BOARD_MASK;
  DOMAIN = from128(DOMAIN128);
}

// random board-ish occupancy
static u64 rng_state = 0x1234567890abcdefULL;
static u64 xrng(void) {
  rng_state ^= rng_state << 13;
  rng_state ^= rng_state >> 7;
  rng_state ^= rng_state << 17;
  return rng_state;
}
static void gen_position(layer *occ, layer *movers, int n_occ, int n_mov) {
  *occ = EMPTY_LAYER;
  *movers = EMPTY_LAYER;
  // Engine invariant: corners act as permanent blockers.
  SET_INDEX((*occ), 0);
  SET_INDEX((*occ), 10);
  SET_INDEX((*occ), 110);
  SET_INDEX((*occ), 120);
  int placed = 0;
  int idxs[121];
  while (placed < n_occ) {
    int i = xrng() % 121;
    if (i == 60)
      continue;
    if (CHECK_INDEX((*occ), i))
      continue;
    SET_INDEX((*occ), i);
    idxs[placed++] = i;
  }
  // movers are a subset of occ
  for (int k = 0; k < n_mov && k < placed; k++) {
    int i = idxs[xrng() % placed];
    SET_INDEX((*movers), i);
  }
}

static int validate(void) {
  int fails = 0;
  for (int trial = 0; trial < 20000; trial++) {
    layer occ, movers;
    gen_position(&occ, &movers, 20 + (xrng() % 20), 5 + (xrng() % 15));
    layer occ_r = rotate_layer_right(occ);
    layer movers_r = rotate_layer_right(movers);

    layer ref = ref_vslide(occ, movers);
    ref = LAYER_AND(ref, DOMAIN);

    layer a_rot = methodA(occ_r, movers_r);
    layer a = rotate_layer_left(a_rot);
    a = LAYER_AND(a, DOMAIN);
    layer b = LAYER_AND(methodB(occ, movers), DOMAIN);
    layer c = LAYER_AND(methodC(occ, movers), DOMAIN);
    layer d = LAYER_AND(methodD(occ, movers), DOMAIN);

    if (!LAYERS_EQUAL(a, ref)) {
      if (fails < 3) {
        printf("A mismatch trial %d\nref:\n", trial);
        print_layer(ref);
        printf("A:\n");
        print_layer(a);
      }
      fails++;
    }
    if (!LAYERS_EQUAL(b, ref))
      fails += (fails < 1000) ? 1 : 0, printf("B mismatch trial %d\n", trial);
    if (!LAYERS_EQUAL(c, ref))
      printf("C mismatch trial %d\n", trial), fails++;
    if (!LAYERS_EQUAL(d, ref))
      printf("D mismatch trial %d\n", trial), fails++;
  }
  return fails;
}

// ---- timing: interleaved rdtsc ---------------------------------------------
#define NPOS 256
static layer g_occ[NPOS], g_mov[NPOS], g_occ_r[NPOS], g_mov_r[NPOS];

static void build_positions(void) {
  for (int i = 0; i < NPOS; i++) {
    gen_position(&g_occ[i], &g_mov[i], 20 + (xrng() % 20), 5 + (xrng() % 15));
    g_occ_r[i] = rotate_layer_right(g_occ[i]);
    g_mov_r[i] = rotate_layer_right(g_mov[i]);
  }
}

static volatile u64 sink;

// Prevent CSE of pure calls across the repetition loop and force outputs to
// be materialized. CLOBBER forces g_* arrays to be reloaded each iteration.
#define CLOBBER() __asm__ volatile("" ::: "memory")
#define USE(v) __asm__ volatile("" : : "r"(v))

int main(void) {
  init_move_globals();
  init_globals();

  int fails = validate();
  printf("=== Exp1 fileray validation: %d mismatches ===\n", fails);
  if (fails) {
    printf("ABORTING timing (incorrect implementation)\n");
    return 1;
  }

  build_positions();

  const int REPS = 4000;
  // interleaved A/B/C/D, median of several rounds
  double best[4] = {1e30, 1e30, 1e30, 1e30};
  for (int round = 0; round < 15; round++) {
    u64 t0, t1;

    t0 = __rdtsc();
    for (int r = 0; r < REPS; r++)
      for (int i = 0; i < NPOS; i++) {
        CLOBBER();
        layer x = methodA(g_occ_r[i], g_mov_r[i]);
        USE(x._[0]);
        USE(x._[1]);
      }
    t1 = __rdtsc();
    double a = (double)(t1 - t0) / (REPS * NPOS);

    t0 = __rdtsc();
    for (int r = 0; r < REPS; r++)
      for (int i = 0; i < NPOS; i++) {
        CLOBBER();
        layer x = methodB(g_occ[i], g_mov[i]);
        USE(x._[0]);
        USE(x._[1]);
      }
    t1 = __rdtsc();
    double b = (double)(t1 - t0) / (REPS * NPOS);

    t0 = __rdtsc();
    for (int r = 0; r < REPS; r++)
      for (int i = 0; i < NPOS; i++) {
        CLOBBER();
        layer x = methodC(g_occ[i], g_mov[i]);
        USE(x._[0]);
        USE(x._[1]);
      }
    t1 = __rdtsc();
    double c = (double)(t1 - t0) / (REPS * NPOS);

    t0 = __rdtsc();
    for (int r = 0; r < REPS; r++)
      for (int i = 0; i < NPOS; i++) {
        CLOBBER();
        layer x = methodD(g_occ[i], g_mov[i]);
        USE(x._[0]);
        USE(x._[1]);
      }
    t1 = __rdtsc();
    double d = (double)(t1 - t0) / (REPS * NPOS);

    if (a < best[0]) best[0] = a;
    if (b < best[1]) best[1] = b;
    if (c < best[2]) best[2] = c;
    if (d < best[3]) best[3] = d;
  }

  printf("\n=== Exp1 file-ray destination generation (cycles/call, best-of-15) ===\n");
  printf("positions=%d, movers per call ~5-20, excludes rotation maintenance for A\n\n", NPOS);
  printf("  A  rotated subtraction+PEXT (current) : %7.2f cyc\n", best[0]);
  printf("  B  hyperbola quintessence per-file    : %7.2f cyc\n", best[1]);
  printf("  C  PEXT gather per-file               : %7.2f cyc\n", best[2]);
  printf("  D  Kogge-Stone fill (portable)        : %7.2f cyc\n", best[3]);
  printf("\n  A excludes the _r maintenance cost (paid per move elsewhere).\n");
  printf("  B/C/D need NO rotated layer at all.\n");
  return (int)sink & 0;
}
