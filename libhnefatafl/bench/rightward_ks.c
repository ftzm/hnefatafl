/*
 * PEXT-free rightward rays (Kogge-Stone occluded fill) vs the shipped
 * PEXT/PDEP rightward_moves_layer, for exact equivalence and cycles.
 *
 * "Rightward" = toward lower bit index within each row. A mover's ray runs
 * through empty squares to just above the nearest blocker; file 10 squares act
 * as blockers so no ray wraps into the previous row; the throne may be passed
 * through but not landed on (pawn semantics). Operating on a 128-bit value
 * removes the word-boundary carry the shipped version needs for row 5.
 */
#include "board.h"
#include "constants.h"
#include "layer.h"
#include "types.h"
#include <stdio.h>
#include <x86intrin.h>

typedef unsigned __int128 u128;
static inline u128 to128(layer l) { return ((u128)l._[1] << 64) | l._[0]; }
static inline layer from128(u128 x) { return (layer){{(u64)x, (u64)(x >> 64)}}; }

// verbatim copy of the shipped rightward_moves_layer (static inline in move.c)
static inline layer shipped_rightward(layer movers, layer occ) {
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

static inline layer ks_rightward(layer movers, layer occ) {
  u128 m = to128(movers);
  u128 empty = ~(to128(occ) | to128(file_mask_10));
  u128 g = m;
  g |= empty & (g >> 1);
  empty &= empty >> 1;
  g |= empty & (g >> 2);
  empty &= empty >> 2;
  g |= empty & (g >> 4);
  empty &= empty >> 4;
  g |= empty & (g >> 8);
  return from128((g & ~m) & ~to128(throne));
}

static u64 rs = 0xbe5466cf34e90c6cULL;
static u64 rnd(void) {
  rs ^= rs << 13;
  rs ^= rs >> 7;
  rs ^= rs << 17;
  return rs;
}

#define N 200000
static layer M[N], O[N];

int main(void) {
  long bad = 0;
  for (int n = 0; n < N; n++) {
    layer occ = EMPTY_LAYER, movers = EMPTY_LAYER;
    SET_INDEX(occ, 0);
    SET_INDEX(occ, 10);
    SET_INDEX(occ, 110);
    SET_INDEX(occ, 120);
    int k = 4 + rnd() % 36;
    for (int j = 0; j < k; j++) {
      int i = rnd() % 121;
      if (i == 0 || i == 10 || i == 110 || i == 120 || i == 60)
        continue;
      SET_INDEX(occ, i);
      if (rnd() % 2)
        SET_INDEX(movers, i);
    }
    M[n] = movers;
    O[n] = occ;
    layer a = shipped_rightward(movers, occ), b = ks_rightward(movers, occ);
    // compare on-board bits only
    a._[1] &= ((u64)1 << 57) - 1;
    b._[1] &= ((u64)1 << 57) - 1;
    if (!LAYERS_EQUAL(a, b)) {
      if (bad < 4) {
        printf("MISMATCH n=%d\n shipped:", n);
        layer c = a;
        MAP_INDICES(c, printf(" %d", i));
        printf("\n ks:     ");
        c = b;
        MAP_INDICES(c, printf(" %d", i));
        printf("\n");
      }
      bad++;
    }
  }
  printf("rightward: %d cases, %ld mismatches\n", N, bad);
  if (bad)
    return 1;
  double bs = 1e30, bk = 1e30;
  volatile u64 sink = 0;
  for (int round = 0; round < 9; round++) {
    u64 acc = 0, t0 = __rdtsc();
    for (int n = 0; n < N; n++) {
      layer r = shipped_rightward(M[n], O[n]);
      acc ^= r._[0] + r._[1];
    }
    u64 t1 = __rdtsc();
    for (int n = 0; n < N; n++) {
      layer r = ks_rightward(M[n], O[n]);
      acc ^= r._[0] + r._[1];
    }
    u64 t2 = __rdtsc();
    sink ^= acc;
    double a = (double)(t1 - t0) / N, c = (double)(t2 - t1) / N;
    if (a < bs) bs = a;
    if (c < bk) bk = c;
  }
  printf("cyc/call shipped(PEXT)=%.2f kogge-stone=%.2f\n", bs, bk);
  return 0;
}
