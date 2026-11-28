/*
 * gen_shield_wall_triggers variants: equivalence and cost per call.
 *
 *   loose      the original implementation (deliberate superset)
 *   layer      exact per-edge geometry with full 128-bit layer ops (superseded)
 *   word       exact per-edge geometry with single-word ops (superseded by
 *              rank-edge triggers on both boards, see capture.c): rank 0 lies in
 *              word 0, rank 10 in word 1, and a file-edge foe and its backer
 *              always share a word (rank 5's file-0 pair is 55/56 in word 0,
 *              its file-10 pair 64/65 in word 1); only the vertical flank
 *              step carries across the word boundary.
 * Each is also timed with the "no foe on an edge" early-out.
 */
#include "board.h"
#include "constants.h"
#include "layer.h"
#include "types.h"
#include <stdio.h>
#include <x86intrin.h>

static layer loose(const layer allies, const layer foes, const layer occ) {
  layer triggers = EMPTY_LAYER;
  layer open = LAYER_NOT(occ);
  {
    u64 edges = foes._[1] & (allies._[1] << 11);
    triggers._[1] |= (edges << 1) | (edges >> 1);
  }
  {
    u64 edges = foes._[0] & (allies._[0] >> 11);
    triggers._[0] |= (edges << 1) | (edges >> 1);
  }
  {
    layer edges = LAYER_AND(foes, LAYER_SHIFTR(allies, 1));
    triggers = LAYER_OR(triggers, LAYER_OR(LAYER_SHIFTL_SHORT(edges, 11),
                                           LAYER_SHIFTR(edges, 11)));
  }
  {
    layer edges = LAYER_AND(foes, LAYER_SHIFTL_SHORT(allies, 1));
    triggers = LAYER_OR(triggers, LAYER_OR(LAYER_SHIFTL_SHORT(edges, 11),
                                           LAYER_SHIFTR(edges, 11)));
  }
  triggers = LAYER_AND(triggers, open);
  return LAYER_AND(triggers, EDGES);
}

static const layer rank_0_mask = {{0x7FFULL, 0}};
static const layer rank_10_mask = {{0, 0x7FFULL << 46}};

static layer exact_layer(const layer allies, const layer foes, const layer occ) {
  layer triggers = EMPTY_LAYER;
  {
    layer edges = LAYER_AND(LAYER_AND(foes, rank_0_mask), LAYER_SHIFTR(allies, 11));
    layer flanks = LAYER_OR(LAYER_SHIFTL_SHORT(edges, 1), LAYER_SHIFTR(edges, 1));
    triggers = LAYER_OR(triggers, LAYER_AND(flanks, rank_0_mask));
  }
  {
    layer edges =
        LAYER_AND(LAYER_AND(foes, rank_10_mask), LAYER_SHIFTL_SHORT(allies, 11));
    layer flanks = LAYER_OR(LAYER_SHIFTL_SHORT(edges, 1), LAYER_SHIFTR(edges, 1));
    triggers = LAYER_OR(triggers, LAYER_AND(flanks, rank_10_mask));
  }
  {
    layer edges = LAYER_AND(LAYER_AND(foes, file_mask_0), LAYER_SHIFTR(allies, 1));
    layer flanks = LAYER_OR(LAYER_SHIFTL_SHORT(edges, 11), LAYER_SHIFTR(edges, 11));
    triggers = LAYER_OR(triggers, LAYER_AND(flanks, file_mask_0));
  }
  {
    layer edges =
        LAYER_AND(LAYER_AND(foes, file_mask_10), LAYER_SHIFTL_SHORT(allies, 1));
    layer flanks = LAYER_OR(LAYER_SHIFTL_SHORT(edges, 11), LAYER_SHIFTR(edges, 11));
    triggers = LAYER_OR(triggers, LAYER_AND(flanks, file_mask_10));
  }
  return LAYER_AND(triggers, LAYER_NOT(occ));
}

#define RANK_0 0x7FFULL
#define RANK_10_HI (0x7FFULL << 46)

static layer exact_word(const layer allies, const layer foes, const layer occ) {
  const u64 a0 = allies._[0], a1 = allies._[1];
  const u64 f0 = foes._[0], f1 = foes._[1];
  // rank 0 backed from rank 1; rank 10 backed from rank 9
  u64 r0 = f0 & RANK_0 & (a0 >> 11);
  u64 r10 = f1 & RANK_10_HI & (a1 << 11);
  u64 t0 = ((r0 << 1) | (r0 >> 1)) & RANK_0;
  u64 t1 = ((r10 << 1) | (r10 >> 1)) & RANK_10_HI;
  // file 0 backed from file 1, file 10 backed from file 9
  u64 e0 = f0 & ((file_mask_0._[0] & (a0 >> 1)) | (file_mask_10._[0] & (a0 << 1)));
  u64 e1 = f1 & ((file_mask_0._[1] & (a1 >> 1)) | (file_mask_10._[1] & (a1 << 1)));
  // flanks one square along the file, carrying across the word boundary
  u64 v0 = (e0 << 11) | (e0 >> 11) | (e1 << 53);
  u64 v1 = (e1 << 11) | (e1 >> 11) | (e0 >> 53);
  t0 |= v0 & (file_mask_0._[0] | file_mask_10._[0]);
  t1 |= v1 & (file_mask_0._[1] | file_mask_10._[1]);
  return (layer){{t0 & ~occ._[0], t1 & ~occ._[1]}};
}

static u64 rs = 0xbb67ae8584caa73bULL;
static u64 rnd(void) {
  rs ^= rs << 13;
  rs ^= rs >> 7;
  rs ^= rs << 17;
  return rs;
}

#define N 400000
static layer A[N], F[N], O[N];

typedef layer (*fn)(const layer, const layer, const layer);

static double time_fn(fn f, bool early_out) {
  double best = 1e30;
  volatile u64 sink = 0;
  for (int round = 0; round < 9; round++) {
    u64 acc = 0, t0 = __rdtsc();
    for (int i = 0; i < N; i++) {
      layer r;
      if (early_out && IS_EMPTY(LAYER_AND(F[i], EDGES)))
        r = EMPTY_LAYER;
      else
        r = f(A[i], F[i], O[i]);
      acc ^= r._[0] + r._[1];
    }
    u64 t1 = __rdtsc();
    sink ^= acc;
    double c = (double)(t1 - t0) / N;
    if (c < best) best = c;
  }
  return best;
}

int main(void) {
  long bad = 0;
  int edge_foes = 0;
  for (int n = 0; n < N; n++) {
    layer allies = corners, foes = EMPTY_LAYER;
    int k = rnd() % 30;
    for (int j = 0; j < k; j++) {
      int i = rnd() % 121;
      if (i == 0 || i == 10 || i == 110 || i == 120) continue;
      // bias toward edges and the lines beside them
      if (rnd() % 2) {
        int r = rnd() % 11, f = rnd() % 11;
        switch (rnd() % 4) {
        case 0: r = (rnd() & 1) ? 0 : 10; break;
        case 1: f = (rnd() & 1) ? 0 : 10; break;
        case 2: r = (rnd() & 1) ? 1 : 9; break;
        default: f = (rnd() & 1) ? 1 : 9; break;
        }
        i = r * 11 + f;
        if (i == 0 || i == 10 || i == 110 || i == 120) continue;
      }
      if (CHECK_INDEX(allies, i) || CHECK_INDEX(foes, i)) continue;
      if (rnd() & 1) SET_INDEX(allies, i);
      else SET_INDEX(foes, i);
    }
    A[n] = allies;
    F[n] = foes;
    O[n] = LAYER_OR(allies, foes);
    edge_foes += NOT_EMPTY(LAYER_AND(foes, EDGES)) ? 1 : 0;
    layer x = exact_layer(allies, foes, O[n]), y = exact_word(allies, foes, O[n]);
    x._[1] &= ((u64)1 << 57) - 1;
    y._[1] &= ((u64)1 << 57) - 1;
    if (!LAYERS_EQUAL(x, y)) bad++;
  }
  printf("exact_layer vs exact_word: %d cases (%d with edge foes), %ld mismatches\n",
         N, edge_foes, bad);
  printf("cyc/call                  plain   with edge early-out\n");
  printf("  loose (original)       %6.2f   %6.2f\n", time_fn(loose, false), time_fn(loose, true));
  printf("  exact, layer ops       %6.2f   %6.2f\n", time_fn(exact_layer, false), time_fn(exact_layer, true));
  printf("  exact, word ops        %6.2f   %6.2f\n", time_fn(exact_word, false), time_fn(exact_word, true));
  return bad != 0;
}
