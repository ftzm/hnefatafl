/*
 * Rule-based reference for quiescence capture candidates, checked against the
 * shipped bitboard versions in both orientations.
 *
 * simple: an empty square d such that, in some orthogonal direction, d+dir is a
 *   capturable foe and d+2dir is an ally/hostile square, all three in line on
 *   the board. Must match exactly.
 * shield trigger: an empty edge square adjacent (along that edge) to a foe on
 *   the same edge that is backed by an ally on the adjacent inner square. The
 *   shipped code computes a deliberate superset of these, so it must CONTAIN
 *   the reference; extras are counted separately.
 */
#include "board.h"
#include "capture.h"
#include "constants.h"
#include "layer.h"
#include "types.h"
#include <stdio.h>
#include <x86intrin.h>

layer gen_shield_wall_triggers(const layer allies, const layer foes,
                               const layer occ);

static u64 rs = 0x13198a2e03707344ULL;
static u64 rnd(void) {
  rs ^= rs << 13;
  rs ^= rs >> 7;
  rs ^= rs << 17;
  return rs;
}

static bool on(layer l, int r, int f) {
  if (r < 0 || r > 10 || f < 0 || f > 10)
    return false;
  return CHECK_INDEX(l, r * 11 + f) != 0;
}
static void set(layer *l, int r, int f) { SET_INDEX((*l), r * 11 + f); }

static const int DR[4] = {1, -1, 0, 0}, DF[4] = {0, 0, 1, -1};

static layer ref_simple(layer allies, layer foes, layer occ) {
  layer out = EMPTY_LAYER;
  for (int r = 0; r < 11; r++)
    for (int f = 0; f < 11; f++) {
      if (on(occ, r, f))
        continue;
      for (int d = 0; d < 4; d++) {
        int r1 = r + DR[d], f1 = f + DF[d], r2 = r + 2 * DR[d],
            f2 = f + 2 * DF[d];
        if (r2 < 0 || r2 > 10 || f2 < 0 || f2 > 10)
          continue;
        if (on(foes, r1, f1) && on(allies, r2, f2)) {
          set(&out, r, f);
          break;
        }
      }
    }
  return out;
}

static layer ref_trig(layer allies, layer foes, layer occ) {
  layer out = EMPTY_LAYER;
  for (int r = 0; r < 11; r++)
    for (int f = 0; f < 11; f++) {
      if (!on(foes, r, f))
        continue;
      int ir = 0, ifl = 0; // inward direction
      bool row_edge;
      if (r == 0) ir = 1, row_edge = true;
      else if (r == 10) ir = -1, row_edge = true;
      else if (f == 0) ifl = 1, row_edge = false;
      else if (f == 10) ifl = -1, row_edge = false;
      else continue;
      if (!on(allies, r + ir, f + ifl))
        continue;
      for (int s = -1; s <= 1; s += 2) {
        int tr = row_edge ? r : r + s, tf = row_edge ? f + s : f;
        if (tr < 0 || tr > 10 || tf < 0 || tf > 10)
          continue;
        if (!on(occ, tr, tf))
          set(&out, tr, tf);
      }
    }
  return out;
}

static layer to_normal(layer rot) {
  layer out = EMPTY_LAYER;
  MAP_INDICES(rot, SET_INDEX(out, rotate_left[i]));
  return out;
}
static layer board_only(layer l) {
  l._[1] &= (((u64)1 << (121 - 64)) - 1);
  return l;
}
static bool subset(layer a, layer b) { // a ⊆ b
  return IS_EMPTY(LAYER_AND(a, LAYER_NOT(b)));
}

static bool free_sq(const board *b, int i) {
  return !(CHECK_INDEX(b->black, i) || CHECK_INDEX(b->white, i) ||
           CHECK_INDEX(b->king, i)) &&
         i != 0 && i != 10 && i != 110 && i != 120;
}

// Bias some pieces onto / next to edges so shield walls actually occur.
static int rand_sq(void) {
  int r = rnd() % 11, f = rnd() % 11;
  switch (rnd() % 4) {
  case 0: r = (rnd() & 1) ? 0 : 10; break;
  case 1: f = (rnd() & 1) ? 0 : 10; break;
  case 2: r = (rnd() & 1) ? 1 : 9; break;
  default: break;
  }
  return r * 11 + f;
}

static board random_board(void) {
  board b = {0};
  int k = (rnd() % 4 == 0) ? 60 : rand_sq();
  while (!free_sq(&b, k))
    k = rand_sq();
  SET_INDEX(b.king, k);
  int nb = 2 + rnd() % 24, nw = rnd() % 13;
  for (int n = 0; n < nb; n++) {
    int i = rand_sq();
    if (free_sq(&b, i) && i != 60)
      SET_INDEX(b.black, i);
  }
  for (int n = 0; n < nw; n++) {
    int i = rand_sq();
    if (free_sq(&b, i) && i != 60)
      SET_INDEX(b.white, i);
  }
  b.black_r = rotate_layer_right(b.black);
  b.white_r = rotate_layer_right(b.white);
  b.king_r = rotate_layer_right(b.king);
  return b;
}

int main(void) {
  long n = 0, simple_bad[4] = {0}, trig_missing[4] = {0}, trig_extra[4] = {0};
  const char *names[4] = {"black", "black_r", "white", "white_r"};
  for (n = 0; n < 300000; n++) {
    board b = random_board();
    // Inputs exactly as the shipped wrappers build them.
    layer occ_b = board_occ(b);
    layer allies_b = LAYER_OR(b.black, corners);
    if (!CHECK_INDEX(b.king, 60))
      allies_b = LAYER_OR(allies_b, throne);
    layer occ_w = LAYER_OR(corners, king_board_occ(b));
    layer allies_w = LAYER_OR(LAYER_OR(LAYER_OR(b.white, b.king), corners),
                              throne);

    layer rs_b = ref_simple(allies_b, b.white, occ_b);
    layer rt_b = ref_trig(allies_b, LAYER_OR(b.white, b.king), occ_b);
    layer rs_w = ref_simple(allies_w, b.black, occ_w);
    layer rt_w = ref_trig(allies_w, b.black, occ_w);

    layer got[4] = {
        board_only(black_capture_destinations(&b)),
        to_normal(board_only(black_capture_destinations_r(&b))),
        board_only(white_capture_destinations(&b)),
        to_normal(board_only(white_capture_destinations_r(&b))),
    };
    layer ref_s[4] = {rs_b, rs_b, rs_w, rs_w};
    layer ref_t[4] = {rt_b, rt_b, rt_w, rt_w};
    for (int k = 0; k < 4; k++) {
      layer want = LAYER_OR(ref_s[k], ref_t[k]);
      if (!subset(ref_s[k], got[k]))
        simple_bad[k]++;
      if (!subset(ref_t[k], got[k]))
        trig_missing[k]++;
      if (!subset(got[k], want))
        trig_extra[k]++;
    }
  }
  int fail = 0;
  for (int k = 0; k < 4; k++) {
    printf("%-8s simple-missing=%-7ld trigger-missing=%-7ld boards-with-extras=%ld\n",
           names[k], simple_bad[k], trig_missing[k], trig_extra[k]);
    fail |= simple_bad[k] || trig_missing[k];
  }
  printf("boards=%ld\n", n);
  return fail;
}
