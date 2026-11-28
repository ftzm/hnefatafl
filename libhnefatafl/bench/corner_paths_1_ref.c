/*
 * corner_paths_1 vs a straight-line reference: for each corner-adjacent escape
 * square in the king's rank or file, if every square from the king (exclusive)
 * to the escape square (inclusive) is empty, those squares are a 1-move route.
 * paths_r must be the rotation of paths. Kings already on an escape square are
 * skipped (the engine treats them as escaped).
 */
#include "board.h"
#include "king_mobility.h"
#include "layer.h"
#include "types.h"
#include <stdio.h>
#include <x86intrin.h>

static const int ESC[8][2] = {{0, 1},  {0, 9},  {1, 0},  {1, 10},
                              {9, 0},  {9, 10}, {10, 1}, {10, 9}};

static bool is_escape(int r, int f) {
  for (int k = 0; k < 8; k++)
    if (ESC[k][0] == r && ESC[k][1] == f)
      return true;
  return false;
}

static layer ref_paths_1(layer occ, int r, int f) {
  layer out = EMPTY_LAYER;
  for (int k = 0; k < 8; k++) {
    int tr = ESC[k][0], tf = ESC[k][1];
    if (tr != r && tf != f)
      continue;
    int dr = (tr > r) - (tr < r), df = (tf > f) - (tf < f);
    layer line = EMPTY_LAYER;
    bool clear = true;
    for (int cr = r + dr, cf = f + df;; cr += dr, cf += df) {
      int i = cr * 11 + cf;
      if (CHECK_INDEX(occ, i)) {
        clear = false;
        break;
      }
      SET_INDEX(line, i);
      if (cr == tr && cf == tf)
        break;
    }
    if (clear) {
      LAYER_OR_ASSG(out, line);
    }
  }
  return out;
}

static u64 rs = 0xa4093822299f31d0ULL;
static u64 rnd(void) {
  rs ^= rs << 13;
  rs ^= rs >> 7;
  rs ^= rs << 17;
  return rs;
}

int main(void) {
  long trials = 0, bad = 0;
  for (int kp = 0; kp < 121; kp++) {
    int r = kp / 11, f = kp % 11;
    if (kp == 0 || kp == 10 || kp == 110 || kp == 120 || is_escape(r, f))
      continue;
    for (int n = 0; n < 4000; n++) {
      layer occ = EMPTY_LAYER;
      int pieces = rnd() % 20;
      for (int j = 0; j < pieces; j++) {
        int i = rnd() % 121;
        if (i != kp && i != 0 && i != 10 && i != 110 && i != 120)
          SET_INDEX(occ, i);
      }
      layer occ_r = rotate_layer_right(occ);
      layer p = EMPTY_LAYER, p_r = EMPTY_LAYER;
      corner_paths_1(occ, occ_r, r, f, &p, &p_r);
      layer want = ref_paths_1(occ, r, f);
      trials++;
      if (!LAYERS_EQUAL(p, want) || !LAYERS_EQUAL(p_r, rotate_layer_right(want))) {
        if (bad < 5) {
          printf("MISMATCH king=%d (r%d,f%d)\n", kp, r, f);
          printf(" got:  ");
          layer c = p;
          MAP_INDICES(c, printf(" %d", i));
          printf("\n want: ");
          c = want;
          MAP_INDICES(c, printf(" %d", i));
          printf("\n got_r==rot(got): %d\n",
                 LAYERS_EQUAL(p_r, rotate_layer_right(p)));
        }
        bad++;
      }
    }
  }
  printf("corner_paths_1: %ld trials, %ld mismatches\n", trials, bad);
  return bad != 0;
}
