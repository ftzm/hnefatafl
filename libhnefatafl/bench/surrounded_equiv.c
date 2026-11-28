/*
 * Equivalence + speed check for surrounded() variants.
 *
 *   ref  = the single-step flood fill (copied verbatim from victory.c)
 *   lib  = whatever victory.c currently ships
 *
 * Boards are random, plus generated enclosures (a white cluster walled in by a
 * black ring with random gaps) so that both `true` and `false` outcomes are
 * well represented. Exits non-zero on any mismatch.
 */
#include "board.h"
#include "constants.h"
#include "layer.h"
#include "types.h"
#include "victory.h"
#include <stdio.h>
#include <x86intrin.h>

static bool surrounded_ref(const board *b) {
  layer white = LAYER_OR(b->white, b->king);
  layer open = LAYER_NOT(board_occ(*b));
  layer prev = EMPTY_LAYER;
  do {
    prev = white;
    if ((white._[0] & EDGE_POSITIONS_0) | (white._[1] & EDGE_POSITIONS_1)) {
      return false;
    }
    layer temp = white;
    LAYER_OR_ASSG(white, LAYER_AND(open, LAYER_SHIFTL_SHORT(temp, 1)));
    LAYER_OR_ASSG(white, LAYER_AND(open, LAYER_SHIFTL_SHORT(temp, 11)));
    LAYER_OR_ASSG(white, LAYER_AND(open, LAYER_SHIFTR(temp, 1)));
    LAYER_OR_ASSG(white, LAYER_AND(open, LAYER_SHIFTR(temp, 11)));
  } while (!LAYERS_EQUAL(white, prev));
  return true;
}

static u64 rs = 0x9e3779b97f4a7c15ULL;
static u64 rnd(void) {
  rs ^= rs << 13;
  rs ^= rs >> 7;
  rs ^= rs << 17;
  return rs;
}

static void place(board *b, int idx, int who) {
  if (idx < 0 || idx > 120 || idx == 0 || idx == 10 || idx == 110 ||
      idx == 120)
    return;
  if (CHECK_INDEX(b->black, idx) || CHECK_INDEX(b->white, idx) ||
      CHECK_INDEX(b->king, idx))
    return;
  if (who == 0)
    SET_INDEX(b->black, idx);
  else if (who == 1)
    SET_INDEX(b->white, idx);
  else
    SET_INDEX(b->king, idx);
}

static board random_board(void) {
  board b = {0};
  int nb = rnd() % 30, nw = rnd() % 13;
  place(&b, 12 + rnd() % 97, 2);
  for (int i = 0; i < nb; i++)
    place(&b, rnd() % 121, 0);
  for (int i = 0; i < nw; i++)
    place(&b, rnd() % 121, 1);
  return b;
}

// White cluster inside a black rectangle ring, with a few random gaps.
static board enclosure_board(void) {
  board b = {0};
  int r0 = 1 + rnd() % 4, c0 = 1 + rnd() % 4;
  int r1 = r0 + 2 + rnd() % (9 - r0 - 1), c1 = c0 + 2 + rnd() % (9 - c0 - 1);
  if (r1 > 9) r1 = 9;
  if (c1 > 9) c1 = 9;
  int gaps = rnd() % 3; // 0 gaps => sealed
  for (int r = r0; r <= r1; r++)
    for (int c = c0; c <= c1; c++) {
      bool ring = r == r0 || r == r1 || c == c0 || c == c1;
      if (ring) {
        if (gaps && rnd() % 12 == 0) {
          gaps--;
          continue;
        }
        place(&b, r * 11 + c, 0);
      }
    }
  int kr = (r0 + r1) / 2, kc = (c0 + c1) / 2;
  place(&b, kr * 11 + kc, 2);
  for (int i = 0; i < 4; i++) {
    int r = r0 + 1 + rnd() % (r1 - r0 - 1 > 0 ? r1 - r0 - 1 : 1);
    int c = c0 + 1 + rnd() % (c1 - c0 - 1 > 0 ? c1 - c0 - 1 : 1);
    place(&b, r * 11 + c, 1);
  }
  for (int i = 0; i < (int)(rnd() % 10); i++)
    place(&b, rnd() % 121, 0);
  return b;
}

#define N 400000
static board boards[N];

int main(void) {
  int mism = 0, trues = 0;
  for (int i = 0; i < N; i++) {
    boards[i] = (i & 1) ? enclosure_board() : random_board();
    bool a = surrounded_ref(&boards[i]), c = surrounded(&boards[i]);
    trues += a;
    if (a != c) {
      if (mism < 5)
        printf("MISMATCH board %d ref=%d lib=%d\n", i, a, c);
      mism++;
    }
  }
  printf("surrounded equivalence: %d boards, %d true, %d mismatches\n", N,
         trues, mism);
  if (mism)
    return 1;

  double best_ref = 1e30, best_lib = 1e30;
  volatile int sink = 0;
  for (int round = 0; round < 7; round++) {
    u64 t0 = __rdtsc();
    int acc = 0;
    for (int i = 0; i < N; i++)
      acc += surrounded_ref(&boards[i]);
    u64 t1 = __rdtsc();
    for (int i = 0; i < N; i++)
      acc += surrounded(&boards[i]);
    u64 t2 = __rdtsc();
    sink += acc;
    double r = (double)(t1 - t0) / N, l = (double)(t2 - t1) / N;
    if (r < best_ref) best_ref = r;
    if (l < best_lib) best_lib = l;
  }
  printf("cyc/call  ref=%.2f  lib=%.2f\n", best_ref, best_lib);
  return 0;
}
