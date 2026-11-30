/*
 * Coverage of the quiescence capture-candidate layers against the engine's own
 * capture code. Quiescence only generates a move whose destination is in
 * black/white_capture_destinations (the king additionally excludes corners),
 * so for every legal move: if apply_captures_z_* captures anything, the
 * destination must be in that layer. Misses are lost capture moves; destinations
 * in the layer that capture nothing are false positives (wasted nodes).
 *
 * Positions are random with deliberately built edge walls so shield-wall
 * captures are common. Every legal move of the side to move is checked.
 */
#include "board.h"
#include "capture.h"
#include "constants.h"
#include "layer.h"
#include "types.h"
#include <stdio.h>
#include <x86intrin.h>

static u64 rs = 0x6a09e667f3bcc908ULL;
static u64 rnd(void) {
  rs ^= rs << 13;
  rs ^= rs >> 7;
  rs ^= rs << 17;
  return rs;
}

static bool corner_sq(int i) { return i == 0 || i == 10 || i == 110 || i == 120; }
static char at(const board *b, int i) {
  return CHECK_INDEX(b->black, i)   ? 'B'
         : CHECK_INDEX(b->white, i) ? 'W'
         : CHECK_INDEX(b->king, i)  ? 'K'
                                    : '.';
}
static void put(board *b, int r, int f, char c) {
  if (r < 0 || r > 10 || f < 0 || f > 10) return;
  int i = r * 11 + f;
  if (corner_sq(i) || i == 60 || at(b, i) != '.') return;
  if (c == 'B') SET_INDEX(b->black, i);
  if (c == 'W') SET_INDEX(b->white, i);
  if (c == 'K') SET_INDEX(b->king, i);
}

static board random_board(void) {
  board b = {0};
  int k;
  do {
    k = rnd() % 121;
  } while (corner_sq(k));
  if (rnd() % 4 == 0) k = 60;
  SET_INDEX(b.king, k);
  // a wall: run of victims along an edge, backers on the inner line
  int walls = rnd() % 3;
  for (int w = 0; w < walls; w++) {
    char victim = (rnd() & 1) ? 'W' : 'B', ally = victim == 'W' ? 'B' : 'W';
    int e = rnd() % 4, len = 1 + rnd() % 4, start = 1 + rnd() % (10 - len);
    for (int j = 0; j < len; j++) {
      int pos = start + j, r, f, ir, ifl;
      if (e == 0) r = 0, f = pos, ir = 1, ifl = 0;
      else if (e == 1) r = 10, f = pos, ir = -1, ifl = 0;
      else if (e == 2) r = pos, f = 0, ir = 0, ifl = 1;
      else r = pos, f = 10, ir = 0, ifl = -1;
      put(&b, r, f, (victim == 'W' && rnd() % 6 == 0) ? 'K' : victim);
      if (rnd() % 7) put(&b, r + ir, f + ifl, ally);
    }
  }
  int nb = rnd() % 20, nw = rnd() % 10;
  for (int j = 0; j < nb; j++) put(&b, rnd() % 11, rnd() % 11, 'B');
  for (int j = 0; j < nw; j++) put(&b, rnd() % 11, rnd() % 11, 'W');
  b.black_r = rotate_layer_right(b.black);
  b.white_r = rotate_layer_right(b.white);
  b.king_r = rotate_layer_right(b.king);
  return b;
}

int main(void) {
  static const int DR[4] = {1, -1, 0, 0}, DF[4] = {0, 0, 1, -1};
  long moves = 0, capturing = 0, wall_capturing = 0, miss = 0, wall_miss = 0,
       candidates = 0, false_pos = 0, fp_simple = 0, fp_simple_king = 0,
       fp_trigger = 0;
  for (int n = 0; n < 60000; n++) {
    board b = random_board();
    bool black = rnd() & 1;
    // Horizontal moves are masked by the unrotated layer, vertical moves by
    // the rotated one (in rotated coordinates), exactly as the search does.
    layer dests = black ? black_capture_destinations(&b)
                        : white_capture_destinations(&b);
    layer dests_r = black ? black_capture_destinations_r(&b)
                          : white_capture_destinations_r(&b);
    for (int o = 0; o < 121; o++) {
      char c = at(&b, o);
      if (black ? c != 'B' : (c != 'W' && c != 'K')) continue;
      for (int d = 0; d < 4; d++) {
        for (int r = o / 11 + DR[d], f = o % 11 + DF[d];
             r >= 0 && r <= 10 && f >= 0 && f <= 10; r += DR[d], f += DF[d]) {
          int t = r * 11 + f;
          if (at(&b, t) != '.') break;
          if ((corner_sq(t) || t == 60) && c != 'K') {
            if (corner_sq(t)) break; // pawns cannot pass a corner
            continue;                // pawns pass through the empty throne
          }
          if (c == 'K' && corner_sq(t)) continue; // escape; not a capture move
          board nb2;
          u64 z = 0;
          layer caps;
          if (c == 'B') {
            nb2 = apply_black_move_m(b, o, t);
            caps = apply_captures_z_black(&nb2, &z, t);
          } else if (c == 'W') {
            nb2 = apply_white_move_m(b, o, t);
            caps = apply_captures_z_white(&nb2, &z, t);
          } else {
            nb2 = apply_king_move_m(b, o, t);
            caps = apply_captures_z_king(&nb2, &z, t);
          }
          // which part is the shield wall? rerun only the shield-wall check
          board nb3 = (c == 'B')   ? apply_black_move_m(b, o, t)
                      : (c == 'W') ? apply_white_move_m(b, o, t)
                                   : apply_king_move_m(b, o, t);
          u64 z3 = 0;
          layer wall = black ? shield_wall_black(&nb3, &z3, t)
                             : shield_wall_white(&nb3, &z3, t);
          moves++;
          bool vertical = DR[d] != 0;
          bool in = vertical ? CHECK_INDEX(dests_r, rotate_right[t]) != 0
                             : CHECK_INDEX(dests, t) != 0;
          if (in) candidates++;
          if (NOT_EMPTY(caps)) {
            capturing++;
            if (NOT_EMPTY(wall)) wall_capturing++;
            if (!in) {
              miss++;
              if (NOT_EMPTY(wall)) wall_miss++;
            }
          } else if (in) {
            false_pos++;
            // Attribute: is the destination a simple-capture candidate, or
            // only a shield-wall trigger?
            layer hostile_throne = CHECK_INDEX(b.king, 60) ? EMPTY_LAYER : throne;
            layer allies =
                black ? LAYER_OR(LAYER_OR(b.black, corners), hostile_throne)
                      : LAYER_OR(LAYER_OR(LAYER_OR(b.white, b.king), corners),
                                 throne);
            layer occ = black ? board_occ(b)
                              : LAYER_OR(corners, king_board_occ(b));
            layer simple = simple_capture_destinations(
                allies, black ? b.white : b.black, occ);
            if (CHECK_INDEX(simple, t)) {
              fp_simple++;
              if (c == 'K') fp_simple_king++;
            } else {
              fp_trigger++;
            }
          }
        }
      }
    }
  }
  printf("moves=%ld capturing=%ld (shield-wall %ld) | MISSED=%ld (shield-wall "
         "%ld) | candidates=%ld false_positives=%ld\n",
         moves, capturing, wall_capturing, miss, wall_miss, candidates,
         false_pos);
  printf("false positives: from simple-capture candidates=%ld (king mover %ld), "
         "trigger-only=%ld\n",
         fp_simple, fp_simple_king, fp_trigger);
  return miss != 0;
}
