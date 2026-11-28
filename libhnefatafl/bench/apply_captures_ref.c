/*
 * Rules reference for move application with captures, compared against
 * apply_*_move_m + apply_captures_z_* on random legal moves.
 *
 * Reference semantics (Copenhagen, with the engine's documented conventions):
 *  - custodial: an enemy pawn adjacent to the destination is captured when the
 *    square beyond it, in line, is hostile to it: a mover-side piece (the king
 *    counts for white), a corner, or the throne (hostile to white only when
 *    empty; to black always).
 *  - shield wall: when the mover lands on a non-corner edge square, for each
 *    direction along that edge, a contiguous run of enemy pieces (the white run
 *    may include the king) whose far end is closed by a mover-side piece or a
 *    corner, and where every run square is backed on the adjacent inner square
 *    by a mover-side piece, loses all its pawns. The king is never removed.
 * Checks: piece layers, rotated layers == rotation of plain layers, returned
 * capture layer, and incremental zobrist == hash_for_board of the result.
 */
#include "board.h"
#include "capture.h"
#include "io.h"
#include "layer.h"
#include "types.h"
#include "zobrist.h"
#include <stdio.h>
#include <x86intrin.h>

static u64 rs = 0x082efa98ec4e6c89ULL;
static u64 rnd(void) {
  rs ^= rs << 13;
  rs ^= rs >> 7;
  rs ^= rs << 17;
  return rs;
}

static bool inb(int r, int f) { return r >= 0 && r <= 10 && f >= 0 && f <= 10; }
static int I(int r, int f) { return r * 11 + f; }
static bool corner(int r, int f) {
  return (r == 0 || r == 10) && (f == 0 || f == 10);
}
static bool throne_sq(int r, int f) { return r == 5 && f == 5; }

typedef struct {
  char s[11][11]; // '.', 'B' black, 'W' white pawn, 'K' king
} grid;

__attribute__((unused)) static grid to_grid(const board *b) {
  grid g;
  for (int r = 0; r < 11; r++)
    for (int f = 0; f < 11; f++) {
      int i = I(r, f);
      g.s[r][f] = CHECK_INDEX(b->black, i)   ? 'B'
                  : CHECK_INDEX(b->white, i) ? 'W'
                  : CHECK_INDEX(b->king, i)  ? 'K'
                                             : '.';
    }
  return g;
}

static board from_grid(const grid *g) {
  board b = {0};
  for (int r = 0; r < 11; r++)
    for (int f = 0; f < 11; f++) {
      if (g->s[r][f] == 'B') SET_INDEX(b.black, I(r, f));
      if (g->s[r][f] == 'W') SET_INDEX(b.white, I(r, f));
      if (g->s[r][f] == 'K') SET_INDEX(b.king, I(r, f));
    }
  b.black_r = rotate_layer_right(b.black);
  b.white_r = rotate_layer_right(b.white);
  b.king_r = rotate_layer_right(b.king);
  return b;
}

static bool king_on_throne(const grid *g) { return g->s[5][5] == 'K'; }

// Is (r,f) hostile to the side being captured, given mover side `black`?
static bool hostile(const grid *g, int r, int f, bool black) {
  if (!inb(r, f)) return false;
  if (corner(r, f)) return true;
  char c = g->s[r][f];
  if (black) {
    if (c == 'B') return true;
    if (throne_sq(r, f) && !king_on_throne(g)) return true;
    return false;
  }
  if (c == 'W' || c == 'K') return true;
  if (throne_sq(r, f)) return true;
  return false;
}
static bool mover_piece(const grid *g, int r, int f, bool black) {
  if (!inb(r, f)) return false;
  char c = g->s[r][f];
  return black ? c == 'B' : (c == 'W' || c == 'K');
}
static bool enemy_pawn(const grid *g, int r, int f, bool black) {
  return inb(r, f) && g->s[r][f] == (black ? 'W' : 'B');
}
static bool enemy_piece(const grid *g, int r, int f, bool black) {
  if (!inb(r, f)) return false;
  char c = g->s[r][f];
  return black ? (c == 'W' || c == 'K') : c == 'B';
}

// Applies captures for a mover that has already landed on (dr,df).
static long ref_wall_captures;
static int wall_mover = -1, wall_flank = -1;
static bool wall_black;

static layer ref_captures(grid *g, int dr, int df, bool black) {
  static const int DR[4] = {1, -1, 0, 0}, DF[4] = {0, 0, 1, -1};
  layer caps = EMPTY_LAYER;
  bool kill[11][11] = {{0}};
  for (int d = 0; d < 4; d++) {
    int vr = dr + DR[d], vf = df + DF[d];
    if (enemy_pawn(g, vr, vf, black) &&
        hostile(g, vr + DR[d], vf + DF[d], black))
      kill[vr][vf] = true;
  }
  bool edge = dr == 0 || dr == 10 || df == 0 || df == 10;
  if (edge && !corner(dr, df)) {
    int ir = dr == 0 ? 1 : dr == 10 ? -1 : 0;
    int ifl = ir ? 0 : (df == 0 ? 1 : -1);
    int ar = ir ? 0 : 1, af = ir ? 1 : 0; // along-edge unit
    for (int s = -1; s <= 1; s += 2) {
      int n = 0;
      int rr = dr + s * ar, ff = df + s * af;
      bool backed = true;
      while (enemy_piece(g, rr, ff, black)) {
        if (!mover_piece(g, rr + ir, ff + ifl, black)) backed = false;
        n++;
        rr += s * ar;
        ff += s * af;
      }
      bool closed = inb(rr, ff) && (corner(rr, ff) || mover_piece(g, rr, ff, black));
      if (n >= 1 && backed && closed) {
        int rr2 = dr + s * ar, ff2 = df + s * af;
        for (int k = 0; k < n; k++, rr2 += s * ar, ff2 += s * af)
          if (g->s[rr2][ff2] != 'K' && !kill[rr2][ff2]) {
            kill[rr2][ff2] = true;
            ref_wall_captures++;
          }
      }
    }
  }
  for (int r = 0; r < 11; r++)
    for (int f = 0; f < 11; f++)
      if (kill[r][f]) {
        g->s[r][f] = '.';
        SET_INDEX(caps, I(r, f));
      }
  return caps;
}

// ---------------------------------------------------------------------------
// position + move generation

static void put(grid *g, int r, int f, char c) {
  if (inb(r, f) && !corner(r, f) && !throne_sq(r, f) && g->s[r][f] == '.')
    g->s[r][f] = c;
}

static grid random_grid(void) {
  grid g;
  for (int r = 0; r < 11; r++)
    for (int f = 0; f < 11; f++) g.s[r][f] = '.';
  int kr, kf;
  do {
    kr = rnd() % 11;
    kf = rnd() % 11;
  } while (corner(kr, kf));
  if (rnd() % 4 == 0) kr = kf = 5;
  g.s[kr][kf] = 'K';
  wall_mover = wall_flank = -1;
  if (rnd() & 1) {
    // deliberate shield wall: run of victims on an edge, backers inside,
    // one flank, the other flank square left for a mover to reach.
    bool black_captures = rnd() & 1;
    char victim = black_captures ? 'W' : 'B', ally = black_captures ? 'B' : 'W';
    int e = rnd() % 4, len = 2 + rnd() % 4, start = 1 + rnd() % (9 - len + 1);
    for (int k = 0; k < len + 2; k++) {
      int pos = start - 1 + k; // along-edge coordinate, start-1 .. start+len
      int r, f, ir, ifl;
      if (e == 0) r = 0, f = pos, ir = 1, ifl = 0;
      else if (e == 1) r = 10, f = pos, ir = -1, ifl = 0;
      else if (e == 2) r = pos, f = 0, ir = 0, ifl = 1;
      else r = pos, f = 10, ir = 0, ifl = -1;
      if (k == 0) {
        if (rnd() % 3) put(&g, r, f, ally);
      } else if (k <= len) {
        put(&g, r, f, (victim == 'W' && rnd() % 5 == 0) ? 'W' : victim);
        if (rnd() % 8) put(&g, r + ir, f + ifl, ally);
      } else {
        // leave the far flank empty; put a mover in line with it inward
        for (int d = 2 + rnd() % 3; d < 11; d++) {
          int mr = r + d * ir, mf = f + d * ifl;
          if (!inb(mr, mf)) break;
          if (g.s[mr][mf] == '.' && !throne_sq(mr, mf)) {
            g.s[mr][mf] = ally;
            wall_mover = I(mr, mf);
            wall_flank = I(r, f);
            wall_black = black_captures;
            break;
          }
        }
      }
    }
  }
  int nb = rnd() % 22, nw = rnd() % 12;
  for (int k = 0; k < nb; k++) put(&g, rnd() % 11, rnd() % 11, 'B');
  for (int k = 0; k < nw; k++) put(&g, rnd() % 11, rnd() % 11, 'W');
  return g;
}

// Pick a random legal move for side `black` (white includes the king).
static bool random_move(const grid *g, bool black, int *o, int *d, char *who) {
  static const int DR[4] = {1, -1, 0, 0}, DF[4] = {0, 0, 1, -1};
  for (int tries = 0; tries < 200; tries++) {
    int r = rnd() % 11, f = rnd() % 11;
    char c = g->s[r][f];
    if (black ? c != 'B' : (c != 'W' && c != 'K')) continue;
    int dir = rnd() % 4, steps = 0, lr = -1, lf = -1;
    int cands[10][2];
    int nc = 0;
    for (int rr = r + DR[dir], ff = f + DF[dir]; inb(rr, ff); rr += DR[dir], ff += DF[dir]) {
      if (g->s[rr][ff] != '.') break;
      bool restricted = corner(rr, ff) || throne_sq(rr, ff);
      if (!restricted || c == 'K') {
        cands[nc][0] = rr;
        cands[nc][1] = ff;
        nc++;
      }
      steps++;
    }
    (void)lr; (void)lf; (void)steps;
    if (!nc) continue;
    int k = rnd() % nc;
    *o = I(r, f);
    *d = I(cands[k][0], cands[k][1]);
    *who = c;
    return true;
  }
  return false;
}

int main(void) {
  long trials = 0, bad = 0, total_caps = 0, wall_caps = 0;
  for (long n = 0; n < 400000; n++) {
    grid g = random_grid();
    bool black = rnd() & 1;
    int o, d;
    char who;
    if (wall_mover >= 0 && rnd() % 5) {
      // play the wall-closing move if its path is clear
      black = wall_black;
      int mr = wall_mover / 11, mf = wall_mover % 11, fr = wall_flank / 11,
          ff = wall_flank % 11;
      int sr = (fr > mr) - (fr < mr), sf = (ff > mf) - (ff < mf);
      bool clear = true;
      for (int rr = mr + sr, cc = mf + sf;; rr += sr, cc += sf) {
        if (g.s[rr][cc] != '.') { clear = false; break; }
        if (rr == fr && cc == ff) break;
      }
      if (!clear) continue;
      o = wall_mover;
      d = wall_flank;
      who = g.s[mr][mf];
    } else if (!random_move(&g, black, &o, &d, &who)) continue;
    if (who == 'K' && corner(d / 11, d % 11)) continue; // game over, no captures
    board b = from_grid(&g);

    // engine
    u64 z = hash_for_board(b, black);
    board nb;
    layer ecaps;
    if (black) {
      nb = apply_black_move_m(b, o, d);
      z = next_hash_black(z, o, d);
      ecaps = apply_captures_z_black(&nb, &z, d);
    } else if (who == 'W') {
      nb = apply_white_move_m(b, o, d);
      z = next_hash_white(z, o, d);
      ecaps = apply_captures_z_white(&nb, &z, d);
    } else {
      nb = apply_king_move_m(b, o, d);
      z = next_hash_king(z, o, d);
      ecaps = apply_captures_z_king(&nb, &z, d);
    }

    // reference
    grid rg = g;
    rg.s[d / 11][d % 11] = rg.s[o / 11][o % 11];
    rg.s[o / 11][o % 11] = '.';
    layer rcaps = ref_captures(&rg, d / 11, d % 11, black);
    board rb = from_grid(&rg);
    total_caps += LAYER_POPCOUNT(rcaps);

    bool ok = LAYERS_EQUAL(nb.black, rb.black) && LAYERS_EQUAL(nb.white, rb.white) &&
              LAYERS_EQUAL(nb.king, rb.king) && LAYERS_EQUAL(nb.black_r, rb.black_r) &&
              LAYERS_EQUAL(nb.white_r, rb.white_r) && LAYERS_EQUAL(nb.king_r, rb.king_r) &&
              LAYERS_EQUAL(ecaps, rcaps) && z == hash_for_board(nb, !black);
    trials++;
    if (!ok) {
      if (bad < 4) {
        printf("MISMATCH (%s %c %d->%d)\n", black ? "black" : "white", who, o, d);
        print_board(b);
        printf(" engine caps:");
        layer c = ecaps;
        MAP_INDICES(c, printf(" %d", i));
        printf("\n ref caps:   ");
        c = rcaps;
        MAP_INDICES(c, printf(" %d", i));
        printf("\n layers_ok=%d rot_ok=%d zobrist_ok=%d\n",
               LAYERS_EQUAL(nb.black, rb.black) && LAYERS_EQUAL(nb.white, rb.white) &&
                   LAYERS_EQUAL(nb.king, rb.king),
               LAYERS_EQUAL(nb.black_r, rotate_layer_right(nb.black)) &&
                   LAYERS_EQUAL(nb.white_r, rotate_layer_right(nb.white)),
               z == hash_for_board(nb, !black));
      }
      bad++;
    }
  }
  (void)wall_caps;
  printf("apply_captures: %ld moves, %ld reference captures (%ld via shield "
         "walls), %ld mismatches\n",
         trials, total_caps, ref_wall_captures, bad);
  return bad != 0;
}
