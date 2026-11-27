/*
 * Exp2: per-node board handling cost.
 *
 *   CM = copy-make (current search style): copy the whole 96 B board, mutate
 *        the copy, apply captures to the copy; parent stays intact.
 *   MU = make/unmake: mutate the board in place, apply captures, then undo
 *        from a tiny record (the move + the returned captures layer).
 *
 * Both perform the identical apply+capture work. The ONLY difference is the
 * 96 B copy (CM) vs the delta restore (MU). Realistic move mix comes from a
 * real mid-game position's generated black moves.
 */
#include "board.h"
#include "capture.h"
#include "io.h"
#include "layer.h"
#include "move.h"
#include "move_legacy.h"
#include "types.h"
#include <stdio.h>
#include <x86intrin.h>

static const char *midgame = " .  .  X  .  X  .  .  O  .  .  . "
                             " .  X  .  X  .  .  .  .  .  .  . "
                             " X  .  .  O  O  X  .  .  X  .  . "
                             " .  .  .  .  .  #  X  .  .  X  . "
                             " .  X  .  .  .  .  O  .  .  .  X "
                             " X  .  .  O  O  .  O  .  .  X  X "
                             " X  .  .  .  O  O  O  .  .  .  X "
                             " X  .  .  .  .  O  .  .  .  .  X "
                             " .  .  .  .  .  .  .  .  O  .  . "
                             " .  .  .  .  .  X  .  .  .  .  . "
                             " .  .  X  .  X  X  X  X  .  .  . ";

static inline void apply_black_inplace(board *b, u8 o, u8 d) {
  CLEAR_INDEX_PTR((&b->black), o);
  SET_INDEX_PTR((&b->black), d);
  CLEAR_INDEX_PTR((&b->black_r), rotate_right[o]);
  SET_INDEX_PTR((&b->black_r), rotate_right[d]);
}

#define CLOBBER() __asm__ volatile("" ::: "memory")
#define USE(v) __asm__ volatile("" : : "r"(v))

static move g_moves[256];
static int g_total;

int main(void) {
  init_move_globals();
  board start = read_board(midgame);

  board bs[256];
  g_total = 0;
  get_team_moves_black(start, &g_total, g_moves, bs);
  printf("=== Exp2 make/unmake: %d black moves from midgame position ===\n",
         g_total);

  // Correctness: MU must leave the board identical to copy-make's result and
  // must restore the board exactly.
  int cap_moves = 0, mismatch = 0;
  for (int i = 0; i < g_total; i++) {
    u8 o = g_moves[i].orig, d = g_moves[i].dest;

    board cm = start;
    u64 h1 = 0;
    apply_black_inplace(&cm, o, d);
    layer cap_cm = apply_captures_z_black(&cm, &h1, d);

    board mu = start;
    u64 h2 = 0;
    apply_black_inplace(&mu, o, d);
    layer cap_mu = apply_captures_z_black(&mu, &h2, d);
    if (!boards_equal(cm, mu) || h1 != h2 || !LAYERS_EQUAL(cap_cm, cap_mu))
      mismatch++;
    if (NOT_EMPTY(cap_mu))
      cap_moves++;

    // undo
    apply_black_inplace(&mu, d, o);
    LAYER_OR_ASSG(mu.white, cap_mu);
    layer c = cap_mu;
    MAP_INDICES(c, { SET_INDEX(mu.white_r, rotate_right[i]); });
    if (!boards_equal(mu, start))
      mismatch++;
  }
  printf("capture-moves=%d/%d, correctness mismatches=%d\n", cap_moves, g_total,
         mismatch);
  if (mismatch) {
    printf("ABORT: unmake not exact\n");
    return 1;
  }

  const int REPS = 60000;
  double bestCM = 1e30, bestMU = 1e30;
  volatile u64 sink = 0;

  for (int round = 0; round < 15; round++) {
    u64 t0, t1;

    // copy-make
    t0 = __rdtsc();
    for (int r = 0; r < REPS; r++)
      for (int i = 0; i < g_total; i++) {
        CLOBBER();
        u8 o = g_moves[i].orig, d = g_moves[i].dest;
        board nb = start; // 96 B copy
        apply_black_inplace(&nb, o, d);
        u64 h = 0;
        layer cap = apply_captures_z_black(&nb, &h, d);
        USE(nb.white._[0]);
        USE(nb.black._[1]);
        USE(h);
        USE(cap._[0]);
      }
    t1 = __rdtsc();
    double cm = (double)(t1 - t0) / (REPS * g_total);

    // make/unmake on a single persistent board
    static board mb;
    mb = start;
    t0 = __rdtsc();
    for (int r = 0; r < REPS; r++)
      for (int i = 0; i < g_total; i++) {
        CLOBBER();
        u8 o = g_moves[i].orig, d = g_moves[i].dest;
        apply_black_inplace(&mb, o, d);
        u64 h = 0;
        layer cap = apply_captures_z_black(&mb, &h, d);
        USE(mb.white._[0]);
        USE(mb.black._[1]);
        USE(h);
        USE(cap._[0]);
        // unmake
        apply_black_inplace(&mb, d, o);
        LAYER_OR_ASSG(mb.white, cap);
        MAP_INDICES(cap, { SET_INDEX(mb.white_r, rotate_right[i]); });
      }
    t1 = __rdtsc();
    double mu = (double)(t1 - t0) / (REPS * g_total);
    sink ^= mb.white._[0];

    if (cm < bestCM) bestCM = cm;
    if (mu < bestMU) bestMU = mu;
  }
  USE(sink);

  printf("\n=== cycles per make (+capture), best-of-15 ===\n");
  printf("  CM  copy-make (96 B copy)        : %6.2f cyc\n", bestCM);
  printf("  MU  make/unmake (delta restore)  : %6.2f cyc\n", bestMU);
  printf("  both do identical apply+capture; delta = copy vs undo\n");
  return 0;
}
