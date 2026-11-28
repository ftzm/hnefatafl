/*
 * End-to-end validation: does the optimized tree actually search faster?
 * Runs fixed-depth searches (deterministic node counts) and reports wall time
 * and nodes/sec. Compare the number across commits (baseline vs optimized).
 */
#include "board.h"
#include "io.h"
#include "move_legacy.h"
#include "search.h"
#include "transposition_table.h"
#include "types.h"
#include <stdio.h>
#include <time.h>

#ifndef DEPTH
#define DEPTH 5
#endif
#define REPS 3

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

typedef search_result (*runner_fn)(board, int, _Atomic bool *,
                                   transposition_table *);

static double run_one(const char *label, board b, runner_fn runner) {
  double best = 1e30;
  long nodes = 0;
  for (int r = 0; r < REPS; r++) {
    _Atomic bool should_stop = false;
    transposition_table *tt = tt_create(32);
    struct timespec t0, t1;
    clock_gettime(CLOCK_MONOTONIC, &t0);
    search_result res = runner(b, DEPTH, &should_stop, tt);
    clock_gettime(CLOCK_MONOTONIC, &t1);
    double sec = (t1.tv_sec - t0.tv_sec) + (t1.tv_nsec - t0.tv_nsec) / 1e9;
    if (sec < best)
      best = sec;
    nodes = res.statistics.search_positions_black +
            res.statistics.search_positions_white;
    destroy_pv_line(&res.pv);
    tt_destroy(tt);
  }
  printf("  %-20s depth=%d  nodes=%-10ld  best=%.4fs  %.2f Mnps\n", label, DEPTH,
         nodes, best, nodes / best / 1e6);
  return best;
}

int main(void) {
  init_move_globals();
  board mid = read_board(midgame);

  printf("=== search nps (depth %d, best-of-%d) ===\n", DEPTH, REPS);
  double total = 0;
  total += run_one("opening black", start_board, search_black_runner);
  total += run_one("opening white", start_board, search_white_runner);
  total += run_one("midgame black", mid, search_black_runner);
  total += run_one("midgame white", mid, search_white_runner);
  printf("  -------- total wall (sum of bests): %.4fs\n", total);
  return 0;
}
