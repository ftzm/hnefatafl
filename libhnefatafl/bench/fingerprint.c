/*
 * Behavioural fingerprint of the search. For a fixed set of positions, both
 * sides and fixed depths, prints every search statistic, the score and the full
 * principal variation, then a combined checksum. A behaviour-preserving change
 * must leave the output byte-identical; any difference in move generation,
 * captures, victory detection, evaluation or move ordering shows up here.
 * Also reports total wall time, so it doubles as a coarse speed check.
 */
#include "board.h"
#include "io.h"
#include "move_legacy.h"
#include "search.h"
#include "transposition_table.h"
#include "types.h"
#include <stdio.h>
#include <time.h>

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

static const char *tactical = " .  .  .  .  .  .  .  .  .  .  . "
                              " .  .  .  .  .  .  .  .  .  .  . "
                              " .  .  .  .  .  .  X  .  .  .  . "
                              " .  .  .  .  X  .  .  .  .  .  . "
                              " .  O  .  X  O  .  O  X  .  .  . "
                              " .  .  .  .  X  #  X  .  .  .  . "
                              " .  .  .  X  O  O  O  X  .  O  . "
                              " .  .  .  .  .  .  X  .  .  .  . "
                              " .  .  .  .  X  .  .  .  .  .  . "
                              " .  .  .  .  .  .  .  .  .  .  . "
                              " .  .  .  .  .  .  .  .  .  .  . ";

static const char *endgame = " .  .  .  .  .  .  .  .  .  .  . "
                             " .  .  .  X  .  .  .  .  .  .  . "
                             " .  .  .  .  .  .  .  O  .  .  . "
                             " .  X  .  .  .  .  .  .  .  .  . "
                             " .  .  .  .  O  .  .  .  .  X  . "
                             " .  .  .  .  .  .  .  .  .  .  . "
                             " .  .  X  .  .  .  #  .  .  .  . "
                             " .  .  .  .  .  .  .  .  X  .  . "
                             " .  .  .  O  .  .  .  .  .  .  . "
                             " .  .  .  .  .  X  .  .  .  .  . "
                             " .  .  .  .  .  .  .  .  .  .  . ";

typedef search_result (*runner_fn)(board, int, _Atomic bool *,
                                   transposition_table *);

static u64 checksum = 1469598103934665603ULL;
static void mix(u64 v) {
  checksum ^= v;
  checksum *= 1099511628211ULL;
}

static double run(const char *label, board b, runner_fn runner, int depth) {
  _Atomic bool should_stop = false;
  transposition_table *tt = tt_create(32);
  struct timespec t0, t1;
  clock_gettime(CLOCK_MONOTONIC, &t0);
  search_result r = runner(b, depth, &should_stop, tt);
  clock_gettime(CLOCK_MONOTONIC, &t1);
  stats s = r.statistics;
  int fields[] = {s.search_positions_black,      s.search_positions_white,
                  s.search_beta_cutoff_black,    s.search_beta_cutoff_white,
                  s.quiescence_positions_black,  s.quiescence_positions_white,
                  s.quiencence_beta_cutoff_black, s.quiencence_beta_cutoff_white,
                  s.quiescence_limit_reached,    s.repeat_moves_encountered,
                  s.tt_hits,                     s.tt_cutoffs,
                  s.null_move_attempts,          s.null_move_cutoffs};
  printf("%-14s d%d score=%d pv=", label, depth, r.pv.score);
  mix((u64)(u32)r.pv.score);
  for (int i = 0; i < r.pv.length; i++) {
    printf("%d-%d ", r.pv.moves[i].orig, r.pv.moves[i].dest);
    mix(r.pv.moves[i].orig * 256 + r.pv.moves[i].dest);
  }
  printf("| stats=");
  for (unsigned i = 0; i < sizeof(fields) / sizeof(fields[0]); i++) {
    printf("%d ", fields[i]);
    mix((u64)(u32)fields[i]);
  }
  printf("\n");
  destroy_pv_line(&r.pv);
  tt_destroy(tt);
  return (t1.tv_sec - t0.tv_sec) + (t1.tv_nsec - t0.tv_nsec) / 1e9;
}

int main(void) {
  init_move_globals();
  board mid = read_board(midgame);
  board tac = read_board(tactical);
  board end = read_board(endgame);
  double t = 0;
  t += run("start/black", start_board, search_black_runner, 5);
  t += run("start/white", start_board, search_white_runner, 5);
  t += run("mid/black", mid, search_black_runner, 5);
  t += run("mid/white", mid, search_white_runner, 5);
  t += run("tactical/black", tac, search_black_runner, 5);
  t += run("tactical/white", tac, search_white_runner, 5);
  t += run("endgame/black", end, search_black_runner, 6);
  t += run("endgame/white", end, search_white_runner, 6);
  printf("CHECKSUM %016llx\n", (unsigned long long)checksum);
  printf("TIME %.3f\n", t);
  return 0;
}
