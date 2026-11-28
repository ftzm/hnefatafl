/*
 * Exp4a: board_occ pass-by-value (current, 96 B struct passed in memory per
 * SysV ABI) vs pass-by-pointer. The library board_occ is cross-TU from here
 * and not inlined (no LTO), exactly as in the real engine's hot paths.
 */
#include "board.h"
#include "constants.h"
#include "io.h"
#include "layer.h"
#include "types.h"
#include <stdio.h>
#include <x86intrin.h>

#define CLOBBER() __asm__ volatile("" ::: "memory")
#define USE(v) __asm__ volatile("" : : "r"(v))

// by-pointer equivalent, noinline to match the cross-TU reality of board_occ
__attribute__((noinline)) static layer board_occ_ptr(const board *b) {
  return (layer){{b->black._[0] | b->white._[0] | b->king._[0] | corners._[0],
                  b->black._[1] | b->white._[1] | b->king._[1] | corners._[1]}};
}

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

int main(void) {
  board b = read_board(midgame);
  const int N = 30000000;
  double bv = 1e30, bp = 1e30;

  for (int round = 0; round < 15; round++) {
    u64 t0, t1;

    t0 = __rdtsc();
    for (int i = 0; i < N; i++) {
      CLOBBER();
      layer o = board_occ(b); // by value: 96 B to stack
      USE(o._[0]);
      USE(o._[1]);
    }
    t1 = __rdtsc();
    double a = (double)(t1 - t0) / N;

    t0 = __rdtsc();
    for (int i = 0; i < N; i++) {
      CLOBBER();
      layer o = board_occ_ptr(&b); // by pointer
      USE(o._[0]);
      USE(o._[1]);
    }
    t1 = __rdtsc();
    double c = (double)(t1 - t0) / N;

    if (a < bv) bv = a;
    if (c < bp) bp = c;
  }

  printf("=== Exp4a board_occ calling convention (cyc/call, best-of-15) ===\n");
  printf("  by value   (96 B struct arg, current) : %5.2f\n", bv);
  printf("  by pointer (const board *)            : %5.2f\n", bp);
  printf("  saving per call: %5.2f cyc\n", bv - bp);
  return 0;
}
