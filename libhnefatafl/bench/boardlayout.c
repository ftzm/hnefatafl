/*
 * Exp3 components: isolate the costs that decide whether the rotated (_r)
 * layers earn their keep.
 *
 *   - board copy: 96 B (6 layers, current) vs 48 B (3 layers, no _r)
 *   - make move: apply with _r maintenance vs without
 *
 * Combined with Exp1 (file-gen: rotated ~5 cyc vs Kogge-Stone ~15 cyc) this
 * gives a per-node model. Note _r is needed ONLY for files; ranks are already
 * contiguous on the non-rotated board.
 */
#include "board.h"
#include "io.h"
#include "layer.h"
#include "types.h"
#include <stdio.h>
#include <x86intrin.h>

typedef struct {
  layer black, white, king;
} board48; // no rotated layers

#define CLOBBER() __asm__ volatile("" ::: "memory")
#define USE(v) __asm__ volatile("" : : "r"(v))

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
  board b96 = read_board(midgame);
  board48 b48 = {b96.black, b96.white, b96.king};
  volatile u64 sink = 0;

  // Volatile sinks force full materialization of a copied board (defeat
  // dead-field elision): we write the whole struct through a volatile pointer.
  static volatile board vb96;
  static volatile board48 vb48;

  const int N = 20000000;
  double c96 = 1e30, c48 = 1e30, aR = 1e30, aN = 1e30;

  for (int round = 0; round < 15; round++) {
    u64 t0, t1;

    // 96 B copy: full store through volatile
    t0 = __rdtsc();
    for (int i = 0; i < N; i++) {
      CLOBBER();
      board nb = b96;
      nb.black._[0] += i;
      vb96 = nb; // whole-struct volatile store
    }
    t1 = __rdtsc();
    double a = (double)(t1 - t0) / N;

    // 48 B copy
    t0 = __rdtsc();
    for (int i = 0; i < N; i++) {
      CLOBBER();
      board48 nb = b48;
      nb.black._[0] += i;
      vb48 = nb;
    }
    t1 = __rdtsc();
    double c = (double)(t1 - t0) / N;

    // _r maintenance delta: in-place toggle on a persistent board, undone each
    // iteration, so the copy cost is removed and only the bit-op delta remains.
    static board pb;
    pb = b96;
    u8 orr27 = rotate_right[27], orr38 = rotate_right[38];
    t0 = __rdtsc();
    for (int i = 0; i < N; i++) {
      CLOBBER();
      TOGGLE_INDEX(pb.black, 27);
      TOGGLE_INDEX(pb.black, 38);
      TOGGLE_INDEX(pb.black_r, orr27);
      TOGGLE_INDEX(pb.black_r, orr38);
      USE(pb.black._[0]);
      USE(pb.black_r._[0]);
    }
    t1 = __rdtsc();
    double ar = (double)(t1 - t0) / N;

    static board48 pb2;
    pb2 = b48;
    t0 = __rdtsc();
    for (int i = 0; i < N; i++) {
      CLOBBER();
      TOGGLE_INDEX(pb2.black, 27);
      TOGGLE_INDEX(pb2.black, 38);
      USE(pb2.black._[0]);
    }
    t1 = __rdtsc();
    double an = (double)(t1 - t0) / N;

    if (a < c96) c96 = a;
    if (c < c48) c48 = c;
    if (ar < aR) aR = ar;
    if (an < aN) aN = an;
  }
  sink ^= vb96.black._[0] ^ vb48.black._[0];
  USE(sink);

  printf("=== Exp3 components (cyc, best-of-15) ===\n");
  printf("  board copy  96 B (6 layers, full store) : %5.2f\n", c96);
  printf("  board copy  48 B (3 layers, full store) : %5.2f\n", c48);
  printf("  bit toggles WITH _r (4 toggles)         : %5.2f\n", aR);
  printf("  bit toggles NO   _r (2 toggles)         : %5.2f\n", aN);
  printf("\n  copy saving dropping _r : %5.2f cyc\n", c96 - c48);
  printf("  _r bit-maintenance cost : %5.2f cyc\n", aR - aN);
  return 0;
}
