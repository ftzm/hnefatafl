/*
 * Exp5: verify king_capture_check (runtime layer_shift, used by black_victory
 * in the search hot path) is semantically identical to king_captured
 * (precomputed surround_masks[] lookup, faster per bench). If identical, the
 * hot path can use the faster one.
 *
 * Exhaustive over every king position and every subset of the 4 orthogonal
 * neighbours being black, with and without extra distant black pieces and with
 * the king on/off the throne-adjacent squares.
 */
#include "board.h"
#include "layer.h"
#include "types.h"
#include "victory.h"
#include <stdio.h>

int main(void) {
  int checked = 0, mismatch = 0;
  for (int kp = 0; kp < 121; kp++) {
    for (int att = 0; att < 16; att++) {
      for (int extra = 0; extra < 2; extra++) {
        board b = {0};
        SET_INDEX(b.king, kp);
        int r = kp / 11, f = kp % 11;
        if ((att & 1) && r < 10)
          SET_INDEX(b.black, kp + 11);
        if ((att & 2) && r > 0)
          SET_INDEX(b.black, kp - 11);
        if ((att & 4) && f > 0)
          SET_INDEX(b.black, kp - 1);
        if ((att & 8) && f < 10)
          SET_INDEX(b.black, kp + 1);
        if (extra) {
          // distant black pieces that must not affect the result
          SET_INDEX(b.black, (kp + 37) % 121);
          SET_INDEX(b.black, (kp + 60) % 121);
        }
        bool a = king_capture_check(&b);
        bool c = king_captured(&b);
        checked++;
        if (a != c) {
          if (mismatch < 10)
            printf("MISMATCH kp=%d att=%d extra=%d: check=%d table=%d\n", kp,
                   att, extra, a, c);
          mismatch++;
        }
      }
    }
  }
  printf("=== king_capture_check vs king_captured: %d checked, %d mismatch ===\n",
         checked, mismatch);
  return mismatch ? 1 : 0;
}
