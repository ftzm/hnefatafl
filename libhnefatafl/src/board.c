#include "board.h"
#include "constants.h"

const char *start_board_string = " .  .  .  X  X  X  X  X  .  .  . "
                                 " .  .  .  .  .  X  .  .  .  .  . "
                                 " .  .  .  .  .  .  .  .  .  .  . "
                                 " X  .  .  .  .  O  .  .  .  .  X "
                                 " X  .  .  .  O  O  O  .  .  .  X "
                                 " X  X  .  O  O  #  O  O  .  X  X "
                                 " X  .  .  .  O  O  O  .  .  .  X "
                                 " X  .  .  .  .  O  .  .  .  .  X "
                                 " .  .  .  .  .  .  .  .  .  .  . "
                                 " .  .  .  .  .  X  .  .  .  .  . "
                                 " .  .  .  X  X  X  X  X  .  .  . ";

int white_pawn_count(const board *b) { return LAYER_POPCOUNT(b->white); }

int black_pawn_count(const board *b) { return LAYER_POPCOUNT(b->black); }

// todo: take reference
int boards_equal(board a, board b) {
  return LAYERS_EQUAL(a.black, b.black)
         && LAYERS_EQUAL(a.white, b.white)
         && LAYERS_EQUAL(a.king, b.king);
}

// todo: take reference
board rotate_board_right(board b) {
  return (board){.black = b.black_r,
                 .black_r = rotate_layer_right(b.black_r),
                 .white = b.white_r,
                 .white_r = rotate_layer_right(b.white_r),
                 .king = b.king_r,
                 .king_r = rotate_layer_right(b.king_r)};
}
