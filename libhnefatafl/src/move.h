#pragma once

#include "board.h"
#include "position_set.h"
#include "stdio.h"
#include "x86intrin.h"
#include "zobrist.h"
#include <stdlib.h>

#define ROTATE_MOVE(_m) ((move){rotate_right[m.orig], rotate_right[m.dest]})

inline layer move_as_layer(move m) {
  layer l = EMPTY_LAYER;
  SET_INDEX(l, m.orig);
  SET_INDEX(l, m.dest);
  return l;
}

int cmp_moves(const move *a, const move *b);

#define MOVES_EQUAL(a, b) (a.orig == b.orig && a.dest == b.dest)

void moves_to(
    layer targets,
    layer targets_r,
    layer movers,
    layer movers_r,
    layer occ,
    layer occ_r,
    move *ms,
    layer *ls,
    layer *ls_r,
    int *total);

void moves_to2(
    layer targets,
    layer targets_r,
    layer movers,
    layer movers_r,
    layer occ,
    layer occ_r,
    move *ms,
    layer *ls,
    layer *ls_r,
    int *total);

void moves_to_king_impl(
    layer targets,
    layer targets_r,
    layer movers,
    layer movers_r,
    layer occ,
    layer occ_r,
    move *ms,
    layer *ls,
    layer *ls_r,
    int *total);

typedef struct moves_to {
  move ms[335];
  layer ls[335];
  layer ls_r[335];
  int total;
} moves_to_t;

static inline moves_to_t
moves_to_black(board b, layer targets, layer targets_r) {
  moves_to_t results = {0};
  results.total = 0;
  moves_to(
      targets,
      targets_r,
      b.black,
      b.black_r,
      board_occ(b),
      board_occ_r(b),
      results.ms,
      results.ls,
      results.ls_r,
      &results.total);
  return results;
}

static inline moves_to_t
moves_to_white(board b, layer targets, layer targets_r) {
  moves_to_t results = {0};
  results.total = 0;
  moves_to(
      targets,
      targets_r,
      b.white,
      b.white_r,
      board_occ(b),
      board_occ_r(b),
      results.ms,
      results.ls,
      results.ls_r,
      &results.total);
  return results;
}

static inline moves_to_t
moves_to_king(board b, layer targets, layer targets_r) {
  moves_to_t results = {0};
  results.total = 0;
  moves_to_king_impl(
      targets,
      targets_r,
      b.king,
      b.king_r,
      king_board_occ(b),
      king_board_occ_r(b),
      results.ms,
      results.ls,
      results.ls_r,
      &results.total);
  return results;
}

/* Moves of the single king at king_pos to squares in targets/targets_r, in
 * the same order moves_to_king_impl produces them: toward higher files
 * unrotated, then rotated, then toward lower files unrotated, then rotated,
 * each ascending. Bits above square 120 in the targets are ignored. */
void king_moves_to(
    layer targets,
    layer targets_r,
    int king_pos,
    layer occ,
    layer occ_r,
    move *ms,
    int *total);

layer white_move_coverage(const board *b);

int black_moves_count(const board *b);
int white_moves_count(const board *b);
int king_moves_count(const board *b);

static inline layer leftward_moves_layer_no_center(layer movers, layer occ) {
  layer output = EMPTY_LAYER;

  // lower
  {
    u64 blockers = occ._[0] | file_mask_0._[0];
    u64 shifted_movers = movers._[0] << 1;
    u64 subtraction = blockers - shifted_movers;
    u64 dests = subtraction & ~(blockers | throne._[0]);
    output._[0] = dests;
  }

  // upper
  {
    u64 blockers = occ._[1] | file_mask_0._[1];
    u64 shifted_movers = (movers._[1] << 1);
    u64 subtraction = blockers - shifted_movers;
    u64 dests = subtraction & ~blockers;
    output._[1] = dests;
  }

  return output;
}

static inline layer rightward_moves_layer_no_center(layer movers, layer occ) {
  layer output = EMPTY_LAYER;

  // upper
  {
    u64 blockers = occ._[1] | file_mask_10._[1];
    u64 extracted_movers = _pext_u64(movers._[1], blockers);
    u64 deposit_mask = 1 | (blockers << 1);
    u64 deposited_movers = _pdep_u64(extracted_movers, deposit_mask);
    u64 dests = movers._[1] - deposited_movers;
    output._[1] = dests;
  }

  // lower
  {
    u64 blockers = occ._[0] | file_mask_10._[0];
    // here I depend on the lower right corner being occupied to ensure that I
    // generate a ray towards it
    u64 extracted_movers = _pext_u64(movers._[0], blockers) >> 1;
    u64 deposited_movers = _pdep_u64(extracted_movers, blockers << 1);
    u64 dests = (movers._[0] - deposited_movers) & ~throne._[0];
    output._[0] = dests;
  }

  return output;
}

inline move read_move(char *s) {
  int input_orig_rank;
  char input_orig_file;
  int input_dest_rank;
  char input_dest_file;
  sscanf(
      s,
      "%c%d%c%d",
      &input_orig_file,
      &input_orig_rank,
      &input_dest_file,
      &input_dest_rank);
  char orig_rank = (input_orig_rank - 1) * 11;
  char orig_file = 10 - (input_orig_file - 97);
  char orig = orig_rank + orig_file;
  char dest_rank = (input_dest_rank - 1) * 11;
  char dest_file = 10 - (input_dest_file - 97);
  char dest = dest_rank + dest_file;
  // print_move(orig, dest);
  return (move){orig, dest};
}

/* all black moves, with any illegal repetitions removed */
move *all_black_moves(board b, position_set *ps, int *total);

/* all white moves, with any illegal repetitions removed */
move *all_white_moves(board b, position_set *ps, int *total);

/* all king moves, with any illegal repetitions removed */
move *all_king_moves(board b, position_set *ps, int *total);

typedef union {
  struct {
    layer leftward;
    layer leftward_r;
    layer rightward;
    layer rightward_r;
  };
  layer layers[4];
  u64 u64s[8];
} move_layers;

move_layers generate_black_move_layers(const board *b);
move_layers generate_white_move_layers(const board *b);
void mask_move_layers(layer l, layer l_r, move_layers *layers);
void subtract_move_layers(move_layers *target, const move_layers *subtract);
void moves_from_layers(
    const move_layers *layers,
    layer movers,
    layer movers_r,
    move *ms,
    layer *ls,
    layer *ls_r,
    int *total);

extern const move start_black_moves[116];

// Generator-style move generation types and functions
typedef enum move_cursor : u8 {
  LOWER_LEFTWARD,
  UPPER_LEFTWARD,
  LOWER_LEFTWARD_R,
  UPPER_LEFTWARD_R,
  LOWER_RIGHTWARD,
  UPPER_RIGHTWARD,
  LOWER_RIGHTWARD_R,
  UPPER_RIGHTWARD_R,
  CENTER_LEFTWARD,
  CENTER_LEFTWARD_R,
  CENTER_RIGHTWARD,
  CENTER_RIGHTWARD_R,
} move_cursor;

typedef struct {
  u64 current;
  u64 movers;
  move_cursor cursor;
} move_state;

typedef struct {
  move m;
  layer l;
  layer l_r;
} move_data;

move_state init_move_state(const move_layers *layers, layer movers);
bool next_move_from_layers(
    const move_layers *layers,
    layer movers,
    layer movers_r,
    move_state *state,
    move_data *result);
