#include "capture.h"
#include "assert.h"
#include "board.h"
#include "greatest.h"
#include "io.h"
#include "stdbool.h"
#include "stdio.h"
#include "stdlib.h"
#include "string.h"
#include "zobrist.h"

void assert_boards_equal(board a, board b, int line, const char *func) {
  if (!boards_equal(a, b)) {

    char a_str[strlen(base) + 1];
    strcpy(a_str, base);
    fmt_board(a, a_str);

    char b_str[strlen(base) + 1];
    strcpy(b_str, base);
    fmt_board(b, b_str);

    printf(
        "Boards not equal in function %s at line %d:\n%s%s",
        func,
        line,
        a_str,
        b_str);
    exit(1);
  }
}

board reverse_teams(board b) {
  return (board){.black = b.white,
                 .black_r = b.white_r,
                 .white = b.black,
                 .white_r = b.black_r,
                 .king = b.king,
                 .king_r = b.king_r};
}

TEST test(
    const char *input,
    const char *expected,
    unsigned char pos,
    int line,
    const char *func) {
  const board exp = read_board(expected);

  board white = read_board(input);
  board black = reverse_teams(white);

  // Calculate zobrist hashes for initial board states
  u64 white_zobrist = hash_for_board(white, false);
  u64 black_zobrist = hash_for_board(black, true);

  // Test that the pos which triggers a shield wall capture is detected in our
  // capture destinations function
  layer pos_layer = EMPTY_LAYER;
  SET_INDEX(pos_layer, pos);
  layer capture_dests_white = white_capture_destinations(&white);
  if (IS_EMPTY(LAYER_AND(pos_layer, capture_dests_white))) {
    printf(
        "%s (line %d): capture_dests_white missing pos %d\nExpected pos "
        "layer:\n",
        func,
        line,
        pos);
    print_layer(pos_layer);
    printf("Actual capture destinations:\n");
    print_layer(capture_dests_white);
    FAIL();
  }
  layer capture_dests_black = black_capture_destinations(&black);
  if (IS_EMPTY(LAYER_AND(pos_layer, capture_dests_black))) {
    printf(
        "%s (line %d): capture_dests_black missing pos %d\nExpected pos "
        "layer:\n",
        func,
        line,
        pos);
    print_layer(pos_layer);
    printf("Actual capture destinations:\n");
    print_layer(capture_dests_black);
    FAIL();
  }

  // bool is_black = true;
  // u64 z = hash_for_board(read_board(board_str), is_black);

  shield_wall_white(&white, &white_zobrist, pos);
  assert_boards_equal(exp, white, line, func);

  shield_wall_black(&black, &black_zobrist, pos);
  assert_boards_equal(reverse_teams(exp), black, line, func);

  u64 white_zobrist_recalculated = hash_for_board(white, false);
  if (white_zobrist_recalculated != white_zobrist) {
    printf("white zobrist unequal\n");
    FAIL();
  }
  u64 black_zobrist_recalculated = hash_for_board(black, true);
  if (black_zobrist_recalculated != black_zobrist) {
    printf("black zobrist unequal\n");
    FAIL();
  }

  PASS();
}

#define TEST_SHIELD_WALL(a, b, p) test(a, b, p, __LINE__, __FUNCTION__)

TEST test_team(
    bool is_black,
    const char *input,
    const char *expected,
    unsigned char pos,
    int line,
    const char *func) {
  const board exp = read_board(expected);

  board got = read_board(input);

  u64 z = 0;

  if (is_black) {
    shield_wall_black(&got, &z, pos);
    assert_boards_equal(exp, got, line, func);
  } else {
    shield_wall_white(&got, &z, pos);
    assert_boards_equal(exp, got, line, func);
  }

  PASS();
}

#define TEST_SHIELD_WALL_TEAM(is_black, a, b, p)                               \
  test_team(is_black, a, b, p, __LINE__, __FUNCTION__)

TEST test_capture_s_m(void) {
  const char *s_input = ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  O  O  O  .  O  O  O  .  ."
                        ".  O  X  X  X  .  X  X  X  O  .";

  const char *s_expected = ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  O  O  O  .  O  O  O  .  ."
                           ".  O  .  .  .  .  .  .  .  O  .";

  return TEST_SHIELD_WALL(s_input, s_expected, 5);
}

TEST test_capture_s_left(void) {
  const char *se_input = ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  O  O  .  ."
                         ".  .  .  .  .  .  O  X  X  .  .";

  const char *se_expected = ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  O  O  .  ."
                            ".  .  .  .  .  .  O  .  .  .  .";

  return TEST_SHIELD_WALL(se_input, se_expected, 1);
}

TEST test_capture_s_right(void) {
  const char *sw_input = ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  O  O  O  O  .  .  .  .  ."
                         ".  .  X  X  X  X  O  .  .  .  .";

  const char *sw_expected = ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  O  O  O  O  .  .  .  .  ."
                            ".  .  .  .  .  .  O  .  .  .  .";

  return TEST_SHIELD_WALL(sw_input, sw_expected, 9);
}

TEST test_capture_e_m(void) {

  const char *e_input = ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  O"
                        ".  .  .  .  .  .  .  .  .  O  X"
                        ".  .  .  .  .  .  .  .  .  O  X"
                        ".  .  .  .  .  .  .  .  .  O  X"
                        ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  O  X"
                        ".  .  .  .  .  .  .  .  .  O  X"
                        ".  .  .  .  .  .  .  .  .  O  X"
                        ".  .  .  .  .  .  .  .  .  .  O"
                        ".  .  .  .  .  .  .  .  .  .  .";

  const char *e_expected = ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  O"
                           ".  .  .  .  .  .  .  .  .  O  ."
                           ".  .  .  .  .  .  .  .  .  O  ."
                           ".  .  .  .  .  .  .  .  .  O  ."
                           ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  O  ."
                           ".  .  .  .  .  .  .  .  .  O  ."
                           ".  .  .  .  .  .  .  .  .  O  ."
                           ".  .  .  .  .  .  .  .  .  .  O"
                           ".  .  .  .  .  .  .  .  .  .  .";
  return TEST_SHIELD_WALL(e_input, e_expected, 55);
}

TEST test_capture_e_r(void) {
  const char *en_input = ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  O"
                         ".  .  .  .  .  .  .  .  .  O  X"
                         ".  .  .  .  .  .  .  .  .  O  X"
                         ".  .  .  .  .  .  .  .  .  O  X"
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  .";

  const char *en_expected = ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  O"
                            ".  .  .  .  .  .  .  .  .  O  ."
                            ".  .  .  .  .  .  .  .  .  O  ."
                            ".  .  .  .  .  .  .  .  .  O  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  .";
  return TEST_SHIELD_WALL(en_input, en_expected, 55);
}

TEST test_capture_e_l(void) {
  const char *es_input = ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  O  X"
                         ".  .  .  .  .  .  .  .  .  O  X"
                         ".  .  .  .  .  .  .  .  .  O  X"
                         ".  .  .  .  .  .  .  .  .  .  O"
                         ".  .  .  .  .  .  .  .  .  .  .";

  const char *es_expected = ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  O  ."
                            ".  .  .  .  .  .  .  .  .  O  ."
                            ".  .  .  .  .  .  .  .  .  O  ."
                            ".  .  .  .  .  .  .  .  .  .  O"
                            ".  .  .  .  .  .  .  .  .  .  .";

  return TEST_SHIELD_WALL(es_input, es_expected, 55);
}

TEST test_capture_w_m(void) {
  const char *w_input = ".  .  .  .  .  .  .  .  .  .  ."
                        "O  .  .  .  .  .  .  .  .  .  ."
                        "X  O  .  .  .  .  .  .  .  .  ."
                        "X  O  .  .  .  .  .  .  .  .  ."
                        "X  O  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  ."
                        "X  O  .  .  .  .  .  .  .  .  ."
                        "X  O  .  .  .  .  .  .  .  .  ."
                        "X  O  .  .  .  .  .  .  .  .  ."
                        "O  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  .";

  const char *w_expected = ".  .  .  .  .  .  .  .  .  .  ."
                           "O  .  .  .  .  .  .  .  .  .  ."
                           ".  O  .  .  .  .  .  .  .  .  ."
                           ".  O  .  .  .  .  .  .  .  .  ."
                           ".  O  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  ."
                           ".  O  .  .  .  .  .  .  .  .  ."
                           ".  O  .  .  .  .  .  .  .  .  ."
                           ".  O  .  .  .  .  .  .  .  .  ."
                           "O  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  .";

  return TEST_SHIELD_WALL(w_input, w_expected, 65);
}

TEST test_capture_w_r(void) {
  const char *wn_input = ".  .  .  .  .  .  .  .  .  .  ."
                         "O  .  .  .  .  .  .  .  .  .  ."
                         "X  O  .  .  .  .  .  .  .  .  ."
                         "X  O  .  .  .  .  .  .  .  .  ."
                         "X  O  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  .";

  const char *wn_expected = ".  .  .  .  .  .  .  .  .  .  ."
                            "O  .  .  .  .  .  .  .  .  .  ."
                            ".  O  .  .  .  .  .  .  .  .  ."
                            ".  O  .  .  .  .  .  .  .  .  ."
                            ".  O  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  .";

  return TEST_SHIELD_WALL(wn_input, wn_expected, 65);
}

TEST test_capture_w_l(void) {
  const char *ws_input = ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         "X  O  .  .  .  .  .  .  .  .  ."
                         "X  O  .  .  .  .  .  .  .  .  ."
                         "X  O  .  .  .  .  .  .  .  .  ."
                         "O  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  .";

  const char *ws_expected = ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  O  .  .  .  .  .  .  .  .  ."
                            ".  O  .  .  .  .  .  .  .  .  ."
                            ".  O  .  .  .  .  .  .  .  .  ."
                            "O  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  .";
  return TEST_SHIELD_WALL(ws_input, ws_expected, 65);
}

TEST test_capture_n_m(void) {
  const char *n_input = ".  O  X  X  X  .  X  X  X  O  ."
                        ".  .  O  O  O  .  O  O  O  .  ."
                        ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  ."
                        ".  .  .  .  .  .  .  .  .  .  .";

  const char *n_expected = ".  O  .  .  .  .  .  .  .  O  ."
                           ".  .  O  O  O  .  O  O  O  .  ."
                           ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  ."
                           ".  .  .  .  .  .  .  .  .  .  .";

  return TEST_SHIELD_WALL(n_input, n_expected, 115);
}

TEST test_capture_n_m_2(void) {
  const char *n_input_2 = ".  .  X  X  X  .  X  X  X  O  ."
                          ".  .  O  O  O  .  O  O  O  .  ."
                          ".  .  .  .  .  .  .  .  .  .  ."
                          ".  .  .  .  .  .  .  .  .  .  ."
                          ".  .  .  .  .  .  .  .  .  .  ."
                          ".  .  .  .  .  .  .  .  .  .  ."
                          ".  .  .  .  .  .  .  .  .  .  ."
                          ".  .  .  .  .  .  .  .  .  .  ."
                          ".  .  .  .  .  .  .  .  .  .  ."
                          ".  .  .  .  .  .  .  .  .  .  ."
                          ".  .  .  .  .  .  .  .  .  .  .";

  const char *n_expected_2 = ".  .  X  X  X  .  .  .  .  O  ."
                             ".  .  O  O  O  .  O  O  O  .  ."
                             ".  .  .  .  .  .  .  .  .  .  ."
                             ".  .  .  .  .  .  .  .  .  .  ."
                             ".  .  .  .  .  .  .  .  .  .  ."
                             ".  .  .  .  .  .  .  .  .  .  ."
                             ".  .  .  .  .  .  .  .  .  .  ."
                             ".  .  .  .  .  .  .  .  .  .  ."
                             ".  .  .  .  .  .  .  .  .  .  ."
                             ".  .  .  .  .  .  .  .  .  .  ."
                             ".  .  .  .  .  .  .  .  .  .  .";
  return TEST_SHIELD_WALL(n_input_2, n_expected_2, 115);
}

TEST test_capture_n_e(void) {
  const char *ne_input = ".  .  .  X  X  X  X  O  .  .  ."
                         ".  .  .  O  O  O  O  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  .";

  const char *ne_expected = ".  .  .  .  .  .  .  O  .  .  ."
                            ".  .  .  O  O  O  O  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  .";
  return TEST_SHIELD_WALL(ne_input, ne_expected, 118);
}

TEST test_capture_n_l(void) {
  const char *nw_input = ".  .  O  X  X  X  X  .  .  .  ."
                         ".  .  .  O  O  O  O  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  ."
                         ".  .  .  .  .  .  .  .  .  .  .";

  const char *nw_expected = ".  .  O  .  .  .  .  .  .  .  ."
                            ".  .  .  O  O  O  O  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  ."
                            ".  .  .  .  .  .  .  .  .  .  .";
  return TEST_SHIELD_WALL(nw_input, nw_expected, 113);
}

TEST test_capture_n_l_king(void) {
  const char *inp = ".  .  X  #  O  O  O  .  .  .  ."
                    ".  .  .  X  X  X  X  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  .";

  const char *exp = ".  .  X  #  .  .  .  .  .  .  ."
                    ".  .  .  X  X  X  X  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  .";
  return TEST_SHIELD_WALL_TEAM(true, inp, exp, 113);
}

TEST test_capture_destinations_runner(
    const char *board_str,
    const char *expected_layer_str,
    bool is_black_turn) {

  board b = read_board(board_str);
  layer expected_layer = read_layer(expected_layer_str, 'X');
  layer actual_layer;

  if (is_black_turn) {
    actual_layer = black_capture_destinations(&b);
  } else {
    actual_layer = white_capture_destinations(&b);
  }

  if (!LAYERS_EQUAL(actual_layer, expected_layer)) {
    printf("Capture destinations test failed\n");
    printf("Expected:\n");
    print_layer(expected_layer);
    printf("Actual:\n");
    print_layer(actual_layer);
    FAIL();
  }

  PASS();
}

#define TEST_CAPTURE_DESTINATIONS(                                             \
    board_str,                                                                 \
    expected_layer_str,                                                        \
    is_black_turn)                                                             \
  test_capture_destinations_runner(board_str, expected_layer_str, is_black_turn)

TEST test_throne_capture_dest_black_occupied(void) {
  const char *board = ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  O  #  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  X  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  .";

  const char *dests = ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  .";
  return TEST_CAPTURE_DESTINATIONS(board, dests, true);
}

TEST test_throne_capture_dest_black_unoccupied(void) {
  const char *board = ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  #  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  O  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  X  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  .";

  const char *dests = ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  X  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  .";
  return TEST_CAPTURE_DESTINATIONS(board, dests, true);
}

TEST test_throne_capture_dest_white_occupied(void) {
  const char *board = ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  X  #  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  O  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  .";

  const char *dests = ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  X  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  .";

  return TEST_CAPTURE_DESTINATIONS(board, dests, false);
}

TEST test_throne_capture_dest_white_unoccupied(void) {
  const char *board = ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  #  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  X  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  O  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  .";

  const char *dests = ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  X  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  ."
                      ".  .  .  .  .  .  .  .  .  .  .";

  return TEST_CAPTURE_DESTINATIONS(board, dests, false);
}

/* A white shield wall on the file-0 edge holding the king and a pawn, backed
 * by black on file 1 and closed by black at (r5,f0)=55. Landing on (r2,f0)=22
 * completes it, so 22 must be a capture destination in both orientations: the
 * unrotated layer masks horizontal moves and the rotated layer masks vertical
 * moves. */
TEST test_shield_wall_dest_with_king_both_orientations(void) {
  const char *inp = ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  X"
                    ".  .  .  .  .  .  .  .  .  X  O"
                    ".  .  .  .  .  .  .  .  .  X  #"
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  .";
  board b = read_board(inp);
  ASSERT(CHECK_INDEX(black_capture_destinations(&b), 22));
  ASSERT(CHECK_INDEX(rotate_layer_left(black_capture_destinations_r(&b)), 22));
  PASS();
}

/* The same wall with its far end (55) open captures nothing, so neither flank
 * is a capture destination. */
TEST test_shield_wall_open_end_is_not_dest(void) {
  const char *inp = ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  X  O"
                    ".  .  .  .  .  .  .  .  .  X  #"
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  .";
  board b = read_board(inp);
  layer dests = black_capture_destinations(&b);
  ASSERT_FALSE(CHECK_INDEX(dests, 22));
  ASSERT_FALSE(CHECK_INDEX(dests, 55));
  PASS();
}

/* A closed, backed wall consisting only of the king captures nothing (the
 * king is never captured by a shield wall), so its flank is not a
 * destination. */
TEST test_shield_wall_king_only_is_not_dest(void) {
  const char *inp = ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  X"
                    ".  .  .  .  .  .  .  .  .  X  #"
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  .";
  board b = read_board(inp);
  ASSERT_FALSE(CHECK_INDEX(black_capture_destinations(&b), 22));
  PASS();
}

/* The king beside corner 0 on the file-0 edge is not backed by any black
 * piece, so it offers no shield-wall flank. (A row-wrapping shift once let
 * corner 10 appear "behind" it and produced a bogus trigger at 22.) */
TEST test_shield_wall_trigger_no_row_wrap(void) {
  const char *inp = ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  #"
                    ".  .  .  .  .  .  .  .  .  .  .";
  board b = read_board(inp);
  ASSERT(IS_EMPTY(black_capture_destinations(&b)));
  ASSERT(IS_EMPTY(black_capture_destinations_r(&b)));
  PASS();
}

/* A foe one square in from the edge is not part of a shield wall, so the edge
 * square beside it is not a trigger, even though it is an empty edge square
 * next to a backed foe. */
TEST test_shield_wall_trigger_requires_foe_on_edge(void) {
  const char *inp = ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  ."
                    ".  .  .  .  X  O  .  .  .  .  ."
                    ".  .  .  .  .  .  .  .  .  .  .";
  board b = read_board(inp);
  ASSERT_FALSE(CHECK_INDEX(black_capture_destinations(&b), 5));
  ASSERT_FALSE(
      CHECK_INDEX(rotate_layer_left(black_capture_destinations_r(&b)), 5));
  PASS();
}

// -----------------------------------------------------------------------------
// Rule-based reference for capture destinations, compared on random positions.

static bool ref_on(layer l, int r, int f) {
  return r >= 0 && r <= 10 && f >= 0 && f <= 10 && CHECK_INDEX(l, r * 11 + f);
}

/* Empty squares from which a move sandwiches a foe against an ally in some
 * orthogonal direction, plus empty edge squares where a landing piece completes
 * a shield wall: a run of wall foes along the edge, each backed by an ally on
 * the inner square, closed at the far end by an ally (allies include the
 * corners), and holding at least one capturable (simple) foe. */
static layer ref_capture_destinations(
    layer allies,
    layer simple_foes,
    layer wall_foes,
    layer occ) {
  static const int dr[4] = {1, -1, 0, 0}, df[4] = {0, 0, 1, -1};
  layer out = EMPTY_LAYER;
  for (int r = 0; r < 11; r++) {
    for (int f = 0; f < 11; f++) {
      if (ref_on(occ, r, f))
        continue;
      for (int d = 0; d < 4; d++) {
        if (ref_on(simple_foes, r + dr[d], f + df[d])
            && ref_on(allies, r + 2 * dr[d], f + 2 * df[d])) {
          SET_INDEX(out, r * 11 + f);
        }
      }
    }
  }
  for (int r = 0; r < 11; r++) {
    for (int f = 0; f < 11; f++) {
      bool edge = r == 0 || r == 10 || f == 0 || f == 10;
      bool corner = (r == 0 || r == 10) && (f == 0 || f == 10);
      if (!edge || corner || ref_on(occ, r, f))
        continue;
      int ir = r == 0 ? 1 : r == 10 ? -1 : 0;
      int ifl = ir ? 0 : (f == 0 ? 1 : -1);
      int ar = ir ? 0 : 1, af = ir ? 1 : 0;
      for (int s = -1; s <= 1; s += 2) {
        int rr = r + s * ar, ff = f + s * af, n = 0;
        bool backed = true, pawn = false;
        while (ref_on(wall_foes, rr, ff)) {
          backed = backed && ref_on(allies, rr + ir, ff + ifl);
          pawn = pawn || ref_on(simple_foes, rr, ff);
          n++, rr += s * ar, ff += s * af;
        }
        if (n && backed && pawn && ref_on(allies, rr, ff))
          SET_INDEX(out, r * 11 + f);
      }
    }
  }
  return out;
}

static layer board_bits(layer l) {
  l._[1] &= ((u64)1 << (121 - 64)) - 1;
  return l;
}

static u64 ref_rng = 0x13198a2e03707344ULL;
static u64 ref_rand(void) {
  ref_rng ^= ref_rng << 13;
  ref_rng ^= ref_rng >> 7;
  ref_rng ^= ref_rng << 17;
  return ref_rng;
}

// Biased towards edges and the rows beside them so shield walls occur often.
static int ref_square(void) {
  int r = ref_rand() % 11, f = ref_rand() % 11;
  switch (ref_rand() % 4) {
  case 0:
    r = (ref_rand() & 1) ? 0 : 10;
    break;
  case 1:
    f = (ref_rand() & 1) ? 0 : 10;
    break;
  case 2:
    r = (ref_rand() & 1) ? 1 : 9;
    break;
  default:
    break;
  }
  return r * 11 + f;
}

static bool ref_free(const board *b, int i) {
  const bool corner = i == 0 || i == 10 || i == 110 || i == 120;
  return !corner
         && !CHECK_INDEX(b->black, i)
         && !CHECK_INDEX(b->white, i)
         && !CHECK_INDEX(b->king, i);
}

TEST test_capture_destinations_match_reference(void) {
  for (int n = 0; n < 20000; n++) {
    board b = {0};
    int k = (ref_rand() % 4 == 0) ? 60 : ref_square();
    while (!ref_free(&b, k))
      k = ref_square();
    SET_INDEX(b.king, k);
    int nb = 2 + ref_rand() % 24, nw = ref_rand() % 13;
    for (int j = 0; j < nb; j++) {
      int i = ref_square();
      if (ref_free(&b, i) && i != 60)
        SET_INDEX(b.black, i);
    }
    for (int j = 0; j < nw; j++) {
      int i = ref_square();
      if (ref_free(&b, i) && i != 60)
        SET_INDEX(b.white, i);
    }
    b.black_r = rotate_layer_right(b.black);
    b.white_r = rotate_layer_right(b.white);
    b.king_r = rotate_layer_right(b.king);

    layer black_allies = LAYER_OR(b.black, corners);
    if (!CHECK_INDEX(b.king, 60))
      black_allies = LAYER_OR(black_allies, throne);
    layer black_expected = ref_capture_destinations(
        black_allies,
        b.white,
        LAYER_OR(b.white, b.king),
        board_occ(b));
    layer white_allies =
        LAYER_OR(LAYER_OR(LAYER_OR(b.white, b.king), corners), throne);
    layer white_expected = ref_capture_destinations(
        white_allies,
        b.black,
        b.black,
        LAYER_OR(corners, king_board_occ(b)));

    ASSERT(LAYERS_EQUAL(
        board_bits(black_capture_destinations(&b)),
        black_expected));
    ASSERT(LAYERS_EQUAL(
        board_bits(black_capture_destinations_r(&b)),
        rotate_layer_right(black_expected)));
    ASSERT(LAYERS_EQUAL(
        board_bits(white_capture_destinations(&b)),
        white_expected));
    ASSERT(LAYERS_EQUAL(
        board_bits(white_capture_destinations_r(&b)),
        rotate_layer_right(white_expected)));

    layer both, both_r;
    black_capture_destinations_both(&b, &both, &both_r);
    ASSERT(LAYERS_EQUAL(board_bits(both), black_expected));
    ASSERT(
        LAYERS_EQUAL(board_bits(both_r), rotate_layer_right(black_expected)));
    white_capture_destinations_both(&b, &both, &both_r);
    ASSERT(LAYERS_EQUAL(board_bits(both), white_expected));
    ASSERT(
        LAYERS_EQUAL(board_bits(both_r), rotate_layer_right(white_expected)));
  }
  PASS();
}

SUITE(capture_suite) {
  RUN_TEST(test_capture_s_m);
  RUN_TEST(test_capture_s_left);
  RUN_TEST(test_capture_s_right);
  RUN_TEST(test_capture_e_m);
  RUN_TEST(test_capture_e_r);
  RUN_TEST(test_capture_e_l);
  RUN_TEST(test_capture_w_m);
  RUN_TEST(test_capture_w_r);
  RUN_TEST(test_capture_w_l);
  RUN_TEST(test_capture_n_m);
  RUN_TEST(test_capture_n_m_2);
  RUN_TEST(test_capture_n_e);
  RUN_TEST(test_capture_n_l);
  RUN_TEST(test_capture_n_l_king);
  RUN_TEST(test_throne_capture_dest_black_occupied);
  RUN_TEST(test_throne_capture_dest_black_unoccupied);
  RUN_TEST(test_throne_capture_dest_white_occupied);
  RUN_TEST(test_throne_capture_dest_white_unoccupied);
  RUN_TEST(test_shield_wall_dest_with_king_both_orientations);
  RUN_TEST(test_shield_wall_open_end_is_not_dest);
  RUN_TEST(test_shield_wall_king_only_is_not_dest);
  RUN_TEST(test_shield_wall_trigger_no_row_wrap);
  RUN_TEST(test_shield_wall_trigger_requires_foe_on_edge);
  RUN_TEST(test_capture_destinations_match_reference);
}
