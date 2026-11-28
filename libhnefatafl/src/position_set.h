#pragma once

#include "stddef.h"
#include "util.h"

typedef struct position_set {
  size_t size;
  u64 *elements;
} position_set;

position_set *create_position_set(size_t max_elems);

void destroy_position_set(position_set *set);

/* The lookup operations are defined inline because the search calls them for
 * every node from another translation unit; out of line, each call would cost
 * more than the probe itself. See position_set.c for the data structure. */

/**
from https://github.com/lemire/fastrange/blob/master/fastrange.h

Given a value "word", produces an integer in [0,p) without division.
The function is as fair as possible in the sense that if you iterate
through all possible values of "word", then you will generate all
possible outputs as uniformly as possible.
*/
static inline u64 fastrange64(u64 word, u64 p) {
  return (u64)(((__uint128_t)word * (__uint128_t)p) >> 64);
}

static inline int
insert_position(position_set *set, u64 position, int *deletion_index) {
  u64 index = fastrange64(position, set->size);

  // iterate until we find an empty cell
  while (set->elements[index]) {

    // if a cell has the value we're trying to insert then we bail out
    // and return an error.
    if (set->elements[index] == position) {
      return 1;
    }

    if (index < (set->size - 1)) {
      index++;
    } else {
      index = 0;
    }
  }

  // If we hit this point we've found an empty cell into which we insert
  set->elements[index] = position;
  *deletion_index = index;
  return 0;
}

static inline void delete_position(position_set *set, u64 index) {
  set->elements[index] = 0;
}

static inline int check_position(position_set *set, u64 position) {
  u64 index = fastrange64(position, set->size);

  // iterate until we find an empty cell
  while (set->elements[index]) {

    // if a cell has the value we're looking for we return an error.
    if (set->elements[index] == position) {
      return 1;
    }

    if (index < (set->size - 1)) {
      index++;
    } else {
      index = 0;
    }
  }

  // If we hit this point we've not encountered our value
  return 0;
}
