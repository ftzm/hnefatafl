/*******************************************************************************
A set containing all positions that have occured in a given game.

Its elements are zobrist hashes.

It is implemented as a hash table which uses simplified linear
probing. The LIFO/stack access pattern characteristic of a game tree
search (in which the elements will only ever be removed in the reverse
order of their insertion) allows us to remove elements without
worrying about the "holes" which typical linear probing
implementations must deal with. This speeds up removal compared to a
standard implementation. In a typical linear probing implementation
holes are created by removing an element which occupies a cell which a
later-inserted element would have liked to occupy--we will never do
that.

NOTE: 0 is used as the empty-slot sentinel. A zobrist hash of exactly
0 cannot be stored or looked up correctly. This is an accepted
trade-off, as the probability of a zobrist hash of 0 is low.

*******************************************************************************/

#include "position_set.h"
#include "stddef.h"
#include "stdlib.h"

position_set *create_position_set(size_t max_elems) {
  // TODO: document why 1.3 times expected size is a good capacity
  size_t size = MAX(max_elems + 1, max_elems * 1.3);
  position_set *set = malloc(sizeof(position_set));
  *set = (position_set){.size = size, .elements = calloc(size, sizeof(u64))};
  return set;
}

void destroy_position_set(position_set *set) {
  free(set->elements);
  free(set);
}
