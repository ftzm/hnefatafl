# Low-level board representation & operations — optimization findings

Autonomous experimentation session, started 2026-11-27 ~23:40 UTC, hard stop
06:00 CET (05:00 UTC). Branch `claude/c-codebase-triage-t75uP`.

## Goal

Explore optimizations to the low-level board representation and hot operations:
board layout, move making/unmaking, move extraction, checks, capture detection.

## Constraints / bias

- **Portable target.** Favor designs that hold on both Intel and AMD. The build
  targets BMI2/AVX2. `PEXT`/`PDEP` are fast (~3c) on Intel and recent AMD but
  microcoded (~18c, ~6× slower) on AMD Zen≤2 — anything leaning on them is
  flagged as a fast-PEXT-only win, not adopted blindly.
- **Green discipline.** Every adopted change is an atomic commit that compiles
  under `-Wall -Wextra -Werror` and passes the full 233-test suite.
- Experiments are additive (new `bench/` files, alt implementations) until a
  win is proven; only then is production code touched.

## Benchmark environment

- CPU: Intel Xeon @ 2.30 GHz (cloud KVM), BMI2 + AVX2 + AVX-512. **Fast PEXT.**
- 4 vCPUs, **no frequency control** (VM) → real run-to-run noise.
- Mitigation: `taskset -c 1`, interleaved A/B/A/B in one process, high iteration
  counts, report **medians** and spread. Absolute ns are indicative; **relative
  deltas within a run** are the signal.
- Framework: ubench.h (existing), plus standalone rdtsc microbench harnesses.

## Baseline

- Full suite green: 233 tests, 0 fail (`LD_LIBRARY_PATH=.lib ./.test_bin/test`,
  exit 0). The `make test` target's trailing "Bad substitution" is the
  `greenest` colorizer under dash, not a test failure.
- Board: 6 layers × 16 B = **96 B** per `board`; search is copy-make
  (`board new_b = apply_*_move_m(b, …)`).

---

## Experiments

### Exp1 — file-ray: rotated+lzcnt vs masked 128-bit hyperbola quintessence
_status: done. bench/fileray.c (4 methods, validated 0 mismatches vs naive ref
over 20k random positions)._

**What was compared** — producing the full vertical-slide destination bitboard
for a set of movers (the hard axis the rotated board serves):

| method | cyc/call | needs `_r` layer | needs PEXT |
|---|---:|:--:|:--:|
| **A** current: rotated subtraction(left)+PEXT(right) | **5.1** | yes | yes |
| **D** Kogge-Stone occluded flood-fill | 14.6 | **no** | **no** |
| **B** hyperbola quintessence, per file, 128-bit | ~82 | no | no |
| **C** PEXT gather, per file | ~182 | no | yes |

(best-of-15, `taskset -c 1`, compiler barriers defeat CSE; stable ±3% run-to-run
except B which is movercount-sensitive.)

**Findings**

1. **The HQ/byteswap chess trick does not port to 11-wide.** Confirmed
   empirically: B and C are 16–36× slower than A. The reason is structural, not
   incidental — A's subtraction trick processes **~5 rows per 64-bit word at
   once** (SWAR), with `file_mask_0/10` as per-row sentinels and a `carryover`
   across the word boundary for the straddling centre row. Per-file methods
   (HQ, PEXT-gather) are inherently one-file-at-a-time (11 iterations) and
   cannot amortise. So maintaining the rotated layer is a *coherent* way to keep
   files contiguous; it is not naïveté.

2. **The live engine already depends on PEXT** for the rightward direction
   (`rightward_moves_layer` uses `_pext_u64`/`_pdep_u64`). So on AMD Zen≤2 the
   *current* code already pays microcoded PEXT (~18c) on half of every ray
   generation. This is a latent portability cost already in the tree.

3. **Kogge-Stone is the one real rotation-free contender.** At 14.6 cyc it is
   ~3× A's per-call cost but is **branchless, fully portable (pure 128-bit
   shift/and/or), needs no rotated layer and no PEXT.** `unsigned __int128`
   compiles the 121-bit shifts cleanly.

**The accounting that decides it (→ Exp2/Exp3).** A's 5.1 cyc *excludes* the
per-move `_r` maintenance and the fact that full move-gen also runs the same
primitive on the non-rotated axis. Rough per-position move-gen:
`current ≈ 2×5 + rotate-maintenance`, `KS ≈ 2×15 + 0`. KS adds ~+20 cyc/position
of generation but removes the rotated layer's make-time cost and 48 B/board of
copy traffic. Net depends on the maintenance cost and the gen:make ratio —
measured next. **No change adopted from Exp1 alone.**

PEXT-per-file (C) could be improved with a 2^11 kindergarten lookup table
instead of its branchy inner loop, but the 11-file loop caps it regardless.

### Exp2 — make/unmake: copy-make (96 B) vs delta-undo
_status: done. bench/makeunmake.c (150 real black moves, unmake validated exact
vs copy-make: 0 mismatches)._

| strategy | cyc per make+capture |
|---|---:|
| **CM** copy-make (96 B copy, current) | **36** |
| MU make/unmake (delta restore) | 43 |

Both run the *identical* apply+capture; the delta is 96 B copy (CM) vs undo
record restore (MU). Stable ±3%.

**Finding: copy-make is correct here — make/unmake would be a ~20% regression.**
Reasons:
- At 96 B the board copy is a handful of SIMD moves (~a dozen cycles), and it is
  dwarfed by the apply+capture work (~30 cyc, dominated by the shield-wall
  scan that runs even when nothing is captured — only 2/150 moves capture).
- Copy-make keeps sibling iterations **independent** (each derives from the
  parent), so the core overlaps them; make/unmake forces a **serial** restore
  chain (each node must fully restore before the next), starving ILP.
- The undo itself (reverse move + OR captures back + rotate captured bits into
  `white_r`) costs *more* than the copy it was meant to avoid.

**Do not adopt make/unmake.** Instead this points at the board *size*: copy-make
cost scales with the board, so the real lever is shrinking `board` — e.g.
dropping the three `_r` layers (96 B → 48 B) would make copy-make strictly
cheaper. That is Exp3, and it is where the rotated-layer question actually bites
(Exp1 showed `_r` buys fast file-gen; Exp2+Exp3 price what it costs).

### Exp3 — board layout: rotated layers vs PEXT file-gather; memory footprint
_status: done. bench/boardlayout.c + synthesis of Exp1/Exp2._

**The rotated `_r` layers exist only for files.** Ranks are contiguous on the
non-rotated board and already use the fast subtraction path there. So dropping
`_r` means: files must use Kogge-Stone (or on-demand gather); everything else is
unchanged.

**Per-node ledger (measured):**

| item | with `_r` (current) | without `_r` | delta |
|---|---|---|---|
| file-move generation (Exp1) | 5 cyc (rotated) | 15 cyc (Kogge-Stone) | **+10 cyc cost** |
| `_r` bit-maintenance per make (Exp3) | 0.54 cyc | 0 | −0.5 cyc saved |
| `occ_r` recompute per node | ~1 cyc | 0 | −1 cyc saved |
| capture `white_r` update | few cyc, rare (2/150 moves) | 0 | ~0 saved |
| board copy (Exp2) | copy-dominated by apply+capture; marginal | smaller | small |

(The standalone 96 B-vs-48 B copy microbench is unreliable — real copy-make cost
is Exp2's 36 cyc, where the copy is a small part. The clean number here is the
**0.54 cyc** `_r` maintenance.)

**Verdict: keep the rotated layers.** They buy ~10 cyc/node of faster file
generation for ~1.5 cyc/node of maintenance — a ~7:1 win, paid at every node.
My earlier "it might be a wash" hypothesis was **wrong**: I had estimated `_r`
maintenance at 3–5 cyc; measured it is 0.5 cyc. Dropping `_r` is a **net speed
regression** here, on top of being the full `move.c` rewrite CLAUDE.md warns of.

**When it could flip** (documented, not recommended tonight): a target where
PEXT is microcoded (AMD Zen≤2) *and* the search is cache-bound at depth, so the
48 B board's smaller footprint (search stack, PV board tables `MAX_DEPTH²`,
TT-adjacent state all halve) matters more than the +10 cyc/node. Kogge-Stone
also removes the file path's PEXT dependence entirely. This is a
portability/memory play, not a speed play, and it is the user's call.

### Exp4 — calling convention + layer logical ops
_status: in progress. **First committed win.**_

**Win found and applied: inline the `board_occ` family.** They were marked
`inline` but *defined in `board.c`*, so with no LTO every one of the **45
cross-TU call sites** (move.c, capture.c, search.c, score.c, …) emitted a real
call that passed the whole `board` **by value** — a 96 B struct, passed in
memory per the SysV ABI. The author even left a `// todo: take reference`.

Measured (`bench/occptr.c`):

| board_occ call | cyc |
|---|---:|
| cross-TU, by value (before) | 4.05 |
| by pointer (`const board *`) | 1.78 |
| **inlined (after)** | **1.26** |

Moving the four definitions (`board_occ`, `board_occ_r`, `king_board_occ`,
`king_board_occ_r`) into `board.h` as `static inline` removes the call and the
copy at every site, **with zero call-site edits** — 4.05 → 1.26 cyc. Fully
portable (no ISA dependence). Called 2–6×/node, so ≈ 6–17 cyc/node saved.

Linkage note: `corners` is `static const`, so an *external* inline can't
reference it (C99 6.7.4); `static inline` is required, which in turn required
making test/score.c's local inline helper chain (`unoccupied*`, `non_capture*`)
`static inline` too (test-only, not cross-referenced). Full suite green
(233/233), static lib rebuilds.

**SIMD `__m128i` (bench/simdlayer.c):** an 8-op pure-logical chain is ~25%
faster in SIMD (1.81 vs 2.41 cyc) *when the result is stored*. But in this
engine almost every mask feeds a `tzcnt`/popcount shortly after, forcing GPR
residency and a `movq` back that erases the ~0.6 cyc gain. **No broad win** — it
would need per-chain analysis for small, uncertain payoff; not adopted. The
calling-convention fix (board_occ) was the real Exp4 win.

Other by-value `board` params checked: `boards_equal` (192 B!) is tests-only,
`all_*_moves` are FFI entry points (not per-node), `hash_for_board`/validation
are cold. None are per-node hot, so none converted.

### Exp5 — capture detection + king-capture checks
_status: in progress. **Second committed win.**_

**Win found and applied: hot-path king-capture used the slower of two identical
implementations.** `victory.c` has two ways to test "king surrounded":
- `king_capture_check` — builds the surround mask with a **runtime
  `layer_shift`** of `SURROUND_MASK`. Used by `black_victory`, which the search
  calls **per node** after black moves (search.c:1070, 2397).
- `king_captured` — a **precomputed `surround_masks[king_pos]` lookup**. Used
  only by the API status path.

Bench (existing `king_capture` suite, 1936 calls/iter):

| impl | time |
|---|---:|
| `king_capture_check` (runtime shift, was in hot path) | 8.59 µs |
| `king_captured` (table lookup) | 7.44 µs |
| `king_capture_check_ref` (naive bit checks) | 15.3 µs |

Verified exhaustively identical (`bench/kingcap_equiv.c`, 3872 configs, 0
mismatch). Pointed `black_victory` at `king_captured` → **~13% faster** on that
per-node check, fully portable, one line. Suite green (233/233).

**Capture application: already well-optimized, no safe win.** `shield_wall_black`
is a `switch(pos)` that returns `EMPTY_LAYER` immediately for every interior
square — directional shield-wall work only runs for the ~36 edge-adjacent
squares where a wall can physically form. The bench's ~13 cyc/call is those edge
cases; a real interior move costs just a jump-table hop. The regular capture
(`apply_captures_niave_z`) uses the precomputed `foe_masks`/`ally_masks`. Given
the correctness-criticality of capture rules and that the common path is already
near-free, I did not modify this path. (A micro-idea for the user: the `switch`
could be a 121-entry function-pointer table, but that trades a predictable
jump-table for an indirect call — likely a wash and less safe. Not pursued.)

### Exp6 — move extraction (bit iteration)
_status: done — already optimal; effort redirected to end-to-end validation._

`moves_from_layers` recomputes each destination's origin with an `lzcnt`/`tzcnt`
chain. The code comment (move.c:124–129) records that the author already
benchmarked the alternative (iterate movers, partition destinations) and found
it *slower* — the per-destination `lzcnt` wins. Confirmed by reading; no change.

Instead I used the remaining time to **validate the two committed wins
end-to-end** (below), which is more valuable than chasing a path the author
already tuned.

### End-to-end validation (the two committed wins together)

`bench/searchnps.c` runs fixed-depth-5 searches (deterministic node counts) on
opening + midgame, both colours, and reports wall time. Comparing this branch's
HEAD (both wins) against the pre-optimization commit (`bb14092`) in a clean
worktree, **interleaved H/B/H/B to cancel machine drift**:

- Node counts **byte-identical** across baseline and optimized (8.0M, 3.0M,
  12.2M, 1.5M) → the optimizations change *speed only*, not search behavior.
- Interleaved total-time ratios (baseline/optimized) over 6 runs: 1.17, 0.98,
  1.12, 1.12, 1.25, 1.07 → **mean ≈ 1.11, ~11% faster overall.**
- Largest gains on midgame positions (more per-node victory checks, so the
  king-capture swap bites hardest): midgame-black consistently ~15–24% faster.

Caveat: this is a shared cloud VM with no frequency control; single-run totals
vary ±10%, which is why the comparison is interleaved and reported as a ratio.
One of six runs inverted (noise). The win is real and consistently positive, but
treat "~11%" as "clearly faster, order-of-10%," not a precise figure.

---

### Exp8 (bonus) — profiling + TT prefetch (investigated, not adopted)

`gprof` (no `perf` in the container) on a depth-5 search flagged `tt_probe` at
**~50% self-time** (74M calls) — suggesting the transposition-table probe's
random bucket access was cache-miss-bound. The classic fix is a software
prefetch of the child's bucket once its (post-capture) hash is known.

Implemented `tt_prefetch()` and inserted it at the 8 main-search recursion sites
(quiesce never probes — `tt_probe` is only called at the two main-search
entries). Node counts stayed byte-identical (prefetch is inert), confirming
correctness. **But it produced no reliable speedup**: depth-5 interleaved ratios
were 0.98–1.25 (3 of 6 were slowdowns — noise), and a depth-6 run was slightly
*slower* (0.95).

**Why:** `gprof -pg` instruments every call, so a function called 74M times has
its share **inflated** by per-call instrumentation overhead — `tt_probe` is not
actually ~50% in the real build. The TT working set at these depths caches well
enough that probes aren't miss-bound, so the prefetch only adds instructions.
**Reverted.** (Prefetch could still help at tournament depths with a much larger
effective TT; that's a candidate for the user to test with a real time-to-depth
harness, not a blind commit.)

Lesson recorded for future profiling here: prefer sampling (`perf`) over `-pg`;
`-pg` flat profiles overstate hot, high-call-count leaf functions.

**Accurate profile (callgrind, instruction counts, depth-4 search).** No single
function dominates — the engine is well-balanced. Top self-cost (excluding the
`__memset` below): `search_black` 9.5%, `simple_capture_destinations` 7.5%,
`gen_shield_wall_triggers` 7.0%, `moves_from_layers` 6.3%, `apply_captures_niave_z`
4.9%, `king_moves_count` 4.6%, `moves_to_king_impl` 3.3%, `surrounded` 2.7%,
`corner_paths_2_new` 2.6%. King-mobility functions together ≈ 12%; capture-related
move-gen (`simple_capture_destinations` + `gen_shield_wall_triggers`) ≈ 14%.
Cache behaviour is excellent: **LL miss rate ~0%** — this engine is compute-bound,
not memory-bound, which is the other reason TT prefetch did nothing.

`__memset_avx2` shows as 3.87% of instructions and 23% of writes, but it is
`tt_create`'s 32 MB zero of a fresh TT, called **per search** by the bench
harness (12×). A real engine creates the TT once and reuses it, so this is a
harness artifact, not a per-game cost — not an optimization target.

**Where a motivated human could look next** (all correctness-critical, needs
care, not done here): the capture-related move-gen pair (~14%) and the
king-mobility cluster (~12%) are the largest aggregates. There is no quick swap
left (the fast variants are already the ones in use); gains there would be real
algorithmic work.

### Exp9 — the two hot clusters, dug into directly (no win; both already optimal)

The callgrind profile's two largest aggregates, examined function by function:

**Capture move-gen (~14%): `simple_capture_destinations` + `gen_shield_wall_triggers`.**
Both are tight, branchless SWAR — a fixed sequence of 128-bit shifts, ANDs and
ORs over the four directions, no redundant recomputation, no branches to guard.
`__m128i` does **not** help: the hot operation is a 128-bit bit-shift that
crosses the two-word boundary (a bit moving from word 0 into word 1), and SSE
has no single-instruction cross-lane bit-shift (`_mm_slli_si128` is byte-granular
and per-lane), so a SIMD version needs *more* instructions than the scalar pair.
These are scalar-optimal. No change.

**King-mobility (~12%): `king_moves_count`, `moves_to_king_impl`,
`corner_paths_2_new`, `corner_moves_2`.** The hot path already uses the
*optimized* variants: `corner_paths_2_new` (the tuned rewrite of
`corner_paths_2`; `corner_paths_1` is a different, cold near-corner computation,
not an alternative), and the fastest `king_moves_count` (its two siblings
`king_moves_count2`/`get_king_move_count` bench the same or slower). No slower
variant is in use, so there is no king_captured-style swap left here. Gains would
require genuinely new path-analysis algorithms — out of scope for an unattended
session on correctness-critical code.

**Conclusion:** after inlining `board_occ` and fixing the king-capture check,
the remaining hot code is already well-tuned. No further safe, measurable,
production-reaching win was found without deep algorithmic work.
_(Superseded by phase 2 below: looking at the search structure and checking the
geometric code against rule references found substantially more.)_

---

## Phase 2 — "investigate everything" (rule-based references + structural waste)

Approach change: instead of micro-tuning leaf functions, (1) a behavioural
**fingerprint** of the search (every stat, score and full PV over 8 searches,
`bench/fingerprint.c`) gates every change — a behaviour-preserving change must
leave it byte-identical; (2) **callgrind instruction counts** on a fixed depth-4
search as a deterministic cost metric (wall time on this VM swings ±40%);
(3) **min-of-N alternating wall time** to confirm anything that changes the
instruction mix rather than removing work; (4) **rule-based reference
implementations** to check hand-optimised geometric code.

### Bugs found and fixed (behaviour changes, each with a failing-then-passing test)

1. **Rotated black shield-wall triggers used the unrotated king**
   (`black_capture_destinations_r` passed `b->king` instead of `b->king_r`). When
   the king was part of a white wall, the flank squares were missing from the
   rotated layer, so quiescence never generated black's vertical moves that
   complete those walls. A rule reference showed required triggers missing on
   4.2% of random positions.
2. **Shield-wall triggers were a loose, row-wrapping superset.** The rank blocks
   covered whole word halves, the file blocks the whole board, and the ±1 shifts
   wrapped across rows (corner 10 "backed" a king on square 11). Every extra was a
   non-capturing move quiescence explored for nothing. Rewritten from exact edge
   geometry; all four destination computations now equal the rule reference.
3. **The TT move was searched twice in `search_black`** (13,309 times over the
   fingerprint run): the "skip TT move" check ran before the selection sort
   swapped a move into the slot.

All three keep identical scores and PVs on all 8 fingerprint searches, with fewer
nodes.

### Performance wins (fingerprint byte-identical)

| change | instructions | wall time |
|---|---:|---:|
| inline `position_set` lookups | −0.6% | (work removal) |
| drop dead escape-in-2 extraction + eager move gen in `quiesce_black` | −4.7% | (work removal) |
| derive rotated capture dests by rotating the sparse result | **−8.7%** | (work removal) |
| skip shield-wall triggers when no foe is on an edge | −1.2% | (work removal) |
| AVX2 exact first-argmax for move ordering | −5.3% | **−5.5%** min-of-12 |
| single-king move generation by row scans (`king_moves_to`) | −1.8% | −1.8% min-of-12 |

The rotated-dests win (the largest) was only valid *because of* bug fixes 1–2:
before them the two orientations didn't agree.

**Cumulative, phase 2:** 10.41G → 8.28G instructions (−20.4%); **10.5% faster**
wall time (min-of-12, depth-5 searches, phase start vs HEAD). With phase 1,
roughly **~22% faster than the start of the session**.

### Verified correct (no change needed)

Rule-reference checks, all 0 mismatches: capture **application** incl. shield
walls, king-in-wall, rotated layers and zobrist (337k moves, 142k wall captures,
`bench/apply_captures_ref.c`); `corner_paths_1` (436k trials,
`bench/corner_paths_1_ref.c`); `surrounded` (400k boards incl. 123k enclosures,
`bench/surrounded_equiv.c`). `corner_paths_2_new` / `corner_moves_2` already have
theft property tests.

### Investigated, not adopted (with measurements)

- **Branchless custodial captures** via `foe_masks`/`ally_masks`: correct, −0.4%
  instructions — original branches are well predicted. Not worth two code paths.
- **`moves_from_layers` empty early-out**: −0.27%. Not worth it.
- **Inline branchless `dirty_get_row`** (128-bit shift): −0.4% instructions but no
  wall-time gain (variable shift vs predicted jump table).
- **Row-scan `king_moves_count`**: exact but *slower* in cycles (14.2 vs 13.3).
- **Deferring `quiesce_black`'s eval past escape-in-1** (23.6% of evals discarded):
  correct, but the saving (~1%) is below the measurable noise floor; not committed.
- **Kogge-Stone `surrounded`**: costed ~3× per iteration vs typical 2–4-step paths.
- **PEXT-free rightward rays** (Kogge-Stone, `bench/rightward_ks.c`): exact, but
  2.35× slower on this fast-PEXT Intel (9.5 vs 4.0 cyc). Likely several times
  *faster* on AMD Zen≤2 where PEXT/PDEP are microcoded. ~10 PEXT sites; a build
  option is a deployment-hardware decision — left to the user.

### Process note

The `position_set` inlining commit broke `bench/position_set.c` (it carried a
private `fastrange64`), and therefore the default `make all`/CI build, until the
follow-up `fix(bench)` commit; my gate built only the fingerprint bench at the
time (it now builds all benchmarks). Squash the two when merging.

## Summary of recommendations

### Applied this session (committed, each green, portable)
1. **Inline the `board_occ` family** (`perf(board)`): they were `inline` in a
   `.c`, so cross-TU callers passed the 96 B board by value. Header `static
   inline` → 4.05→1.26 cyc/call, 45 sites, zero call-site edits.
2. **Hot-path king-capture uses the table lookup** (`perf(victory)`):
   `black_victory` now calls `king_captured` (precomputed `surround_masks[]`)
   instead of `king_capture_check` (runtime `layer_shift`) — identical result,
   ~13% faster on a per-node check.

Together: **~11% faster fixed-depth search**, identical node counts.

### Settled questions (no change — and why)
- **Rotated `_r` layers: keep them.** They buy ~10 cyc/node file-gen for ~1.5
  cyc/node maintenance (~7:1). The HQ "byteswap" chess trick does not port to an
  11-wide, two-word board (16–36× slower per-file). (Exp1, Exp3)
- **Copy-make: keep it.** Make/unmake is ~20% slower here — the 96 B board is
  small enough that copying beats undo bookkeeping and pipelines better. (Exp2)
- **No broad `__m128i` win** — gains are erased once a mask is bit-scanned. (Exp4)
- **Capture application already tight** — shield wall is switch-guarded to
  near-zero for interior moves. (Exp5)
- **Move extraction already optimal** — author pre-tuned; confirmed. (Exp6)

### Exp7 (bonus) — link-time optimization

The build has **no `-flto`** — which is *why* `board_occ` wasn't inlining
cross-TU in the first place. Whole-program LTO builds of the search, interleaved
vs no-LTO (both already carrying the board_occ fix), ratios no-LTO/LTO over 5
runs: 1.11, 1.08, 1.10, 0.97, 1.18 → **mean ≈ 1.09, ~8–9% faster**, from LTO
auto-inlining the remaining cross-TU hot functions (score updates, victory
checks, move-gen helpers). Zero source change.

**RETRACTED as a production win — it does not help this project.** Both shipped
artifacts are Haskell: the web API server *and* the release CLI
(`build-release.sh` builds `hnefatafl:exe:cli`, a cabal executable). Both link
`libhnefatafl.a` through GHC. Cross-TU LTO is a whole-program *link-time* step;
GHC links the static archive normally and never runs that step over it, so the
C library's internal cross-TU inlining never happens for production. The ~8–9%
measured above was a standalone whole-program C build (bench/test binaries),
which is **not** a shipped artifact. So `-flto` on `CFLAGS` would speed up the
C test/bench binaries only, not the server or CLI. Not worth the build-config
churn. (Separately, the Haskell toolchain can't be provisioned in this container
anyway — `nix develop` needs `haskell.nix` from GitHub, which the proxy blocks.)

This is also *why the board_occ and king_captured wins are the right kind*: they
are source changes compiled into the `.a`'s C objects at C-compile time, so they
reach production regardless of how GHC links — unlike LTO.

### Candidate for the user to decide (not done — risk/scope or a judgment call)
- ~~Enable `-flto`~~ **RETRACTED** (Exp7): measured ~8–9% on standalone C
  binaries, but both production artifacts (server + CLI) are GHC-linked against
  the static lib, and GHC does not run cross-TU LTO over it — so LTO gives *no*
  production benefit here. Not worth doing.
- **Kogge-Stone file generation to drop `_r`** (bench/fileray.c shows it's the
  only viable rotation-free method, ~3× per-call cost). Net on this fast-PEXT
  box it is a *speed regression*, but on AMD Zen≤2 + cache-bound deep search the
  smaller 48 B board and PEXT-free file path could win. It is the full `move.c`
  rewrite CLAUDE.md warns of — a portability/memory play, the user's call.
