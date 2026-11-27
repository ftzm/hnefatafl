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
_status: pending_

### Exp3 — board layout: rotated layers vs PEXT file-gather; memory footprint
_status: pending_

### Exp4 — layer logical ops: scalar 2×u64 vs `__m128i`
_status: pending_

### Exp5 — capture detection + king-capture checks
_status: pending_

### Exp6 — move extraction (bit iteration)
_status: pending_

---

## Summary of recommendations

_(filled in as evidence accrues)_
