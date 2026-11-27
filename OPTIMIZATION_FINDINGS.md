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
_status: in progress_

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
