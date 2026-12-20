# TODO

Follow-up refactoring and macroization items from the Gemini Neon (XHigh)
review of `06d292e^..03fc20b` (`v1.1.1`) deferred from `v1.1.2`.
Re-verify benchmarks after each `simd.lisp` change to confirm identical codegen
and zero regressions.

## `simd.lisp` kernel macroization

- **Dual-width 32/16-byte SIMD probe macro** (`simd.lisp`): factor the ~45-line
  scan+tail bodies duplicated between 32-byte AVX2 and 16-byte AVX arms in
  `are-vector-probe-short-literal` and `are-vector-probe-req-pair-range`
  (emitting `vzeroupper` only on 32-byte YMM paths).
- **`are-sap-ref-short-literal-word` macro** (`simd.lisp`, `are.lisp`): share
  the clamped 64-bit word load repeated across both SIMD arms and SWAR.
- **`%avx2-aligned-4x-scan` macro** (`simd.lisp`): parameterize lane count, byte
  stride, match form, and return form for the aligned 4x-unrolled AVX2 loops in
  `are-vector-probe-literals` and `are-vector-probe-char` (base and wide).
- **Teddy 2/3-byte & 32/16-lane kernel macro** (`simd.lisp`): collapse
  `are-vector-probe-teddy2`, `are-vector-probe-short-teddy2`,
  `are-vector-probe-teddy3`, and `are-vector-probe-short-teddy3` into a
  compile-time macro parameterized by arity (`2`/`3`) and width (`32`/`16`).

## Lower-priority cleanup / dedup

- Remove unreachable `*are-vector-probe-short-pair*` /
  `are-vector-probe-short-pair` (`are.lisp`, `simd.lisp`, `simd-swar.lisp`,
  `nfa.lisp`).
- Pass pre-parsed `(ranges lead-boundary trail-boundary)` from
  `compile-literal-choices-program` (`api.lisp`) to `build-literal-choices`
  (`nfa.lisp`) to avoid parsing `literal-choice-ranges` twice, and share the
  doubled-16-byte Teddy nibble LUT helper.
- Sync `run-direct-vm-det` (`scan.lisp`) with `run-direct-vm`'s SIMD/SWAR
  `+vm-not-char-run+` fast path and lazy operand loads via a shared
  `direct-vm-scan-until-char` helper (keeping the two functions separate).
- Deduplicate the scalar prefix loop in `scan-try-anchored-prefix-value`
  (`scan.lisp`) and local `or-mask` / `verify-dir` / `probe-loop` `macrolet`s
  in `nfa.lisp`.
- Consolidate `step-bits` and non-ASCII atom mask scanning between
  `are-build-small-dfa` and `are-build-start-dfa` (`nfa.lisp`), and extract
  inline `are-ascii-mask-fold-hi`.
- Simplify `api.lisp` fast-path asymmetries (`delim` length gate,
  `are-backref-fast-ascii` in `match-span`) and `are-exec-fast-ascii-backref`
  wide-string `char-probe` / `%with-string-layout`.
- Bring `simd-symbols-p` in `pg-are.asd` up to date with the full set of
  `SB-SIMD-AVX2` / `SB-SIMD-AVX` ops used in `simd.lisp` (note: do not require
  `fboundp`, because Postgres's `build-simd-runtime.lisp` replay exports the
  symbols without retaining `sb-simd`).
