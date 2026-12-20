# TODO

Follow-up refactoring and macroization items from the Gemini Neon (XHigh)
review of `06d292e^..03fc20b` (`v1.1.1`) deferred from `v1.1.2`.
The `simd.lisp` kernel macroizations and `*are-vector-probe-short-pair*`
removal landed in `v1.1.5`.

## Lower-priority cleanup / dedup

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
