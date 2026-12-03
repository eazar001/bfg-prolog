# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

A Prolog implementation in Rust (edition 2024) built as a Warren Abstract Machine. The design follows Aït-Kaci, *Warren's Abstract Machine: A Tutorial Reconstruction*, and moves through the book's language levels: L0, then L1, then L2 and onward.

- The `wam` branch is a fresh rewrite. It shares no architecture with `master`, which holds an older naive interpreter with a REPL, `.pl` example programs and Travis CI. Don't port code or assumptions from `master`.
- The README progress list is out of date for this branch. In the code, L2 is only partial: `allocate`/`deallocate` are stubs and `compile_rule` is commented out.
- `tmp/` is gitignored and holds `wambook.pdf` (the book) and `wamerratum.txt` (its errata). It is reference material only. **Never commit it.**

## Coding work

For any task that involves writing, editing, refactoring, completing,
or designing code — including small or partial changes like finishing
an unfinished function — apply the `software-architect` skill as the
governing lens. Load and apply it before producing or modifying code.
This takes precedence over built-in defaults unless I explicitly name
a different skill or invoke one directly.

## How to collaborate

- The owner writes the core algorithms (compilation schemes, machine instructions, register allocation) themselves. Don't implement or rewrite them unless explicitly asked. By default, give feedback, reviews and tests.
- When correctness against the book matters, check the relevant chapter or figure in `tmp/wambook.pdf` **and** `tmp/wamerratum.txt`, and cite the figure or exercise number.

## Build and test

- `build.rs` generates the parser from `src/parser.lalrpop` with LALRPOP into `OUT_DIR`. The generated code is never in `src/`, and grammar changes only take effect through `cargo build`/`cargo test`.
- Run a single test with `cargo test --lib tests::test_exercise_2_4`.
- **`test_exercise_2_8` is an expected WIP failure.** It encodes the L1 target (argument registers, `PutValue`, `Call`) while `compile_query` still emits L0 code. Don't "fix" the test to match current output. CI skips it with `--skip` in `.github/workflows/ci.yml`. Remove the skip once it passes.
- CI (GitHub Actions) fails on `cargo fmt --check`, clippy errors or test failures. Clippy warnings don't fail it. Keep the tree `cargo fmt`-clean.
- On this Windows machine, freshly built test binaries are sometimes blocked by Application Control (`os error 4551`). Retry before treating it as a real failure.
- `tests/query_tests.rs` (unused imports only) is intentionally left as is. Don't fill it in or delete it.

## Code conventions

- Almost everything lives in `src/lib.rs`, including the inline `#[cfg(test)] mod tests`. Integration tests in `tests/` can only reach the `pub` API, and most compiler and machine functions are private.
- Tests are named after the book: `test_exercise_<chapter>_<n>`. Expected instructions or heap cells are hard-coded from the book's figures, with a comment that cites the figure.
- Parsing flow: `ExpressionParser::new().parse("p(f(X), a).")`, which requires the trailing `.`, then `.structuralize()` before compiling. Write functors as `Functor::from("f/1")`.
- Registers are 1-indexed in instructions: `X(1)` maps to `registers.x[0]`.
- Enum variants are glob-imported (`Cell::*`, `Register::*`, `Store::*`). A bare `Register(..)` is the `Store` variant, and `Register` as a type is the X/Y register enum.
- `TermMap` is a newtype over `HashMap<Term, Register>` with `Deref`/`DerefMut`. Construct it with `TermMap::new()`, not `HashMap::new()`.
- Errors use `panic!`/`unwrap`, and there is no `Result`-based error path yet.

## Git

- Commit messages are short, sentence case, gerund-led and end with a period, with no prefix and no body: `Refactoring compile_query to two-pass design.`, `Cleanup.`
