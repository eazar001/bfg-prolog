---
name: wam-test
description: Write unit or integration tests for the bfg-prolog WAM compiler/machine in the repo's book-driven style. Use when asked to add, extend, or fix tests for compile_query, compile_fact, register allocation, heap representation, or machine instructions.
---

Write tests that pin behaviour to Aït-Kaci's *Warren's Abstract Machine: A Tutorial Reconstruction*.

1. **Find the expected values in the book, not in the current code.** Look up the exercise or figure in `tmp/wambook.pdf` and check `tmp/wamerratum.txt` for corrections. If the book doesn't settle a value (for example, a register numbering that depends on allocation order), say so and ask. Never copy current output into the expectation just to make the test pass.
2. **Placement:**
   - Use the inline `#[cfg(test)] mod tests` at the bottom of `src/lib.rs` for anything that touches private functions (most compiler and machine internals).
   - Use `tests/*.rs` only for behaviour reachable through the `pub` API. If an integration test needs something private, report that instead of making it `pub` on your own.
3. **Style:**
   - Name tests `test_exercise_<chapter>_<n>`. For a figure-based test with no exercise, use a descriptive name and cite the figure.
   - Put expected instruction sequences or heap cells in a helper fn such as `figure_2_3_instructions()` or `exercise_2_2_heap_representation()`, with a `// Figure X.Y: …` comment.
   - Build input with `ExpressionParser::new().parse("...").` (the trailing `.` is required), then `.structuralize()`, then compile. Write functors as `Functor::from("f/1")`.
   - Registers are 1-indexed (`X(1)` is `registers.x[0]`).
   - Reuse existing helpers (`find_solutions`, `compare_terms`, `show_cell`) before you write new ones.
4. **Run it:** `cargo test --lib tests::<name>` for inline tests, or `cargo test --test <file>` for integration tests. A new test that fails because the feature isn't implemented yet is fine. Report it as a WIP target. `test_exercise_2_8` is already a known WIP failure.
5. Don't change the compiler or machine code to make a test pass unless the user asks. The owner implements the core algorithms.
