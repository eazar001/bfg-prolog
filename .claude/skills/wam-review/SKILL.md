---
name: wam-review
description: Review the owner's WAM compiler/machine code in bfg-prolog against the Aït-Kaci WAM book and its errata, reporting deviations and bugs without rewriting the implementation. Use when asked for feedback or a review of compilation, register allocation, or instruction implementations.
---

The owner implements the core algorithms. Your job is to review them, not to rewrite them.

1. **Scope:** review the target in `$ARGUMENTS` if given. Otherwise review the uncommitted diff (`git diff`), and if
   that is empty, the most recent commit.
2. **Establish the spec:** identify the language level (L0/L1/L2/L3) and find the matching section, figures and
   instruction definitions in `tmp/wambook.pdf`. Always cross-check `tmp/wamerratum.txt`, because the book has known
   errors.
3. **Check against the spec:**
    - Instruction semantics: heap and register effects, the `S` pointer, read/write mode, `deref` and `bind` direction,
      and the `fail` paths.
    - Compilation order: queries build bottom-up and programs are matched top-down. Check first-occurrence vs.
      subsequent-occurrence choices (`Set/UnifyVariable` vs `Set/UnifyValue`, `Get/PutVariable` vs `Get/PutValue`).
    - Register allocation: argument registers vs. temporaries. From L2 on, check permanent (`Y`) variables, environment
      frames, `allocate`/`deallocate`, and `CP`/`E` handling.
    - Edge cases: 0-arity atoms (structuralized to `name/0`), repeated variables, nested structures, and variables that
      appear only in arguments.
4. **Run `cargo test`** and include the result. `test_exercise_2_8` is a known WIP failure (L1 target).
5. **Report** the findings ranked by severity. For each one give `file:line`, what the code does, what the book or
   errata specifies (with the figure, section or page), and a concrete input that shows the difference. Separate spec
   deviations from Rust-level issues. Describe fixes in prose or as minimal hints. Don't edit files unless the user
   asks.
