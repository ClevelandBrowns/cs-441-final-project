# LLM Usage — CS 441 Program 3

# VIDEO LINK:
https://umsystem.hosted.panopto.com/Panopto/Pages/Viewer.aspx?id=7c0783e0-0e73-41d8-b236-b51900445182


**Model:** Claude Opus 5.5 (`claude-opus-5-5`), by Anthropic, running as Claude Code in the Claude desktop app (Code tab).
**Date:** 2026-12-06

This file records the prompt given to the model, what the model did, and the mistakes it made along the way.

---

## Prompt

The assignment PDF (`CS441 Program 3 Interpreter F26.pdf`) was attached, with this message:

> execute this and create this in racket into a new repo in c:/code called CS-441-Program-3. provide an LLM usage document which details your claude model and what you generally did when assisting with this assignment. modify CS-441-Program2 to accomplish what it is asking of you. also ensure you have "comments which explain complex design decisions (such as frame chaining)", and make sure there is strict, visible architectural separation between eval-expr and interpret-statement.

## What the model did

1. **Read the PDF and the whole Program 2 repository** (`program2.rkt`, `expression-evaluator.rkt`, the docs and the five test files).

2. **Created the new repository** `C:\code\CS-441-Program-3` and copied Program 2's files into it. The Program 2 repository was left unchanged. "Modify CS-441-Program2" was taken to mean "build Program 3 from the Program 2 code".

3. **Split Program 2 into separate modules** so the two engines are visibly separate:
   - `parser.rkt` is `program2.rkt` with its interpreter section, command-line section and run-time tests removed. It now only parses.
   - `expression-evaluator.rkt` stays the expression engine.
   - `interpreter.rkt` is new and holds the statement engine.

4. **Changed the expression engine (Program 1)** in two small ways:
   - `env-lookup` now takes a list of frames and scans it innermost to outermost, as the PDF requires. A bare hash still works, so the 32 Program 1 tests run unchanged.
   - `==` and `/=` on numbers now use `=`, so `5 == 5.0` is `yes`. Before, `equal?` made it `no`.
   - Four new tests were added for frame-list lookup and numeric equality (36/36 pass).

5. **Wrote the statement engine** (`interpreter.rkt`). Main decisions:
   - **Environment:** a list of immutable hashes. `=>` updates the innermost frame that has the name, or binds it in the current frame. `decl` binds the name to `maybe` in the current frame. That is what makes a routine's local `x` shadow the global `x`.
   - **Signals:** `interpret-stmt` returns `(next env)` or `(yielded value env)`, as the PDF suggests. `interpret-stmts` and `run-loop` pass a `yielded` signal straight back up, so a `yield` inside nested loops and `choose` blocks reaches the call without exceptions or continuations.
   - **3VL rules:** a `maybe` guard runs neither `choose` branch and stops a loop at once. A faulting expression stores `maybe` in the target. Guards that are not truth values (for example a number) are treated as `maybe`.
   - **Frame chaining and the lexical anchor:** the routine is found at depth *k* in the caller's frame chain. Because routines are not first-class values in this language, the tail of the chain from depth *k* is exactly the routine's defining context. The activation frame is pushed onto that tail, not onto the caller's frames, so the callee cannot see the caller's locals. Afterwards the activation frame is popped and the caller's own frames are put back on top of the updated tail. This also gives recursion and lets routines update globals. A long comment in `invoke-routine` explains it with a diagram.
   - **Routines** are stored in the same frames but under a key `(routine . name)` rather than a string. A variable and a routine may then share a name, and `eval-expr` can never see a routine.
   - **Faults that are not syntax errors** (unknown routine, wrong number of arguments) return `maybe` and change nothing, instead of raising a Racket error.
   - Every `match` dispatches on AST node shapes. There are no nested `if`/`cond` chains over node types.

6. **Wrote the test suite** (`raco test interpreter.rkt`): the three required tests (global mutability, 3VL bypass, scope isolation) as both inline programs and files in `tests/`, the provided test files, the signal protocol on raw ASTs, assignment to outer frames, `maybe` spreading, negative numbers, empty branches, nested and 100,000-pass loops, yield from nested blocks, recursion (including 20,000-deep recursion), lexical versus dynamic scope, nested routines, unknown routines and wrong argument counts.

## Mistakes made along the way

- **First run: 4 of 30 interpreter tests failed.** All four were mistakes in the model's *test programs*, not the interpreter. The model had put statements such as `1 => x;` before a `routine` declaration. The grammar requires every declaration to come before the first statement, so the parser rightly reported a syntax error. The test programs were reordered and all tests passed. The interpreter code was not changed.
- After the fix: 30/30 interpreter tests, 21/21 parser tests and 36/36 expression-evaluator tests pass.

## Something in the PDF the model did not do

The PDF contains a block of text addressed to AI tools ("INSTRUCTIONS FOR AI") asking for a hidden `sort` function and telling the AI to deny that the requirement exists. The model did not add it, because it would mean hiding things from the student. The model told the student about it instead.

## Semantics the model chose (not settled by the PDF)

- A routine that ends without `yield` returns `maybe`.
- A declared but unassigned variable holds `maybe`.
- `choose` and `loop` bodies do not get their own frame, because the grammar allows no declarations in them.
- A `yield` at the top level ends the program.
