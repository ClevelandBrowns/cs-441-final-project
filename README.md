# CS 441 Program 3 — The Interpreter

A tree-walking interpreter for the course language. It joins the Program 2 lexer and parser to the Program 1 three-valued-logic expression evaluator and adds a stateful statement engine.

VIDEO LINK: https://umsystem.hosted.panopto.com/Panopto/Pages/Viewer.aspx?id=7c0783e0-0e73-41d8-b236-b51900445182


| File | Role |
|---|---|
| `parser.rkt` | Front end: scanner and recursive-descent parser from Program 2. Source text in, AST out. Runs nothing. |
| `expression-evaluator.rkt` | **Expression engine** `eval-expr` from Program 1. Reads an environment (a list of frames), never changes it. |
| `interpreter.rkt` | **Statement engine** `interpret-stmt`, routine calls, frame chaining, and the program runner. |
| `run-tests.rkt` | The full test suite (158 tests) in one file. |
| `tests/` | The provided course files (`Testfile-1..5.txt`) and the three required test programs. |

## Run

Run one or more programs. Each prints its AST and final global variables, or a syntax error:

```powershell
racket interpreter.rkt tests/global-mutability.txt tests/maybe-bypass.txt tests/scope-isolation.txt
```

## Test

Run the whole test suite with one command:

```powershell
racket run-tests.rkt
```

Every test prints a `PASS` or `FAIL` line. Tests are grouped into 14 sections: scanner, parser, syntax errors, expression engine, Kleene logic, faults, environments, `choose`, `loop until`, guard re-evaluation, routines and scope, the three required test elements, and the provided course files. Each section ends with a count, and the run ends with `ALL 158 TESTS PASSED` or a list of the failed tests. A `FAIL` line shows the expected and actual values. Each test has a 10-second time limit, so an infinite loop shows up as a failure instead of hanging the run. The exit code is 0 only if every test passed.

Section 11 checks that a loop's guard is evaluated again against the environment each pass produces. If `run-loop` reused the old environment, the loop could never see its own progress, and every test in that section would time out.

The smaller suites built into each source file also still run:

```powershell
raco test interpreter.rkt parser.rkt expression-evaluator.rkt
```

## Design summary

- **Two engines.** `eval-expr` handles only `lit`, `var`, `not` and `binary-op`. `interpret-stmt` handles only `assign`, `choose`, `loop-until`, `invoke` and `yield`. They meet at one function, `evaluate` in `interpreter.rkt`.
- **Environments.** An environment is a list of immutable hash frames, innermost first. Lookup scans left to right. `=>` updates the innermost frame that already has the name, or creates the name in the current frame.
- **Signals.** `interpret-stmt` returns `(next env)` or `(yielded value env)`. Statement lists and loops pass a `yielded` signal straight up until the routine call catches it.
- **Calls.** Arguments are evaluated first, in the caller's environment. The activation frame is pushed onto the routine's *defining* context, which is the tail of the caller's frame chain where the routine is bound, not onto the caller's frames. See the "FRAME CHAINING" comment in `interpreter.rkt`.
- **3VL.** A `maybe` guard skips both branches of `choose` and stops a loop. A faulting expression stores `maybe`. Unknown routines and wrong argument counts give `maybe`. None of these raise a Racket exception.

See `LLM_USAGE.md` and `LLM_USED_CODE.md` for how AI was used.
