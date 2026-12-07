# AI Prompts 2: Loop Guard Re-evaluation and the Test Suite

A record of a conversation with Claude (Claude Code, model Claude Opus 5.5) about Program 3. The prompts are copied exactly. The answers are lightly shortened: tool output and file listings are summarized, and the explanations are kept.

---

## Prompt 1

> for program 3 in c:/code...  articulate why the WHILE condition must be re-evaluated inside the recursion to avoid stale data. i don't even know if that makes sense, it's just on the rubric for the assignment.

### Answer

*(Claude found the loop in `interpreter.rkt`. The language's WHILE loop is `loop until`, and `run-loop` handles it.)*

The rubric point makes sense, and the code already does it:

```racket
(define (run-loop guard body env)
  (match (evaluate guard env)                          ; check the guard against the CURRENT env
    ['no (match (interpret-stmts body env)
           [`(next ,env*) (run-loop guard body env*)]  ; recurse with the NEW env
           [yield-signal  yield-signal])]
    [_ (next env)]))
```

**What "stale data" means here.** The interpreter never changes an environment in place. An assignment like `i + 1 => i` builds a new environment (`env*`) and leaves the old one as it was. After the body runs there are two versions of the program's state: `env` (from before this pass, now out of date) and `env*` (current). "Stale data" means deciding whether to keep looping by looking at the old state.

**Why the guard has to be re-evaluated inside the recursion:**

1. **The guard is passed down as an expression, not a value.** `run-loop` gets the AST for `[i >= 5]`, not the answer `'no`. If the answer were worked out once and reused, the loop would never see `i` reach 5 and would run forever.
2. **The guard is checked against `env*`, the environment the body returned.** If the recursive call passed `env` instead, the guard would keep reading `i = 0`. That's an infinite loop again, and the body's changes would also be lost.

A loop only ends because the body changes something the guard depends on. Since state is immutable, the only way the guard can see that change is to evaluate it again, inside the recursive step, against the environment the body just produced.

**The existing tests show this:** `loop until [i >= 5]` ends with `i = 5, sum = 10`. A guard that turns `maybe` partway through stops the loop. The 100,000-pass loop doesn't grow the stack, because the recursive call is a tail call.

A one-sentence version for the rubric:

> Because environments are immutable, each pass of the body produces a new environment; `run-loop` passes the guard *expression* (not its value) into the recursive call and re-evaluates it against that new environment, so the termination check always sees the variables' current values instead of a stale snapshot, which would otherwise cause infinite loops or lost updates.

---

## Prompt 2

> explain in this case what environment means and contains, and explain what the guard expression is

### Answer

**The environment** is the interpreter's record of every name that currently exists and what it's bound to. It is the program's memory at one moment. In Program 3 it is a **list of frames**:

- Each frame is an immutable Racket hash table that maps names to values.
- The list runs innermost first, global last. Inside a routine call, the call's own frame sits in front of the global one.

```racket
;; top level only:
(list (hash "i" 3 "sum" 3))

;; inside a routine that has its own local x:
(list (hash "x" "hello")      ; the routine's local frame
      (hash "x" 3 "i" 3))     ; the global frame
```

| Key | Value |
|---|---|
| `"name"` (a string) | a variable's value: a number, a string, or `'yes` / `'no` / `'maybe` |
| `(routine . name)` (a pair) | a routine's parameters and body |

Lookup searches the frames from left to right, so a local variable hides a global variable with the same name. Frames are never changed in place: `assign-variable` builds a new list with one frame replaced. That's why `run-loop` holds both `env` and `env*`.

**The guard expression** is the condition in square brackets, the `[i >= 5]` in `loop until [i >= 5] do { ... }`. What `run-loop` receives is not the answer to that condition but its parse tree (AST):

```racket
(binary-op ">=" (var "i") (lit 5))
```

This is a recipe: "look up `i`, compare it with 5 using `>=`". It has no value for `i`. The value comes from whichever environment you pair it with:

```racket
(evaluate guard env)   ; env has i = 0  ->  'no    (keep looping)
(evaluate guard env*)  ; env* has i = 5 ->  'yes   (stop)
```

The guard is a question with a blank in it. The environment fills in the blank. The answer is only true for that environment. So the guard has to stay an unevaluated expression and be asked again on every pass, against the newest environment.

---

## Prompt 3

> and what is this "loop" corresponding to the guard?

### Answer

The loop is the language's version of a WHILE loop, written `loop until`:

```
loop until [i >= 5] do {
    sum + i => sum;
    i + 1 => i;
};
```

It has a **guard** (`[i >= 5]`, which decides when to stop) and a **body** (the statements that run on each pass). A normal `while` runs *as long as* the condition is true. `loop until` runs *until* the condition becomes true:

| Guard evaluates to | What happens |
|---|---|
| `'no` | run the body, then check the guard again |
| `'yes` | stop; keep whatever the body changed |
| `'maybe` | stop (you can't tell whether to keep going, so you stop rather than risk looping forever) |

The parser turns it into one statement node, `(loop-until GUARD (STMT ...))`. `interpret-stmt` passes both parts to `run-loop`.

The interpreter has no actual `for` or `while`: `run-loop` repeats by calling itself. Each recursive call is one pass of the loop, and the only thing that changes between calls is the environment:

```
run-loop  i=0 → guard 'no  → body → i=1
run-loop  i=1 → guard 'no  → body → i=2
  ...
run-loop  i=5 → guard 'yes → stop
```

---

## Prompt 4

> right but what is the loop iterating thru

### Answer

It isn't iterating through anything.

- **Collection loops** (`for x in list`) step through items that already exist.
- **Condition loops** (`while`, `loop until`) have no items. They repeat the same body until a condition changes.

`loop until` is the second kind. What changes from pass to pass is the **environment**, a chain of environments each produced by the pass before it:

```
env₀  {i: 0, sum: 0}   guard 'no  → body →
env₁  {i: 1, sum: 0}   guard 'no  → body →
  ...
env₅  {i: 5, sum: 10}  guard 'yes → stop
```

This sequence doesn't exist ahead of time. `i` isn't a built-in counter, just an ordinary variable that the body increments and the guard reads. Since nothing outside the body moves the loop forward, the only way it can end is if the body produces a new environment and the guard is checked again against that environment.

---

## Prompt 5

> but what does the loop DO

### Answer

The loop itself does almost nothing. Its only job is to keep running the body until the guard says stop. The body does the actual work.

| Pass | Before the pass | Body does | After the pass |
|---|---|---|---|
| 1 | i=0, sum=0 | sum += 0, i += 1 | i=1, sum=0 |
| 2 | i=1, sum=0 | sum += 1, i += 1 | i=2, sum=1 |
| 3 | i=2, sum=1 | sum += 2, i += 1 | i=3, sum=3 |
| 4 | i=3, sum=3 | sum += 3, i += 1 | i=4, sum=6 |
| 5 | i=4, sum=6 | sum += 4, i += 1 | i=5, sum=10 |
| — | i=5 | guard is `'yes` → stop | |

That loop adds up 0 to 4. In one sentence: a loop is a way to say "repeat these statements until this condition is true". The guard is the "until" part and the body is the "these statements" part. `run-loop` asks the guard, runs the body if needed, and goes back using the updated variables.

---

## Prompt 6

> ok so what does the body DO

### Answer (interrupted)

*(Claude began a general answer: the body is a list of statements run in order, which can be any of assign, choose, a nested loop, invoke, or yield. The user interrupted it.)*

---

## Prompt 7

> ok... in this case, what the WHILE loop body does... not in general, in this specific project

### Answer

*(Claude looked at the loops in the test files and ran `racket interpreter.rkt tests/Testfile-1.txt`.)*

The loop in Testfile-1 (Testfiles 2, 4 and 5 are the same):

```
10 => x;
5.5 => score;

loop until [x > 0] do {
    invoke calculateBonus(score, x) => score;   -- score = score * x
    x - 1 => x;                                 -- count x down by 1
};
```

Each pass is meant to call `calculateBonus`, which multiplies `score` by `x`, and then subtract 1 from `x`.

**But the body ran zero times.** The output was `msg = "Failed!"`, `score = 5.5`, `x = 10`. `x` starts at 10, so `[x > 0]` is `'yes` on the first check, and `loop until` exits before the first pass.

Claude then suggested the test programs might have been written as if this were a WHILE loop, which would mean `run-loop` had its `'yes` and `'no` cases swapped.

---

## Prompt 8

> wait so the interpreter could be wrong

### Answer

*(Claude checked the README and parser. The repo had no copy of the spec.)*

Claude said it was possible, and listed the evidence:

- **For WHILE behavior:** Testfile-3's loop has the comment "this won't execute but should parse", which suggests the other loops were expected to run. Counting `x` down from 10 under `[x > 0]` reads like a WHILE loop. The rubric says "WHILE condition".
- **For the current behavior:** the keyword is `until`, which means "stop when this becomes true".

The possible fix would be to run the body on `'yes` and stop on `'no` or `'maybe`, and the inline tests would need their guards flipped. Claude recommended checking the spec before changing anything.

---

## Prompt 9

> ok, so wait a second. so right now, the interpreter body doesn't run on the testfiles?

### Answer

*(Claude ran every test file.)*

| File | Loop body runs? | Why |
|---|---|---|
| Testfile-1 | No | `[x > 0]` is `'yes` on the first check |
| Testfile-2 | No | same loop |
| Testfile-3 | No (expected) | `[x > \`Hello\`]` is `'maybe` |
| Testfile-4 | Program never runs | syntax error on line 5 (missing `;`), an error-reporting test |
| Testfile-5 | Program never runs | unterminated string on line 25, an error-recovery test |
| maybe-bypass.txt | Yes, 3 passes | `[count >= 3]` starts as `'no` |

---

## Prompt 10

> "
> Your interpreter must check the guard condition before every cycle iteration. Execution rules must
> match the state:
> • If the condition is 'yes', the loop terminates instantly, maintaining any state modifications
> made so far
> • If the condition is no, the sequence of instructions inside the block must be executed. Once
> the loop completes, the guard condition will need to be evaluated again.
> • If the guard expression evaluates to 'maybe', the loop sequence cannot safely determine if it
> should terminate or execute. To guard against indeterminate logical execution looks, a
> 'maybe' evaluation on a loop guard must immediately halt further iterations and break out
> of the block.
> " this is what the project doc from the prof specifies to do...

### Answer

Then the interpreter is correct, and Claude was wrong to lean toward WHILE behavior. Nothing should change.

| Spec says | The code |
|---|---|
| Check the guard before every iteration | `(evaluate guard env)` runs at the top of every `run-loop` call |
| `'yes` → stop instantly, keep changes made so far | `[_ (next env)]` returns the current environment |
| `'no` → run the block, then check the guard again | `['no ...]` runs the body, then calls `run-loop` again with `env*` |
| `'maybe` → stop immediately | also falls into `[_ (next env)]` |

For Testfiles 1 and 2, the body not running is the correct output. The final state `x = 10, score = 5.5, msg = "Failed!"` is what a correct interpreter should print. "WHILE condition" in the rubric is just a general name for the loop's guard. The spec backs up the stale-data point directly: "Once the loop completes, the guard condition will need to be evaluated again." Each pass produces `env*`, and the recursive call has to evaluate the guard again against that new environment, not the old one.

---

## Prompt 11

> make a more comprehensive test suite for program 3 and make it simple to run from a single file and shows clearly that the tests passed

### Answer

*(Claude read the three source files and the existing tests, then wrote `run-tests.rkt`.)*

Claude added a single test file, `run-tests.rkt`, run with:

```powershell
racket run-tests.rkt
```

It has 158 tests in 14 sections:

1. Scanner (tokenize)
2. Parser: expressions (precedence, associativity, `not`, non-chaining relational operators)
3. Parser: declarations and statements (every statement form, keywords as names, comments)
4. Parser: syntax errors (line numbers and messages)
5. Expression engine: arithmetic, strings, comparison
6. Expression engine: full Kleene truth tables for and / or / not
7. Expression engine: faults become `maybe`
8. Environments and assignment (frame updates, immutability)
9. Selection (`choose`)
10. Iteration: each guard rule from the professor's spec
11. Iteration: guard re-evaluated each pass (no stale data)
12. Routines, yield and scope
13. The three required test elements
14. The provided course test files

Every test prints a `PASS` or `FAIL` line, and each section ends with a count. A `FAIL` line shows the expected and actual values. The run ends with `ALL 158 TESTS PASSED` or a list of failed tests, and the exit code is 0 only if everything passed. Each test has a 10-second time limit, so an infinite loop shows up as a failure instead of freezing the run.

The first run had one failure, and it was a mistake in the test. Claude had written `[i == 0 or i == 2]`, but in this grammar `or` binds tighter than `==`, so it needed parentheses: `[(i == 0) or (i == 2)]`. After that fix, all 158 passed.

**Checking that section 11 tests the right thing:** in a scratch copy, Claude changed `run-loop` to recurse with the old `env` instead of `env*`. Then 19 tests failed: all 9 in section 11 timed out, along with 10 others. That shows the suite catches the stale-data bug.

Claude also added a "Test" section to `README.md` explaining how to run the suite. The existing `raco test` suites in each source file still work.

---

## Prompt 12

> make a md file of this whole conversation and put it in the program 3 repo, called AI_PROMPTS_2

### Answer

This file.
