#lang racket

;; ====================================================================
;; CS 441 - Program 3: The Interpreter
;; --------------------------------------------------------------------
;; A tree-walking interpreter built from the earlier programs:
;;
;;   source --parser.rkt--> AST --interpret-stmt--> final environment
;;                                    |
;;                                    | every expression goes through
;;                                    v the single bridge `evaluate`
;;                          eval-expr (expression-evaluator.rkt)
;;
;; TWO ENGINES, STRICTLY SEPARATED
;; ---------------------------------------------------------------------
;;   EXPRESSION ENGINE  eval-expr : EXPR env -> (lit value)
;;     Lives in expression-evaluator.rkt (Program 1). Handles only
;;     lit / var / not / binary-op. Reads the environment, never
;;     changes it, never runs statements, never calls routines.
;;
;;   STATEMENT ENGINE   interpret-stmt : STMT env -> signal
;;     Lives in THIS file (section 4). Handles only assign / choose /
;;     loop-until / invoke / yield. It is the only code that builds a
;;     new environment. It never inspects expression nodes itself:
;;     it hands them to eval-expr through `evaluate` (section 3).
;;
;; This file does not import anything from expression-evaluator.rkt
;; except eval-expr, and it contains no expression-evaluation logic.
;;
;; File layout:
;;   1. Environments: frame chains     (lookup / assign / declare)
;;   2. Execution signals              (next / yielded)
;;   3. The bridge to the expression engine   (evaluate)
;;   4. The statement engine           (interpret-stmt, interpret-stmts)
;;   5. Routine invocation             (invoke-routine)
;;   6. Programs                       (run-program, run-source, run-file)
;;   7. Command line                   (module+ main)
;;   8. Test suite                     (module+ test; raco test interpreter.rkt)
;; ====================================================================

(require "parser.rkt"               ; source text  -> AST
         "expression-evaluator.rkt") ; expression engine: eval-expr only

(provide interpret-stmt interpret-stmts
         run-program run-source run-file
         global-variables)

;; ====================================================================
;; 1. ENVIRONMENTS: FRAME CHAINS
;; ====================================================================
;; An environment is a LIST OF FRAMES, innermost (local) first and the
;; global frame last. Each frame is an IMMUTABLE hash:
;;
;;   global only:            (list (hash "X" 3))
;;   inside a routine
;;   with its own X:         (list (hash "X" "hello") (hash "X" 3))
;;
;; Reading a name scans left to right, so the innermost binding wins
;; (that scan is env-lookup in expression-evaluator.rkt).
;;
;; Because frames are immutable, "changing" a variable means building a
;; new list in which ONE frame has been replaced by an updated copy.
;; Frames we did not touch are shared, not copied, so this is cheap, and
;; any older environment value is left exactly as it was.
;;
;; Keys in a frame:
;;   "name"              a variable  -> its value (number, string,
;;                                      'yes / 'no / 'maybe)
;;   (routine-key name)  a routine   -> a `routine` struct
;; Routines get their own key space (a pair, never a string), so a
;; variable and a routine may share a name, and eval-expr -- which only
;; looks up string names -- can never see a routine.

(struct routine (params body) #:transparent) ; param names, (block ...) AST

(define (routine-key name) (cons 'routine name))

(define (push-frame env [frame (hash)]) (cons frame env))
(define (pop-frame env) (cdr env))

;; frame-depth : env key -> (or natural #f)
;; Index of the innermost frame that binds key, or #f.
(define (frame-depth env key)
  (for/first ([frame (in-list env)] [depth (in-naturals)]
              #:when (hash-has-key? frame key))
    depth))

;; bind-local : env key value -> env
;; Creates or replaces a binding in the innermost frame only.
(define (bind-local env key value)
  (cons (hash-set (car env) key value) (cdr env)))

;; assign-variable : env name value -> env
;; The `=>` rule: update the INNERMOST frame where name already exists,
;; even if that is an outer (e.g. global) frame. If no frame has it,
;; create a local binding in the current frame.
(define (assign-variable env name value)
  (match (frame-depth env name)
    [#f    (bind-local env name value)]
    [depth (list-set env depth (hash-set (list-ref env depth) name value))]))

;; declare : DECL env -> env
;; `decl x as T;` creates x in the CURRENT frame. That is what makes a
;; routine's local x shadow a global x: once x exists in the activation
;; frame, assign-variable finds it there first and never reaches the
;; global one. A declared-but-unassigned variable holds 'maybe (it has
;; no known value). A parameter is not reset by re-declaring it.
;; `routine f(...)` stores the routine's code in the current frame.
(define (declare decl env)
  (match decl
    [`(decl ,names ,_type)
     (for/fold ([env env]) ([name (in-list names)])
       (if (hash-has-key? (car env) name) env (bind-local env name 'maybe)))]
    [`(routine ,name ((param ,param-names ,_types) ...) ,_return-type ,body)
     (bind-local env (routine-key name) (routine param-names body))]))

;; global-variables : env -> (immutable-hash string value)
;; The variables in the outermost frame (routines left out).
(define (global-variables env)
  (for/hash ([(key value) (in-hash (last env))] #:when (string? key))
    (values key value)))

;; ====================================================================
;; 2. EXECUTION SIGNALS
;; ====================================================================
;; interpret-stmt never returns a bare environment. It returns one of
;; two tagged lists, and every caller must `match` on the tag:
;;
;;   (next ENV)            normal completion; run the next statement
;;                         with ENV.
;;   (yielded VALUE ENV)   a `yield` ran. Stop this statement list, AND
;;                         every enclosing loop body and choose branch,
;;                         and carry VALUE up to the routine call that
;;                         is waiting for it.
;;
;; This is how a yield deep inside loops and conditionals gets out
;; without exceptions or continuations: each layer that runs a list of
;; statements (interpret-stmts, run-loop) passes any `yielded` signal
;; straight back to its caller unchanged, until invoke-routine catches it.

(define (next env) (list 'next env))
(define (yielded value env) (list 'yielded value env))

;; ====================================================================
;; 3. THE BRIDGE TO THE EXPRESSION ENGINE
;; ====================================================================
;; evaluate : EXPR env -> value
;; The ONLY place the statement engine calls the expression engine.
;; eval-expr returns a (lit v) node; statements work with the bare v.
;; eval-expr never fails on a well-formed AST, so a fault inside the
;; expression comes back as 'maybe, never as a Racket exception.
(define (evaluate expr env)
  (match (eval-expr expr env)
    [`(lit ,value) value]))

;; ====================================================================
;; 4. THE STATEMENT ENGINE
;; ====================================================================

;; interpret-stmt : STMT env -> signal
(define (interpret-stmt stmt env)
  (match stmt
    ;; invoke f(args) => x : run the routine, then store what it yielded.
    ;; The routine may have changed outer variables, so x is assigned in
    ;; the environment the call RETURNED, not the one we started with.
    [`(assign ,target (invoke ,name ,arg-exprs))
     (match-define (list value env*) (invoke-routine name arg-exprs env))
     (next (assign-variable env* target value))]

    ;; expr => x : 3VL integrity -- if expr collapses to 'maybe (division
    ;; by zero, unbound name, bad types), 'maybe is stored in x like any
    ;; other value, and later reads of x see 'maybe.
    [`(assign ,target ,expr)
     (next (assign-variable env target (evaluate expr env)))]

    ;; invoke f(args); : a call for its effects; the yielded value is dropped.
    [`(invoke ,name ,arg-exprs)
     (match-define (list _value env*) (invoke-routine name arg-exprs env))
     (next env*)]

    ;; choose [guard] match {...} otherwise {...}
    ;; 'maybe (or any non-truth value) runs NEITHER branch.
    [`(choose ,guard ,then-stmts ,otherwise-stmts)
     (match (evaluate guard env)
       ['yes (interpret-stmts then-stmts env)]
       ['no  (interpret-stmts otherwise-stmts env)]
       [_    (next env)])]

    [`(loop-until ,guard ,body)
     (run-loop guard body env)]

    [`(yield ,expr)
     (yielded (evaluate expr env) env)]))

;; interpret-stmts : (STMT ...) env -> signal
;; Runs statements in order, threading each one's environment into the
;; next. An empty list is simply (next env). A `yielded` signal stops
;; the list and is returned as is (see section 2).
(define (interpret-stmts stmts env)
  (match stmts
    ['() (next env)]
    [(cons stmt rest)
     (match (interpret-stmt stmt env)
       [`(next ,env*) (interpret-stmts rest env*)]
       [yield-signal  yield-signal])]))

;; run-loop : EXPR (STMT ...) env -> signal
;; loop until [guard] do { body }. The guard is checked before every pass:
;;   'no    -> run the body, then check again (tail call, so a long
;;             loop uses no extra stack)
;;   'yes   -> the loop is finished; keep the changes made so far
;;   'maybe -> we cannot tell whether to stop, so stop now rather than
;;             risk looping forever (non-truth values are treated the same)
;; Loop and choose bodies are plain statement lists (the grammar allows
;; no declarations in them), so they run in the enclosing frame; no
;; frame is pushed for them.
(define (run-loop guard body env)
  (match (evaluate guard env)
    ['no (match (interpret-stmts body env)
           [`(next ,env*) (run-loop guard body env*)]
           [yield-signal  yield-signal])]
    [_ (next env)]))

;; run-block : (block DECLS STMTS) env -> signal
;; Declarations go into the CURRENT frame (the caller pushed it), then
;; the statements run.
(define (run-block block env)
  (match block
    [`(block ,decls ,stmts)
     (interpret-stmts stmts (foldl declare env decls))]))

;; ====================================================================
;; 5. ROUTINE INVOCATION
;; ====================================================================
;; invoke-routine : name (EXPR ...) env -> (list value env)
;; Returns the yielded value and the caller's environment after the call.
;;
;; FRAME CHAINING AND THE LEXICAL ANCHOR
;; ---------------------------------------------------------------------
;; A routine's body must see the scope it was WRITTEN in (lexical
;; scoping), not the scope it was CALLED from (dynamic scoping).
;;
;; We find the routine by scanning the caller's frame chain. Say it is
;; bound in the frame at depth k. Routines are not values in this
;; language: they cannot be stored, passed or returned, so a routine can
;; only be called from inside the scope that declares it. That means the
;; tail of the caller's chain starting at depth k IS the routine's
;; defining context -- the very frames it was declared in, with their
;; CURRENT values:
;;
;;      caller-env = ( f0  f1 ... f(k-1)    fk  ...  global )
;;                     \___ caller-only ___/ \__ defining ctx __/
;;                     (hidden from callee)  (shared with callee)
;;
;; The activation frame (parameters, then the body's declarations) is
;; pushed onto the DEFINING context, not onto the caller's chain, so the
;; callee cannot see the caller's locals.
;;
;; Using the live tail (rather than a copy saved when the routine was
;; declared) means the routine sees up-to-date globals, can call itself
;; recursively (its own binding is in frame k), and its updates to outer
;; variables survive. When it finishes we pop the activation frame and
;; put the caller-only frames back on top of the updated tail.
(define (invoke-routine name arg-exprs caller-env)
  ;; 1. Argument freeze: eager evaluation, in the CALLER's environment.
  (define arg-values (for/list ([arg (in-list arg-exprs)]) (evaluate arg caller-env)))
  ;; 2. Fetch the routine from the frame chain.
  (define depth (frame-depth caller-env (routine-key name)))
  (match (and depth (hash-ref (list-ref caller-env depth) (routine-key name)))
    [(routine params body)
     #:when (= (length params) (length arg-values))
     (define-values (caller-only-frames defining-env) (split-at caller-env depth))
     ;; 3. Lexical anchor: the activation frame's parent is the
     ;;    defining context.
     (define activation-frame
       (for/hash ([param (in-list params)] [value (in-list arg-values)])
         (values param value)))
     (define-values (result final-env)
       (match (run-block body (push-frame defining-env activation-frame))
         [`(yielded ,value ,env) (values value env)]
         [`(next ,env)           (values 'maybe env)])) ; fell off the end
     ;; Yield intercept: drop the activation frame; reattach the caller.
     (list result (append caller-only-frames (pop-frame final-env)))]
    ;; Unknown routine or wrong number of arguments: a semantic fault,
    ;; so in 3VL style the call is 'maybe and changes nothing.
    [_ (list 'maybe caller-env)]))

;; ====================================================================
;; 6. PROGRAMS
;; ====================================================================

;; run-program : AST -> env
;; Runs a whole program in a fresh global frame and returns the final
;; environment (a one-frame list). A top-level `yield` ends the program.
(define (run-program ast)
  (match ast
    [`(program ,_name ,body)
     (match (run-block body (push-frame '()))
       [`(next ,env)              env]
       [`(yielded ,_value ,env)   env])]))

;; run-source : string -> (or (immutable-hash string value) string)
;; Parse and run; returns the global variables, or the syntax-error
;; message string.
(define (run-source source)
  (match (parse source)
    [(? string? syntax-error) syntax-error]
    [ast (global-variables (run-program ast))]))

(define (run-file path)
  (run-source (file->string path)))

;; ====================================================================
;; 7. COMMAND LINE:   racket interpreter.rkt <source-file> ...
;; ====================================================================

(module+ main
  (define (report path)
    (printf "=== ~a ===\n" path)
    (match (parse-file path)
      [(? string? message) (printf "~a\n\n" message)]
      [ast
       (printf "AST:\n")
       (pretty-write ast)
       (define globals (global-variables (run-program ast)))
       (printf "\nFinal global variables:\n")
       (for ([name (in-list (sort (hash-keys globals) string<?))])
         (printf "  ~a = ~v\n" name (hash-ref globals name)))
       (newline)]))
  (match (current-command-line-arguments)
    [(vector) (displayln "usage: racket interpreter.rkt <source-file> ...")]
    [(vector paths ...) (for-each report paths)]))

;; ====================================================================
;; 8. TEST SUITE   (run with:  raco test interpreter.rkt)
;; ====================================================================

(module+ test
  (require rackunit racket/runtime-path)

  (define-runtime-path test-dir "tests")
  (define (test-path name) (build-path test-dir name))

  (define (program-with body) (string-append "program T {\n" body "\n}"))
  (define (run body) (run-source (program-with body)))
  ;; the subset of the globals named in keys
  (define (globals-of body . keys)
    (define globals (run body))
    (for/hash ([key (in-list keys)]) (values key (hash-ref globals key 'UNBOUND))))

  ;; ------------------------------------------------------------------
  ;; The three required test-suite elements
  (test-case "1. global mutability: 5 => x; x + 2 => y;"
    (check-equal? (run "5 => x; x + 2 => y;") (hash "x" 5 "y" 7))
    (check-equal? (run-file (test-path "global-mutability.txt"))
                  (hash "x" 5 "y" 7 "z" 14)))

  (test-case "2. 3VL bypass: maybe guards skip choose and stop loops"
    ;; unbound variable in a choose guard: neither branch runs
    (check-equal? (run "1 => x; choose [ghost > 0] match { 2 => x; } otherwise { 3 => x; };")
                  (hash "x" 1))
    ;; unbound variable in a loop guard: the loop stops at once, no hang
    (check-equal? (run "0 => n; loop until [ghost] do { n + 1 => n; };") (hash "n" 0))
    (check-equal? (run-file (test-path "maybe-bypass.txt"))
                  (hash "count" 3 "status" "untouched" "broken" 'maybe "after" "reached")))

  (test-case "3. variable isolation: a routine's local x never touches the global x"
    (check-equal? (run-file (test-path "scope-isolation.txt"))
                  (hash "x" 3 "result" 100)))

  ;; ------------------------------------------------------------------
  ;; Provided course test files
  (test-case "Testfiles 1-3 run"
    (define expected (hash "x" 10 "y" 'maybe "score" 5.5 "msg" "Failed!"))
    (check-equal? (run-file (test-path "Testfile-1.txt")) expected)
    (check-equal? (run-file (test-path "Testfile-2.txt")) expected)
    ;; x > `Hello` is 'maybe, so the loop stops before its first pass
    (check-equal? (run-file (test-path "Testfile-3.txt")) expected))

  (test-case "Testfiles 4-5 are syntax errors; 4 runs once its ';' is restored"
    (check-regexp-match #rx"^Syntax error on line 5" (run-file (test-path "Testfile-4.txt")))
    (check-regexp-match #rx"^Syntax error on line 25" (run-file (test-path "Testfile-5.txt")))
    (define fixed (string-replace (file->string (test-path "Testfile-4.txt"))
                                  "decl a, b, c, d as bool" "decl a, b, c, d as bool;"))
    (define globals (run-source fixed))
    (check-equal? (hash-ref globals "d") 'yes)
    (check-equal? (hash-ref globals "c") 'maybe))

  ;; ------------------------------------------------------------------
  ;; interpret-stmt on raw ASTs: the signal protocol
  (test-case "interpret-stmt returns (next env) and (yielded value env)"
    (define env (list (hash "x" 1)))
    (check-equal? (interpret-stmt '(assign "x" (binary-op "+" (var "x") (lit 1))) env)
                  (list 'next (list (hash "x" 2))))
    (check-equal? (interpret-stmt '(yield (binary-op "*" (var "x") (lit 10))) env)
                  (list 'yielded 10 env))
    (check-equal? (interpret-stmts '() env) (list 'next env))
    ;; the caller's environment value is never changed in place
    (check-equal? env (list (hash "x" 1))))

  (test-case "=> updates the innermost frame that already has the name"
    (define env (list (hash "a" 1) (hash "a" 10 "g" 20)))
    (check-equal? (interpret-stmt '(assign "g" (lit 0)) env)
                  (list 'next (list (hash "a" 1) (hash "a" 10 "g" 0))))
    (check-equal? (interpret-stmt '(assign "a" (lit 0)) env)
                  (list 'next (list (hash "a" 0) (hash "a" 10 "g" 20))))
    (check-equal? (interpret-stmt '(assign "new" (lit 5)) env)
                  (list 'next (list (hash "a" 1 "new" 5) (hash "a" 10 "g" 20)))))

  ;; ------------------------------------------------------------------
  ;; Assignment and 3VL integrity
  (test-case "a faulting expression stores 'maybe, which then spreads"
    (check-equal? (globals-of "10 / 0 => bad; bad + 1 => worse; `a` + 1 => typo; ghost => g;"
                              "bad" "worse" "typo" "g")
                  (hash "bad" 'maybe "worse" 'maybe "typo" 'maybe "g" 'maybe))
    ;; a variable that held a good value is overwritten by 'maybe
    (check-equal? (run "5 => x; x / 0 => x;") (hash "x" 'maybe)))

  (test-case "declared but never assigned variables read as 'maybe"
    (check-equal? (run "decl a, b as int; a + 1 => b;") (hash "a" 'maybe "b" 'maybe)))

  (test-case "negative values and reals"
    (check-equal? (run "0 - 5 => n; n * 2.5 => r; n < 0 => neg;")
                  (hash "n" -5 "r" -12.5 "neg" 'yes)))

  ;; ------------------------------------------------------------------
  ;; Selection
  (test-case "choose: yes runs match, no runs otherwise, missing otherwise is fine"
    (check-equal? (run "choose [1 < 2] match { `m` => r; } otherwise { `o` => r; };") (hash "r" "m"))
    (check-equal? (run "choose [1 > 2] match { `m` => r; } otherwise { `o` => r; };") (hash "r" "o"))
    (check-equal? (run "0 => r; choose [1 > 2] match { 1 => r; };") (hash "r" 0))
    ;; a non-boolean guard is treated like maybe
    (check-equal? (run "0 => r; choose [5] match { 1 => r; } otherwise { 2 => r; };") (hash "r" 0)))

  (test-case "choose with an empty branch"
    (check-equal? (run "0 => r; choose [yes] match { } otherwise { 1 => r; };") (hash "r" 0)))

  ;; ------------------------------------------------------------------
  ;; Iteration
  (test-case "loop until: body runs while the guard is no; yes keeps changes"
    (check-equal? (run "0 => i; 0 => sum;
                        loop until [i >= 5] do { sum + i => sum; i + 1 => i; };")
                  (hash "i" 5 "sum" 10)))

  (test-case "a guard that turns maybe part way through halts the loop"
    ;; after two passes x becomes a string, so x > 3 is maybe
    (check-equal? (run "0 => x; loop until [x > 3] do {
                          x + 1 => x;
                          choose [x == 2] match { `two` => x; };
                        };")
                  (hash "x" "two")))

  (test-case "long loops do not grow the stack"
    (check-equal? (run "0 => i; loop until [i == 100000] do { i + 1 => i; };") (hash "i" 100000)))

  (test-case "nested loops"
    (check-equal? (run "0 => i; 0 => total;
                        loop until [i == 3] do {
                          0 => j;
                          loop until [j == 4] do { total + 1 => total; j + 1 => j; };
                          i + 1 => i;
                        };")
                  (hash "i" 3 "j" 4 "total" 12)))

  ;; ------------------------------------------------------------------
  ;; Routines and yield
  (test-case "arguments are evaluated eagerly in the caller's environment"
    (check-equal? (globals-of "routine double(n : int) returns int { yield n * 2; }
                               4 => a; invoke double(a + 1) => r;"
                              "a" "r")
                  (hash "a" 4 "r" 10)))

  (test-case "yield bubbles out of nested loops and choose blocks"
    (check-equal? (globals-of "routine find(limit : int) returns int {
                                 decl i as int;
                                 0 => i;
                                 loop until [no] do {
                                   loop until [no] do {
                                     choose [i == limit] match { yield i * 100; };
                                     i + 1 => i;
                                   };
                                 };
                               }
                               invoke find(7) => r;"
                              "r" "i")
                  ;; i was local to find, so it is gone after the call
                  (hash "r" 700 "i" 'UNBOUND)))

  (test-case "a routine that never yields returns maybe"
    (check-equal? (globals-of "routine nothing() returns int { 1 => t; } invoke nothing() => r;"
                              "r" "t")
                  (hash "r" 'maybe "t" 'UNBOUND)))

  (test-case "recursion"
    (check-equal? (globals-of "routine fact(k : int) returns int {
                                 decl rest as int;
                                 choose [k <= 1] match { yield 1; };
                                 invoke fact(k - 1) => rest;
                                 yield k * rest;
                               }
                               invoke fact(10) => answer;"
                              "answer")
                  (hash "answer" 3628800)))

  (test-case "deep recursion does not crash"
    (check-equal? (globals-of "routine down(k : int) returns int {
                                 choose [k == 0] match { yield 0; };
                                 invoke down(k - 1) => k;
                                 yield k;
                               }
                               invoke down(20000) => r;"
                              "r")
                  (hash "r" 0)))

  (test-case "routines can update globals they do not shadow"
    (check-equal? (globals-of "decl count as int;
                               routine bump() returns int { count + 1 => count; yield count; }
                               0 => count;
                               invoke bump(); invoke bump(); invoke bump() => last;"
                              "count" "last")
                  (hash "count" 3 "last" 3)))

  (test-case "parameters shadow globals and are dropped after the call"
    (check-equal? (globals-of "decl n as int;
                               routine f(n : int) returns int { n + 100 => n; yield n; }
                               1 => n;
                               invoke f(5) => r;"
                              "n" "r")
                  (hash "n" 1 "r" 105)))

  (test-case "lexical, not dynamic, scope"
    ;; show() is declared at the top level, so its x is the GLOBAL x,
    ;; even when it is called from a routine that has its own local x.
    (check-equal? (globals-of "decl x, r as int;
                               routine show() returns int { yield x; }
                               routine caller() returns int {
                                 decl x as int;
                                 99 => x;
                                 invoke show() => r;
                                 yield r;
                               }
                               1 => x;
                               invoke caller() => r;"
                              "x" "r")
                  (hash "x" 1 "r" 1)))

  (test-case "nested routines see their enclosing routine's locals"
    (check-equal? (globals-of "decl result as int;
                               routine outer(base : int) returns int {
                                 decl total as int;
                                 routine add(k : int) returns int { total + k + base => total; yield total; }
                                 0 => total;
                                 invoke add(1); invoke add(2);
                                 yield total;
                               }
                               invoke outer(10) => result;"
                              "result")
                  ;; (0 + 1 + 10) + 2 + 10 = 23
                  (hash "result" 23)))

  (test-case "the ScopeCheck sample: undeclared name inside an inner routine is maybe"
    (check-equal? (globals-of "decl globalVar as int;
                               routine Outer() returns int {
                                 decl outerVar as int;
                                 routine Inner() returns int {
                                   decl innerVar as int;
                                   5 => innerVar;
                                   yield innerVar + globalVar0;
                                 }
                                 invoke Inner() => outerVar;
                                 yield outerVar;
                               }
                               invoke Outer() => globalVar;"
                              "globalVar")
                  (hash "globalVar" 'maybe)))

  (test-case "unknown routines and wrong argument counts are maybe, not crashes"
    (check-equal? (run "1 => x; invoke nowhere(x) => x;") (hash "x" 'maybe))
    (check-equal? (globals-of "routine f(a : int) returns int { 7 => side; yield a; }
                               invoke f() => r; invoke f(1, 2) => s;"
                              "r" "s" "side")
                  (hash "r" 'maybe "s" 'maybe "side" 'UNBOUND)))

  (test-case "a variable and a routine may share a name"
    (check-equal? (run "routine total() returns int { yield 42; } invoke total() => total;")
                  (hash "total" 42)))

  (test-case "a top-level yield ends the program"
    (check-equal? (run "1 => a; yield a; 2 => a;") (hash "a" 1)))

  (test-case "keywords as variable names still run (Testfile-2 style)"
    (check-equal? (globals-of "decl until, do as int; 0 => until; 3 => do;
                               loop until [until == do] do { until + 1 => until; };"
                              "until" "do")
                  (hash "until" 3 "do" 3))))
