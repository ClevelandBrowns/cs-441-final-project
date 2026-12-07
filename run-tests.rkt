#lang racket

;; ====================================================================
;; CS 441 - Program 3: Full Test Suite
;; --------------------------------------------------------------------
;; Run everything with ONE command from this folder:
;;
;;     racket run-tests.rkt
;;
;; Every test prints a PASS or FAIL line, grouped into sections. A FAIL
;; line also prints what was expected and what actually came back. The
;; last lines give the totals, and the exit code is 0 only when every
;; test passed (1 otherwise), so the suite can also be used in scripts.
;;
;; Each test runs with a time limit, so a loop that never ends shows up
;; as a FAIL ("timed out") instead of hanging the whole suite.
;;
;; Sections:
;;    1. Scanner (tokenize)
;;    2. Parser: expressions
;;    3. Parser: declarations and statements
;;    4. Parser: syntax errors
;;    5. Expression engine: arithmetic, strings, comparison
;;    6. Expression engine: Kleene three-valued logic
;;    7. Expression engine: faults become maybe
;;    8. Environments and assignment
;;    9. Selection (choose)
;;   10. Iteration (loop until) -- guard rules from the spec
;;   11. Iteration -- guard re-evaluation (no stale data)
;;   12. Routines, yield and scope
;;   13. Required test elements
;;   14. Provided course test files
;; ====================================================================

(require "parser.rkt"
         "expression-evaluator.rkt"
         "interpreter.rkt"
         racket/runtime-path)

(define-runtime-path tests-dir "tests")
(define (test-file name) (build-path tests-dir name))

;; ====================================================================
;; THE TEST RUNNER
;; ====================================================================

(define TIME-LIMIT-SECONDS 10)

(define total 0)
(define failures '())          ; (list section name detail) for the summary
(define current-section "")
(define section-total 0)
(define section-passed 0)

(define (finish-section)
  (when (> section-total 0)
    (printf "  -- ~a/~a passed\n" section-passed section-total)))

(define (section title)
  (finish-section)
  (set! current-section title)
  (set! section-total 0)
  (set! section-passed 0)
  (printf "\n== ~a ==\n" title))

;; run-with-limit : (-> any) -> (list 'value v) | (list 'error msg) | (list 'timeout)
;; Runs thunk in its own thread so an infinite loop or a crash in the
;; code under test cannot stop the suite.
(define (run-with-limit thunk)
  (define result-box (box (list 'timeout)))
  (define worker
    (thread (λ ()
              (set-box! result-box
                        (with-handlers ([(λ (e) #t)
                                         (λ (e) (list 'error (if (exn? e) (exn-message e) (format "~v" e))))])
                          (list 'value (thunk)))))))
  (unless (sync/timeout TIME-LIMIT-SECONDS worker)
    (kill-thread worker))
  (unbox result-box))

;; record! : string boolean (-> string) -> void
(define (record! name ok? describe-failure)
  (set! total (add1 total))
  (set! section-total (add1 section-total))
  (cond
    [ok?
     (set! section-passed (add1 section-passed))
     (printf "  PASS  ~a\n" name)]
    [else
     (define detail (describe-failure))
     (set! failures (cons (list current-section name detail) failures))
     (printf "  FAIL  ~a\n~a" name detail)]))

(define (outcome->string outcome)
  (match outcome
    [(list 'value v)   (format "~v" v)]
    [(list 'error msg) (format "ERROR: ~a" msg)]
    [(list 'timeout)   (format "timed out after ~a seconds" TIME-LIMIT-SECONDS)]))

;; (test name actual expected) : actual must be equal? to expected
(define-syntax-rule (test name actual expected)
  (run-equal-test name (λ () actual) expected))

(define (run-equal-test name thunk expected)
  (define outcome (run-with-limit thunk))
  (record! name
           (equal? outcome (list 'value expected))
           (λ () (format "          expected: ~v\n          actual:   ~a\n"
                         expected (outcome->string outcome)))))

;; (test-error name actual rx) : actual must be a string matching rx
;; (used for syntax-error messages, which parse/run-source return as strings)
(define-syntax-rule (test-error name actual rx)
  (run-error-test name (λ () actual) rx))

(define (run-error-test name thunk rx)
  (define outcome (run-with-limit thunk))
  (record! name
           (match outcome
             [(list 'value (? string? s)) (regexp-match? rx s)]
             [_ #f])
           (λ () (format "          expected: a message matching ~s\n          actual:   ~a\n"
                         (object-name rx) (outcome->string outcome)))))

;; ====================================================================
;; HELPERS
;; ====================================================================

;; Wrap statements/declarations in a program and run it -> globals hash
(define (program-with body) (string-append "program T {\n" body "\n}"))
(define (run body) (run-source (program-with body)))

;; Only the named globals (missing ones show up as 'UNBOUND)
(define (globals-of body . keys)
  (define globals (run body))
  (if (string? globals)
      globals
      (for/hash ([key (in-list keys)]) (values key (hash-ref globals key 'UNBOUND)))))

;; Scanner output as simple (kind text) pairs, without the final eof
(define (tokens-of source)
  (for/list ([t (in-list (tokenize source))] #:unless (eq? (tok-kind t) 'eof))
    (list (tok-kind t) (tok-text t))))

(define (token-lines source)
  (for/list ([t (in-list (tokenize source))] #:unless (eq? (tok-kind t) 'eof))
    (tok-line t)))

;; Scanner/parser errors are raised as syntax-err; return the message
(define (error-message-of thunk)
  (with-handlers ([syntax-err? exn-message]) (thunk) "no error"))

;; The statement list / declaration list of a parsed program
(define (statements-of body)
  (match (parse (program-with body))
    [`(program ,_ (block ,_ ,stmts)) stmts]
    [message message]))
(define (declarations-of body)
  (match (parse (program-with body))
    [`(program ,_ (block ,decls ,_)) decls]
    [message message]))

;; Evaluate an expression written as source text; returns the bare value
(define (ev source [env (hash)])
  (match (eval-expr (parse-expression-string source) env)
    [`(lit ,v) v]))

;; Evaluate a raw AST; returns the bare value
(define (ev-ast ast [env (hash)])
  (match (eval-expr ast env)
    [`(lit ,v) v]))

;; ====================================================================
;; 1. SCANNER
;; ====================================================================
(section "1. Scanner (tokenize)")

(test "words, ints, reals, strings and operators"
      (tokens-of "x <= 3.5 + 10 ~ `hi there`")
      '((word "x") (punct "<=") (real "3.5") (punct "+") (int "10") (punct "~") (string "hi there")))

(test "two-character operators are scanned as one token"
      (tokens-of "=> == /= <= >=")
      '((punct "=>") (punct "==") (punct "/=") (punct "<=") (punct ">=")))

(test "one-character punctuation"
      (tokens-of "( ) { } [ ] , ; :")
      '((punct "(") (punct ")") (punct "{") (punct "}") (punct "[") (punct "]")
        (punct ",") (punct ";") (punct ":")))

(test "identifiers may contain digits and underscores"
      (tokens-of "total_2 x9")
      '((word "total_2") (word "x9")))

(test "keywords are ordinary word tokens (no reserved words)"
      (tokens-of "loop until do")
      '((word "loop") (word "until") (word "do")))

(test "-- comments are skipped to the end of the line"
      (tokens-of "a -- ignore => this\nb")
      '((word "a") (word "b")))

(test "line numbers are tracked across blank lines and comments"
      (token-lines "a\n\n-- note\nb\n  c")
      '(1 4 5))

(test "an empty string literal"
      (tokens-of "``")
      '((string "")))

(test-error "an unterminated string is a syntax error with its line"
            (error-message-of (λ () (tokenize "a\n`oops")))
            #rx"^Syntax error on line 2: unterminated string")

(test-error "a string may not span lines"
            (error-message-of (λ () (tokenize "`one\ntwo`")))
            #rx"^Syntax error on line 1: unterminated string")

(test-error "an unexpected character is a syntax error"
            (error-message-of (λ () (tokenize "x @ y")))
            #rx"^Syntax error on line 1: unexpected character '@'")

;; ====================================================================
;; 2. PARSER: EXPRESSIONS
;; ====================================================================
(section "2. Parser: expressions")

(test "literals: int, real, string, yes/no/maybe"
      (map parse-expression-string '("7" "2.5" "`s`" "yes" "no" "maybe"))
      '((lit 7) (lit 2.5) (lit "s") (lit yes) (lit no) (lit maybe)))

(test "a variable"
      (parse-expression-string "total")
      '(var "total"))

(test "* binds tighter than +"
      (parse-expression-string "a + b * c")
      '(binary-op "+" (var "a") (binary-op "*" (var "b") (var "c"))))

(test "subtraction is left-associative: 10 - 4 - 3"
      (parse-expression-string "10 - 4 - 3")
      '(binary-op "-" (binary-op "-" (lit 10) (lit 4)) (lit 3)))

(test "division is left-associative: a / b / c"
      (parse-expression-string "a / b / c")
      '(binary-op "/" (binary-op "/" (var "a") (var "b")) (var "c")))

(test "parentheses override precedence"
      (parse-expression-string "(a + b) * c")
      '(binary-op "*" (binary-op "+" (var "a") (var "b")) (var "c")))

(test "relational operators bind loosest"
      (parse-expression-string "a + 1 >= b * 2")
      '(binary-op ">=" (binary-op "+" (var "a") (lit 1)) (binary-op "*" (var "b") (lit 2))))

(test "and binds tighter than or"
      (parse-expression-string "a or b and c")
      '(binary-op "or" (var "a") (binary-op "and" (var "b") (var "c"))))

(test "not applies to a single factor"
      (parse-expression-string "not a and b")
      '(binary-op "and" (not (var "a")) (var "b")))

(test "not of a parenthesised expression"
      (parse-expression-string "not (a == b)")
      '(not (binary-op "==" (var "a") (var "b"))))

(test "string concatenation with ~"
      (parse-expression-string "`a` ~ name")
      '(binary-op "~" (lit "a") (var "name")))

(test-error "relational operators do not chain: 1 < 2 < 3"
            (error-message-of (λ () (parse-expression-string "1 < 2 < 3")))
            #rx"^Syntax error on line 1: unexpected '<'")

(test-error "a missing ) is reported"
            (error-message-of (λ () (parse-expression-string "(a + b")))
            #rx"expected '\\)'")

;; ====================================================================
;; 3. PARSER: DECLARATIONS AND STATEMENTS
;; ====================================================================
(section "3. Parser: declarations and statements")

(test "the smallest program"
      (parse "program Empty { }")
      '(program "Empty" (block () ())))

(test "variable declarations with several names"
      (declarations-of "decl x, y as int; decl s as string; decl r as real; decl b as bool;")
      '((decl ("x" "y") int) (decl ("s") string) (decl ("r") real) (decl ("b") bool)))

(test "a routine declaration with parameters"
      (declarations-of "routine add(a : int, b : int) returns int { yield a + b; }")
      '((routine "add" ((param "a" int) (param "b" int)) int
                 (block () ((yield (binary-op "+" (var "a") (var "b"))))))))

(test "a routine with no parameters and its own declarations"
      (declarations-of "routine f() returns real { decl t as real; 1.5 => t; yield t; }")
      '((routine "f" () real
                 (block ((decl ("t") real))
                        ((assign "t" (lit 1.5)) (yield (var "t")))))))

(test "assignment"
      (statements-of "x + 1 => x;")
      '((assign "x" (binary-op "+" (var "x") (lit 1)))))

(test "invoke with and without a target"
      (statements-of "invoke f(1, a) => r; invoke g();")
      '((assign "r" (invoke "f" ((lit 1) (var "a")))) (invoke "g" ())))

(test "choose with an otherwise block"
      (statements-of "choose [x > 0] match { 1 => s; } otherwise { 2 => s; };")
      '((choose (binary-op ">" (var "x") (lit 0)) ((assign "s" (lit 1))) ((assign "s" (lit 2))))))

(test "choose without an otherwise block"
      (statements-of "choose [ok] match { 1 => s; };")
      '((choose (var "ok") ((assign "s" (lit 1))) ())))

(test "loop until"
      (statements-of "loop until [i == 3] do { i + 1 => i; };")
      '((loop-until (binary-op "==" (var "i") (lit 3)) ((assign "i" (binary-op "+" (var "i") (lit 1)))))))

(test "yield"
      (statements-of "yield x * 2;")
      '((yield (binary-op "*" (var "x") (lit 2)))))

(test "empty statements are dropped"
      (statements-of "; 1 => a; ; ;")
      '((assign "a" (lit 1))))

(test "comments inside a program are ignored"
      (statements-of "1 => a; -- set a\n-- whole line\n2 => b;")
      '((assign "a" (lit 1)) (assign "b" (lit 2))))

(test "keywords can be used as variable names"
      (parse (program-with "decl until, do, match as int; until + do => match;"))
      '(program "T" (block ((decl ("until" "do" "match") int))
                           ((assign "match" (binary-op "+" (var "until") (var "do")))))))

(test "`not` alone is a variable, not the operator"
      (statements-of "not => x;")
      '((assign "x" (var "not"))))

(test "`boolean` is accepted as another name for bool"
      (declarations-of "decl f as boolean;")
      '((decl ("f") bool)))

;; ====================================================================
;; 4. PARSER: SYNTAX ERRORS
;; ====================================================================
(section "4. Parser: syntax errors")

(test-error "missing ';' after a statement is reported on that statement's line"
            (parse "program T {\n  1 => a\n  2 => b;\n}")
            #rx"^Syntax error on line 2: missing ';' after statement")

(test-error "missing ';' after a declaration"
            (parse "program T {\n  decl x as int\n  1 => x;\n}")
            #rx"^Syntax error on line 2: missing ';' after declaration")

(test-error "missing '=>' in an assignment"
            (parse (program-with "1 + 2 x;"))
            #rx"expected '=>'")

(test-error "missing target after '=>'"
            (parse (program-with "1 => ;"))
            #rx"expected a variable name after '=>'")

(test-error "missing ']' after a loop guard"
            (parse (program-with "loop until [x > 0 do { };"))
            #rx"expected '\\]' to close the loop condition")

(test-error "missing 'do' after a loop guard"
            (parse (program-with "loop until [x > 0] { };"))
            #rx"expected keyword 'do'")

(test-error "missing 'match' after a choose guard"
            (parse (program-with "choose [x] { };"))
            #rx"expected keyword 'match'")

(test-error "an unknown type name"
            (parse (program-with "decl x as float;"))
            #rx"expected a type")

(test-error "missing 'returns' in a routine"
            (parse (program-with "routine f() int { yield 1; }"))
            #rx"expected keyword 'returns'")

(test-error "the program is not closed (ends early)"
            (parse "program T {\n 1 => a;\n")
            #rx"^Syntax error on line 3: expected '}' to close the program body")

(test-error "text after the end of the program"
            (parse "program T { } extra")
            #rx"unexpected 'extra' after the end of the program")

(test-error "a file that does not start with 'program'"
            (parse "decl x as int;")
            #rx"^Syntax error on line 1")

;; ====================================================================
;; 5. EXPRESSION ENGINE: ARITHMETIC, STRINGS, COMPARISON
;; ====================================================================
(section "5. Expression engine: arithmetic, strings, comparison")

(test "integer arithmetic follows precedence" (ev "2 + 3 * 4") 14)
(test "left-associative subtraction: 10 - 4 - 3 = 3" (ev "10 - 4 - 3") 3)
(test "parentheses: (2 + 3) * 4" (ev "(2 + 3) * 4") 20)
(test "exact division" (ev "10 / 2") 5)
(test "real arithmetic" (ev "7.0 / 2") 3.5)
(test "mixing ints and reals" (ev "5.5 * 10") 55.0)
(test "negative results" (ev "0 - 5") -5)
(test "variables are read from the environment" (ev "x * y" (hash "x" 6 "y" 7)) 42)
(test "string concatenation" (ev "`ab` ~ `cd`") "abcd")
(test "number comparisons" (map ev '("1 < 2" "2 < 1" "2 <= 2" "3 > 2" "2 >= 3" "4 == 4" "4 /= 4"))
      '(yes no yes yes no yes no))
(test "5 == 5.0 compares numbers by value" (ev "5 == 5.0") 'yes)
(test "string comparisons" (map ev '("`a` < `b`" "`b` < `a`" "`x` == `x`" "`x` /= `y`"))
      '(yes no yes yes))
(test "inner frame shadows outer frame on lookup"
      (ev "x" (list (hash "x" "local") (hash "x" "global")))
      "local")
(test "outer frames are searched when the inner one lacks the name"
      (ev "g" (list (hash "x" 1) (hash "g" 99)))
      99)

;; ====================================================================
;; 6. EXPRESSION ENGINE: KLEENE THREE-VALUED LOGIC
;; ====================================================================
(section "6. Expression engine: Kleene three-valued logic")

(define truth-values '(yes no maybe))
(define (logic op a b) (ev-ast `(binary-op ,op (lit ,a) (lit ,b))))

;; Rows are the left operand (yes, no, maybe), columns the right one.
(test "AND truth table"
      (for/list ([a truth-values]) (for/list ([b truth-values]) (logic "and" a b)))
      '((yes   no maybe)
        (no    no no)
        (maybe no maybe)))

(test "OR truth table"
      (for/list ([a truth-values]) (for/list ([b truth-values]) (logic "or" a b)))
      '((yes yes   yes)
        (yes no    maybe)
        (yes maybe maybe)))

(test "NOT truth table"
      (for/list ([a truth-values]) (ev-ast `(not (lit ,a))))
      '(no yes maybe))

(test "a compound boolean expression (Testfile-4's last line)"
      (ev "(a and (not b or c))" (hash "a" 'yes "b" 'no "c" 'maybe))
      'yes)

(test "no AND an unknown value is still no"
      (ev "no and ghost")
      'no)

(test "yes OR an unknown value is still yes"
      (ev "yes or ghost")
      'yes)

;; ====================================================================
;; 7. EXPRESSION ENGINE: FAULTS BECOME MAYBE
;; ====================================================================
(section "7. Expression engine: faults become maybe (never a crash)")

(test "division by zero" (ev "10 / 0") 'maybe)
(test "division by a zero variable" (ev "10 / z" (hash "z" 0)) 'maybe)
(test "unbound variable" (ev "ghost") 'maybe)
(test "unbound variable inside arithmetic" (ev "ghost + 1") 'maybe)
(test "number + string" (ev "1 + `a`") 'maybe)
(test "~ on numbers" (ev "1 ~ 2") 'maybe)
(test "comparing a number with a string" (ev "1 < `a`") 'maybe)
(test "comparing booleans with <" (ev "yes < no") 'maybe)
(test "and on numbers" (ev "1 and 2") 'maybe)
(test "not on a number" (ev "not 5") 'maybe)
(test "maybe spreads through arithmetic" (ev "m + 1" (hash "m" 'maybe)) 'maybe)
(test "x * 0 is 0 even if x is unbound (algebraic identity)" (ev "ghost * 0") 0)
(test "x - x is 0 (algebraic identity)" (ev "ghost - ghost") 0)

;; ====================================================================
;; 8. ENVIRONMENTS AND ASSIGNMENT
;; ====================================================================
(section "8. Environments and assignment")

(test "statements run in order and see earlier results"
      (run "1 => a; a + 1 => b; b * 10 => c;")
      (hash "a" 1 "b" 2 "c" 20))

(test "re-assigning a variable replaces its value"
      (run "1 => a; 2 => a;")
      (hash "a" 2))

(test "assigning an undeclared name creates it"
      (run "5 => fresh;")
      (hash "fresh" 5))

(test "declared but unassigned variables hold maybe"
      (run "decl a, b as int;")
      (hash "a" 'maybe "b" 'maybe))

(test "a faulting expression stores maybe, which spreads"
      (run "10 / 0 => bad; bad + 1 => worse;")
      (hash "bad" 'maybe "worse" 'maybe))

(test "a good value can be overwritten by maybe"
      (run "5 => x; x / 0 => x;")
      (hash "x" 'maybe))

(test "all value types can be stored"
      (run "1 => i; 2.5 => r; `s` => s; yes => b; maybe => m;")
      (hash "i" 1 "r" 2.5 "s" "s" "b" 'yes "m" 'maybe))

(test "interpret-stmt returns (next env) for an assignment"
      (interpret-stmt '(assign "x" (binary-op "+" (var "x") (lit 1))) (list (hash "x" 1)))
      (list 'next (list (hash "x" 2))))

(test "interpret-stmt returns (yielded value env) for yield"
      (interpret-stmt '(yield (lit 9)) (list (hash)))
      (list 'yielded 9 (list (hash))))

(test "=> updates the innermost frame that already has the name"
      (interpret-stmt '(assign "g" (lit 0)) (list (hash "a" 1) (hash "g" 20)))
      (list 'next (list (hash "a" 1) (hash "g" 0))))

(test "=> on a new name creates it in the innermost frame"
      (interpret-stmt '(assign "n" (lit 5)) (list (hash "a" 1) (hash "g" 20)))
      (list 'next (list (hash "a" 1 "n" 5) (hash "g" 20))))

(test "environments are immutable: the old env is unchanged after a statement"
      (let ([env (list (hash "x" 1))])
        (interpret-stmts '((assign "x" (lit 2)) (assign "y" (lit 3))) env)
        env)
      (list (hash "x" 1)))

;; ====================================================================
;; 9. SELECTION (choose)
;; ====================================================================
(section "9. Selection (choose)")

(test "yes runs the match block"
      (run "choose [1 < 2] match { `m` => r; } otherwise { `o` => r; };")
      (hash "r" "m"))

(test "no runs the otherwise block"
      (run "choose [1 > 2] match { `m` => r; } otherwise { `o` => r; };")
      (hash "r" "o"))

(test "no with no otherwise block does nothing"
      (run "0 => r; choose [1 > 2] match { 1 => r; };")
      (hash "r" 0))

(test "a maybe guard runs neither block"
      (run "0 => r; choose [maybe] match { 1 => r; } otherwise { 2 => r; };")
      (hash "r" 0))

(test "a faulting guard (unbound name) runs neither block"
      (run "0 => r; choose [ghost > 0] match { 1 => r; } otherwise { 2 => r; };")
      (hash "r" 0))

(test "a non-boolean guard runs neither block"
      (run "0 => r; choose [5] match { 1 => r; } otherwise { 2 => r; };")
      (hash "r" 0))

(test "an empty match block"
      (run "0 => r; choose [yes] match { } otherwise { 1 => r; };")
      (hash "r" 0))

(test "nested choose"
      (run "5 => x; choose [x > 0] match {
              choose [x > 10] match { `big` => r; } otherwise { `small` => r; };
            } otherwise { `neg` => r; };")
      (hash "x" 5 "r" "small"))

(test "both blocks share the enclosing variables"
      (run "1 => a; choose [yes] match { a + 1 => a; 7 => b; };")
      (hash "a" 2 "b" 7))

;; ====================================================================
;; 10. ITERATION (loop until) -- THE SPEC'S GUARD RULES
;; ====================================================================
(section "10. Iteration (loop until): guard rules from the spec")

(test "yes on the first check: the body never runs (state kept)"
      (run "10 => x; 0 => passes; loop until [x > 0] do { passes + 1 => passes; x - 1 => x; };")
      (hash "x" 10 "passes" 0))

(test "no: the body runs, then the guard is checked again"
      (run "0 => i; loop until [i == 3] do { i + 1 => i; };")
      (hash "i" 3))

(test "yes part way through stops and keeps the changes so far"
      (run "0 => i; 0 => sum; loop until [i >= 5] do { sum + i => sum; i + 1 => i; };")
      (hash "i" 5 "sum" 10))

(test "a maybe literal guard halts at once"
      (run "0 => n; loop until [maybe] do { n + 1 => n; };")
      (hash "n" 0))

(test "an unbound variable in the guard halts at once (no hang)"
      (run "0 => n; loop until [ghost] do { n + 1 => n; };")
      (hash "n" 0))

(test "a type-mismatch guard (x > `Hello`) halts at once"
      (run "10 => x; loop until [x > `Hello`] do { x - 1 => x; };")
      (hash "x" 10))

(test "a non-boolean guard halts at once"
      (run "0 => n; loop until [7] do { n + 1 => n; };")
      (hash "n" 0))

(test "a guard that turns maybe part way through halts and keeps changes"
      (run "0 => x; 0 => passes;
            loop until [x > 3] do {
              x + 1 => x;
              passes + 1 => passes;
              choose [x == 2] match { `two` => x; };
            };")
      (hash "x" "two" "passes" 2))

(test "an empty body with a yes guard is fine"
      (run "loop until [yes] do { }; 1 => after;")
      (hash "after" 1))

(test "execution continues after the loop"
      (run "0 => i; loop until [i == 2] do { i + 1 => i; }; `done` => s;")
      (hash "i" 2 "s" "done"))

(test "nested loops"
      (run "0 => i; 0 => total;
            loop until [i == 3] do {
              0 => j;
              loop until [j == 4] do { total + 1 => total; j + 1 => j; };
              i + 1 => i;
            };")
      (hash "i" 3 "j" 4 "total" 12))

(test "a loop inside a choose and a choose inside a loop"
      (run "0 => i; 0 => evens;
            choose [yes] match {
              loop until [i == 6] do {
                choose [(i == 0) or (i == 2) or (i == 4)] match { evens + 1 => evens; };
                i + 1 => i;
              };
            };")
      (hash "i" 6 "evens" 3))

(test "long loops do not grow the stack (100,000 passes)"
      (run "0 => i; loop until [i == 100000] do { i + 1 => i; };")
      (hash "i" 100000))

(test "loop-until on a raw AST returns (next env)"
      (interpret-stmt '(loop-until (binary-op ">=" (var "i") (lit 3))
                                   ((assign "i" (binary-op "+" (var "i") (lit 1)))))
                      (list (hash "i" 0)))
      (list 'next (list (hash "i" 3))))

;; ====================================================================
;; 11. ITERATION -- GUARD RE-EVALUATION (NO STALE DATA)
;; --------------------------------------------------------------------
;; Each pass of the body produces a NEW environment. The guard must be
;; evaluated again against that new environment on every pass. If it
;; were evaluated once, or against the old environment, the loop would
;; never see its own progress: these tests would time out (infinite
;; loop) or stop with the wrong values.
;; ====================================================================
(section "11. Iteration: guard re-evaluated each pass (no stale data)")

(test "the guard is checked exactly once per pass, plus the final check"
      ;; 4 passes, so the guard is evaluated 5 times: 4 x no, 1 x yes
      (run "0 => i; 0 => passes; loop until [i == 4] do { i + 1 => i; passes + 1 => passes; };")
      (hash "i" 4 "passes" 4))

(test "the guard sees a value changed by the LAST statement of the body"
      (run "0 => i; 0 => sum; loop until [sum > 10] do { i + 1 => i; sum + i => sum; };")
      ;; sums 1, 3, 6, 10, 15 -> stops at 15
      (hash "i" 5 "sum" 15))

(test "the guard reads two variables changed in different statements"
      (run "0 => a; 10 => b; loop until [a >= b] do { a + 2 => a; b - 1 => b; };")
      ;; (2,9) (4,8) (6,7) (8,6) -> stop
      (hash "a" 8 "b" 6))

(test "the guard sees a global changed by a routine called in the body"
      (globals-of "decl count as int;
                   routine bump() returns int { count + 1 => count; yield count; }
                   0 => count;
                   loop until [count >= 3] do { invoke bump(); };"
                  "count")
      (hash "count" 3))

(test "the guard sees a value assigned from a routine's yield"
      (globals-of "routine double(n : int) returns int { yield n * 2; }
                   1 => x;
                   loop until [x > 50] do { invoke double(x) => x; };"
                  "x")
      ;; 1 2 4 8 16 32 64
      (hash "x" 64))

(test "the guard sees a value that the body changes from no to maybe"
      (run "0 => x; loop until [x > 100] do { choose [x == 3] match { `stop` => x; } otherwise { x + 1 => x; }; };")
      (hash "x" "stop"))

(test "an inner loop's guard is re-checked fresh on each outer pass"
      ;; j is reset to 0 each outer pass; a stale inner guard would stop the inner loop forever
      (run "0 => i; 0 => total;
            loop until [i == 3] do {
              0 => j;
              loop until [j == i + 1] do { total + 1 => total; j + 1 => j; };
              i + 1 => i;
            };")
      ;; inner runs 1 + 2 + 3 = 6 times
      (hash "i" 3 "j" 3 "total" 6))

(test "a body that changes a variable the guard does NOT read does not stop the loop early"
      (run "0 => i; 0 => other; loop until [i == 3] do { other + 10 => other; i + 1 => i; };")
      (hash "i" 3 "other" 30))

(test "the starting environment is not changed by running the loop"
      (let ([env (list (hash "i" 0))])
        (interpret-stmt '(loop-until (binary-op "==" (var "i") (lit 5))
                                     ((assign "i" (binary-op "+" (var "i") (lit 1)))))
                        env)
        env)
      (list (hash "i" 0)))

;; ====================================================================
;; 12. ROUTINES, YIELD AND SCOPE
;; ====================================================================
(section "12. Routines, yield and scope")

(test "a simple call returns its yielded value"
      (globals-of "routine add(a : int, b : int) returns int { yield a + b; }
                   invoke add(2, 3) => r;"
                  "r")
      (hash "r" 5))

(test "arguments are evaluated eagerly in the caller's environment"
      (globals-of "routine double(n : int) returns int { yield n * 2; }
                   4 => a; invoke double(a + 1) => r;"
                  "a" "r")
      (hash "a" 4 "r" 10))

(test "yield stops the routine immediately"
      (globals-of "routine f() returns int { yield 1; 2 => never; yield 2; }
                   invoke f() => r;"
                  "r" "never")
      (hash "r" 1 "never" 'UNBOUND))

(test "yield leaves nested loops and choose blocks"
      (globals-of "routine find(limit : int) returns int {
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
      (hash "r" 700 "i" 'UNBOUND))

(test "a routine that never yields returns maybe"
      (globals-of "routine nothing() returns int { 1 => t; } invoke nothing() => r;"
                  "r" "t")
      (hash "r" 'maybe "t" 'UNBOUND))

(test "a call without a target still runs for its effects"
      (globals-of "decl c as int; routine inc() returns int { c + 1 => c; yield c; }
                   0 => c; invoke inc(); invoke inc();"
                  "c")
      (hash "c" 2))

(test "recursion: factorial of 10"
      (globals-of "routine fact(k : int) returns int {
                     decl rest as int;
                     choose [k <= 1] match { yield 1; };
                     invoke fact(k - 1) => rest;
                     yield k * rest;
                   }
                   invoke fact(10) => answer;"
                  "answer")
      (hash "answer" 3628800))

(test "deep recursion (20,000 calls) does not crash"
      (globals-of "routine down(k : int) returns int {
                     choose [k == 0] match { yield 0; };
                     invoke down(k - 1) => k;
                     yield k;
                   }
                   invoke down(20000) => r;"
                  "r")
      (hash "r" 0))

(test "routines can update globals they do not shadow"
      (globals-of "decl count as int;
                   routine bump() returns int { count + 1 => count; yield count; }
                   0 => count;
                   invoke bump(); invoke bump(); invoke bump() => last;"
                  "count" "last")
      (hash "count" 3 "last" 3))

(test "parameters shadow globals and disappear after the call"
      (globals-of "decl n as int;
                   routine f(n : int) returns int { n + 100 => n; yield n; }
                   1 => n;
                   invoke f(5) => r;"
                  "n" "r")
      (hash "n" 1 "r" 105))

(test "a routine's local variables do not leak out"
      (globals-of "routine f() returns int { decl secret as int; 42 => secret; yield secret; }
                   invoke f() => r;"
                  "r" "secret")
      (hash "r" 42 "secret" 'UNBOUND))

(test "lexical, not dynamic, scope"
      (globals-of "decl x, r as int;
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
      (hash "x" 1 "r" 1))

(test "a callee cannot see its caller's locals"
      (globals-of "routine peek() returns int { yield hidden; }
                   routine caller() returns int { decl hidden as int; 5 => hidden; invoke peek() => hidden; yield hidden; }
                   invoke caller() => r;"
                  "r")
      (hash "r" 'maybe))

(test "nested routines see their enclosing routine's locals"
      (globals-of "decl result as int;
                   routine outer(base : int) returns int {
                     decl total as int;
                     routine add(k : int) returns int { total + k + base => total; yield total; }
                     0 => total;
                     invoke add(1); invoke add(2);
                     yield total;
                   }
                   invoke outer(10) => result;"
                  "result")
      (hash "result" 23))

(test "an undeclared name inside an inner routine is maybe (ScopeCheck sample)"
      (globals-of "decl globalVar as int;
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
      (hash "globalVar" 'maybe))

(test "calling an unknown routine gives maybe, not a crash"
      (run "1 => x; invoke nowhere(x) => x;")
      (hash "x" 'maybe))

(test "wrong argument counts give maybe and run nothing"
      (globals-of "routine f(a : int) returns int { 7 => side; yield a; }
                   invoke f() => r; invoke f(1, 2) => s;"
                  "r" "s" "side")
      (hash "r" 'maybe "s" 'maybe "side" 'UNBOUND))

(test "a variable and a routine may share a name"
      (run "routine total() returns int { yield 42; } invoke total() => total;")
      (hash "total" 42))

(test "a top-level yield ends the program"
      (run "1 => a; yield a; 2 => a;")
      (hash "a" 1))

(test "routine values are not listed as global variables"
      (run "routine f() returns int { yield 1; }")
      (hash))

;; ====================================================================
;; 13. REQUIRED TEST ELEMENTS
;; ====================================================================
(section "13. Required test elements")

(test "1. global mutability: 5 => x; x + 2 => y;"
      (run "5 => x; x + 2 => y;")
      (hash "x" 5 "y" 7))

(test "1. global mutability (tests/global-mutability.txt)"
      (run-file (test-file "global-mutability.txt"))
      (hash "x" 5 "y" 7 "z" 14))

(test "2. 3VL bypass (tests/maybe-bypass.txt)"
      (run-file (test-file "maybe-bypass.txt"))
      (hash "count" 3 "status" "untouched" "broken" 'maybe "after" "reached"))

(test "3. variable isolation (tests/scope-isolation.txt)"
      (run-file (test-file "scope-isolation.txt"))
      (hash "x" 3 "result" 100))

;; ====================================================================
;; 14. PROVIDED COURSE TEST FILES
;; ====================================================================
(section "14. Provided course test files")

;; In Testfiles 1-3, x starts at 10. For 1 and 2 the guard [x > 0] is
;; already yes, so per the spec the loop ends before its first pass.
;; For 3 the guard [x > `Hello`] is maybe, so the loop halts at once.
(define testfile-result (hash "x" 10 "y" 'maybe "score" 5.5 "msg" "Failed!"))

(test "Testfile-1 runs (loop guard is yes at once)"
      (run-file (test-file "Testfile-1.txt"))
      testfile-result)

(test "Testfile-2 runs (keywords used as names)"
      (run-file (test-file "Testfile-2.txt"))
      testfile-result)

(test "Testfile-3 runs (loop guard is maybe)"
      (run-file (test-file "Testfile-3.txt"))
      testfile-result)

(test-error "Testfile-4 is a syntax error on line 5 (missing ';')"
            (run-file (test-file "Testfile-4.txt"))
            #rx"^Syntax error on line 5: missing ';'")

(test "Testfile-4 runs once its ';' is restored"
      (let ([fixed (string-replace (file->string (test-file "Testfile-4.txt"))
                                   "decl a, b, c, d as bool" "decl a, b, c, d as bool;")])
        (run-source fixed))
      (hash "x" 10 "y" 'maybe "score" 5.5 "msg" "Failed!"
            "a" 'yes "b" 'no "c" 'maybe "d" 'yes))

(test-error "Testfile-5 is a syntax error on line 25 (unterminated string)"
            (run-file (test-file "Testfile-5.txt"))
            #rx"^Syntax error on line 25: unterminated string")

;; ====================================================================
;; SUMMARY
;; ====================================================================
(finish-section)

(define failed (length failures))
(define passed (- total failed))

(newline)
(displayln (make-string 60 #\=))
(cond
  [(zero? failed)
   (printf "  ALL ~a TESTS PASSED\n" total)
   (displayln (make-string 60 #\=))]
  [else
   (printf "  ~a of ~a tests passed, ~a FAILED:\n" passed total failed)
   (for ([f (in-list (reverse failures))])
     (printf "    [~a] ~a\n" (first f) (second f)))
   (displayln (make-string 60 #\=))
   (exit 1)])
