#lang racket

;; ============================================================
;; CS 441 - Program 1: The Expression Evaluator
;; A tree-walking evaluator for a small expression language with
;; Kleene's Three-Valued Logic (3VL): 'yes, 'no, 'maybe
;;
;; Program 2 change: the test suite below now lives in a `test`
;; submodule, so `(require "expression-evaluator.rkt")` does not
;; print the whole Program 1 test run. Run the tests with:
;;     raco test expression-evaluator.rkt
;;
;; Program 3 changes (this file is the EXPRESSION ENGINE of the
;; interpreter; the STATEMENT ENGINE is interpreter.rkt):
;;   * eval-expr's env is now a LIST OF FRAMES (innermost first),
;;     each frame an immutable hash.  See env-lookup.  A bare hash is
;;     still accepted and treated as a one-frame environment, so the
;;     Program 1 tests below run unchanged.
;;   * Numeric == and /= use numeric equality (=), so 5 == 5.0 is yes.
;;
;; Contract with the statement engine:
;;   eval-expr only READS the environment.  It never adds, removes or
;;   changes a binding, it never runs a statement, and it never calls a
;;   routine.  Every fault (unbound name, bad types, division by zero)
;;   becomes '(lit maybe) instead of a Racket exception.
;; ============================================================

(provide eval-expr)

;; ------------------------------------------------------------
;; Small helpers for working with '(lit val) nodes
;; ------------------------------------------------------------

;; lit? : any -> boolean
;; Is this AST node a literal node, i.e. '(lit val) ?
(define (lit? node)
  (and (pair? node) (eq? (car node) 'lit)))

;; lit-val : (lit val) -> val
(define (lit-val node)
  (cadr node))

(define (make-lit v) (list 'lit v))
(define MAYBE (list 'lit 'maybe))
(define ZERO  (list 'lit 0))
(define ONE   (list 'lit 1))

;; bool-sym? : any -> boolean
;; Is this one of our 3VL truth symbols?
(define (bool-sym? v)
  (and (symbol? v) (memq v '(yes no maybe))))

;; ------------------------------------------------------------
;; Kleene's Three-Valued Logic
;; ------------------------------------------------------------

;; kleene-and : sym sym -> sym
;; 'no dominates; otherwise 'yes only if both 'yes; else 'maybe
(define (kleene-and l r)
  (cond [(or (eq? l 'no) (eq? r 'no)) 'no]
        [(and (eq? l 'yes) (eq? r 'yes)) 'yes]
        [else 'maybe]))

;; kleene-or : sym sym -> sym
;; 'yes dominates; otherwise 'no only if both 'no; else 'maybe
(define (kleene-or l r)
  (cond [(or (eq? l 'yes) (eq? r 'yes)) 'yes]
        [(and (eq? l 'no) (eq? r 'no)) 'no]
        [else 'maybe]))

;; kleene-not : sym -> sym
(define (kleene-not v)
  (cond [(eq? v 'yes) 'no]
        [(eq? v 'no) 'yes]
        [else 'maybe]))

;; ------------------------------------------------------------
;; Environment lookup
;; ------------------------------------------------------------

;; env-lookup : env string -> (lit val)
;; env is a list of frames ordered innermost (local) -> outermost
;; (global).  Scanning left to right means the FIRST frame that binds
;; id wins, which is exactly how an inner declaration shadows an outer
;; one: a routine's local X hides the global X without touching it.
;; If no frame binds id, degrade to '(lit maybe) (Unbound Variable rule).
(define (env-lookup env id)
  (define frames (if (hash? env) (list env) env))
  (match (findf (λ (frame) (hash-has-key? frame id)) frames)
    [#f MAYBE]
    [frame (make-lit (hash-ref frame id))]))

;; ------------------------------------------------------------
;; Comparators for relational operators (numbers or strings only)
;; ------------------------------------------------------------

(define (compare-vals op lv rv)
  (cond
    ;; numbers compare by value (5 == 5.0); strings by contents
    [(string=? op "==") (if (number? lv) (= lv rv) (equal? lv rv))]
    [(string=? op "/=") (if (number? lv) (not (= lv rv)) (not (equal? lv rv)))]
    [(number? lv)
     (cond [(string=? op "<")  (<  lv rv)]
           [(string=? op "<=") (<= lv rv)]
           [(string=? op ">")  (>  lv rv)]
           [(string=? op ">=") (>= lv rv)]
           [else (error "unknown relational operator" op)])]
    [(string? lv)
     (cond [(string=? op "<")  (string<?  lv rv)]
           [(string=? op "<=") (string<=? lv rv)]
           [(string=? op ">")  (string>?  lv rv)]
           [(string=? op ">=") (string>=? lv rv)]
           [else (error "unknown relational operator" op)])]
    [else #f]))

;; ------------------------------------------------------------
;; Applying a binary operator to two ALREADY-EVALUATED operands
;; (each of which is guaranteed to be a '(lit val) node)
;; ------------------------------------------------------------

(define (apply-op op le re)
  (define lv (lit-val le))
  (define rv (lit-val re))
  (cond
    ;; ---- Arithmetic: "+" "-" "*" "/"  (Numbers only) ----
    [(member op '("+" "-" "*" "/"))
     (cond
       [(not (and (number? lv) (number? rv))) MAYBE]        ; Type Mismatch
       [(and (string=? op "/") (zero? rv)) MAYBE]            ; Division by Zero
       [(string=? op "+") (make-lit (+ lv rv))]
       [(string=? op "-") (make-lit (- lv rv))]
       [(string=? op "*") (make-lit (* lv rv))]
       [(string=? op "/") (make-lit (/ lv rv))])]

    ;; ---- String concatenation: "~" (Strings only) ----
    [(string=? op "~")
     (if (and (string? lv) (string? rv))
         (make-lit (string-append lv rv))
         MAYBE)]

    ;; ---- Relational: "==" "/=" "<" "<=" ">" ">="  (Numbers or Strings) ----
    [(member op '("==" "/=" "<" "<=" ">" ">="))
     (if (or (and (number? lv) (number? rv))
             (and (string? lv) (string? rv)))
         (make-lit (if (compare-vals op lv rv) 'yes 'no))
         MAYBE)]

    ;; ---- Logical: "and" "or"  (3VL symbols only) ----
    [(member op '("and" "or"))
     (if (and (bool-sym? lv) (bool-sym? rv))
         (make-lit (if (string=? op "and") (kleene-and lv rv) (kleene-or lv rv)))
         MAYBE)]

    [else (error "eval-expr: unknown operator" op)]))

;; ------------------------------------------------------------
;; Structural algebraic identities.
;; These are checked BEFORE evaluating sub-expressions, which is
;; why e.g. `(var "total") * (lit 0)` never touches the environment.
;; Returns the simplified AST node, or #f if no identity applies.
;; ------------------------------------------------------------

(define (try-identity op left right)
  (cond
    ;; Additive identity:  X + 0 = X   /   0 + X = X
    [(and (string=? op "+") (equal? right ZERO)) left]
    [(and (string=? op "+") (equal? left  ZERO)) right]

    ;; Subtractive identity: X - 0 = X
    [(and (string=? op "-") (equal? right ZERO)) left]
    ;; Subtractive identity: X - X = 0  (structural equality;
    ;; excludes plain literal-vs-literal, e.g. yes - yes should
    ;; go through normal type checking instead of this shortcut)
    [(and (string=? op "-")
          (equal? left right)
          (not (lit? left)))
     ZERO]
    ;; Distributive-ish constant folding: nV - mV = (n-m)V
    [(and (string=? op "-") (try-distribute left right)) => values]

    ;; Multiplicative identity: X * 1 = X  /  1 * X = X
    [(and (string=? op "*") (equal? right ONE)) left]
    [(and (string=? op "*") (equal? left  ONE)) right]
    ;; Multiplicative zero: X * 0 = 0  /  0 * X = 0
    [(and (string=? op "*") (equal? right ZERO)) ZERO]
    [(and (string=? op "*") (equal? left  ZERO)) ZERO]

    [else #f]))

;; try-distribute : looks for (n * V) - (m * V)  =>  (n - m) * V
(define (try-distribute left right)
  (match (list left right)
    [(list (list 'binary-op "*" (list 'lit n1) v1)
           (list 'binary-op "*" (list 'lit n2) v2))
     #:when (and (number? n1) (number? n2) (equal? v1 v2))
     (list 'binary-op "*" (make-lit (- n1 n2)) v1)]
    [_ #f]))

;; ------------------------------------------------------------
;; Evaluating a binary-op node
;; ------------------------------------------------------------

(define (eval-binary op left right env)
  (define shortcut (try-identity op left right))
  (if shortcut
      shortcut
      ;; No structural identity applies: fully evaluate both
      ;; operands (post-order), then apply the operator.
      (let* ([le (eval-expr left env)]
             [re (eval-expr right env)])
        (apply-op op le re))))

;; ------------------------------------------------------------
;; One rewrite step
;; ------------------------------------------------------------

(define (eval-step ast env)
  (match ast
    [`(lit ,val) ast]
    [`(var ,id)  (env-lookup env id)]
    [`(not ,e)
     (define ev (eval-expr e env))
     (make-lit (if (and (lit? ev) (bool-sym? (lit-val ev)))
                   (kleene-not (lit-val ev))
                   'maybe))]
    [`(binary-op ,op ,left ,right)
     (eval-binary op left right env)]
    [_ (error "eval-expr: Invalid AST node structure" ast)]))

;; ------------------------------------------------------------
;; eval-expr : AST env -> AST
;; The main total, functional evaluator. Repeatedly rewrites the
;; expression until a fixed point is reached (the result is
;; identical to what was passed in).
;; ------------------------------------------------------------

(define (eval-expr ast env)
  (define result (eval-step ast env))
  (if (equal? result ast)
      result
      (eval-expr result env)))

;; ============================================================
;; Below: test suite (run with 'raco test expression-evaluator.rkt')
;; Wrapped in a `test` submodule for Program 2 so that requiring
;; this file does not run the tests.
;; ============================================================

(module+ test

(define pass-count 0)
(define fail-count 0)

;; run-test : string AST env AST -> void
;; Evaluates expr, compares to expected, prints a pass/fail line.
(define (run-test label expr env expected)
  (define actual (eval-expr expr env))
  (cond
    [(equal? actual expected)
     (set! pass-count (add1 pass-count))
     (printf "[PASS] ~a\n       expr: ~a\n       => ~a\n\n" label expr actual)]
    [else
     (set! fail-count (add1 fail-count))
     (printf "[FAIL] ~a\n       expr: ~a\n       expected ~a but got ~a\n\n"
             label expr expected actual)]))

(printf "===================================================\n")
(printf " CS 441 Program 1 - Expression Evaluator Test Suite\n")
(printf "===================================================\n\n")

;; --- Identity tests -------------------------------------------------

(run-test "x + 0, x bound"
          '(binary-op "+" (var "x") (lit 0)) #hash(("x" . 42))
          '(lit 42))

(run-test "x + 0, x unbound"
          '(binary-op "+" (var "x") (lit 0)) #hash()
          '(lit maybe))

(run-test "y - 0, y bound"
          '(binary-op "-" (var "y") (lit 0)) #hash(("y" . -15.5))
          '(lit -15.5))

(run-test "(10/0) - 0 : div by zero propagates"
          '(binary-op "-" (binary-op "/" (lit 10) (lit 0)) (lit 0)) #hash()
          '(lit maybe))

(run-test "z - z : identity, hash never checked"
          '(binary-op "-" (var "z") (var "z")) #hash(("z" . 99))
          '(lit 0))

(run-test "yes - yes : incompatible types (bools don't subtract)"
          '(binary-op "-" (lit yes) (lit yes)) #hash()
          '(lit maybe))

(run-test "score * 1, score bound"
          '(binary-op "*" (var "score") (lit 1)) #hash(("score" . 88.7))
          '(lit 88.7))

(run-test "maybe * 1 : incompatible types"
          '(binary-op "*" (lit maybe) (lit 1)) #hash()
          '(lit maybe))

(run-test "total * 0 : identity, hash never checked"
          '(binary-op "*" (var "total") (lit 0)) #hash(("total" . 500))
          '(lit 0))

(run-test "6A - 3A -> 3A -> 30, A bound"
          '(binary-op "-"
                      (binary-op "*" (lit 6) (var "A"))
                      (binary-op "*" (lit 3) (var "A")))
          #hash(("A" . 10))
          '(lit 30))

(run-test "6A - 3A -> 3A -> maybe, A unbound"
          '(binary-op "-"
                      (binary-op "*" (lit 6) (var "A"))
                      (binary-op "*" (lit 3) (var "A")))
          #hash()
          '(lit maybe))

;; --- Boolean / 3VL tests ---------------------------------------------

(run-test "yes and no"
          '(binary-op "and" (lit yes) (lit no)) #hash()
          '(lit no))

(run-test "yes or no"
          '(binary-op "or" (lit yes) (lit no)) #hash()
          '(lit yes))

(run-test "not no"
          '(not (lit no)) #hash()
          '(lit yes))

(run-test "no and maybe"
          '(binary-op "and" (lit no) (lit maybe)) #hash()
          '(lit no))

(run-test "yes or maybe"
          '(binary-op "or" (lit yes) (lit maybe)) #hash()
          '(lit yes))

(run-test "maybe and yes"
          '(binary-op "and" (lit maybe) (lit yes)) #hash()
          '(lit maybe))

(run-test "unbound_flag and no"
          '(binary-op "and" (var "unbound_flag") (lit no)) #hash()
          '(lit no))

(run-test "(5 + \"hello\") or yes"
          '(binary-op "or"
                      (binary-op "+" (lit 5) (lit "hello"))
                      (lit yes))
          #hash()
          '(lit yes))

(run-test "not (10 / 0)"
          '(not (binary-op "/" (lit 10) (lit 0))) #hash()
          '(lit maybe))

(run-test "x < 100, x = 50"
          '(binary-op "<" (var "x") (lit 100)) #hash(("x" . 50))
          '(lit yes))

(run-test "50 == \"fifty\" : invalid type comparison"
          '(binary-op "==" (lit 50) (lit "fifty")) #hash()
          '(lit maybe))

(run-test "(y > 10) or yes, y unbound"
          '(binary-op "or"
                      (binary-op ">" (var "y") (lit 10))
                      (lit yes))
          #hash()
          '(lit yes))

;; --- Additional tests from the raw AST snippets in the test file -----

(run-test "(20 / (8 - 4)) + 5 = 10"
          '(binary-op "+"
                      (binary-op "/" (lit 20) (binary-op "-" (lit 8) (lit 4)))
                      (lit 5))
          #hash()
          '(lit 10))

(run-test "X + Y, X unbound, Y bound -> maybe"
          '(binary-op "+" (var "X") (var "Y")) #hash(("Y" . 10))
          '(lit maybe))

(run-test "string concatenation, nested ~"
          '(binary-op "~" (lit "this ") (binary-op "~" (lit "and ") (lit "that")))
          #hash()
          '(lit "this and that"))

(run-test "\"number \" ~ 5 : incompatible types"
          '(binary-op "~" (lit "number ") (lit 5)) #hash()
          '(lit maybe))

(run-test "\"number \" + 5 : incompatible types"
          '(binary-op "+" (lit "number ") (lit 5)) #hash()
          '(lit maybe))

;; --- Extra sanity tests (not in provided file, but good coverage) ----

(run-test "nested boundary check: (score >= 75.0) and not flag"
          '(binary-op "and"
                      (binary-op ">=" (var "score") (lit 75.0))
                      (not (var "flag")))
          #hash(("score" . 80.0) ("flag" . no))
          '(lit yes))

(run-test "deep fixed point: (* 1 (+ x 0)), x bound"
          '(binary-op "*" (lit 1) (binary-op "+" (var "x") (lit 0)))
          #hash(("x" . 7))
          '(lit 7))

(run-test "string relational: \"apple\" < \"banana\""
          '(binary-op "<" (lit "apple") (lit "banana")) #hash()
          '(lit yes))

(run-test "not on non-boolean is a type mismatch"
          '(not (lit 5)) #hash()
          '(lit maybe))

;; --- Program 3: environments are lists of frames ---------------------

(run-test "frame list: innermost frame shadows the global X"
          '(var "X") (list (hash "X" "hello") (hash "X" 3))
          '(lit "hello"))

(run-test "frame list: falls through to the global frame"
          '(binary-op "+" (var "X") (var "Y")) (list (hash "Y" 1) (hash "X" 3))
          '(lit 4))

(run-test "frame list: unbound in every frame -> maybe"
          '(var "Z") (list (hash "X" 1) (hash "Y" 2))
          '(lit maybe))

(run-test "numeric equality across int and real: 5 == 5.0"
          '(binary-op "==" (lit 5) (lit 5.0)) #hash()
          '(lit yes))

(printf "===================================================\n")
(printf "Results: ~a passed, ~a failed (of ~a)\n" pass-count fail-count (+ pass-count fail-count))
(printf "===================================================\n"))
