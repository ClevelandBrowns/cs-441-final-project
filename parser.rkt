#lang racket

;; ====================================================================
;; CS 441 - Program 3: Front End (lexer + recursive descent parser)
;; --------------------------------------------------------------------
;; This is the Program 2 scanner and parser. For Program 3 the small
;; statement runner that used to live at the bottom of this file was
;; removed: execution now belongs to interpreter.rkt, so this module
;; only turns source text into an AST and never runs anything.
;;
;;   source text --tokenize--> tokens --parse--> AST
;;                                                |
;;                     interpreter.rkt (interpret-stmt) runs statements,
;;                     expression-evaluator.rkt (eval-expr) runs expressions
;;
;; Pipeline pieces, in file order:
;;   1. Tokens and syntax errors      (tok, syntax-err, report-syntax-error)
;;   2. The scanner                   (tokenize, skip-comment)
;;   3. Token patterns for `match`    (kw, ident, punct, end-of-file)
;;   4. The recursive descent parser  (one function per BNF non-terminal)
;;   5. Public parse API              (parse, parse-file, parse-expression-string)
;;   6. Test suite                    (module+ test; run `raco test parser.rkt`)
;;
;; HOW CONTEXT-SENSITIVE KEYWORDS ARE HANDLED: "Parser-Level Demotion"
;; ---------------------------------------------------------------------
;; Keywords are NOT reserved words. The scanner never decides whether a
;; word is a keyword; every word (decl, match, until, x, ...) becomes a
;; plain 'word token. The parser decides, using `match` with one or two
;; tokens of lookahead, whether a word is acting as a keyword *in the
;; place it appears*.  For example:
;;
;;   statement position:  choose [ ...      -> conditional ("choose" + "[")
;;                        choose => x       -> assignment to/from variable
;;   after "]" of choose: match             -> required keyword
;;   anywhere else:       match             -> ordinary identifier
;;
;; Each rule is documented where it is implemented.
;;
;; AST SHAPES (expression nodes are exactly the Program 1 shapes)
;; ---------------------------------------------------------------------
;;   (program NAME BLOCK)
;;   (block (DECL ...) (STMT ...))
;;   DECL ::= (decl (NAME ...) TYPE)
;;          | (routine NAME ((param NAME TYPE) ...) TYPE BLOCK)
;;   TYPE ::= int | real | bool | string
;;   STMT ::= (assign NAME EXPR)
;;          | (assign NAME (invoke NAME (EXPR ...)))   ; invoke f(..) => x
;;          | (invoke NAME (EXPR ...))
;;          | (choose EXPR (STMT ...) (STMT ...))      ; match / otherwise
;;          | (loop-until EXPR (STMT ...))
;;          | (yield EXPR)
;;   EXPR ::= (lit VALUE) | (var NAME) | (not EXPR)
;;          | (binary-op OP EXPR EXPR)                  ; OP is a string
;;
;; Literal values: integers are exact, reals are flonums, strings are
;; Racket strings, and the 3-valued booleans are the symbols
;; 'yes 'no 'maybe -- exactly what eval-expr expects.
;; ====================================================================

(provide tokenize
         parse parse-or-raise parse-file parse-expression-string
         (struct-out tok)
         (struct-out syntax-err))

;; ====================================================================
;; 1. TOKENS AND SYNTAX ERRORS
;; ====================================================================

;; A token. kind is one of 'word 'int 'real 'string 'punct 'eof.
;; text is the token's spelling (for strings: the text between the
;; backticks). line is the 1-based source line. idx is the token's
;; position in the token stream, used to find the previous token when
;; reporting a missing ';'.
(struct tok (kind text line idx) #:transparent)

;; syntax-err : the exception raised for every syntax error (scanner or
;; parser). It is an exn:fail, so its message is the printable
;; "Syntax error on line N: ..." statement; it also carries the line.
(struct syntax-err exn:fail (line) #:transparent)

;; report-syntax-error : (or tok natural) format-string any ... -> (never returns)
;; Raises a `syntax-err` exception reporting the line of the given
;; token (or the given line number).
(define (report-syntax-error where fmt . args)
  (define line (if (tok? where) (tok-line where) where))
  (raise (syntax-err (format "Syntax error on line ~a: ~a" line (apply format fmt args))
                     (current-continuation-marks)
                     line)))

;; describe : tok -> string
;; A human-readable rendering of a token for error messages.
(define (describe t)
  (match t
    [(tok 'eof _ _ _)    "end of file"]
    [(tok 'string s _ _) (format "string `~a`" s)]
    [(tok _ text _ _)    (format "'~a'" text)]))

;; ====================================================================
;; 2. THE SCANNER
;; ====================================================================
;; tokenize : string -> (listof tok)
;; Walks the source as a list of characters, using `match` to recognise
;; each lexeme. Every word becomes a 'word token (no reserved words --
;; see "Parser-Level Demotion" above). Comments are discarded here, so
;; the parser never sees them. The list always ends with an 'eof token.

;; Operators/punctuation. Two-character ones are tried first
;; (longest match), so "<=" is never scanned as "<" "=".
(define two-char-operators '("=>" "==" "/=" "<=" ">="))
(define one-char-operators (string->list "+-*/~<>(){}[],;:"))

(define (digit? c) (and (char<=? #\0 c) (char<=? c #\9)))
(define (identifier-char? c) (or (char-alphabetic? c) (digit? c) (char=? c #\_)))
(define (one-char-operator? c) (memv c one-char-operators))

;; skip-comment : (listof char) -> (listof char)
;; Called just after a "--" has been consumed; discards the rest of the
;; comment up to (but not including) the newline, so line counting
;; stays correct.
(define (skip-comment chars)
  (dropf chars (λ (c) (not (char=? c #\newline)))))

(define (tokenize source)
  (let scan ([chars (string->list source)] [line 1] [n 0] [tokens '()])
    ;; emit : add one token and keep scanning after it
    (define (emit kind text rest)
      (scan rest line (add1 n) (cons (tok kind text line n) tokens)))
    (match chars
      ['() (reverse (cons (tok 'eof "" line n) tokens))]

      [(cons #\newline rest)            (scan rest (add1 line) n tokens)]
      [(cons (? char-whitespace?) rest) (scan rest line n tokens)]  ; incl. \r and \t

      ;; -- comment to end of line
      [(list* #\- #\- rest) (scan (skip-comment rest) line n tokens)]

      ;; `string literal` -- may not span lines
      [(cons #\` rest)
       (define-values (body after)
         (splitf-at rest (λ (c) (not (memv c '(#\` #\newline))))))
       (match after
         [(cons #\` rest) (emit 'string (list->string body) rest)]
         [_ (report-syntax-error line "unterminated string literal (missing closing `)")])]

      ;; identifier or (soft) keyword: <letter> <alphanumeric_list>
      [(cons (? char-alphabetic?) _)
       (define-values (word rest) (splitf-at chars identifier-char?))
       (emit 'word (list->string word) rest)]

      ;; int_literal or real_literal (a real needs digits on both sides of ".")
      [(cons (? digit?) _)
       (define-values (whole rest) (splitf-at chars digit?))
       (match rest
         [(list* #\. (? digit?) _)
          (define-values (fraction rest*) (splitf-at (cdr rest) digit?))
          (emit 'real (string-append (list->string whole) "." (list->string fraction)) rest*)]
         [_ (emit 'int (list->string whole) rest)])]

      ;; operators and punctuation
      [(list* a b rest)
       #:when (member (string a b) two-char-operators)
       (emit 'punct (string a b) rest)]
      [(cons (? one-char-operator? c) rest) (emit 'punct (string c) rest)]

      [(cons c _) (report-syntax-error line "unexpected character '~a'" c)])))

;; ====================================================================
;; 3. TOKEN PATTERNS FOR `match`
;; ====================================================================
;; These match-expanders let the parser's patterns read like the BNF:
;;   (list* (kw "loop") (kw "until") rest)   ;  "loop" "until" ...
;;
;; (kw "text")     a word spelled exactly "text", acting as a keyword
;; (ident pat)     any word, acting as an identifier
;; (punct pat)     an operator/punctuation token
;; (end-of-file)   the final 'eof token
;; kw and ident match the same tokens -- the name records which role the
;; word is playing at that point in the grammar.

(define-match-expander kw
  (syntax-rules () [(_ text) (tok 'word text _ _)]))
(define-match-expander ident
  (syntax-rules () [(_ name) (tok 'word name _ _)]))
(define-match-expander punct
  (syntax-rules () [(_ text) (tok 'punct text _ _)]))
(define-match-expander end-of-file
  (syntax-rules () [(_) (tok 'eof _ _ _)]))

;; ====================================================================
;; 4. THE RECURSIVE DESCENT PARSER
;; ====================================================================
;; Every parse-<non-terminal> function takes the remaining token list
;; and returns two values: the AST it built, and the tokens left over.
;; Because the token list is immutable, "lookahead" is just a deeper
;; `match` pattern -- nothing is ever consumed by peeking.

;; The whole token stream as a vector, so an error can look up the
;; token *before* the offending one (see expect-semicolon).
(define current-tokens (make-parameter (vector)))

(define (previous-token t)
  (define i (tok-idx t))
  (and (> i 0) (vector-ref (current-tokens) (sub1 i))))

;; ---- expect helpers: consume one required token or report an error ----

(define (expect-punct tokens text context)
  (match tokens
    [(cons (punct (== text)) rest) rest]
    [(cons t _) (report-syntax-error t "expected '~a' ~a, but found ~a" text context (describe t))]))

(define (expect-keyword tokens text context)
  (match tokens
    [(cons (kw (== text)) rest) rest]
    [(cons t _) (report-syntax-error t "expected keyword '~a' ~a, but found ~a" text context (describe t))]))

(define (expect-identifier tokens context)
  (match tokens
    [(cons (ident name) rest) (values name rest)]
    [(cons t _) (report-syntax-error t "expected an identifier ~a, but found ~a" context (describe t))]))

;; A missing ';' is reported on the line of the token it should have
;; followed (the end of the statement/declaration), not on the line of
;; whatever token happens to come next -- that is where the programmer
;; needs to look.
(define (expect-semicolon tokens context)
  (match tokens
    [(cons (punct ";") rest) rest]
    [(cons t _)
     (report-syntax-error (or (previous-token t) t)
                "missing ';' ~a (found ~a on line ~a instead)"
                context (describe t) (tok-line t))]))

;; ---- <program> ::= "program" <identifier> "{" <declaration_list> <statement_list> "}"
;; "program" is a keyword only as the first meaningful token of the file:
;; this is the only place the parser ever looks for it. Everywhere else
;; it is an ordinary identifier.
(define (parse-program tokens)
  (match tokens
    [(list* (kw "program") (ident name) (punct "{") rest)
     (let*-values ([(body rest) (parse-block-body rest)]
                   [(rest) (expect-punct rest "}" "to close the program body")])
       (values `(program ,name ,body) rest))]
    [(list* (kw "program") (ident _) t _)
     (report-syntax-error t "expected '{' after the program name, but found ~a" (describe t))]
    [(list* (kw "program") t _)
     (report-syntax-error t "expected a program name after 'program', but found ~a" (describe t))]
    [(cons t _)
     (report-syntax-error t "a program must begin with the keyword 'program', but found ~a" (describe t))]))

;; The inside of a "{ ... }" that may declare things:
;;   <declaration_list> <statement_list>   ==>   (block DECLS STMTS)
(define (parse-block-body tokens)
  (let*-values ([(decls rest) (parse-declaration-list tokens)]
                [(stmts rest) (parse-statement-list rest)])
    (values `(block ,decls ,stmts) rest)))

;; ---- <declaration_list> ::= <var_decl_list> <proc_decl_list>
(define (parse-declaration-list tokens)
  (let*-values ([(vars rest) (parse-var-decl-list tokens)]
                [(procs rest) (parse-proc-decl-list rest)])
    (values (append vars procs) rest)))

;; ---- <var_decl_list> ::= <var_declaration> <var_decl_list> | ""
;; CONTEXT RULE: "decl" is a keyword only at the start of a declaration,
;; i.e. when it is followed by the identifier being declared. (A word
;; "decl" followed by anything else cannot start a declaration, so the
;; declaration list ends and the word is left for the statement parser,
;; where it is an ordinary variable: `decl + 1 => decl;`.)
;; `decl decl as int;` is therefore fine: keyword, then identifier.
(define (parse-var-decl-list tokens)
  (match tokens
    [(list* (kw "decl") (ident _) _)
     (let*-values ([(decl rest) (parse-var-declaration tokens)]
                   [(decls rest) (parse-var-decl-list rest)])
       (values (cons decl decls) rest))]
    [_ (values '() tokens)]))

;; ---- <var_declaration> ::= "decl" <identifier_list> "as" <type> ";"
(define (parse-var-declaration tokens)
  (match tokens
    [(cons (kw "decl") rest)
     (let*-values ([(names rest) (parse-identifier-list rest)]
                   [(rest) (expect-keyword rest "as" "after the declared names")]
                   [(type rest) (parse-type rest)]
                   [(rest) (expect-semicolon rest "after declaration")])
       (values `(decl ,names ,type) rest))]))

;; ---- <identifier_list> ::= <identifier> | <identifier> "," <identifier_list>
;; Any word may be declared, keywords included: `decl until, do as int;`
;; and even `decl as as int;` (the first "as" is the variable).
(define (parse-identifier-list tokens)
  (match tokens
    [(list* (ident name) (punct ",") rest)
     (let-values ([(names rest) (parse-identifier-list rest)])
       (values (cons name names) rest))]
    [(cons (ident name) rest) (values (list name) rest)]
    [(cons t _) (report-syntax-error t "expected a variable name, but found ~a" (describe t))]))

;; ---- <type> ::= "int" | "real" | "bool" | "string"
;; The assignment text also calls the type "boolean"; both spellings
;; are accepted and normalised to 'bool.
(define (parse-type tokens)
  (match tokens
    [(cons (kw (and type (or "int" "real" "bool" "string"))) rest)
     (values (string->symbol type) rest)]
    [(cons (kw "boolean") rest) (values 'bool rest)]
    [(cons t _)
     (report-syntax-error t "expected a type (int, real, bool or string), but found ~a" (describe t))]))

;; ---- <proc_decl_list> ::= <proc_declaration> <proc_decl_list> | ""
;; "routine" starts a declaration only when followed by the routine's
;; name; a variable named routine could never be followed by a word.
(define (parse-proc-decl-list tokens)
  (match tokens
    [(list* (kw "routine") (ident _) _)
     (let*-values ([(proc rest) (parse-proc-declaration tokens)]
                   [(procs rest) (parse-proc-decl-list rest)])
       (values (cons proc procs) rest))]
    [_ (values '() tokens)]))

;; ---- <proc_declaration> ::= "routine" <identifier> <formal_params> "returns" <type>
;;                              "{" <declaration_list> <statement_list> "}"
;; CONTEXT RULE: "returns" is only looked for right after the ")" that
;; closes a routine's parameter list.
(define (parse-proc-declaration tokens)
  (match tokens
    [(list* (kw "routine") (ident name) rest)
     (let*-values ([(params rest) (parse-formal-params rest)]
                   [(rest) (expect-keyword rest "returns" "after the parameter list")]
                   [(type rest) (parse-type rest)]
                   [(rest) (expect-punct rest "{" (format "to begin the body of routine ~a" name))]
                   [(body rest) (parse-block-body rest)]
                   [(rest) (expect-punct rest "}" (format "to close the body of routine ~a" name))])
       (values `(routine ,name ,params ,type ,body) rest))]))

;; ---- <formal_params> ::= "(" <param_list> ")" | "()"
(define (parse-formal-params tokens)
  (match tokens
    [(list* (punct "(") (punct ")") rest) (values '() rest)]
    [(cons (punct "(") rest)
     (let*-values ([(params rest) (parse-param-list rest)]
                   [(rest) (expect-punct rest ")" "to close the parameter list")])
       (values params rest))]
    [(cons t _) (report-syntax-error t "expected '(' to begin the parameter list, but found ~a" (describe t))]))

;; ---- <param_list> ::= <param> | <param> "," <param_list>
(define (parse-param-list tokens)
  (let-values ([(param rest) (parse-param tokens)])
    (match rest
      [(cons (punct ",") rest)
       (let-values ([(params rest) (parse-param-list rest)])
         (values (cons param params) rest))]
      [_ (values (list param) rest)])))

;; ---- <param> ::= <identifier> ":" <type>
(define (parse-param tokens)
  (let*-values ([(name rest) (expect-identifier tokens "for a parameter name")]
                [(rest) (expect-punct rest ":" (format "after parameter ~a" name))]
                [(type rest) (parse-type rest)])
    (values `(param ,name ,type) rest)))

;; ---- <statement_list> ::= <statement> ";" <statement_list> | <statement> ";"
;; Statements are read until the "}" that closes the enclosing block
;; (the caller consumes that "}"). Empty statements are dropped from
;; the AST.
(define (parse-statement-list tokens)
  (match tokens
    [(cons (or (punct "}") (end-of-file)) _) (values '() tokens)]
    [_
     (let*-values ([(stmt rest) (parse-statement tokens)]
                   [(rest) (expect-semicolon rest "after statement")]
                   [(stmts rest) (parse-statement-list rest)])
       (values (if (equal? stmt '(empty)) stmts (cons stmt stmts)) rest))]))

;; ---- <statement> ::= <assignment_stmt> | <conditional_stmt> | <loop_stmt>
;;                    | <call_stmt> | <return_stmt> | <empty_stmt>
;; This is where most keyword/identifier decisions are made. A word is
;; treated as a statement keyword only when the token after it is one
;; that could legally follow the keyword; otherwise the statement is an
;; assignment and the word is a variable. Each check is unambiguous,
;; because a variable could never be followed by that token:
;;   choose  + "["          ("[" never appears in an expression)
;;   loop    + "until"      (two adjacent words never form an expression)
;;   invoke  + identifier   (same reason)
;;   yield   + start of an expression  (`yield + 1 => yield;` is an
;;             assignment to a variable named yield)
(define (parse-statement tokens)
  (match tokens
    [(cons (punct ";") _)                       (values '(empty) tokens)]
    [(list* (kw "choose") (punct "[") rest)     (parse-conditional rest)]
    [(list* (kw "loop") (kw "until") rest)      (parse-loop rest)]
    [(list* (kw "invoke") (ident _) _)          (parse-call tokens)]
    [(list* (kw "yield") (? factor-start?) _)   (parse-return tokens)]
    [_                                          (parse-assignment tokens)]))

;; ---- <assignment_stmt> ::= <expression> "=>" <identifier>
(define (parse-assignment tokens)
  (let-values ([(expr rest) (parse-expression tokens)])
    (match rest
      [(list* (punct "=>") (ident target) rest) (values `(assign ,target ,expr) rest)]
      [(list* (punct "=>") t _)
       (report-syntax-error t "expected a variable name after '=>', but found ~a" (describe t))]
      [(cons t _)
       (report-syntax-error t "expected '=>' to complete an assignment, but found ~a" (describe t))])))

;; ---- <conditional_stmt> ::= "choose" "[" <expression> "]" "match" "{" <statement_list> "}"
;;                            [ "otherwise" "{" <statement_list> "}" ]
;; Called with the tokens after "choose" "[".
;; CONTEXT RULE: "match" is a keyword only right after the "]" that
;; closes a choose condition -- the expect-keyword below is the only
;; place it is ever treated as one. "otherwise" is likewise only a
;; keyword right after the "}" of the match block.
(define (parse-conditional tokens)
  (let*-values ([(test rest) (parse-expression tokens)]
                [(rest) (expect-punct rest "]" "to close the choose condition")]
                [(rest) (expect-keyword rest "match" "after the choose condition")]
                [(rest) (expect-punct rest "{" "to begin the match block")]
                [(then rest) (parse-statement-list rest)]
                [(rest) (expect-punct rest "}" "to close the match block")])
    (match rest
      [(list* (kw "otherwise") (punct "{") rest)
       (let*-values ([(otherwise rest) (parse-statement-list rest)]
                     [(rest) (expect-punct rest "}" "to close the otherwise block")])
         (values `(choose ,test ,then ,otherwise) rest))]
      [_ (values `(choose ,test ,then ()) rest)])))

;; ---- <loop_stmt> ::= "loop" "until" "[" <expression> "]" "do" "{" <statement_list> "}"
;; Called with the tokens after "loop" "until" (so "until" was a keyword
;; only because it immediately followed "loop").
;; CONTEXT RULE: "do" is a keyword only right after the "]" that closes
;; the loop condition.
(define (parse-loop tokens)
  (let*-values ([(rest) (expect-punct tokens "[" "after 'loop until'")]
                [(test rest) (parse-expression rest)]
                [(rest) (expect-punct rest "]" "to close the loop condition")]
                [(rest) (expect-keyword rest "do" "after the loop condition")]
                [(rest) (expect-punct rest "{" "to begin the loop body")]
                [(body rest) (parse-statement-list rest)]
                [(rest) (expect-punct rest "}" "to close the loop body")])
    (values `(loop-until ,test ,body) rest)))

;; ---- <call_stmt> ::= "invoke" <identifier> <actual_params> [ "=>" <identifier> ]
;; The grammar's call_stmt has no "=>", but the sample programs write
;; `invoke calculateBonus(score, x) => score;` to store the routine's
;; yielded value, so the optional "=> target" is supported. That form
;; becomes (assign target (invoke name args)).
(define (parse-call tokens)
  (match tokens
    [(list* (kw "invoke") (ident name) rest)
     (let-values ([(args rest) (parse-actual-params rest)])
       (match rest
         [(list* (punct "=>") (ident target) rest)
          (values `(assign ,target (invoke ,name ,args)) rest)]
         [(list* (punct "=>") t _)
          (report-syntax-error t "expected a variable name after '=>', but found ~a" (describe t))]
         [_ (values `(invoke ,name ,args) rest)]))]))

;; ---- <actual_params> ::= "(" <expression_list> ")" | "()"
(define (parse-actual-params tokens)
  (match tokens
    [(list* (punct "(") (punct ")") rest) (values '() rest)]
    [(cons (punct "(") rest)
     (let*-values ([(args rest) (parse-expression-list rest)]
                   [(rest) (expect-punct rest ")" "to close the argument list")])
       (values args rest))]
    [(cons t _) (report-syntax-error t "expected '(' to begin the argument list, but found ~a" (describe t))]))

;; ---- <expression_list> ::= <expression> | <expression> "," <expression_list>
(define (parse-expression-list tokens)
  (let-values ([(expr rest) (parse-expression tokens)])
    (match rest
      [(cons (punct ",") rest)
       (let-values ([(exprs rest) (parse-expression-list rest)])
         (values (cons expr exprs) rest))]
      [_ (values (list expr) rest)])))

;; ---- <return_stmt> ::= "yield" <expression>
(define (parse-return tokens)
  (match tokens
    [(cons (kw "yield") rest)
     (let-values ([(expr rest) (parse-expression rest)])
       (values `(yield ,expr) rest))]))

;; --------------------------------------------------------------------
;; Expressions
;; --------------------------------------------------------------------
;; Precedence comes from the grammar's layering, loosest to tightest:
;;   <expression>   relational   ==  /=  <  <=  >  >=   (non-associative)
;;   <simple_expr>  additive     +  -  or  ~
;;   <term>         multiplicative  *  /  and
;;   <factor>       literals, variables, ( ... ), not
;;
;; ASSOCIATIVITY: the BNF is written right-recursively
;; (<term> <addop> <simple_expr>), which taken literally would parse
;; 10 - 4 - 3 as 10 - (4 - 3) = 9. Arithmetic must be LEFT-associative
;; ((10 - 4) - 3 = 3), so <simple_expr> and <term> are parsed as
;; "operand { operator operand }" and folded to the left. The same
;; language is recognised; only the tree shape differs.

;; ---- <relop> / <addop> / <mulop> : token predicates
;; Operators that are words ("or", "and") are only operators in operator
;; position; in operand position they are identifiers.
(define (relop? t) (match t [(punct (or "==" "/=" "<" "<=" ">" ">=")) #t] [_ #f]))
(define (addop? t) (match t [(or (punct (or "+" "-" "~")) (kw "or")) #t] [_ #f]))
(define (mulop? t) (match t [(or (punct (or "*" "/")) (kw "and")) #t] [_ #f]))

;; factor-start? : tok -> boolean
;; Could this token begin a <factor>? Used for the "yield" and "not"
;; keyword decisions.
(define (factor-start? t)
  (match t
    [(tok (or 'int 'real 'string) _ _ _) #t]
    [(punct "(") #t]
    [(tok 'word w _ _) (not (member w '("and" "or")))]
    [_ #f]))

;; ---- <expression> ::= <simple_expr> | <simple_expr> <relop> <simple_expr>
(define (parse-expression tokens)
  (let-values ([(left rest) (parse-simple-expr tokens)])
    (match rest
      [(cons (? relop? op) rest)
       (let-values ([(right rest) (parse-simple-expr rest)])
         (values `(binary-op ,(tok-text op) ,left ,right) rest))]
      [_ (values left rest)])))

;; parse-left-associative : (tokens -> AST tokens) (tok -> boolean) tokens -> AST tokens
;; Parses  operand { operator operand }  and builds a left-leaning tree.
(define (parse-left-associative parse-operand operator? tokens)
  (let-values ([(first rest) (parse-operand tokens)])
    (let fold-left ([left first] [tokens rest])
      (match tokens
        [(cons (? operator? op) rest)
         (let-values ([(right rest) (parse-operand rest)])
           (fold-left `(binary-op ,(tok-text op) ,left ,right) rest))]
        [_ (values left tokens)]))))

;; ---- <simple_expr> ::= <term> | <term> <addop> <simple_expr>
(define (parse-simple-expr tokens)
  (parse-left-associative parse-term addop? tokens))

;; ---- <term> ::= <factor> | <factor> <mulop> <term>
(define (parse-term tokens)
  (parse-left-associative parse-factor mulop? tokens))

;; ---- <factor> ::= <identifier> | <int_literal> | <real_literal> | <bool_literal>
;;                 | <string_literal> | "(" <expression> ")" | "not" <factor>
;; "not" is the operator only when a factor follows it; `not => x;`
;; uses a variable named not.
;; yes / no / maybe are always the 3-valued boolean literals here.
(define (parse-factor tokens)
  (match tokens
    [(cons (tok 'int digits _ _) rest)   (values `(lit ,(string->number digits)) rest)]
    [(cons (tok 'real digits _ _) rest)  (values `(lit ,(exact->inexact (string->number digits))) rest)]
    [(cons (tok 'string text _ _) rest)  (values `(lit ,text) rest)]
    [(cons (kw (and truth (or "yes" "no" "maybe"))) rest)
     (values `(lit ,(string->symbol truth)) rest)]
    [(cons (punct "(") rest)
     (let*-values ([(expr rest) (parse-expression rest)]
                   [(rest) (expect-punct rest ")" "to close the parenthesised expression")])
       (values expr rest))]
    [(list* (kw "not") (? factor-start?) _)
     (let-values ([(operand rest) (parse-factor (cdr tokens))])
       (values `(not ,operand) rest))]
    [(cons (ident name) rest) (values `(var ,name) rest)]
    [(cons t _) (report-syntax-error t "expected an expression, but found ~a" (describe t))]))

;; ====================================================================
;; 5. PUBLIC PARSE API
;; ====================================================================

;; parse-or-raise : string -> AST      (raises `syntax-err` on a syntax error)
(define (parse-or-raise source)
  (define tokens (tokenize source))
  (parameterize ([current-tokens (list->vector tokens)])
    (let-values ([(ast rest) (parse-program tokens)])
      (match rest
        [(cons (end-of-file) _) ast]
        [(cons t _) (report-syntax-error t "unexpected ~a after the end of the program" (describe t))]))))

;; parse : string -> (or AST string)
;; Returns the program's AST, or -- on a syntax error -- the statement
;; "Syntax error on line N: <description>".
(define (parse source)
  (with-handlers ([syntax-err? exn-message])
    (parse-or-raise source)))

;; parse-file : path -> (or AST string)
(define (parse-file path)
  (parse (file->string path)))

;; parse-expression-string : string -> expression AST  (raises `syntax-err`)
;; Parses a lone <expression>; handy for feeding eval-expr directly.
(define (parse-expression-string source)
  (define tokens (tokenize source))
  (parameterize ([current-tokens (list->vector tokens)])
    (let-values ([(expr rest) (parse-expression tokens)])
      (match rest
        [(cons (end-of-file) _) expr]
        [(cons t _) (report-syntax-error t "unexpected ~a after the expression" (describe t))]))))

;; ====================================================================
;; 6. TEST SUITE   (run with:  raco test parser.rkt)
;; ====================================================================
;; Parsing only. Tests that RUN programs live in interpreter.rkt.
;; eval-expr is required here just to check that parsed expressions
;; have the shapes the expression engine expects.

(module+ test
  (require rackunit racket/runtime-path "expression-evaluator.rkt")

  (define-runtime-path test-dir "tests")
  (define (test-file n) (build-path test-dir (format "Testfile-~a.txt" n)))

  ;; syntax-error-line : (or AST string) -> (or natural #f)
  (define (syntax-error-line result)
    (match (and (string? result) (regexp-match #rx"^Syntax error on line ([0-9]+)" result))
      [(list _ line) (string->number line)]
      [_ #f]))

  ;; Wrap statements in a minimal program so snippets can be tested.
  (define (program-with body) (string-append "program T {\n" body "\n}"))
  (define (body-of ast) (match ast [`(program ,_ (block ,decls ,stmts)) (list decls stmts)]))

  ;; ------------------------------------------------------------------
  (test-case "scanner: words, numbers, strings, operators, comments, lines"
    (check-equal? (map (λ (t) (list (tok-kind t) (tok-text t) (tok-line t)))
                       (tokenize "decl x as real; -- a comment => ignored\n5.25 => x;\n`hi there` ~ y <= 10 /= 3"))
                  '((word "decl" 1) (word "x" 1) (word "as" 1) (word "real" 1) (punct ";" 1)
                    (real "5.25" 2) (punct "=>" 2) (word "x" 2) (punct ";" 2)
                    (string "hi there" 3) (punct "~" 3) (word "y" 3) (punct "<=" 3)
                    (int "10" 3) (punct "/=" 3) (int "3" 3)
                    (eof "" 3))))

  (test-case "scanner: comment at end of file with no newline"
    (check-equal? (map tok-kind (tokenize "x -- trailing")) '(word eof)))

  (test-case "scanner errors carry line numbers"
    (check-equal? (syntax-error-line (parse "program P {\n  decl x as int;\n  `oops => x;\n}")) 3)
    (check-equal? (syntax-error-line (parse "program P {\n decl x as int;\n 5 # x;\n}")) 3))

  ;; ------------------------------------------------------------------
  ;; The five provided test files
  (test-case "Testfile-1: sample program parses to the expected AST"
    (check-equal?
     (parse-file (test-file 1))
     '(program "CustomDemo"
        (block
         ((decl ("x" "y") int)
          (decl ("score") real)
          (decl ("msg") string)
          (routine "calculateBonus" ((param "base" real) (param "multiplier" int)) real
            (block ((decl ("temp") real))
                   ((assign "temp" (binary-op "*" (var "base") (var "multiplier")))
                    (yield (var "temp"))))))
         ((assign "x" (lit 10))
          (assign "score" (lit 5.5))
          (assign "msg" (lit "Player Score: "))
          (loop-until (binary-op ">" (var "x") (lit 0))
            ((assign "score" (invoke "calculateBonus" ((var "score") (var "x"))))
             (assign "x" (binary-op "-" (var "x") (lit 1)))))
          (choose (binary-op ">=" (var "score") (lit 100.0))
            ((assign "msg" (binary-op "~" (var "msg") (lit "Passed!"))))
            ((assign "msg" (lit "Failed!")))))))))

  (test-case "Testfile-2: keywords used as parameter and variable names"
    (match-define (list decls _) (body-of (parse-file (test-file 2))))
    (check-equal? (last decls)
                  '(routine "calculateBonus" ((param "choose" real) (param "results" int)) real
                     (block ((decl ("match") real))
                            ((assign "match" (binary-op "*" (var "choose") (var "results")))
                             (yield (var "match")))))))

  (test-case "Testfile-3: comparing an int with a string still parses"
    (match-define (list _ stmts) (body-of (parse-file (test-file 3))))
    (check-equal? (second (fourth stmts)) '(binary-op ">" (var "x") (lit "Hello"))))

  (test-case "Testfile-4: missing ';' after a declaration -> error on line 5"
    (define result (parse-file (test-file 4)))
    (check-equal? (syntax-error-line result) 5)
    (check-regexp-match #rx"missing ';'" result))

  (test-case "Testfile-5: unterminated string at end of file -> error on line 25"
    (define result (parse-file (test-file 5)))
    (check-equal? (syntax-error-line result) 25)
    (check-regexp-match #rx"unterminated string" result))

  ;; ------------------------------------------------------------------
  ;; Context rules from the assignment
  (test-case "decl: keyword at the start of a declaration, identifier elsewhere"
    (check-equal? (body-of (parse (program-with "decl decl as int; 5 => decl;")))
                  '(((decl ("decl") int)) ((assign "decl" (lit 5)))))
    (check-equal? (syntax-error-line (parse "program P {\n  decl decl as int;\n  decl = 5;\n}")) 3))

  (test-case "match: keyword only after the ']' of a choose condition"
    (check-equal? (body-of (parse (program-with
                                   "decl match as bool; yes => match;
                                    choose [match] match { no => match; };")))
                  '(((decl ("match") bool))
                    ((assign "match" (lit yes))
                     (choose (var "match") ((assign "match" (lit no))) ())))))

  (test-case "the assignment's test string"
    (check-equal? (second (body-of (parse (program-with
                                           "decl choose, match as bool;
                                            choose [choose == match] match { yes => choose; };"))))
                  '((choose (binary-op "==" (var "choose") (var "match"))
                            ((assign "choose" (lit yes)))
                            ()))))

  (test-case "until / do as variables, and as loop keywords"
    (define src (program-with "decl until, do as int; 10 => until; 20 => do;
                               loop until [until < do] do { until + 1 => until; };"))
    (check-equal? (last (second (body-of (parse src))))
                  '(loop-until (binary-op "<" (var "until") (var "do"))
                               ((assign "until" (binary-op "+" (var "until") (lit 1)))))))

  (test-case "returns: keyword only after a routine's parameter list"
    (define src (program-with "decl returns as string;
                               routine check() returns bool { yield yes; }
                               `yes` => returns;"))
    (check-equal? (body-of (parse src))
                  '(((decl ("returns") string)
                     (routine "check" () bool (block () ((yield (lit yes))))))
                    ((assign "returns" (lit "yes"))))))

  (test-case "program: keyword only as the first token of the file"
    (check-equal? (parse "-- leading comment\nprogram Demo2 {\n decl program as real;\n 2.5 => program;\n}")
                  '(program "Demo2" (block ((decl ("program") real))
                                           ((assign "program" (lit 2.5))))))
    (check-equal? (syntax-error-line (parse "\n\ndecl x as int;")) 3))

  (test-case "other statement keywords demote to identifiers when they must"
    (check-equal?
     (second (body-of (parse (program-with
                              "decl invoke, yield, loop, routine, not, otherwise as int;
                               invoke + 1 => invoke;
                               yield + 1 => yield;
                               loop => loop;
                               routine * 2 => routine;
                               not not => not;
                               otherwise => otherwise;"))))
     '((assign "invoke" (binary-op "+" (var "invoke") (lit 1)))
       (assign "yield" (binary-op "+" (var "yield") (lit 1)))
       (assign "loop" (var "loop"))
       (assign "routine" (binary-op "*" (var "routine") (lit 2)))
       (assign "not" (not (var "not")))
       (assign "otherwise" (var "otherwise")))))

  (test-case "type names and 'as' can be variables too"
    (check-equal? (first (body-of (parse (program-with "decl int, real, as as string; decl b as boolean;"))))
                  '((decl ("int" "real" "as") string) (decl ("b") bool))))

  ;; ------------------------------------------------------------------
  ;; Precedence and associativity
  (test-case "precedence: * binds tighter than +, relational loosest"
    (check-equal? (parse-expression-string "1 + 2 * 3")
                  '(binary-op "+" (lit 1) (binary-op "*" (lit 2) (lit 3))))
    (check-equal? (parse-expression-string "x + 1 > y * 2")
                  '(binary-op ">" (binary-op "+" (var "x") (lit 1))
                                  (binary-op "*" (var "y") (lit 2))))
    (check-equal? (parse-expression-string "a or b and c")
                  '(binary-op "or" (var "a") (binary-op "and" (var "b") (var "c"))))
    (check-equal? (parse-expression-string "not a and b")
                  '(binary-op "and" (not (var "a")) (var "b"))))

  (test-case "associativity: - and / are left-associative"
    (check-equal? (parse-expression-string "10 - 4 - 3")
                  '(binary-op "-" (binary-op "-" (lit 10) (lit 4)) (lit 3)))
    (check-equal? (eval-expr (parse-expression-string "10 - 4 - 3") (hash)) '(lit 3))
    (check-equal? (eval-expr (parse-expression-string "100 / 10 / 5") (hash)) '(lit 2)))

  (test-case "tandem with Program 1: parsed expressions evaluate"
    (check-equal? (eval-expr (parse-expression-string "(20 / (8 - 4)) + 5") (hash)) '(lit 10))
    (check-equal? (eval-expr (parse-expression-string "`this ` ~ `and ` ~ `that`") (hash))
                  '(lit "this and that"))
    (check-equal? (eval-expr (parse-expression-string "(score >= 75.0) and not flag")
                             (hash "score" 80.0 "flag" 'no))
                  '(lit yes))
    (check-equal? (eval-expr (parse-expression-string "maybe or no") (hash)) '(lit maybe))
    (check-equal? (eval-expr (parse-expression-string "`Abc` == `abc`") (hash)) '(lit no)))

  ;; ------------------------------------------------------------------
  ;; Syntax errors
  (test-case "syntax errors report the right line"
    (define (line-of src) (syntax-error-line (parse src)))
    ;; missing 'match'
    (check-equal? (line-of "program P {\n decl x as bool;\n choose [x] {\n yes => x; };\n}") 3)
    ;; missing 'do'
    (check-equal? (line-of "program P {\n decl x as int;\n loop until [x > 3]\n { x + 1 => x; };\n}") 4)
    ;; missing 'returns'
    (check-equal? (line-of "program P {\n routine f()\n int { yield 1; }\n}") 3)
    ;; missing ';' after a statement is reported where the statement ends
    (check-equal? (line-of "program P {\n decl x as int;\n 1 => x\n 2 => x;\n}") 3)
    ;; missing closing '}'
    (check-equal? (line-of "program P {\n decl x as int;\n 1 => x;\n") 4)
    ;; something after the program
    (check-equal? (line-of "program P {\n 1 => x;\n}\nextra") 4)
    ;; bad expression
    (check-equal? (line-of "program P {\n decl x as int;\n 1 + * 2 => x;\n}") 3)
    ;; relational operators do not chain
    (check-equal? (line-of "program P {\n decl x as bool;\n 1 < 2 < 3 => x;\n}") 3)
    ;; an invalid type
    (check-equal? (line-of "program P {\n decl x as float;\n}") 2))

  (test-case "the parser returns the statement rather than raising"
    (check-equal? (parse "program") "Syntax error on line 1: expected a program name after 'program', but found end of file")))
