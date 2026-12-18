#lang typed/racket/base

;; microKanren, with streams replaced by amb.
;;
;; Source: https://github.com/jasonhemann/microKanren -- microKanren.scm
;; (the core) and miniKanren-wrappers.scm (the user-level forms), from
;; Jason Hemann and Daniel P. Friedman, "μKanren: A Minimal Functional
;; Core for Relational Programming", Scheme Workshop 2013.
;; Copyright (C) 2013 Jason Hemann and Daniel P. Friedman.  MIT License;
;; see NOTICE for the full text and for the changes made here.
;;
;; This follows the Typed Racket rewrite typed/microKanren of the
;; miniKanren-typed package, except that a goal returns one state
;; instead of a stream of states: it chooses among its answers with
;; amb, and fails with amb-fail.  The stream operations (unit, mzero,
;; mplus, bind, pull) are therefore gone.

(require (for-syntax racket/base syntax/parse)
         typed/amb
         "../../private/search.rkt")
(provide (except-out (all-defined-out) make-relation predicate->relation resolved-ground?))


;;; Terms, substitutions, and states

(define-type Literal (∪ Boolean Number Char Bytes String Keyword Null Symbol))
(define-type Term (∪ Literal Var (Pair Term Term)))
(define-type Substitution (Listof (Pair Var Term)))
;; A state is a substitution and the counter for the next fresh variable.
(define-type State (Pair Substitution Natural))

;; A variable is identified by its counter.
(struct var ([c : Natural])
  #:type-name Var
  #:transparent)

(: var=? (→ Var Var Boolean))
(define (var=? x1 x2) (= (var-c x1) (var-c x2)))

(: walk (→ Term Substitution Term))
(define (walk u s)
  (let ([pr (and (var? u) (assf (λ ([v : Var]) (var=? u v)) s))])
    (if pr (walk (cdr pr) s) u)))

(: ext-s (→ Var Term Substitution Substitution))
(define (ext-s x v s) (cons (cons x v) s))


;;; Goals

;; A goal returns one of its states; the others are produced by
;; backtracking into the choices it made with amb.
(define-type Goal (→ State State))

(: == (→ Term Term Goal))
(define ((== u v) s/c)
  (cons (unify u v (car s/c)) (cdr s/c)))

;; Fails with amb-fail where microKanren returns #f.
(: unify (→ Term Term Substitution Substitution))
(define (unify u v s)
  (let ([u (walk u s)] [v (walk v s)])
    (cond
      [(and (var? u) (var? v) (var=? u v)) s]
      [(var? u) (ext-s u v s)]
      [(var? v) (ext-s v u s)]
      [(and (pair? u) (pair? v))
       (unify (cdr u) (cdr v) (unify (car u) (car v) s))]
      [(equal? u v) s]
      [else (amb-fail)])))

(: call/fresh (→ (→ Var Goal) Goal))
(define ((call/fresh f) s/c)
  (let ([c (cdr s/c)])
    ((f (var c)) (cons (car s/c) (+ c 1)))))

(: disj (→ Goal Goal Goal))
(define ((disj g1 g2) s/c) ((amb g1 g2) s/c))

;; bind: g2 continues from each answer of a local search of g1.
(: conj (→ Goal Goal Goal))
(define ((conj g1 g2) s/c) (g2 (amb-local (g1 s/c))))


;;; User-level forms (miniKanren-wrappers.scm)

;; Inverse-η-delay: suspends before running the goal, so that a
;; recursive relation gives the other choices a turn instead of looping.
(define-syntax-rule (Zzz g)
  (λ ([s/c : State]) (amb-pause) (g s/c)))

(define-syntax conj+
  (syntax-rules ()
    [(_ g) (Zzz g)]
    [(_ g0 g ...) (conj (Zzz g0) (conj+ g ...))]))

(define-syntax disj+
  (syntax-rules ()
    [(_ g) (Zzz g)]
    [(_ g0 g ...) (disj (Zzz g0) (disj+ g ...))]))

(define-syntax fresh
  (syntax-rules ()
    [(_ () g0 g ...) (conj+ g0 g ...)]
    [(_ (x0 x ...) g0 g ...)
     (call/fresh
      (λ ([x0 : Var])
        (fresh (x ...) g0 g ...)))]))

(define-syntax-rule (conde [g0 g ...] ...)
  (disj+ (conj+ g0 g ...) ...))

(: resolved-ground? (→ Term Substitution Boolean))
(define (resolved-ground? v s)
  (let loop : Boolean ([v : Term v] [path : (Listof (Pair Term Term)) '()])
    (define w (walk v s))
    (cond
      [(var? w) #f]
      [(pair? w)
       (and (not (memq w path))
            (let ([more (cons w path)])
              (and (loop (car w) more) (loop (cdr w) more))))]
      [else #t])))

(: predicate->relation (→ (→ Term Boolean) (→ Term Goal)))
(define ((predicate->relation p) x)
  (λ ([s/c : State])
    (if (and (resolved-ground? x (car s/c))
             (p (walk* x (car s/c))))
        s/c
        (amb-fail))))

(define-syntax-rule (make-relation T)
  (predicate->relation (make-predicate T)))

(begin-for-syntax
  (define (parse-run-binders bs)
    (define-values (xs relation-bindings checks)
      (for/fold ([xs '()] [relation-bindings '()] [checks '()])
                ([b (in-list (syntax->list bs))])
        (syntax-parse b
          #:datum-literals (:)
          [x:id (values (cons #'x xs) relation-bindings checks)]
          [[x:id : T]
           (if (and (identifier? #'T) (free-identifier=? #'T #'Any))
               (values (cons #'x xs) relation-bindings checks)
               (with-syntax ([r (car (generate-temporaries (list #'x)))])
                 (values (cons #'x xs)
                         (cons #'[r (make-relation T)] relation-bindings)
                         (cons #'(r x) checks))))])))
    (values (reverse xs) (reverse relation-bindings) (reverse checks))))

(define-syntax (run stx)
  (syntax-parse stx
    [(_ n (b ...) g0 g ...)
     (define-values (xs relation-bindings checks) (parse-run-binders #'(b ...)))
     (with-syntax ([(x ...) xs]
                   [(binding ...) relation-bindings]
                   [(check ...) checks])
       (if (null? relation-bindings)
           #'(map reify-1st
                  (take n (λ () (call/goal (fresh (x ...) g0 g ...)))))
           #'(let (binding ...)
               (map reify-1st
                    (take n (λ () (call/goal (fresh (x ...) g0 g ... check ...))))))))]))

(define-syntax (run* stx)
  (syntax-parse stx
    [(_ (b ...) g0 g ...)
     (define-values (xs relation-bindings checks) (parse-run-binders #'(b ...)))
     (with-syntax ([(x ...) xs]
                   [(binding ...) relation-bindings]
                   [(check ...) checks])
       (if (null? relation-bindings)
           #'(map reify-1st
                  (take-all (λ () (call/goal (fresh (x ...) g0 g ...)))))
           #'(let (binding ...)
               (map reify-1st
                    (take-all (λ () (call/goal (fresh (x ...) g0 g ... check ...))))))))]))

(: empty-state State)
(define empty-state (cons '() 0))

(: call/goal (→ Goal State))
(define (call/goal g) (g empty-state))

;; Collects the results of a nondeterministic computation.
(: take-all (∀ (a) (→ (→ a) (Listof a))))
(define (take-all th) (take-answers #f th))

(: take (∀ (a) (→ Natural (→ a) (Listof a))))
(define (take n th) (take-answers n th))

;; The value of the first variable, with its fresh variables reified.
(: reify-1st (→ State Term))
(define (reify-1st s/c)
  (let ([v (walk* (var 0) (car s/c))])
    (walk* v (reify-s v '()))))

(: walk* (→ Term Substitution Term))
(define (walk* v s)
  (let ([v (walk v s)])
    (cond
      [(var? v) v]
      [(pair? v) (cons (walk* (car v) s) (walk* (cdr v) s))]
      [else v])))

(: reify-s (→ Term Substitution Substitution))
(define (reify-s v s)
  (let ([v (walk v s)])
    (cond
      [(var? v)
       (let ([n (reify-name (length s))])
         (cons (cons v n) s))]
      [(pair? v) (reify-s (cdr v) (reify-s (car v) s))]
      [else s])))

(: reify-name (→ Natural Symbol))
(define (reify-name n)
  (string->symbol (string-append "_" "." (number->string n))))

;; Applies f to n fresh variables.
(: fresh/nf (→ Natural (→ Var * Goal) Goal))
(define (fresh/nf n f)
  (let app-f/v* ([n : Natural n] [v* : (Listof Var) '()])
    (cond
      [(zero? n) (apply f (reverse v*))]
      [else (call/fresh
             (λ ([x : Var])
               (app-f/v* (- n 1) (cons x v*))))])))
