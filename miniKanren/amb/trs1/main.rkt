#lang typed/racket/base

;; The user-level language of ambKanren.
;;
;; The interface follows The Reasoned Schemer, first edition (Friedman,
;; Byrd, and Kiselyov, MIT Press, 2005).  The cond-aux and all-aux macros
;; keep the structure of the book's appendix A; run and the
;; if-forms are rewritten on top of amb.  The internal goal combinators
;; and delay forms are adapted from microKanren.  See NOTICE.

(require (for-syntax racket/base syntax/parse)
         "base.rkt"
         (except-in racket/match ==)
         typed/amb typed/amb/merge
         "../../../private/search.rkt")

(provide (all-from-out "base.rkt")
         run run* λG fresh
         all alli all-aux
         ife ifi ifa ifu
         conde condi conda condu cond-aux)


(: disj (→ Goal * Goal))
(define (disj . gs)
  (λ (s)
    ((parameterize ([current-amb-merger amb-append]) (sequence->amb gs)) s)))

(: conj (→ Goal * Goal))
(define (conj . gs)
  (cond
    [(null? gs) succeed]
    [(null? (cdr gs)) (car gs)]
    [else
     (define first (car gs))
     (define rest (apply conj (cdr gs)))
     (λ (s) (rest (parameterize ([current-amb-merger amb-append])
                   (amb-local* (λ () (first s))))))]))

(: disji (→ Goal * Goal))
(define (disji . gs)
  (λ (s)
    ((parameterize ([current-amb-merger amb-alternate]) (sequence->amb gs)) s)))

(: conji (→ Goal * Goal))
(define (conji . gs)
  (cond
    [(null? gs) succeed]
    [(null? (cdr gs)) (car gs)]
    [else
     (define first (car gs))
     (define rest (apply conji (cdr gs)))
     (λ (s) (rest (parameterize ([current-amb-merger amb-alternate])
                   (amb-local* (λ () (first s))))))]))


(define-syntax-rule (λG (x) body ...) (ann (λ (x) body ...) Goal))

(: predicate->relation (→ (→ Term Boolean) (→ Term Goal)))
(define ((predicate->relation p) x)
  (λG (s)
    (define v (walk* x s))
    (if (and (data? v) (p v)) (succeed s) (fail s))))

(define-syntax-rule (make-relation T)
  (predicate->relation (make-predicate T)))

(define-syntax (run stx)
  (syntax-parse stx
    #:datum-literals (:)
    [(_ n (x:id) g* ...)
     #'(let ([x (var 'x)])
         (map (λ ([s : Substitution]) (reify (walk* x s)))
              (take-answers n (λ () ((all g* ...) empty-s)))))]
    [(_ n ([x:id : T]) g* ...)
     (if (and (identifier? #'T) (free-identifier=? #'T #'Any))
         #'(run n (x) g* ...)
         #'(let ([r (make-relation T)])
             (run n (x) g* ... (r x))))]))
(define-syntax-rule (run* (x) g* ...) (run #f (x) g* ...))

(define-syntax-rule (Zzz g) (λG (s) (g s)))

(define-syntax-rule (fresh (x ...) g ...)
  (λG (s)
    (let ([x (var 'x)] ...)
      ((all g ...) s))))

(define-syntax-rule (disj+  g ...) (disj  (Zzz g) ...))
(define-syntax-rule (disji+ g ...) (disji (Zzz g) ...))
(define-syntax-rule (conj+  g ...) (conj  (Zzz g) ...))
(define-syntax-rule (conji+ g ...) (conji (Zzz g) ...))

;; Binding forms capture the answer expression in a local amb search.
;; They stay private: unlike the reference library's bind functions,
;; they operate on an amb computation rather than an explicit stream.
(define-syntax-rule (bind e g)
  (g (parameterize ([current-amb-merger amb-append]) (amb-local e))))
(define-syntax-rule (bindi e g)
  (g (parameterize ([current-amb-merger amb-alternate]) (amb-local e))))

(define-syntax all-aux
  (syntax-rules ()
    [(_ bnd) succeed]
    [(_ bnd g) g]
    [(_ bnd g0 g ...)
     (let ([g^ g0])
       (λG (s)
         (bnd (g^ s)
              (all-aux bnd g ...))))]))
(define-syntax-rule (all  g ...) (all-aux bind  g ...))
(define-syntax-rule (alli g ...) (all-aux bindi g ...))

(define-syntax-rule (if-aux disj+ g0 g1 g2) (disj+ (all g0 g1) g2))
(define-syntax-rule (ife g0 g1 g2) (if-aux disj+  g0 g1 g2))
(define-syntax-rule (ifi g0 g1 g2) (if-aux disji+ g0 g1 g2))
(define-syntax-rule (ifa g0 g1 g2)
  (λG (s)
    (define-values (v next) (first-answer (λ () (g0 s))))
    (if v
        (g1 (parameterize ([current-amb-merger amb-append])
              (make-amb (λ () (values v next)))))
        (g2 s))))
(define-syntax-rule (ifu g0 g1 g2)
  (λG (s)
    (define-values (v next) (first-answer (λ () (g0 s))))
    (if v (g1 (car v)) (g2 s))))

(define-syntax cond-aux
  (syntax-rules (else)
    [(_ ifer) fail]
    [(_ ifer [else g ...]) (all g ...)]
    [(_ ifer [g ...]) (all g ...)]
    [(_ ifer [g0 g ...] c ...)
     (ifer g0 (all g ...) (cond-aux ifer c ...))]))
(define-syntax-rule (conde c ...) (cond-aux ife c ...))
(define-syntax-rule (condi c ...) (cond-aux ifi c ...))
(define-syntax-rule (conda c ...) (cond-aux ifa c ...))
(define-syntax-rule (condu c ...) (cond-aux ifu c ...))
