#lang scribble/manual

@(require (for-label typed/racket/base
                     typed/miniKanren/amb/trs1))

@title[#:tag "typed-run-elaboration"]{How query annotations become goals}

All three editions support optional type annotations in the binder lists
of @racket[run] and @racket[run*]. Their query syntax and answer shapes
are documented separately: @secref["microKanren-wrappers"],
@secref["trs1-interface"] in the first edition, and
@secref["trs2-interface"] in the second edition. These annotations do
not apply to @racket[fresh].

For an annotation other than the built-in @racket[Any], the first form
behaves like the schematic expansion below it:

@racketblock[
 (run* ([x : T]) g)
 (let ([to (make-relation T)])
   (run* (x) g (to x)))
]

Here @tt{make-relation} is a private macro: @tt{(make-relation T)}
stands for @tt{(predicate->relation (make-predicate T))}.
@tt{make-predicate} builds a Typed Racket predicate; Typed Racket
rejects types for which it cannot build one. @tt{predicate->relation}
lifts the predicate to a relation: given a term, it returns a goal that
succeeds only if the term is fully resolved and finite and the predicate
accepts it. Neither helper is part of the public API; the second form
illustrates the expansion, not a query to copy into a client module.

The relation is constructed outside the logic variable's scope, so the
query binder cannot shadow a type name in the annotation. The goal
@tt{(to x)} runs after the query's own goals, before counting or reifying
answers. For example, in @racket[(run* ([x : Integer]) (== x 42))],
unification binds @racket[x] before the check; running the check first
would fail on the unbound variable. The annotation is neither a static
type for the logic variable nor a constraint propagated by unification.
An unannotated binder or one annotated with the built-in @racket[Any]
adds no goal and can still produce symbolic answers.

The check is an ordinary conjunct, not a filter over an already
reified sequence of answers. It does not change the search algorithm,
but adding a goal can change the timing of the search: in microKanren
the existing conjunction form uses @racketidfont{Zzz}, which gives the
added check a pause. A failed check does not undo a choice already
committed by @racket[conda] or @racket[condu] in either edition of
@italic{The Reasoned Schemer}.
