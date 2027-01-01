---
title: "define-instance"
description: "Type class instance definition form."
hideMeta: true
weight: 90
---

`define-instance` implements a type class for a specific type or constrained type pattern.

## Syntax

```lisp
(overlap)?
(define-instance (⟨instance-context⟩? ⟨class-name⟩ ⟨type⟩+)
  ⟨docstring⟩?
  ⟨method-def⟩*)

;; ⟨instance-context⟩ := ⟨predicate⟩ =>
;;                     | (⟨predicate⟩)+ =>
;; ⟨method-def⟩       := ⟨method-attr⟩*
;;                       (define ⟨method-name⟩ ⟨body-element⟩* ⟨expr⟩)
;;                     | ⟨method-attr⟩*
;;                       (define (⟨method-name⟩ ⟨arg⟩* [&key (⟨kw-var⟩ ⟨default-expr⟩)*])
;;                         ⟨body-element⟩*
;;                         ⟨expr⟩)
;; ⟨method-attr⟩      := (inline) | (abi :auto | :lisp | :unpacked | :unboxed)
```

## Semantics

- `define-instance` is a top-level form valid inside [`coalton-toplevel`](/manual/operators/coalton-toplevel/).
- The instance head `(⟨class-name⟩ ⟨type⟩+)` specifies the class and type arguments being implemented; any predicates before [`=>`](/manual/operators/constraint-arrow/) form the instance context (prerequisite constraints on type variables in the head).
- Every method of `⟨class-name⟩` must be defined exactly once in the instance, and no unknown methods may appear.
- All superclass instances required by `⟨class-name⟩` must be satisfied by the global environment together with `⟨instance-context⟩`.
- A constraint in the instance context can supply its own superclass dictionary. For example, if `Left :x` and `Right :x` both require `Parent :x :y`, and `:x` determines `:y`, `(define-instance (Left :x => Right :x))` can use that dictionary without naming `:y`.
- **Type variable scoping**: Type variables appearing in the instance head or context, as well as any explicit [`forall`](/manual/operators/forall/) binders declared on the corresponding method in [`define-class`](/manual/operators/define-class/), are in lexical scope inside the method body.
- **No narrowing**: A method implementation must work for the full generality of the instance head; it is a compile-time error for a method body to unify two distinct instance type variables or specialize an instance type variable to a concrete type.
- **Functional dependencies**: For each dependency declared by `⟨class-name⟩`, the determining types in the instance head, together with dependencies supplied by the instance context, must determine the dependent types. If a superclass instance determines a hidden type, the subclass instance need not repeat it in its head or context. The head and context must still be consistent with superclass dependencies.
- **Inlining and ABI**: Individual method definitions may be preceded by [`(inline)`](/manual/operators/inline/) or [`(abi ...)`](/manual/operators/abi/) to control inlining and worker entrypoints when the instance dictionary is statically resolved.
- **Overlap**: Two instances for the same class whose heads can unify are rejected unless both carry the [`overlap`](/manual/operators/overlap/) attribute.

## Examples

```lisp
(coalton-toplevel
  (define-type Status
    Active
    Inactive)

  (define-type (Box :a)
    (Box :a))

  ;; Unconstrained instance for a concrete type
  (define-instance (Eq Status)
    (inline)
    (define (== a b)
      (match (Tuple a b)
        ((Tuple (Active) (Active)) True)
        ((Tuple (Inactive) (Inactive)) True)
        (_ False))))

  ;; Constrained instance for a parameterized type
  (define-instance (Eq :a => Eq (Box :a))
    (define (== (Box x) (Box y))
      (== x y))))
```

## Other notes

- Unconstrained instances compile to static global dictionary values; constrained instances compile to dictionary-constructor functions that accept the prerequisite dictionaries as arguments.
- A method defined by an expression rather than as a function is computed once per dictionary, including when its value is a function: when the instance is loaded if it has no context, and otherwise the first time it is used through a dictionary built for that context. For example, `(define next (make-counter seed))` stores one counter per dictionary, and `next` returns that counter even through a superclass or an inlined call. The expression may use the instance being defined; other methods of that instance are read from the same dictionary, and a value that depends on itself signals an error. In `(define (next) body)` or `(define next (fn () body))`, `body` runs on each call.
- The [value restriction](/manual/topics/advanced-coalton-programming/#polymorphism-mutation-and-the-value-restriction) applies to a stored value's method-local type variables, such as `:a` in `(fail-with (String -> :m :a))`. In an instance without a context, such a value must be generalizable. An instance with a context instead computes a value that is not generalizable each time it is used, as in `(define fail-with (compose lift fail-with))`. Use a function method when each caller needs a fresh allocation.
- Common standard library classes (`Eq`, `PartialOrd`, `Ord`, `Hash`, `Default`, `Show`) can be generated automatically for [`define-type`](/manual/operators/define-type/) and [`define-struct`](/manual/operators/define-struct/) using [`derive`](/manual/operators/derive/).
- For a hand-written total order, `(define-total-order T (define (<=> x y) ...))` defines both `Ord T` and `PartialOrd T` from the same comparator. It requires `Eq T`. A type with genuinely unordered pairs should implement only `PartialOrd`.

