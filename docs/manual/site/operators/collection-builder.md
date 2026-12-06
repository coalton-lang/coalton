---
title: "[]"
description: "Collection builder and collection comprehension syntax."
hideMeta: true
weight: 145
---

`[]` is reader syntax for finite collection builders and collection comprehensions, overloaded across collection types.

## Syntax

```lisp
;; Empty collection builder
[]

;; Itemized collection builder
[⟨elem-expr⟩+]

;; Collection comprehension
[⟨head-expr⟩ ⟨clause⟩+]

;; ⟨clause⟩ := :for ⟨var-or-_⟩ :below ⟨bound-expr⟩
;;           | :for ⟨var-or-_⟩ :in ⟨iterable-expr⟩
;;           | :with ⟨var-or-_⟩ = ⟨expr⟩
;;           | :when ⟨boolean-expr⟩
```

## Semantics

- `[...]` is polymorphic over any collection type `:c` with element type `:e`:
  - Itemized builders `[e1 ... en]` (including `[]`) desugar to the `FromItemizedCollection :c :e :s` typeclass protocol (`begin-collection-builder`, `adjoin-to-collection-builder`, `finalize-collection-builder`), passing the exact element count `n` up front.
  - Comprehensions `[head ⟨clause⟩+]` desugar to the `FromCollectionComprehension :c :e :s` typeclass protocol (`begin-collection-comprehension`, `adjoin-to-collection-comprehension`, `finalize-collection-comprehension`). When the first clause is `:for ⟨var⟩ :in ⟨iter⟩`, the iterator's `size-hint` (`Optional UFix`) is passed to `begin-collection-comprehension`.
- All element expressions in an itemized builder must unify to the same element type `:e` and are evaluated left-to-right in index order.
- **Comprehension clauses** are nested left-to-right from outermost to innermost:
  - `:for ⟨var-or-_⟩ :below ⟨bound-expr⟩` evaluates `⟨bound-expr⟩` once as an upper bound and iterates `⟨var-or-_⟩` from `0` by `1+` while `(< i bound)` (for any type implementing `Num` and `Ord`).
  - `:for ⟨var-or-_⟩ :in ⟨iterable-expr⟩` converts `⟨iterable-expr⟩` via `coalton/iterator:into-iter` (`IntoIterator`) and folds over its elements.
  - `:with ⟨var-or-_⟩ = ⟨expr⟩` binds `⟨var-or-_⟩` to `⟨expr⟩` for the remaining clauses and `⟨head-expr⟩`.
  - `:when ⟨boolean-expr⟩` filters iterations: subsequent clauses and `⟨head-expr⟩` run only when `⟨boolean-expr⟩` evaluates to `True`.
- **Type defaulting**: If the surrounding context does not determine a specific collection type `:c`, Coalton defaults `:c` to `(Seq :e)` while still inferring the element type `:e` normally. Empty builders `[]` whose element type is also unconstrained often need [`the`](/manual/operators/the/) (e.g., `(the (Vector Integer) [])`).
- Literals used at `:f :a` and `:f :b` share the collection constructor `:f`, not necessarily the element type. If `:f` defaults to `Seq`, both literals must fit that choice. Swapping the arguments does not discard either literal's element type.
- Literals with independent collection types need not take the same default. For example, a fold over `[Unit]` can establish the key of an overloaded call that requires `[True]` to build a `List Boolean`. Several literals can establish a compound key together, and that key can determine a shorter one through another lookup. A shorter key does not take priority if the lookups it enables require incompatible types for the same result, even when those lookups belong to different classes.
- If a class has dependencies in both directions, either side can determine the other. For example, if another call, a declared constraint, or a matching instance relates `Seq :a` to `List :b`, defaulting `[a]` to a sequence can establish that `[b]` builds a list. The instance key must already match; Coalton does not choose a literal's type just because only one instance is defined. Repeating the call does not change those types.
- An enclosing constraint can supply a call only if all its arguments match, not just the key of a functional dependency. Matching cannot specialize the caller's type, even if that same variable occurs in the call. If the constraint and the matching instance agree on part of the result, that part can guide a literal's type. For example, both may require a unary function of the element type without agreeing on what it returns.
- A default can also expose an element's field type. If `(.items row)` returns `List Boolean`, `[True]` in `(if b (.items row) [True])` builds a list, not a `Seq`.
- A collection type fixed by the caller, directly or through a functional dependency, is not defaulted. A lookup key can combine a known type, a result from another lookup, and the type of another literal. If that lookup fixes `:a` to `Boolean`, an association literal required at `:f :a` must build an `:f Boolean`; it cannot default `:a` to a key/value pair. A lookup and a separate literal can also fix different types inside a compound element. A third literal cannot equate those types by defaulting. Giving `[e]` the type `Seq :a` does not by itself decide what `:a` is.

## Examples

```lisp
;; Itemized collection with type annotation
(coalton (the (List Integer) [1 2 3 4]))
; => (1 2 3 4)

;; Comprehension with multiple generators, `:with`, and `:when`
(coalton
  (the (Vector #[UFix UFix])
    [#[x y]
     :for x :below 4
     :for y :below 4
     :with sum = (+ x y)
     :when (even? sum)]))
; => #(#[0 0] #[0 2] #[1 1] #[1 3]
;      #[2 0] #[2 2] #[3 1] #[3 3])

;; Defaulting to `Seq` when consumed by a generic `Foldable` operation
(coalton (fold + 0 [10 20 30]))
; => 60
```

## Other notes

- Standard library types supporting `[]` are `Seq`, `List`, `Vector`, `Queue`, and `LispArray`. (For key-value maps and associations, use [`[=>]`](/manual/operators/association-builder/); for fixed-arity tuples, use [`#[]`](/manual/operators/tuple-syntax/).)
- User-defined collection types can opt into `[]` syntax by implementing `FromItemizedCollection` and `FromCollectionComprehension` from `coalton/classes`.

