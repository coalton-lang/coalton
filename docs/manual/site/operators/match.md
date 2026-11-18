---
title: "match"
description: "Pattern matching form."
hideMeta: true
weight: 150
---

`match` evaluates a scrutinee expression, tests it against a sequence of patterns in order, and evaluates the body of the first matching branch.

## Syntax

```lisp
(match ⟨scrutinee-expr⟩
  (⟨pattern⟩ ⟨body-element⟩* ⟨expr⟩)
  ...)

;; ⟨pattern⟩ := ⟨literal⟩
;;            | ⟨var⟩
;;            | _
;;            | (= ⟨var⟩ ⟨pattern⟩)
;;            | (⟨ctor-name⟩ ⟨pattern⟩*)
;;            | #[⟨pattern⟩ ⟨pattern⟩+]
```

## Semantics

- `⟨scrutinee-expr⟩` is evaluated once and must produce a single value.
- Branches are tested top-to-bottom. The first branch whose `⟨pattern⟩` matches the scrutinee is selected, its pattern variables are bound, and its body is evaluated.
- **Pattern forms**:
  - **Constructor patterns**: `(⟨ctor-name⟩ ⟨pattern⟩*)` matches a constructor of an algebraic data type or struct. Constructor patterns must **always** be parenthesized, including nullary constructors such as `(None)` or `(Nil)`. Writing an unparenthesized `None` or `Nil` creates a variable pattern that matches anything and binds the variable `None` or `Nil`!
  - **Tuple patterns**: `#[⟨pattern⟩ ...]` matches `Tuple` through `Tuple8` values by arity (2 to 8 elements); see [`#[]`](/manual/operators/tuple-syntax/).
  - **Variable patterns**: A bare identifier `⟨var⟩` (not `_` and not `*...*`) matches any value and binds `⟨var⟩` across the branch body. All variables bound within a single pattern must be distinct.
  - **Wildcard pattern**: [`_`](/manual/operators/wildcard/) matches any value without binding a variable.
  - **Alias (`=`) patterns**: `(= ⟨var⟩ ⟨pattern⟩)` matches `⟨pattern⟩` and also binds `⟨var⟩` to the entire subvalue matched by `⟨pattern⟩` (see [`=`](/manual/operators/pattern-bind/)).
  - **Literal patterns**: Numeric, character, and string literals match equal values. An integer pattern uses `from-int` to construct the value and `==` to compare it. It requires both `Ring` and `Eq`; a `Num` instance is sufficient but not necessary.
- Each branch body is an implicit [`progn`](/manual/operators/progn/) (supporting multiple expressions and shorthand `let`).
- All branch bodies must unify to the same result type, which may be a single value, `Void`, or multiple values.
- The final expression of each branch body is in tail position when the `match` expression is in tail position (including for [`rec`](/manual/operators/rec/) tail calls).
- **Exhaustiveness**: The compiler checks pattern exhaustiveness and emits a warning at compile time if cases are missing. If a non-exhaustive `match` falls through at runtime without matching any branch, it signals an error.
- **GADT patterns**: Matching a constructor declared inside [`define-type`](/manual/operators/define-type/) can refine the scrutinee's type arguments inside that branch. Coverage starts from the incoming scrutinee type: a constructor returning `Tag String` is not required for a `Tag Integer` (and a pattern for it is a type error), but it cannot be omitted merely because another branch matches `Tag Integer`. A type hidden by the constructor (an existential type) is known only within the branch and cannot escape it.
- Positional parameter patterns in both `define` and `fn` are matched together. A witness in one parameter can justify a nested pattern in another, in either order. For example, if one parameter matches a witness that `:a` is `Integer`, a parameter of type `Tag :a` need only cover `Tag Integer`. This does not change the order in which arguments are evaluated.
- Within a branch, an equality witness also applies to scoped annotations and existing typeclass constraints. If `Refl` proves that `:a` and `:b` are equal, an `Eq :b` constraint suffices to compare a value of `:a` with one of `:b`. The equality does not hold outside that branch.
- A shorthand `(let pattern = value)` has the same refinement scope as a one-arm match whose body is the rest of the block. Unlike an explicit `match`, the binding pattern must be exhaustive.

## Examples

```lisp
(coalton-toplevel
  ;; Matching an algebraic data type with nested and alias patterns
  (declare describe-top ((List (Optional Integer)) -> String))
  (define (describe-top xs)
    (match xs
      ((Cons (Some 0) _)          "starts with Some 0")
      ((Cons (= opt (Some _)) _)  (<> "starts with " (show-as-string opt)))
      ((Cons (None) _)            "starts with None")
      ((Nil)                      "empty"))))

;; Common pitfall: always parenthesize nullary constructors!
;; (match opt
;;   ((Some x) x)
;;   (None     0))  ; <-- BUG: `None` is a variable pattern here; write `((None) 0)`!
```

## Other notes

- Matching on a `Boolean` with `(True)` and `(False)` branches compiles directly to `cl:if`. Matching on a [`(repr :enum)`](/manual/operators/repr/) type compiles to a `cl:case` jump table.
- In release mode, matching on a locally constructed data type or struct—including values produced across local `if`, `cond`, and `match` branches—can eliminate the intermediate allocation and keep extracted fields in typed local bindings. When a `match` scrutinizes a freshly constructed value whose pattern bindings do not escape, the scrutinee is also declared `dynamic-extent`. See [Performance and Optimization](/manual/topics/performance-and-optimization/).

### Advanced details

- An integer literal pattern only tests equality and does not select a constructor: if the rest of its pattern fails, a later branch can still match the same value by constructor. When the literal's type is known only from a GADT constructor elsewhere in the same pattern, that constructor is tested first.
- A literal pattern can match a field whose type, such as `Measure :unit`, mentions a type hidden by the constructor, if `Eq` and `Num` are defined for every `Measure :unit`. Matching does not reveal the hidden type.
- The exhaustiveness checker does not run user-defined `fromInt` or `==`. For a datatype with a `Num` instance, it can report a missing constructor even if that constructor's values would match an earlier literal; cover the constructor or add a wildcard.
- A constructor need not be covered if one of its fields cannot have a value: for example, an equality witness for `Integer` and `String`, a tuple containing one, or a value of a type whose constructors all have such fields. This search is bounded: if recursive or abstract types prevent a proof, the case is still required. Every written pattern must be compatible with its input type, even if that type has no values.

