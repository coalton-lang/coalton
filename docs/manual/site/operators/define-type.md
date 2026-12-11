---
title: "define-type"
description: "Algebraic data type definition form."
hideMeta: true
math: true
weight: 50
---

`define-type` defines a nominal algebraic data type and its value constructors.

## Syntax

```lisp
⟨repr-directive⟩?
⟨derive-directive⟩?
(define-type ⟨type-head⟩
  ⟨docstring⟩?
  ⟨constructor-spec⟩*)

;; ⟨type-head⟩        := ⟨type-name⟩
;;                     | (⟨type-name⟩ ⟨type-var⟩+)
;; ⟨constructor-spec⟩ := ⟨ctor-name⟩ ⟨docstring⟩?
;;                     | (⟨ctor-name⟩ ⟨field-type⟩*) ⟨docstring⟩?
;;                     | (declare ⟨ctor-name⟩ ⟨constructor-signature⟩) ⟨docstring⟩?
;; ⟨repr-directive⟩   := (repr :enum | :transparent | :lisp | :native ⟨lisp-type⟩)
;; ⟨derive-directive⟩ := (derive ⟨class-name⟩+)
```

## Semantics

- `define-type` is a top-level form valid inside [`coalton-toplevel`](/manual/operators/coalton-toplevel/). Both `⟨type-name⟩` and all `⟨ctor-name⟩` symbols must belong to the current package.
- A non-parametric type is written as a bare symbol `⟨type-name⟩`; a parametric type is written `(⟨type-name⟩ :a :b ...)` with one or more distinct keyword type variables.
- In ordinary field syntax, every free type variable appearing in a constructor field must be declared in `⟨type-head⟩` (unless bound locally by an explicit `forall` in that field type).
- Kinds of type parameters are inferred from their uses in constructor fields (including higher-kinded parameters such as `:f` used as `(:f :a)`). The resulting type constructor produces a type of kind `Type`.
- Variance of each type parameter is inferred automatically across mutually recursive type definitions. Unused (phantom) type parameters default to covariant; opaque types with zero constructors default to invariant.
- Each `⟨constructor-spec⟩` defines a constructor in the current package:
  - A nullary constructor written `C` or `(C)` is a value of the defined type.
  - A constructor `(C t1 ... tn)` with $n \ge 1$ fields is a function of type `(t1 * ... * tn -> ⟨type⟩)` that can be called or passed as a first-class function value.
  - An optional constructor docstring string literal may follow the constructor form.
  - In [`match`](/manual/operators/match/) and other patterns, constructors must always be parenthesized: `(C)` for nullary constructors and `(C p1 ... pn)` for constructors with fields.
- A `define-type` may have zero constructors to represent an uninhabited type or, with `(repr :native ⟨lisp-type⟩)`, an opaque foreign Common Lisp type.
- Preceding [`repr`](/manual/operators/repr/) and [`derive`](/manual/operators/derive/) attributes may be supplied in either order (at most one of each).

### GADTs

- A generalized algebraic data type (GADT) uses [`declare`](/manual/operators/declare/) for **every** constructor. `(declare C signature)` introduces `C` and gives its whole type; do not add a separate constructor entry or `define`. In contrast, `(C (Integer -> String))` is an ordinary constructor that stores a function. A single `define-type` cannot mix the two styles.
- A constructor signature must return the datatype being defined, but its type arguments can be specialized or repeated. Use a bare result type for a nullary constructor and positional inputs for a constructor with fields. Each signature binds its own variables, implicitly or with [`forall`](/manual/operators/forall/); for example, `(declare Wrap (forall (:x) (:x -> Box :x)))`. A variable occurring only in the fields or constraints is existential: the caller chooses its type when constructing the value, and a pattern may use the field but cannot choose its type anew or return it at an arbitrary type. Diagnostics print such pattern-local types as `<existential :A>`.
- A constructor signature may carry typeclass constraints, such as `(declare PackEqPair (Eq :a => :a * :a -> SomeEqPair))` or `(declare HasEq (Eq :a => EqWitness :a))`. Constructing a value requires dictionaries for the constructor's constraints and stores them inside the value; matching the constructor recovers those stored dictionaries for dependent subpatterns and the branch body without changing the constructor's visible arity or pattern syntax. Because constrained constructors store runtime dictionary fields, they cannot be used with `(repr :enum)`, `(repr :transparent)`, or `(repr :native ...)`.
- Matching a GADT constructor refines the type's parameters, called its *indices*, within that branch (see [`match`](/manual/operators/match/)). A function whose result type depends on a refined index, such as `evaluate` and `cast-with` below, needs a type declaration. Without one, all branches must share a single result type; for example, returning `0` in one branch and `""` in another fails with `Unknown instance Ring String`.
- GADT indices are treated as invariant because constructor results can constrain them even when no field mentions them.
- [`derive`](/manual/operators/derive/) cannot be applied to a GADT.

## Examples

```lisp
(coalton-toplevel
  ;; Enumeration with derived Eq and Show
  (derive Eq Show)
  (repr :enum)
  (define-type Direction
    "Cardinal compass directions."
    North "Due north."
    South "Due south."
    East  "Due east."
    West  "Due west.")

  ;; Parametric recursive algebraic data type
  (derive Eq Show)
  (define-type (Tree :a)
    (Leaf :a)
    (Branch (Tree :a) (Tree :a)))

  (declare tree-sum (Num :a => (Tree :a) -> :a))
  (define (tree-sum t)
    (match t
      ((Leaf x) x)
      ((Branch l r) (+ (tree-sum l) (tree-sum r))))))
```

### GADTs

`Expr :a` describes expressions that evaluate to an `:a`. Matching refines `:a` in each branch of `evaluate`: in the `IntE` branch it is `Integer`, so returning `n` is well typed. The declaration also lets the recursive calls use other types, such as `Expr Boolean` for the condition of `IfE`:

```lisp
(coalton-toplevel
  (define-type (Expr :a)
    (declare IntE (Integer -> Expr Integer))
    (declare BoolE (Boolean -> Expr Boolean))
    (declare Add (Expr Integer * Expr Integer -> Expr Integer))
    (declare IfE (Expr Boolean * Expr :a * Expr :a -> Expr :a)))

  (declare evaluate (Expr :a -> :a))
  (define (evaluate e)
    (match e
      ((IntE n) n)
      ((BoolE b) b)
      ((Add x y) (+ (evaluate x) (evaluate y)))
      ((IfE c x y) (if (evaluate c) (evaluate x) (evaluate y))))))

(coalton (evaluate (IfE (BoolE True) (Add (IntE 1) (IntE 2)) (IntE 0))))
; => 3
```

`Refl` constructs evidence that two types are the same. The result of `cast-with` can have type `:b` because matching `Refl` proves that `:a` and `:b` are equal **in that branch**:

```lisp
(coalton-toplevel
  (define-type (Same :a :b)
    (declare Refl (Same :x :x)))
  (declare cast-with (Same :a :b * :a -> :b))
  (define (cast-with witness x)
    (match witness ((Refl) x))))
```

A constructor signature can also package typeclass evidence with a value or witness:

```lisp
(coalton-toplevel
  (define-type SomeEqPair
    (declare PackEqPair (Eq :a => :a * :a -> SomeEqPair)))

  (declare same-elements (SomeEqPair -> Boolean))
  (define (same-elements p)
    (match p
      ((PackEqPair x y) (== x y)))))
```

## Other notes

- By default, `define-type` compiles to CLOS classes in development mode (supporting interactive redefinition) and frozen `cl:defstruct` definitions in release mode. Use [`repr`](/manual/operators/repr/) to select `:enum`, `:transparent`, `:lisp`, or `:native` representations explicitly.
- In release mode, the compiler can eliminate locally constructed data type values—including single-constructor types such as `Tuple` and sum types such as `Optional` and `Result` produced across local `if`, `cond`, and `match` branches—when they are consumed only by local pattern matching. Constructor arguments still evaluate once, in left-to-right order. See [Performance and Optimization](/manual/topics/performance-and-optimization/).
- Type and constructor names are conventionally written in `CamelCase`.

