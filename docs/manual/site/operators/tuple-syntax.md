---
title: "#[]"
description: "Tuple construction, pattern matching, and type syntax."
hideMeta: true
weight: 147
---

`#[]` is reader syntax for constructing, pattern matching, and typing fixed-arity heterogeneous tuples (`Tuple` through `Tuple8`).

## Syntax

```lisp
;; Tuple construction (2 to 8 elements)
#[⟨expr⟩ ⟨expr⟩+]

;; Tuple pattern (2 to 8 elements)
#[⟨pattern⟩ ⟨pattern⟩+]

;; Tuple type (2 to 8 elements)
#[⟨type⟩ ⟨type⟩+]
```

## Semantics

- **Arity selects the tuple type and constructor**:
  - 2 elements: `coalton/classes:Tuple`
  - 3 elements: `coalton/tuple:Tuple3`
  - 4 elements: `coalton/tuple:Tuple4`
  - 5 elements: `coalton/tuple:Tuple5`
  - 6 elements: `coalton/tuple:Tuple6`
  - 7 elements: `coalton/tuple:Tuple7`
  - 8 elements: `coalton/tuple:Tuple8`
- **Unsupported arities are errors**: `#[]` (use `Unit` for a 0-tuple), `#[x]` (use `coalton/monad/identity:Identity` for a 1-tuple), and tuples with 9 or more elements are rejected.
- **Construction**: `#[e1 ... en]` evaluates its elements left-to-right and applies the corresponding tuple constructor.
- **Pattern matching**: `#[p1 ... pn]` is valid anywhere a pattern is accepted, including [`match`](/manual/operators/match/), [`define`](/manual/operators/define/), [`fn`](/manual/operators/fn/), shorthand `(let #[...] = ...)`, [`do`](/manual/operators/do/), and [`=`](/manual/operators/pattern-bind/).
- **Type syntax**: `#[T1 ... Tn]` is valid anywhere a type is accepted. Compound element types such as function types must be parenthesized (e.g., `#[(Integer -> String) Boolean]`), while outer parentheses around `#[...]` are not required (e.g., `List #[Integer String]`).
- **Printing**:
  - `cl:print-object` (when `*print-readably*` is false) and `coalton/show:Show` format `Tuple` through `Tuple8` values as `#[...]`. Under `*print-readably*`, `cl:print-object` falls back to readable `#.(...)` notation.
  - Fully applied `Tuple` through `Tuple8` types print as `#[...]`, while partially applied constructors such as `Tuple` or `(Tuple :a)` retain their named form.
  - Non-exhaustive match diagnostics print missing tuple patterns as `#[...]`.

## Examples

```lisp
;; Construction and printing
(coalton #[1 "hello"])
; => #[1 "hello"]

(coalton #[1 "hello" True])
; => #[1 "hello" T]

(coalton (show-as-string #[1 "hello" True]))
; => "#[1 \"hello\" True]"

;; Types and pattern matching in `define`, `match`, and shorthand `let`
(coalton-toplevel
  (declare swap (#[:a :b] -> #[:b :a]))
  (define (swap #[a b])
    #[b a])

  (declare sum-triple (#[Integer Integer Integer] -> Integer))
  (define (sum-triple triple)
    (let #[a b c] = triple)
    (+ a (+ b c)))

  (declare describe-pair (#[Boolean (Optional Integer)] -> String))
  (define (describe-pair pair)
    (match pair
      (#[(True) (Some n)] (show-as-string n))
      (#[(True) (None)]   "missing")
      (#[(False) _]       "disabled"))))

;; Combining `#[]` with collection comprehensions
(coalton
  (the (List #[UFix UFix])
    [#[x (* x x)] :for x :below 4]))
; => (#[0 0] #[1 1] #[2 4] #[3 9])
```

## Other notes

- `#[]` is available whenever the `coalton:coalton` readtable is active, including inside `.ct` files, `(coalton ...)` and `(coalton-toplevel ...)` forms, macros, and `(lisp ...)` bodies.
- For returning multiple values from a function without allocating a tuple, see [`values`](/manual/operators/values/).
- See also [`[]`](/manual/operators/collection-builder/), [`[=>]`](/manual/operators/association-builder/), [`match`](/manual/operators/match/), and [`let`](/manual/operators/let/).
