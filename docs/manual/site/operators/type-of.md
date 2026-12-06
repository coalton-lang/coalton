---
title: "type-of"
description: "Inspect the inferred type of an expression."
hideMeta: true
weight: 300
---

`type-of` is an in-language Coalton expression form that reflects the inferred static type scheme of an expression as a runtime `TypeScheme` value without evaluating the expression.

## Syntax

```lisp
(type-of ⟨expr⟩)
```

## Semantics

- `type-of` is a Coalton expression operator (used inside [`coalton`](/manual/operators/coalton/) or [`coalton-toplevel`](/manual/operators/coalton-toplevel/)).
- It infers the principal type scheme of `⟨expr⟩` at compile time—performing unification, functional-dependency improvement, struct accessor resolution, and context reduction—and evaluates at runtime to a `coalton/types:TypeScheme` object representing that scheme.
- `⟨expr⟩` is **not** evaluated at runtime, so `(type-of ⟨expr⟩)` never performs side effects and is treated as a non-expansive value by the typechecker.
- `⟨expr⟩` may be polymorphic or have unresolved typeclass constraints. Its result type is inferred using the evidence in scope, including GADT pattern equalities. Any constraints still needed by the operand appear in the returned `TypeScheme`, not as requirements on the function returning it.
- A constraint that follows from the dictionaries in scope is omitted. A functional dependency on one of those dictionaries can determine an operand type: if `Keyed` declares `:k -> :v` and `Keyed Integer String` is in scope, looking up an `Integer` key has reflected type `String`. An instance or one of its prerequisites can establish the key type first. Conversely, `type-of` does not assume that a key of unknown type is an `Integer` to use that dictionary.
- A prerequisite's functional dependency, direct or inherited, can determine a result even when another prerequisite establishes its input type later. The result can be partly known: if all possible dictionaries agree on the struct but not its type arguments, `type-of` can resolve a field without choosing those arguments. Knowing the result does not supply the dictionary; any constraint still needed remains in the scheme.
- Two lookups whose result is the same unnamed superclass type are reflected as `Tuple :v :v`, not `Tuple :a :b`. If a use of that result still needs evidence, the scheme retains both the use and the constraint that determines `:v`. An unnamed dictionary type is not a numeric default.
- A local function that reads from one supplied dictionary does not get a fresh result type at each call. If the dictionary fixes the result to `:v`, two calls must agree on `:v`, even if no enclosing function parameter has that type. By contrast, if each call supplies its own dictionary, the two dictionaries need not share their hidden superclass types.
- A GADT pattern inside a reflected function can refine the index it matches, but it does not choose the type of an unrelated function parameter. If an overloaded use is still unresolved when it leaves the arm, a later application needs evidence at the application site. A dictionary available only in the arm cannot discharge that constraint or determine a shared result.
- When choosing a collection literal's type, neither a dictionary nor a global instance can specialize a caller's type. This holds even when that type occurs only in the call, or first becomes visible in a dictionary through a pattern equality. An input introduced by the reflected function can still be determined by a later application.
- A field read inside a GADT arm uses that arm's equalities, even when a recursive binding supplies the receiver type later. For example, reading a Boolean field in one arm need not make the caller's type `Boolean` in the other arms.
- A delayed field read still has to agree with every use of its result. A local function cannot use that result at two incompatible types, even if the receiver is defined later. A `forall` field is instantiated independently at each read; checking the same read again does not change its type.
- Functional dependencies must be consistent across **all** remaining constraints, even those from different arms. Two lookups at the same key cannot require both `Integer` and `String`. Agreement can determine just part of a result: if a supplied dictionary returns `Tuple Integer Point`, checking a lookup against `Tuple :p :x` can establish that `:x` is `Point` without choosing `Integer` for the caller's `:p`. The remaining constraint does not depend on which lookup appears first.
- If one lookup supplies the key for another, a chain of intermediate keys can expose a more specific result type, even across match arms. Every component of a compound key must agree before the lookup can determine an output. A dictionary in scope can supply the next lookup without a second call at the same key. Even if two arms suggest different output types, a shared key can determine the result. The scheme still includes each unproved constraint; a dependency between types does not make a dictionary from one arm available in another.
- If a simple key already determines that a value is a struct, a second lookup keyed by a pair containing that value need not fix its type first. The struct's field type can still depend on an unproved constraint: knowing that a value is a `Box :a` does not by itself identify `:a` with a caller's type.
- Introducing a local `let` does not freeze a flexible function argument: a functional dependency can still determine its struct type before a field is selected. A local function with a declaration, or a callback checked against a `forall` type, can use both its own dictionaries and the enclosing dictionaries. A dictionary promised to the callback is an assumption, not a request to specialize a caller's type to fit a global instance.
- If the operand discards a result of private type, the supplied dictionary and its superclass fields can justify its uses without naming that type in the scheme or selecting a global instance. A positional or keyword parameter of a reflected function is not discarded, even when it does not appear in the return type. If another use of the same value still needs an unproved constraint, the scheme retains both that constraint and the one that determines the type.
- A constraint on a hidden type opened **before** `type-of` can remain in the scheme: it describes that type without making it universally quantified. Agreement on one component of a result can determine a field even when another component still depends on that hidden type. A hidden type opened **inside** the operand cannot escape its pattern through an unresolved constraint.
- Patterns in `⟨expr⟩` are checked against their final input types, including refinements from the enclosing expression. Not evaluating an operand does not make an incompatible constructor or a non-exhaustive binding pattern valid.
- The returned `TypeScheme` can be printed with `show`, converted to a `String` with `show-as-string`, or inspected directly at the Common Lisp REPL.

## Examples

```lisp
;; Inspect the inferred type of a polymorphic expression at the REPL
(coalton (type-of (fn (xs) (map ƒx.(+ x 1) xs))))
; => ∀ (:F (Type → Type)) :A. (Num :A) (Functor :F) ⇒ :F :A → :F :A

;; Convert a reflected TypeScheme to a Coalton String
(coalton (show-as-string (type-of (Tuple 1 "hello"))))
; => "∀ :A. Num :A ⇒ Tuple :A String"
```

## Other notes

- How `TypeScheme` objects render type aliases is controlled by [`set-type-printing-mode`](/manual/operators/set-type-printing-mode/).
- For a Common Lisp REPL helper that looks up a global symbol by name and prints its type and aliases directly to `*standard-output*`, see [`describe-type-of`](/manual/operators/describe-type-of/).

