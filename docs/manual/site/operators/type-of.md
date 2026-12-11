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
- `⟨expr⟩` may be polymorphic or have unresolved typeclass constraints; those constraints and quantified type variables become part of the returned `TypeScheme`.
- `⟨expr⟩` is inferred with the evidence in scope: the constraints of the enclosing declaration or instance, the constraints and type equalities recovered by enclosing GADT patterns, and their functional dependencies. Constraints that this evidence proves are omitted from the scheme; the remaining ones are not requirements of the code containing the `type-of`.
- Reflection does not relax typing: `⟨expr⟩` is checked as if it were evaluated. Its patterns must be compatible with their input types, binding patterns must be exhaustive, and a type hidden by a pattern inside `⟨expr⟩` cannot escape through the scheme.
- A GADT equality established by a pattern inside `⟨expr⟩` holds only within that branch. It does not choose the type of an unrelated parameter, and a dictionary recovered in the branch does not satisfy constraints outside it; those constraints remain in the scheme.
- The returned `TypeScheme` can be printed with `show`, converted to a `String` with `show-as-string`, or inspected directly at the Common Lisp REPL.

## Examples

```lisp
;; Inspect the inferred type of a polymorphic expression at the REPL
(coalton (type-of (fn (xs) (map ƒx.(+ x 1) xs))))
; => ∀ (:F (Type → Type)) :A. (Ring :A) (Functor :F) ⇒ :F :A → :F :A

;; Convert a reflected TypeScheme to a Coalton String
(coalton (show-as-string (type-of (Tuple 1 "hello"))))
; => "∀ :A. Ring :A ⇒ Tuple :A String"
```

## Other notes

- How `TypeScheme` objects render type aliases is controlled by [`set-type-printing-mode`](/manual/operators/set-type-printing-mode/).
- For a Common Lisp REPL helper that looks up a global symbol by name and prints its type and aliases directly to `*standard-output*`, see [`describe-type-of`](/manual/operators/describe-type-of/).

### Advanced details

- **Functional dependencies.** A functional dependency of a constraint in scope can determine types in `⟨expr⟩`, including through superclasses, chains of dependencies, and match branches. For example, if `Keyed :k :v` declares `(:k -> :v)` and the enclosing declaration has the constraint `Keyed Integer String`, then its method `key-value (:k -> :v)` applied to an `Integer` is reflected as returning `String`. Determining a type this way does not prove a constraint. All constraints must agree, even across branches: two constraints with the same input have the same output.
- **General types stay general.** Evidence in scope never specializes a type that the surrounding code leaves general, such as the type `:x` of a parameter, to make a dictionary or global instance apply: with `Keyed Integer String` in scope, `(key-value x)` keeps a `Keyed` constraint rather than assuming that `:x` is `Integer`. The same holds when choosing a collection literal's type.
- **Existential types opened outside `⟨expr⟩`.** A constraint on an existential type opened by an enclosing pattern can remain in the scheme if no evidence proves it. The hidden type then appears in the scheme without being quantified.

