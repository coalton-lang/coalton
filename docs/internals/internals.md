# Internals

This document gives some notes about the internals of the Coalton system.

## Where it all begins

There are a few places where Coalton "starts".

### Reader

File: `src/reader.lisp`

We define our own reader to allow for portable and good error messages. There are pros and cons to this approach which we won't get into here.

The named readtable `coalton:coalton` is defined and sets `#\(` to invoke `read-coalton-toplevel-open-paren`. This function basically itself calls `maybe-read-coalton`.

The function `maybe-read-coalton` looks at a form like `(op a1 a2 ...)`. It checks if `op` is one of the Coalton toplevel operators (`coalton`, `coalton-toplevel`, `coalton-codegen`, etc.) and immediately proceeds to perform that action.

**It is important to note that in the current design of Coalton, code is processed at read-time!**

The actions performed are broken into two steps: parsing and compilation.

### Parsing entry point

File: `src/parser/toplevel.lisp`

The main entry point is `read-program`. This takes a stream which is expected to have Coalton code, parses it out, and produces a `program` object. Parsing itself is a "read-parse-fill" action:

1. Read: Read a form from the stream.
2. Parse: Parse it out with `parse-toplevel-form`.
3. Fill: Add it to the mutable `program` object.

The secondary entry point is `read-expression` for reading individual expressions. This is used to implement the `coalton` operator.

The parser takes great care in trying to produce very good user error messages.

### Compilation entry points

File: `src/entry.lisp`

At this point we will have a `program` object.

The main entry points for transforming a parsed AST into Common Lisp code. This includes the `entry-point` function and the `expression-entry-point` function.

## Compiler phases overview

The compiler is structured into three large phases:

1. Parsing (`src/parser/`)
2. Type checking (`src/typechecker/`)
3. Code generation (`src/codegen/`)

Each of these has its own distinct AST representations. In fact, a lot of the code in the respective modules are "re-definitions" of previous data structures for expressing ASTs.

`util:define-list-type` defines a proper-list type from a named element
predicate, retaining a `satisfies` predicate named `<type>-p` in the type's
package. Use `:compile-toplevel t` only when that list predicate must also be
available during compilation, such as for checking an empty slot default.
Element predicates are called inside the traversal, so compiling these defaults
does not require the corresponding `defstruct` predicates to have been loaded.

## Parsing phase
### Intermediate representation for expressions

File: `src/parser/expression.lisp`

The IR of this phase is an AST. Each node is a sub-structure of `node`.

Parsing of expressions also occurs in this file.

### Intermediate representation for types

File: `src/parser/types.lisp`

The IR for types is a relatively straightforward data structure, which are substructures of `ty`. This file also contains the parser for said data structure

### Transformations of the AST

File: `src/parser/renamer.lisp`

There are two functions, `rename-variables` and `rename-type-variables`, which are used by the compilation entry point.

After `rename-variables`, lexical references have fresh names. To find a
binding's dependencies, call `parser:collect-referenced-variable-names` on the
whole binding: keyword parameter defaults are stored separately from the body.
Type inference filters those references to the bindings being grouped;
redefinition tracking filters them to values in the global environment.

## Type checking phase
### Intermediate representation for expressions

File: `src/typechecker/expression.lisp`

This mostly mirrors the parser AST but it includes type information.

### Intermediate representation for expressions

File: `src/typechecker/types.lisp`

This mostly mirrors the parser AST.

### Coalton-Lisp type correspondence

File: `src/typechecker/lisp-type.lisp`

The function `lisp-type` provides the Lisp type representation of a Coalton type. Special handling of `LispArray` and `Complex` happen here.

### AST traversal

File: `src/typechecker/traverse.lisp`

The type checker's `traverse` and `visit` take the same `traverse-block` of callbacks and walk children before their parents, left to right. Use `traverse` to rewrite a tree: each callback receives a node with rewritten children and returns its replacement. Use `visit` for analysis: callbacks see the original nodes, and their results are ignored. Both use the same child readers; binding names, patterns, and embedded Lisp forms are not expression children.

### Type checking

Type checking relies mainly on:

- substitution via `apply-substitution`, defined in `src/typechecker/substitutions.lisp` and `src/typechecker/expression.lisp`
- unification via `mgu` and `unify`, defined in `src/typechecker/unify.lisp`
- inference and bidirectional Rank-$N$ checking via `infer-expression-type` and `check-forall-expression-type`, defined in `src/typechecker/define.lisp` (see [Rank-$N$ Polymorphism](./rank-n-types.md))

There are other modules to handle more specific things, but the bulk of the "type calculus" is defined above.

`apply-substitution` uses the first `ty=` binding for a variable and does not
substitute into its replacement. To refine earlier bindings, pass the new
substitutions first to `compose-substitution-lists`. Treat a substitution list
as immutable during traversal: recursive calls share its validation and may
index it by variable ID. A different list, such as one filtered to exclude
`forall` binders, cannot reuse that index.

`infer-bindings-type` checks bindings in dependency groups (strongly connected
components). Each completed top-level group returns fully substituted typed
nodes and closed type schemes. Its substitutions are local to that group and
are discarded before checking the next one. Local bindings still propagate
substitutions, since they can constrain types captured from an enclosing scope.

### GADT result proofs

`src/typechecker/define.lisp` owns the lifetime of pattern evidence. It passes
the current reflection scope to `src/typechecker/predicate-evidence.lisp`,
which improves predicate types and checks whether hidden obligations can be
discharged. A saved arm can tell the solver that a dictionary might supply a
predicate; that can rule out a competing instance, but it is not itself proof.

A constructor's index equations are local to its arm. When a named match
result has not yet acquired its final type, an enclosing explicit binding can
retain result-dependent predicate obligations and the arm's equations.
Checking an expression against an expected `forall` owns a separate proof
scope: its obligations are discharged and its typed arms normalized before
the quantified variables are relaxed or its dictionaries abstracted.
An unresolved obligation independent of those quantified variables can remain
with an enclosing result check, retaining its arm evidence but not the inner
quantified dictionaries, provided this does not cross a local generalization
boundary.
Retention supplies neither an equation nor a dictionary: the completed result
must justify each obligation, and unresolved existential variables cannot escape.
An independently synthesized local function keeps its own result predicates
for generalization; an enclosing declaration does not make its result contextual.

Before dictionary elaboration, the typed arm is normalized with the same local
equations used to discharge its obligations. Each typed branch has a stable
identity preserved by substitution and traversal; diagnostic locations cannot
identify branches because synthetic arms can share a location.
Ordinary result unification can rename an index even in a fallback arm with no
new evidence. Transport saved equations on both sides to that representative;
do not infer constructor equalities from the absence of earlier patterns.
Contradictory arms remain subject to the normal pattern-compatibility and
declaration-generality diagnostics, not an incidental equation-transport error.

Dictionary elaboration uses the typed predicate, not a same-class guess from
the lexical context. A polymorphic `lisp` capture may instantiate fresh lookup
variables from an unambiguous supplied predicate, but cannot equate existing
lexical variables. An unresolved fresh capture predicate is ambiguous, not a
request for defaulting. Settled predicates still undergo ordinary checking.

### Environment

File: `src/typechecker/environment.lisp`

Information about all of the discovered types and the like are defined in this file. The `environment` structure contains everything.

The local `define-environment` declaration lists its typed, read-only
sub-environments once, with explicit overrides for the early type and
constructor defaults. It generates `make-default-environment` and
`update-environment` alongside the structure; named, logged environment setters
and their checks remain separate.

Each compiled unit records an upper bound on its type variable IDs. At load
time it reserves those IDs before replaying environment updates or
registering an expression's instance selections. Overlap checks during
replay can themselves allocate fresh variables.

Recompile units that predate these reservations and rebuild any Miser tapes
containing them. Even with a newer compiler, older updaters rescan the entire
accumulated type environment after replay. This scan can miss an ID stored
only in generated code, allowing the allocator to reuse it.

## Code generation phase

Code generation is responsible for both optimization and code generation. The steps for optimization are contained in:

1. The monomorphizer (`src/codegen/monomorphize.lisp`)
2. The specializer (`src/codegen/specializer.lisp`)
3. The inliner (`src/codegen/inliner.lisp`)
4. The constant propagator (`src/codegen/constant-propagation.lisp`)

The entry point to optimization is `src/codegen/optimizer.lisp`.

Local variable occurrences in typed codegen IR can carry a more specific type
than their binding, justified by an enclosing indexed constructor pattern.
Variable substitution and freshening must preserve that occurrence type.
After moving a match to a more specific scrutinee, match specialization threads
constructor equalities through sibling patterns and nested matches, without
sharing an alternative's equalities with its siblings.

Scalar replacement records the original constructor's index equalities in
`match-branch-index-equalities` when replacing an indexed sum test with a
Boolean or integer tag test. This list contains adjacent pairs of equal types;
it is compile-time evidence, not a runtime cast or test. IR copies, type
substitution, type-variable collection, and stored-code freshening preserve
this evidence so a later caller can specialize the optimized body. A shared
fallback covering several constructors carries no single constructor's
equalities.

Inlining can bring an already optimized function body back through constant
propagation. For example, scalar replacement can turn a `Cell` into a mutable
lexical variable. Constant propagation and alias elimination use
`node-mutated-variables` to distinguish bindings that are assigned from
immutable ones; a constant initializer alone does not make a binding constant.

Actual code generation is handled in the respective files: `codegen-*.lisp`.
`src/codegen/intrinsic-applications.lisp` recognizes calls to `inline` and
`noinline` by symbol. The function definitions for these hints, `likely`, and
`unlikely` live in `library/intrinsic-applications.ct` and are available when
`coalton/library` loads. Keeping Coalton definitions out of `coalton-compiler`
lets the same compiler FASLs generate code in either mode.
