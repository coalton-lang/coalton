# Function application in Coalton

Coalton source functions are fixed-arity. A type such as `A * B -> C` denotes
one function that takes two arguments. A type such as `A -> B -> C` denotes a
function that takes one argument and returns another function; this is how
user-written currying is represented.

At the public entry point, a visible type such as `A &key (:x B) (:y C) -> D`
has one required Common Lisp positional argument and a `cl:&key` tail for the
Coalton keywords.

Immediate calls stay direct. If the callee is constrained, the compiler resolves
the needed dictionaries and prepends them at the same call site. It does not
eta-expand immediate calls into forwarding lambdas just to supply hidden
arguments.

At runtime, first-class Coalton functions are ordinary Common Lisp function
objects. When a constrained function becomes a first-class value, the compiler
captures the resolved hidden dictionaries in a closure whose Common Lisp lambda
list matches the remaining visible positional and keyword interface, so Common
Lisp performs the runtime arity and keyword checks. `call-coalton-function`
forwards its arguments unchanged. Generated indirect calls use `funcall` or `apply`.

## Keyword calls

A keyword function has a public `cl:&key` entry point. Development builds,
definitions marked `(abi :lisp)`, and calls through a function value whose
target is unknown use this interface. In a release build, a call to a known
callee can instead go straight to a private positional worker. The worker
contains the function body and is eligible for the same inlining,
monomorphization, and specialized calling conventions as other positional functions.

The compiler uses the typed public wrapper as a template for the direct call.
The caller evaluates the supplied arguments once, in source order, then
matches positional parameter patterns and evaluates only the missing defaults,
in definition order. Each copy of the template has fresh lexical bindings.
A `return` in a default exits the function being called, not its caller.
Values captured by a closure are still evaluated when the closure is created.

There is one positional worker for the definition, not one per keyword subset. The
compiler can copy a small, call-free default into its caller. For a larger
default or one containing a call or closure, it generates a shared helper
that takes the earlier parameters the default needs. This keeps recursive
defaults from expanding at every call site. A default containing embedded
Lisp without [`:clonable t`](../lisp-annotations.md#clonable) also stays in a
shared helper, so all callers use the same compiled occurrence. A helper can still inline if it
becomes small and call-free, for example when a concrete dictionary lets a
default fold to a literal.

Loading a compiled definition from a FASL also restores its template, so
callers in other files can use it. When a polymorphic function or a partially
monomorphized copy can be specialized further, the compiler keeps a version
that still names the original callee. Later specialization can then select
the defaults of the definition it actually calls.

## Calling conventions and multi-entrypoint functions

Every top-level Coalton function `f` is compiled into a coordinated bundle of
one or more entrypoints recorded on its `function-env-entry`:

1. **`:lisp` (Canonical Boxed Entrypoint)**:
   - Bound to `(fdefinition 'f)` and the global lexical value `f`.
   - Uses standard Common Lisp boxed arguments and return values, including any
     `cl:&key` parameters.
   - Used for higher-order values (`#'f`), `call-coalton-function`, calls without a
     statically selected worker, Common Lisp / FFI interop, and REPL inspection.
   - When `f` has a specialized primary worker entrypoint, the `:lisp`
     entrypoint is emitted as a lightweight trampoline that unpacks composite
     inputs, delegates to the primary worker, and packs the return value.

2. **`:unpacked` (Flattened Composite Worker Entrypoint, `f%UNPACKED`)**:
   - Flattens eligible single-constructor product arguments (`define-struct`
     and single-constructor `define-type` ADTs such as `Tuple`) into individual
     positional parameters when the parameter is purely destructured in the
     worker body.
   - Returns eligible single-constructor product results as multiple Common
     Lisp return values (`cl:values`), and returns eligible concrete sum
     results (such as `Optional` and `Result`) as `(cl:values tag payload_1 ...)`
     (`Boolean` tag for 2-variant sums, `UFix` tag for 3–8 variant sums).
   - A higher-rank field occupies one value slot. Its `forall` describes how
     consumers can instantiate it; the closure in the slot retains its
     physical parameter list, including any leading typeclass dictionaries.
     Unpacking a product neither applies those dictionaries nor adds them as
     separate worker arguments.

3. **`:unboxed` (SBCL Register-Specialized Worker Entrypoint, `f%UNBOXED`)**:
   - Extends the flattened `:unpacked` layout with SBCL's internal register
     calling convention (`sb-int:specialized-xep` /
     `sb-impl::%defun-specialized-xep`).
   - Passes and returns machine scalars (`U64`, `I64`, `UFix`/`IFix`, `F32`,
     `F64`, `(Complex F32)`, `(Complex F64)`, and `sb-sys:system-area-pointer`)
     directly in general-purpose and XMM registers across non-inlined,
     recursive, and cross-file calls without heap boxing.

### Call-site selection and pack/unpack cancellation

After `direct-application` identifies saturated direct calls (`node-direct-application`),
`rewrite-callsite-entrypoints` rewrites each eligible direct call to target the
callee's highest-priority worker entrypoint (`:unboxed` > `:unpacked` > `:lisp`),
inserting AST-level input unpacking and output packing around the worker call.
Subsequent `lawnmow` and `scalar-replace` passes cancel back-to-back pack/unpack
boundaries across chained calls (`(f (g x))`), `match` scrutinees, and tail
returns.

### Redefinition semantics

Redefining `f` with the same ABI layout updates `f` and its named `f%UNPACKED`
and `f%UNBOXED` entry points in place. Calls that still go through those entry
points see the new definition. If a redefinition retires one of those ABI workers,
`emit-stale-entrypoint-stubs` installs a forwarding stub that packs the old
arguments, calls the public `f`, and unpacks the result to the old layout.

SBCL can also specialize ordinary Lisp calls independently of Coalton's workers.
While compiling a recursive group, a call uses the ordinary entry point if the
callee's registered specialization still has its previous signature.

These updates do not rewrite compiled callers. Release mode assumes functions
are not redefined.

