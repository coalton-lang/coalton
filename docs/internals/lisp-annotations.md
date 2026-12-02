# Lisp annotations

`(lisp [options] (-> ...) (bindings ...) body ...)` accepts an optional literal property list **before** its return specification. For example, `(lisp () (-> Integer) () 42)` is equivalent to `(lisp (-> Integer) () 42)`. The brackets here denote optional syntax, not a collection literal.

An option is a keyword followed by a literal value. The list must be proper and contain complete pairs; unknown keys, duplicate keys, and invalid values are source errors. Options are not evaluated. Omitting an option makes no promise.

The parser stores only validated options. They are metadata on the embedded Lisp node through renaming, typechecking, optimization, and storage of compiler IR in FASLs. They are not passed to the Common Lisp form.

## Supported options

Options take literal `t` or `nil`, not Coalton expressions. `nil` makes the same promise as omission: none.

### `:flushable`

With `:flushable t`, when **all** results are unused the optimizer may omit an evaluation that would otherwise take place. This must preserve observable behavior for valid inputs, including termination, conditions and nonlocal exits, side effects, and load-time behavior if the host code is omitted. For example, reading a slot from an already evaluated, valid cell can be flushable even though moving the read across a write would change its value. I/O, exact division that can signal on zero, and a form with an observable load-time initializer are not flushable.

The permission is for the embedded operation, not for the computations producing its inputs, nor for a different expression sequenced before it. It permits neither reordering nor duplicating an evaluation. Dead control-flow paths do not need this annotation to be unreachable at runtime.

In the standard library, an unused `Cons` allocation can be omitted: nobody can observe the fresh cons, but its operands still run. As with scalar replacement, the optimizer need not reproduce heap exhaustion from that dead allocation. This does not authorize discarding `gensym`, which advances a counter, or an allocation with an unchecked dimension that can signal a bounds error.

Macro-generated primitives need permissions appropriate to the *particular expansion*. Unsigned wrapping addition is flushable, but checked signed addition must still signal overflow. Coalton does not require unused primitive floating-point arithmetic to raise hardware FP traps or update FP status flags. This narrow exception permits flushing those operations, not reassociating used operations or erasing conversions with independent failure modes, such as converting infinity to an integer.

The dead-result pass works on expressions, not just `lisp` forms. In a discarded position it keeps the evaluations still required in their original order. A saturated positional call to an immutable lexical function can therefore disappear without inlining, while an argument that reads a sample, mutates state, or transfers control stays at the call site. Boolean conditionals still select a single branch. Multiple values can all be discarded without discarding the effects that produced them.

Call summaries are inferred from the function body in its **definition** scope and cached only within the optimization pass. A recursive dependency does not prove termination. Unknown callbacks, keyword/default argument calls, and ordinary global calls stay conservative. Inlining or dictionary specialization can expose more known code; this inference does not freeze a redefinable function or record a new contract in its FASL.

### `:clonable`

With `:clonable t`, the compiler may copy the code into another function. Calling a copy **instead of** the original, with the same operands and dynamic context, must preserve values, effects, conditions, control flow, and observable compile/load-time behavior. This is a promise about the expanded Common Lisp, including macros. It excludes dependencies on unlisted lexical bindings, enclosing control targets, or the identity of the compiled occurrence. For example, incrementing a supplied counter is clonable; incrementing a private counter allocated by `load-time-value` is not.

Cloning code does not permit evaluating it more often, earlier, later, or not at all. `:clonable` and `:flushable` are independent. Neither one implies that a function object passed to Lisp will not escape.

The monomorphizer requires this permission for embedded Lisp in the body it proposes to clone, whether specializing dictionaries or callbacks. A callback copied into that body must meet the same requirement. The annotations do not change the meaning of Common Lisp declarations, explicit inlining directives, or `unsafe`.
