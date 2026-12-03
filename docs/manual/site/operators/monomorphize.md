---
title: "monomorphize"
description: "Monomorphization attribute for declarations and definitions."
hideMeta: true
weight: 72
---

`monomorphize` is a top-level optimization attribute that specializes polymorphic helper calls reachable from a [`declare`](/manual/operators/declare/) or [`define`](/manual/operators/define/) entry point.

## Syntax

```lisp
(monomorphize)
(declare ⟨name⟩ ⟨type⟩)

(monomorphize)
(define (⟨name⟩ ⟨arg⟩*)
  ⟨body⟩+)
```

## Semantics

- `(monomorphize)` takes no arguments and must appear immediately before a top-level `declare` or `define` form (and may be combined with [`inline`](/manual/operators/inline/)).
- It marks `⟨name⟩` as a root for Coalton's call-graph monomorphization pass during optimization.
- Starting from `⟨name⟩`, the monomorphizer looks for calls to known helpers with static typeclass dictionaries or callbacks alongside runtime arguments. In release mode this includes positional workers for functions declared with [`&key`](/manual/operators/keyword-tail/). The compiler can remove the static parameters from a specialized copy without inlining the helper into its caller.
- A saturated positional call can specialize on a monomorphic `fn` with no runtime captures. The helper calls the parameter directly (possibly inside a non-escaping local function) and must forward it unchanged in the same slot on every self-recursive call. Returning or storing the callback, exposing it to `lisp`, or passing an ordinary global function value does not qualify. A callback cannot transfer control to a block or loop outside itself.
- Callback specializations share a budget per callee and compilation unit. Once it is exhausted, later call sites can reuse an existing specialization or fall back to dictionary specialization without specializing the callback.
- The compiler reuses an existing specialization for the same static arguments, including on recursive calls. If recursion would require a new specialization of the same helper on the same call path, or the root's clone budget is exhausted, the call can stay generic.
- `monomorphize` is most effective on functions declared with a concrete type (or partially known types) whose implementation calls polymorphic, typeclass-constrained helpers (including recursive polymorphic functions that cannot be fully inlined).
- `monomorphize` does not alter program semantics.

## Examples

```lisp
(coalton-toplevel
  (monomorphize)
  (declare sum-doubles ((List F64) -> F64))
  (define (sum-doubles xs)
    (fold (fn (acc x) (+ acc x)) 0.0d0 xs)))
```

The specialized list fold still recurses, but no longer takes a function object on each iteration. A callback can also become capture-free **after** specialization: for example, the `+` passed to `fold!` inside `iter:sum!` no longer needs a local `Num` dictionary when the element type is known.

```lisp
(coalton-toplevel
  (monomorphize)
  (declare axpy (F32 * F32 * F32 -> F32))
  (define (axpy a x y)
    (+ (* a x) y)))
```

Here the body uses generic typeclass methods `+` and `*`, which would otherwise pass `Num F32` dictionaries or call generic helpers. With `(monomorphize)`, the calls are specialized and inlined to unboxed single-precision floating-point instructions, as shown in this ARM64 disassembly:

```
COALTON-USER> (disassemble #'axpy)
; disassembly for AXPY
; Size: 48 bytes. Origin: #x7021136678                        ; AXPY
; 78:       AA0A40F9         LDR R0, [THREAD, #16]            ; binding-stack-pointer
; 7C:       AA0B00F9         STR R0, [CFP, #16]

; 80:       6008221E         FMUL S0, S3, S2
; 84:       0028211E         FADD S0, S0, S1

; 88:       0100261E         FMOV WNL1, S0
; 8C:       217C60D3         LSL NL1, NL1, #32
; 90:       2A640091         ADD R0, NL1, #25
; 94:       FB031DAA         MOV CSP, CFP
; 98:       5F0300F1         CMP NULL, #0
; 9C:       BD7B40A9         LDP CFP, LR, [CFP]
; A0:       C0035FD6         RET
; A4:       E00120D4         BRK #15                          ; Invalid argument count trap
```

## Other notes

- The candidate table is shared by all roots in a `coalton-toplevel` unit. A particular callback binding and static dictionaries can reuse a clone; separate lambda expressions are not assumed to have the same identity merely because they look alike.
- During monomorphization, any matching [`specialize`](/manual/operators/specialize/) rules are also applied automatically once types become concrete.
- See [`inline`](/manual/operators/inline/), [`specialize`](/manual/operators/specialize/), and [Performance and Optimization](/manual/topics/performance-and-optimization/).
