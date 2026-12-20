---
title: "Configuring Coalton"
description: "Configuration options for controlling the Coalton compiler."
hideMeta: true
weight: 50
---

Coalton allows a bit of configuration. **For ordinary development, it is not necessary!** There are a few ways Coalton can be configured, but in this document, we will limit our discussion to configuration through the `:coalton-config` keyword.

## Example configuration through `:coalton-config`

The compiler reads the property list of `:coalton-config` when it loads. Set these properties before loading Coalton, for example in your Lisp system's init file (such as SBCL's `.sbclrc`). Here is an example configuration for day-to-day development:

```
(let ((config '((:compiler-mode                   "development")
                (:print-unicode                   t)
                (:perform-specialization          nil)
                (:emit-type-annotations           nil)
                (:print-types                     t)
                (:print-rewrites                  nil)
                (:auto-continue-redefinition      t)
                (:deprecation-warnings-as-errors  nil))))
  (setf (symbol-plist ':coalton-config) nil)
  (loop :for (key value) :in config
        :do (setf (get ':coalton-config key) value)))
```

This ensures Coalton is in development mode, turns off various optimizations, but enables printing of Coalton types when your code is being compiled. Here is another example configuration that one might use for working on high-performance code:

```
(let ((config '((:compiler-mode                 "release")
                (:print-unicode                 t)
                (:perform-specialization        t)
                (:emit-type-annotations         t)
                (:print-types                   t)
                (:print-rewrites                t))))
  (setf (symbol-plist ':coalton-config) nil)
  (loop :for (key value) :in config
        :do (setf (get ':coalton-config key) value)))
```

This puts Coalton in release mode, tells Coalton to perform specialization, tells Coalton to type-annotate all generated Lisp code, and tells Coalton to print information about what rewriting it's doing. This code will be very inflexible, and may take longer to compile, but may help diagnose issues pertaining to optimization and high performance.

## Options for `:coalton-config`

### `:compiler-mode`

This selects the mode for compiling Coalton code, including the standard library.
The same `coalton-compiler` FASLs work in either mode. When switching modes,
start a fresh Lisp and use a separate ASDF cache for the standard library and
your Coalton code, or recompile them.

Allowed options:
- `"development"`: Makes most things redefinable. Disables certain optimizations that impede interactive development. Functions default to the `:lisp` calling convention unless an explicit `(abi ...)` attribute is provided.
- `"release"`: Assumes most data structures are frozen. Enables certain optimizations, including automatic multi-entrypoint calling conventions (`:unpacked` and `:unboxed`) for composite and machine-typed functions.

Release mode assumes functions are not redefined. Use development mode for interactive redefinition.

### `:print-unicode`

This controls whether types are printed with Unicode characters, e.g., `:a → :b` versus `:a -> :b`.

Allowed options:
- `t`: Print with Unicode.
- `nil`: Don't.

### `:perform-specialization`

This controls whether specialization is performed. Certain functions in Coalton may be specialized with the `specialize` directive, which allows replacing a function call with a more specialized one if the argument and return types match a pattern. This usually results in more optimized code, especially for numerical code. This configuration option should not affect the semantics of your program.

Allowed options:
- `t`: Allow Coalton to specialize function calls.
- `nil`: Don't.

### `:emit-type-annotations`

This controls whether the generated Lisp code should be annotated with Lisp types (e.g., `declare`). This allows the host Lisp compiler to generate more efficient code with better error checking. However, it can increase compile time.

Allowed options:
- `t`: Allow Coalton to emit type declarations.
- `nil`: Don't emit type declarations.

### `:print-types`

This controls whether function and value types are printed as they're compiled. For example, with this option enabled, compiling the following code:

```
(coalton-toplevel
  (define (square x)
    (* x x))

  (define (unit? x)
    (and (<= 0 x) (<= x 1))))
```

will produce the following compilation output (with Unicode printing on):

```
;; UNIT? :: ∀ A. (ORD A) (NUM A) ⇒ (A → BOOLEAN)
;; SQUARE :: ∀ A. NUM A ⇒ (A → A)
```

Allowed options:
- `t`: Print function and value types during compilation.
- `nil`: Don't.

### `:print-rewrites`

This controls whether information about how the compiler rewrites code should be printed. This includes specialization, inlining, and calling-convention entrypoint generation and call-site rewriting information. This is noisy output and is used for performance debugging, typically. For example, this code:

```
(coalton-toplevel
  (inline)
  (define (double x)
    (* 2.0 x))

  (define (quadruple x)
    (double (double x))))
```

may display something like this in the compilation output:

```
;; Optimization run #1
;; Inlining method * -> COALTON/MATH/NUM::|INSTANCE/CLS:NUM SINGLE-FLOAT-COALTON/CLASSES:*|
;; Inlining COALTON/MATH/NUM::|INSTANCE/CLS:NUM SINGLE-FLOAT-COALTON/CLASSES:*|
;; Optimization run #2
;; Optimization run #1
;; Inlining DOUBLE
;; Inlining DOUBLE
;; Optimization run #2
;; Inlining method * -> COALTON/MATH/NUM::|INSTANCE/CLS:NUM SINGLE-FLOAT-COALTON/CLASSES:*|
;; Inlining method * -> COALTON/MATH/NUM::|INSTANCE/CLS:NUM SINGLE-FLOAT-COALTON/CLASSES:*|
;; Inlining COALTON/MATH/NUM::|INSTANCE/CLS:NUM SINGLE-FLOAT-COALTON/CLASSES:*|
;; Inlining COALTON/MATH/NUM::|INSTANCE/CLS:NUM SINGLE-FLOAT-COALTON/CLASSES:*|
;; Optimization run #3
;; DOUBLE :: (SINGLE-FLOAT → SINGLE-FLOAT)
;; QUADRUPLE :: (SINGLE-FLOAT → SINGLE-FLOAT)
```

The precise format of the output is not guaranteed.

Allowed options:
- `t`: Print rewriting information.
- `nil`: Don't.

### `:auto-continue-redefinition`

This controls whether to automatically continue with incompatible function redefinitions at the REPL instead of raising an error. This is useful for interactive development when you're experimenting with changing function signatures and don't want to be blocked by redefinition errors.

When an incompatible redefinition is detected (e.g., changing a function's type signature), Coalton will:
- With `nil` (default): Raise an error showing the detailed list of affected functions and provide restart options
- With `t`: Automatically continue with the redefinition and issue a concise warning showing only the count of affected functions

The warning message when auto-continuing shows only the count rather than listing all affected functions to keep the output concise, as the list could be quite long in a large codebase.

Example scenario where this is useful:
```lisp
;; Original definition
(coalton-toplevel
  (define (add x y)
    (+ x y)))

;; Later, changing the signature
(coalton-toplevel
  (define (add x y z)  ; Adding a third parameter
    (+ (+ x y) z)))
```

With `:auto-continue-redefinition` set to `t`, the second definition will succeed with a warning. With it set to `nil`, you'll get an error with restart options.

Allowed options:
- `t`: Automatically continue with incompatible redefinitions.
- `nil`: Raise an error and provide restart options (default).

### `:deprecation-warnings-as-errors`

This controls whether Coalton language deprecations are signaled as warnings or errors. Deprecation warnings are `coalton:deprecation-warning` conditions and are also Common Lisp `style-warning` conditions, so they can be muffled or handled with ordinary style warning handlers.

Allowed options:
- `t`: Signal Coalton deprecations as errors.
- `nil`: Signal Coalton deprecations as warnings (default).

## Delivering compiled executables

When saving a standalone executable image after all Coalton code has been compiled and loaded, you can call [`coalton:strip-compiler-metadata`](/manual/operators/strip-compiler-metadata/) to discard Coalton's compiler environment, docstrings, compiler hints, and (optionally) compiler-only packages before dumping the image.

## Further reading

More details about configuration can be found in the Coalton source code for [settings](https://github.com/coalton-lang/coalton/blob/main/src/settings.lisp).
