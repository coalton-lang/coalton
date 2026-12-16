---
title: "strip-compiler-metadata"
description: "Strip Coalton's compile-time metadata before delivering a compiled executable."
hideMeta: true
weight: 330
---

`strip-compiler-metadata` is a Common Lisp function that deletes Coalton's compile-time metadata—and optionally unloads Coalton's compiler-only packages—from the running Lisp image prior to saving a standalone executable.

## Syntax

```lisp
(strip-compiler-metadata &key (docstrings t)
                              (compiler-hints t)
                              (make-load-forms t)
                              (unload-packages nil))
```

## Semantics

- `strip-compiler-metadata` is an ordinary Common Lisp function (called outside `coalton`), intended to be invoked once after all Coalton systems have been loaded and before dumping an executable image (for example with `sb-ext:save-lisp-and-die` or `uiop:dump-image`).
- It clears Coalton's global compiler environment (`coalton-impl/entry:*global-environment*`) and internal compiler registries and caches, reclaiming stored compiler ASTs, typechecker tables, source locations, and redefinition-tracking graphs.
- Before clearing the global environment, it preserves compact `symbol -> source-name` lookup tables for types and classes so that runtime reflection via [`type-of`](/manual/operators/type-of/) and `coalton/show:Show` on `coalton/types:TypeScheme` continues to format names with their original casing.
- Compiled Coalton code, `coalton:call-coalton-function`, and [`set-type-printing-mode`](/manual/operators/set-type-printing-mode/) remain usable at runtime.
- After stripping, attempting to compile Coalton code, load Coalton FASL environment updates, or call environment-inspection helpers (such as [`describe-type-of`](/manual/operators/describe-type-of/), [`kind-of`](/manual/operators/kind-of/), or `print-value-db`) signals `coalton:compiler-metadata-stripped-error`. Its `coalton:compiler-metadata-stripped-error-operation` reader identifies the attempted operation.
- The keyword arguments control optional cleanup steps (all must be booleans):
  - `:docstrings` (default `t`): clears docstrings on Coalton-defined symbols and Coalton packages.
  - `:compiler-hints` (default `t`): clears Coalton compile-time symbol properties and, on SBCL when supported, clears saved inline expansions and `ftype` declarations on Coalton-defined symbols.
  - `:make-load-forms` (default `t`): removes `cl:make-load-form` methods specialized on Coalton types and compiler structures.
  - `:unload-packages` (default `nil`): when true, also unloads and deletes Coalton's compiler-only packages (such as parser, analysis, codegen, redefinition-detection, deriver, and documentation packages) while keeping Coalton's runtime kernel and runtime type-printing packages intact.
- Repeated calls are idempotent.

## Examples

```lisp
;; Strip compiler metadata before saving an executable on SBCL
(coalton:strip-compiler-metadata)
(sb-ext:save-lisp-and-die "my-program"
                          :toplevel #'my-app:main
                          :executable t)

;; Also unload Coalton's compiler-only packages for a smaller image
(coalton:strip-compiler-metadata :unload-packages t)
(sb-ext:save-lisp-and-die "my-program"
                          :toplevel #'my-app:main
                          :executable t)
```

## Other notes

- Unrelated Common Lisp definitions, docstrings, `make-load-form` methods, and third-party packages are not modified.
- If the `coalton:coalton` readtable is active when `strip-compiler-metadata` runs, it is reset to standard Common Lisp syntax so subsequent Lisp forms in the same delivery script continue to read cleanly.
- On Miser, Coalton automatically registers the `:coalton-compiler` feature with `miser-exe:define-executable-feature` at stripping level 2. Saving a world or executable with `miser-exe:save-executable` or `miser-exe:save-the-world` at level 2 or above strips Coalton's compiler metadata and unloads its compiler-only packages automatically unless `:keep-coalton-compiler t` is passed; docstring removal continues to follow Miser's `:documentation` / `:keep-documentation` setting.
