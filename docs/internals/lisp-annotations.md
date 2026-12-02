# Lisp annotations

`(lisp [options] (-> ...) (bindings ...) body ...)` accepts an optional literal property list **before** its return specification. For example, `(lisp () (-> Integer) () 42)` is equivalent to `(lisp (-> Integer) () 42)`. The brackets here denote optional syntax, not a collection literal.

An option is a keyword followed by a literal value. The list must be proper and contain complete pairs; unknown keys, duplicate keys, and invalid values are source errors. Options are not evaluated. Omitting an option makes no promise.

The parser stores only validated options. They are metadata on the embedded Lisp node through renaming, typechecking, optimization, and storage of compiler IR in FASLs. They are not passed to the Common Lisp form.

## Supported options

No options are currently supported.
