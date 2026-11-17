# How type classes are compiled in Coalton

## Function calls
 
Type class constraints on functions are turned into additional parameters. These additional parameters are used to pass type class dictionaries. For example the following type `f :: (Num :a) (Ord :a) => :a * :a -> :a` would be compiled to the following lisp function definition.

```lisp
(defun f (G103 G104 A-27 B-28)
  ...)
```

Here `G103` and `G104` will hold the `Num` and `Ord` instance dictionaries for whichever `:a` is chosen by the caller. Immediate calls on constrained functions pass these dictionary arguments directly.
When a constrained function is used as a first-class value, Coalton keeps it as a
function value and binds the hidden dictionary arguments onto that value instead
of synthesizing a forwarding wrapper lambda.

## Classes

Each class defines a struct with fields for methods and superclasses. For instance `Num` looks like:

```lisp
(defstruct CLASS/NUM
  SUPER-0 ; holds CLASS/EQ
  +       ; remaining fields hold methods
  -
  *
  FROM-INT)
```

Classes also define stub functions for dispatching methods on a dictionary. Each stub function selects the correct field from a dict and forwards the remaining arguments. A field may hold a lazy field (see below), so the stub reads it with `field-value`. See the definition of the `+` stub function below:

```lisp
(defun + (dict a b)
  (funcall (field-value (CLASS/NUM-+ dict) dict) a b))
```

## Instances

Instances without constraints are compiled to variables.

```lisp
(defvar |INSTANCE/NUM INTEGER|
  (make-CLASS/NUM
   :SUPER-0 |INSTANCE/EQ INTEGER|
   :+ (lambda (a b)
        (cl:+ a b))
   :- (lambda (a b)
        (cl:- a b))
   :* (lambda (a b)
        (cl:* a b))
   :FROM-INT (lambda (a)
              a)))
```

Instances with constraints such as `Eq :a => (Eq (Optional :a))` are compiled to functions.

```lisp
(defun |INSTANCE/EQ OPTIONAL :A| (G105)
  (make-CLASS/NUM ...))
```

Each method definition in an instance is also compiled to a separate function.
These functions are used for static method calls. The `==` method on
`Eq :a => (Eq (Optional :a))` would be compiled to:

```lisp
(defun |INSTANCE/EQ OPTIONAL :A-=| (G106 a b)
  ...)
```

In an instance with a context, a method defined by an expression rather than as
a function, such as `(define next (make-counter seed))`, is stored as a lazy
field. The first time the method is used, the field calls a separate function,
`|INITIALIZER/INSTANCE/...-NEXT|`, with the dictionary and its context, and
keeps the result. Within that function the dictionary is the instance's own
evidence, so other methods of the instance are read from the same dictionary.
Keeping the initializer out of the constructor stops optimizations from moving
its work into dictionary construction, which would not terminate when the
initializer needs a dictionary whose superclass is the one being built. The
method's own function then builds a dictionary and calls the method through it,
so code compiled against an earlier function definition observes a
redefinition.

If the value restriction would keep the value from being polymorphic in one of
the method's own type variables, one stored value cannot serve every type that
callers choose. The type checker records such a method in the instance's
`recomputed-methods`, and its lazy field calls the initializer at each use
without keeping the result.

## Static method inlining

Coalton maintains a mapping of `(method, instance) -> static method`. These mappings are used to rewrite method calls on instances known at compile time.

* `(+ |INSTANCE/NUM INTEGER| 1 2)` becomes `(|INSTANCE/NUM INTEGER-+| 1 2)`
* `(== (|INSTANCE/EQ OPTIONAL :A| G106) (Some a) (Some b))` becomes `(|INSTANCE/EQ OPTIONAL :A-==| G106 (Some a) (Some b))`

Note that in the second example, the context variable `G106` become a parameter to `|INSTANCE/EQ OPTIONAL :A-==|`.

For an instance with a context, only methods defined as functions have such
mappings. A method whose class declares a value, such as `(pick :f)`, is not
rewritten where it is read at a function type: the method's function would need
that function's arguments as well as the context.
