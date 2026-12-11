---
title: "Numbers and Math"
description: "A guide to numeric types, everyday arithmetic, and mathematical type classes in Coalton."
hideMeta: true
math: true
weight: 30
---

Coalton is statically typed and never performs implicit runtime coercion between
distinct numeric types, yet it supports overloaded numeric literals and fast
native arithmetic on machine types.

This article begins with a practical guide to everyday numbers and arithmetic in
Coalton, followed by a look at the algebraic type classes used for more advanced
mathematical programming.

{{<toc>}}

## Concrete Number Types

Coalton's built-in number types are available in `coalton-prelude` and compile
directly to their underlying Common Lisp representations:

| Type | Description | Overflow / Range |
|---|---|---|
| `Integer` | Arbitrary-precision signed integer | Unbounded (fixnum when small) |
| `I8`, `I16`, `I32`, `I64` | Signed fixed-width integers | Signals an error on overflow |
| `IFix` | Signed machine-sized fixnum | Signals an error on overflow |
| `U8`, `U16`, `U32`, `U64` | Unsigned fixed-width integers | Wraps modulo $2^w$ |
| `UFix` | Unsigned machine-sized fixnum | Wraps |
| `Bit` | Single bit (`0` or `1`) | Wraps modulo $2$ (`+` is XOR, `*` is AND) |
| `Fraction` | Exact reduced ratio of `Integer`s | Unbounded |
| `F32` | IEEE 754 single-precision float | Supports `nan` and `infinity` |
| `F64` | IEEE 754 double-precision float | Supports `nan` and `infinity` |
| `Complex :a` | Complex number with `:a` components | Native `(cl:complex ...)` where supported |

### Literals and Conversions

Integer literals such as `0`, `1`, and `42` are overloaded: they can stand for
any numeric type (`Integer`, `I32`, `F64`, `Fraction`, etc.) as long as the
surrounding code determines which type is needed. When unconstrained by
context, integer literals default to `Integer`. To pin a literal to a specific
type, use [`the`](/manual/operators/the/):

```lisp
(the I32 42)
(the F64 10)
```

Rational literals use Common Lisp ratio syntax (`1/2`, `-3/4`) and always have
type `Fraction`. Floating-point literals follow Common Lisp exponent markers:
`1.0f0` (or `1.0` in standard readtable settings) is `F32`, and `1.0d0` is
`F64`.

Because Coalton does not implicitly cast variables at runtime, mixing variables
of different number types in `+` or `*` is a type error. Instead, convert
explicitly:

- [`as`](/manual/operators/as/) (or `into` from `Into :a :b`): infallible,
  lossless conversion (e.g., `(as Integer (the I32 5))`).
- [`try-as`](/manual/operators/try-as/) (or `try-into` from `TryInto :a :b`):
  checked conversion returning `Result String :b` (e.g., `I64` to `I16`).
- `integral->num` (in `coalton/math/integral`): converts any integer type into
  any numeric type.
- `inexact/` and `fromfrac` (in `coalton/math/real`): converts integer ratios
  or `Fraction`s to floating-point types.

Notice that an expression like `(+ 0.5d0 10)` *does* typecheck without a cast:
`0.5d0` fixes the expression's type to `F64`, so the literal `10` is understood
at compile time as `10.0d0`.

---

## Everyday Arithmetic

For ordinary numerical code, four type classes cover nearly every function
signature you will write:

| Goal | Operations | Class Constraint |
|---|---|---|
| Add, subtract, multiply, use integer literals, test `==` | `+`, `-`, `neg`, `*`, `zero`, `one`, `from-int`, `==` | `Num :a` |
| Divide or take reciprocals | `/`, `recip`, `^^` | `Reciprocable :a` |
| Integer quotients, remainders, parity, bit shifts | `quot`, `rem`, `quotrem`, `div`, `mod`, `divmod`, `to-integer`, `even?`, `odd?`, `lsh`, `rsh` | `Integral :a` |
| Compare values or take extrema | `<`, `<=`, `>`, `>=`, `min`, `max` | `PartialOrd :a` (`abs` also needs `AdditiveGroup :a`) |

### Negation and Subtraction

Because Coalton functions have fixed arity, `-` is strictly a two-argument
subtraction operator (`(- a b)` computes $a - b$). To negate a single number `x`,
use `(neg x)`:

```lisp
(coalton (neg 5))         ; => -5
(coalton (- 10 3))        ; => 7
```

### Division: `/`, `general/`, `quot`, and `div`

Coalton distinguishes three kinds of division:

1. **Same-type division (`/` and `recip` from `Reciprocable :a`):**
   Divides two values of type `:a` and returns a value of the same type `:a`
   (and `(recip x)` computes `(/ 1 x)`).
   This works on `Fraction`, `F32`, `F64`, and `Complex :a`:
   ```lisp
   (coalton (/ 1.0d0 4.0d0))        ; => 0.25d0
   (coalton (recip (the Fraction 4))) ; => 1/4
   ```
   `Integer` does *not* support `/`, because dividing two integers (like `1` and
   `4`) does not generally produce an integer.
2. **Type-changing division (`general/` from `Dividable :arg :res`):**
   Divides two values of one type to produce a result of another type. For
   instance, `(Dividable Integer Fraction)` lets you divide two `Integer`s to
   get a `Fraction` (or use `exact/` from `coalton/math/real`, which is
   specialized to `Integer * Integer -> Fraction`).
3. **Integer division with remainder (`quot`/`rem` and `div`/`mod`):**
   For integer types (`Integral :a`), you can compute an integer quotient and
   remainder in two ways:
   - `quot` and `rem` truncate the quotient toward zero (matching Common Lisp
     `cl:truncate` and `cl:rem`).
   - `div` and `mod` floor the quotient toward negative infinity (matching
     Common Lisp `cl:floor` and `cl:mod`).
   - `quotrem` and `divmod` return both the quotient and remainder at once as
     multiple values:
     ```lisp
     (let (values q r) = (quotrem -17 5))
     ;; q = -3, r = -2
     (let (values d m) = (divmod -17 5))
     ;; d = -4, m = 3
     ```

### Exponentiation: `^`, `^^`, and `pow`

Coalton provides three exponentiation functions depending on what kind of
exponent you have:

- `(^ base power)`: Raises `base` to a non-negative integer `power` (e.g.,
  `(^ 2 10)` is `1024`, and `(^ 1.5d0 3)` is `3.375d0`).
- `(^^ base power)`: Raises a `Reciprocable` `base` (such as a `Fraction` or
  `F64`) to a signed integer `power`, allowing negative exponents (e.g.,
  `(^^ (the Fraction 2) -3)` is `1/8`).
- `(pow x y)`: Raises `x` to a non-integer power `y` of the same type (e.g.,
  `(pow 2.0d0 0.5d0)`).

### Rounding, Elementary Functions, and Complex Numbers

```mermaid
graph TD
    PartialOrd --> Ord
    Ord --> Bounded
    PartialOrd --> Quantizable
    Ring --> Quantizable
    Transfinite --> IEEEFloat
    Reciprocable --> Elementary
    Radical --> Elementary
    Exponentiable --> Elementary
    Trigonometric --> Elementary
    Ring --> ComplexComponent
```

#### Bounds and Infinities (`coalton/math/bounded`, `coalton/math/arith`)

Fixed-width integers have finite minimum and maximum values, while floating-point
and extended number systems represent infinite and indeterminate values:

- **`Bounded :a`**: types with minimum and maximum bounds (`min-bound`, `max-bound`).
- **`Transfinite :a`**: types with an infinity representation (`infinity`, `negative-infinity`, `infinite?`, `finite?`).
- **`IEEEFloat :a`**: floating-point types supporting IEEE 754 Not-a-Number (`nan`, `nan?`).

`F32`, `F64`, and `BigFloat` have `PartialOrd`, **not** `Ord`. When either
operand is NaN, `<`, `<=`, `>`, `>=`, and `==` all return `False`, and
`partial-compare` returns `None`. In particular `>=` is not the negation
of `<`. Use `nan?` to recognize NaN. Under Coalton's normal floating-point
environment, direct comparisons on known `F32` or `F64` operands specialize
to the native predicates without testing for NaN first. If host Lisp code
enables invalid-operation traps, a native comparison involving NaN may signal.

`min` and `max` ignore a single NaN; two NaNs give NaN. On a tie they
return the second operand. Positive and negative zero compare equal and
have the same hash.

Sorting needs a **total** order. Choose one explicitly with `sortBy`, or
wrap floats in `math:OrderedFloat` to use them as `OrdMap` or `OrdTree`
keys. Coalton's `math:float-total-compare` groups all NaNs before all
numbers and treats the two signed zeros as equal. This preserves the
numerical sorting convention; it does not sort by IEEE bit patterns.
An `IEEEFloat` type that provides `PartialOrd` must make every pair of
non-NaN values comparable for this policy to yield a total order.

```lisp
(coalton
  (map math:nan?
       (coalton/list:sortBy math:float-total-compare [2.0d0 math:nan -1.0d0])))
;; => (True False False)

(coalton
  (let ((key (math:OrderedFloat (the F64 math:nan))))
    (coalton/ordmap:lookup (coalton/ordmap:insert coalton/ordmap:empty key 7) key)))
;; => (Some 7)
```

In generic code, use `PartialOrd` for numerical predicates and `Ord` for
`<=>` or default sorting. To migrate a hand-written total order, change
`(define-instance (Ord T) ...)` to `(define-total-order T ...)` and keep
the existing `<=>` definition. The macro supplies both instances from
that one comparison. For a structural order, use `(derive Eq PartialOrd Ord)`.

#### Rounding and Approximation (`coalton/math/real`)

Real-valued types can be rounded to nearby integers or approximated to a chosen
number of binary digits in another numeric representation:

- **`Quantizable :a`**: rounding finite real values (or an instance's real projection) to `Integer`, e.g. `floor`, `ceiling`, `truncate`, `round`. The mathematical bounds on the result do not require neighboring integers to fit back into `:a`.
- **`Approximable :a :b`**: `(approx bits x)` guarantees *absolute* error at most $2^{-\mathtt{bits}}$, component by component. It signals an error when it cannot certify that bound. For example, no `F32` lies within $1/2$ of the integer $16777217$. Use `from-int`, `fromfrac`, or `big-float:round-to-f32` / `round-to-f64` for ordinary rounded conversion without this guarantee.
- **`Rationalizable :a`**: `(simplest-fraction bits x)` returns a fraction of least positive denominator in the **closed** tolerance interval, breaking ties by least absolute numerator. `simplest-fraction-between` takes two exact rational endpoints. `CReal` supplies an approximation oracle, not decidable endpoint comparisons: use `rational-approx` or `cr:rationalize` for a guaranteed approximation without global minimality.

Computable reals (`cr` below is `coalton/xmath/computable-reals`) have `Ring`
but not `Eq`, `PartialOrd`, `Ord`, `Num`, or `Hash`. Instead of setting a comparison
threshold, pass a bit budget to `(cr:compare-at bits x y)`. It returns
`Some LT` or `Some GT` only for strictly separated enclosures, `Some EQ` for
equal stored rationals, and `None` if the budget does not settle the order.
Here `None` means *unknown at this precision*, not unordered as with NaN.
For example, `(cr:compare-at 0 (into 1/3) (/ 2 6))` certifies equality;
comparing an opaque value such as `(sqrt 2)` with itself does not.
`cr:floor-at`, `cr:ceiling-at`, `cr:truncate-at`, and `cr:round-at` likewise
take `bits` and a `CReal` and return an `Optional Integer` rather than guessing
at a rounding boundary.

#### Roots, Exponentials, and Trigonometry (`coalton/math/elementary`)

Elementary transcendental and algebraic functions are grouped by capability so
that types like polynomials, power series, or real algebraic numbers can
implement the subset they support:

- **`Radical :a`**: square roots, $n$th roots and hypotenuses (`sqrt`, `nth-root`, `hypot`).
- **`Exponentiable :a`**: exponentials, logarithms, and hyperbolic functions (e.g., `exp`, `ln`, `pow`, `sinh`, `cosh`).
- **`Trigonometric :a`**: trigonometric and inverse trigonometric functions (e.g., `sin`, `cos`, `tan`, `atan`).
- **`Polar :a`**: principal angle (`phase`) and decomposition (`polar`). `magnitude` and `cis` need only `ComplexComponent` with `Radical` and `Trigonometric`, respectively.
- **`Elementary :a`**: mathematical constants `pi` ($\pi$) and `ee` ($e$) on types supporting all elementary operations.

`magnitude` uses the scalar `hypot` method, so it avoids unnecessary overflow
even in polymorphic code. The hyperbolic functions likewise dispatch through
`Exponentiable`, and `atan2` through `Elementary`. Only the `atan2` method
requires `PartialOrd`, not the entire class. To retain the algebraic formulas in
custom instances, forward these methods to their `canonical-` counterparts
(for example, `canonical-hypot`, `canonical-sinh`, or `canonical-atan2`).
These helpers compose ordinary operations; they do not promise single rounding.
Identities for logarithms, roots and inverse functions assume the appropriate
real domain or complex branch; they are not bitwise identities for rounded numbers.

For `BigFloat`, a **single** arithmetic or real elementary operation in
`rndu`, `rndd`, `rndz`, or `rnda` returns the correctly rounded value at the
selected precision or signals `big-float:uncertified-rounding`. Up and down
mean the *nearest* representable upper and lower neighbors, not just bounds.
This includes `pow`, `hypot`, the hyperbolic functions, `atan2`, and the
constants `pi` and `ee`. For example, the fourth root of a stored $81$ is
exactly $3$ in either direction at four bits. The proof is for the stored
operands: `^`, `^^`, the `canonical-` formulas, and generic complex arithmetic
compose separately rounded operations. Nearest-mode transcendental results
retain their existing approximation semantics. See the
[BigFloat README](https://github.com/coalton-lang/coalton/tree/main/xmath/big-float)
for supported ranges, exact shortcuts, and refinement limits.

#### Complex Numbers (`coalton/math/complex`)

Any numeric type implementing `ComplexComponent` can serve as the real and
imaginary parts of `(Complex :a)` (using specialized native Common Lisp complex
representations where available):

- **`ComplexComponent :a`**: types that can form `Complex :a` numbers (constructed with `complex`, destructured with `real-part` and `imag-part`, with imaginary unit `ii`).

`ComplexComponent` requires `Ring`, not `Num`. For equality on `Complex :a`,
require `Eq :a` as well. In particular `Complex CReal` supports arithmetic
and magnitude, but not equality or principal phase.

---

## Defining Your Own Number Type

To overload just `+`, implement `HasAdd`; you need not define a zero or
multiplication. For an ordinary number type, the `define-num` macro from
`coalton/classes` needs an `Eq` instance and definitions of `+`, `-`, `*`,
and `from-int`. It derives `zero`, `one`, and `neg` from `from-int` and `-`
unless you supply them:

```lisp
(coalton-toplevel
  (derive Eq)
  (repr :transparent)
  (define-type Mod7
    (%Mod7 Integer))

  (declare mod7 (Integer -> Mod7))
  (define (mod7 n)
    (%Mod7 (coalton/math:mod n 7)))

  (define-num Mod7
    (define (+ (%Mod7 a) (%Mod7 b)) (mod7 (+ a b)))
    (define (- (%Mod7 a) (%Mod7 b)) (mod7 (- a b)))
    (define (* (%Mod7 a) (%Mod7 b)) (mod7 (* a b)))
    (define (from-int n)            (mod7 n))))

(coalton (== (+ (mod7 6) 3) (mod7 2))) ; => True
```

Keep the raw constructor `%Mod7` private. The public `mod7` reduces its
argument to the range 0 through 6, so derived equality compares residues correctly.

If your type has a more direct way to construct `zero` or `one` or to compute
`neg`, you can include `(define zero ...)`, `(define one ...)`, or
`(define (neg x) ...)` inside the `define-num` form as well.

---

## The Algebraic Class Hierarchy

> [!NOTE]
> This section covers slightly more advanced mathematics, drawing primarily on
> concepts from abstract algebra (such as groups, semirings, rings, modules, and
> integral domains). If you are only writing everyday numerical code, the classes
> in [Everyday Arithmetic](#everyday-arithmetic) and `define-num` above are all
> you need.

When writing generic mathematical code—or implementing types like vectors,
matrices, tropical weights, or polynomials that are *not* full rings with
equality—you can constrain functions to the exact algebraic structure they need.

Most of these numerical and algebraic classes carry mathematical laws
(associativity, identity, inverse, distributivity, and so on) that generic
algorithms rely on. When implementing instances for your own types, your
implementations should respect the laws outlined in each class's documentation
in the [Standard Library Reference](/reference/).

### Additive and Multiplicative Classes (`coalton/classes`)

If a function only calls `+`, it needs `HasAdd :a`; if it only calls `*`, it
needs `HasMul :a`. Neither constraint supplies an identity or permits changing
the order or grouping of operations. For example, an entrywise matrix sum can
check the two shapes at runtime without needing a matrix `zero`. Summing a
possibly empty list without an explicit seed, on the other hand, needs `Additive`.
Use `zero` for that identity: the integer literal `0` requires `Ring`.

```mermaid
graph TD
    HasAdd --> Additive
    HasMul --> Multiplicative
    Additive --> AdditiveGroup
    Additive --> Semiring
    Multiplicative --> Semiring
    AdditiveGroup --> Ring
    Semiring --> Ring
    Ring --> Num
    Eq --> Num
```

| Class | Methods | Typical Examples |
|---|---|---|
| `HasAdd :a` | `+` | Two values that can be added, including matrices of matching shape |
| `HasMul :a` | `*` | Two values that can be multiplied, including matrices with matching inner dimensions |
| `Additive :a` | `zero` | Numbers, fixed-dimensional vectors, polynomials |
| `AdditiveGroup :a` | `-`, `neg` | Displacements, vectors, signed numbers |
| `Multiplicative :a` | `one` | Numbers, endomorphisms of a fixed space |
| `Semiring :a` | — | Natural numbers, tropical $(\min, +)$ semiring, polynomials over a semiring |
| `Ring :a` | `from-int` | Integers, computable reals (`CReal`), formal power series |
| `Num :a` | — | `Integer`, `Fraction`, `F32`, `F64`, `Complex :a`, `Polynomial :a` |

When defining instances manually, put `+` in `HasAdd` and `zero` in
`Additive`; likewise, put `*` in `HasMul` and `one` in `Multiplicative`.
The `define-ring` and `define-num` shorthands still accept the same methods.
For instance, a 2D vector can support `+`, `-`, `neg`, and `list:sum`
without defining a vector-vector `*` or `from-int`:

```lisp
(coalton-toplevel
  (derive Eq)
  (define-struct Vec2
    (x F64)
    (y F64))

  (define-instance (HasAdd Vec2)
    (define (+ (Vec2 x1 y1) (Vec2 x2 y2))
      (Vec2 (+ x1 x2) (+ y1 y2))))

  (define-instance (Additive Vec2)
    (define zero (Vec2 0.0d0 0.0d0)))

  (define-instance (AdditiveGroup Vec2)
    (define (- (Vec2 x1 y1) (Vec2 x2 y2))
      (Vec2 (- x1 x2) (- y1 y2)))
    (define (neg (Vec2 x y))
      (Vec2 (neg x) (neg y)))))
```

### Conjugation, Modules, and Inner-Product Spaces (`coalton/math/arith`)

Linear structures where a scalar `:s` acts on a vector or module element `:v`
are expressed with multi-parameter classes in `coalton/math/arith`:

```mermaid
graph TD
    Scale["Scale :s :v"] --> Module["Module :r :m"]
    Ring["Ring :r"] --> Module
    Ring --> ConjugateRing["ConjugateRing :k"]
    AdditiveGroup["AdditiveGroup :m"] --> Module
    Module --> VectorSpace["VectorSpace :k :v"]
    DivisionRing["DivisionRing :k"] --> VectorSpace
    VectorSpace --> InnerSpace["InnerSpace :k :v"]
    Module --> HermitianForm["HermitianForm :k :v"]
    ConjugateRing --> HermitianForm
    HermitianForm --> InnerSpace
```

- **`ConjugateRing :a`**:
  A ring with an involutive anti-automorphism `(conjugate x)` (a $\ast$-ring or
  "star ring"). On real types, `conjugate` is the identity; on `Complex :a`,
  it maps $a + bi \mapsto a - bi$.
- **`Scale :s :v`**:
  Left scaling `(scale c v)` of `:v` by `:s`.
- **`Module :r :m`**:
  A module `:m` over a ring `:r`.
- **`VectorSpace :k :v`**:
  Every left module over a `DivisionRing` is automatically a vector space.
  The vector type need not determine a unique scalar field: `Complex Fraction`
  is a vector space over both `Fraction` and `Complex Fraction`.
- **`HermitianForm :k :v`**:
  Provides `(inner-product x y)`, conjugate symmetric and left-linear in `y`.
  The standard coordinate form is $\langle x,y\rangle=\sum_i y_i\overline{x_i}$;
  reversing these factors is not equivalent for quaternion scalars. Where
  several forms exist, annotate the result type to select the scalar field.
- **`InnerSpace :k :v`**:
  A vector space with a nondegenerate Hermitian form: only the zero vector
  is orthogonal to *every* vector. This does not forbid a nonzero vector
  from being orthogonal to *itself*. `try-gram-schmidt` reports such a pivot
  as `None`, rather than treating it as linear dependence.

Continuing our `Vec2` example above, its numerical dot product needs no claim
that `F64` is an exact division ring:

```lisp
(coalton-toplevel
  (define-instance (math:Scale F64 Vec2)
    (define (math:scale k (Vec2 x y))
      (Vec2 (* k x) (* k y))))

  (define-instance (math:Module F64 Vec2))

  (define-instance (math:HermitianForm F64 Vec2)
    (define (math:inner-product (Vec2 x1 y1) (Vec2 x2 y2))
      (+ (* x1 x2) (* y1 y2)))))
```

For restriction of scalars, no wrapper or new vector representation is needed:

```lisp
(coalton
 (let ((z (math:complex (the Fraction 1) 2)))
  (values (math:scale (the Fraction 2) z)              ; 2 + 4i
          (math:scale (the (Complex Fraction) math:ii) z) ; -2 + i
          (the Fraction (math:inner-product z z))       ; 5
          (the (Complex Fraction) (math:inner-product z z))))) ; 5 + 0i
```

### GCD Domains, Euclidean Domains, and Integers (`coalton/math/integral`)

Machine division and exact domain arithmetic are separate interfaces:

```mermaid
graph TD
    CommutativeRing --> GcdDomain
    GcdDomain --> EuclideanDomain
    QuotRem --> EuclideanDomain
    QuotRem --> Remainder
    Remainder --> Integral
    Num --> Integral
    Ord --> Integral
    Reciprocable --> DivisionRing
    DivisionRing --> Field
    GcdDomain --> Field
```

- **`GcdDomain :a`**:
  Provides canonical unit decomposition `x == (* (unit-part x) (normal-part x))`,
  exact division `(exact-quot a b)` returning `Optional :a` (plus `(exact-div a b)`),
  and greatest common divisor `(gcd a b)` (plus derived `(lcm a b)`).
  - For `Integer`, `unit-part` is the sign ($\pm 1$) and `normal-part` is `abs`.
  - For Gaussian integers `Complex Integer`, `normal-part` rotates nonzero
    elements into the first quadrant $\{a + bi : a > 0, b \ge 0\}$.
  - For polynomials `Polynomial :a` over any `GcdDomain :a`, `normal-part`
    unit-normalizes the leading coefficient (making polynomials over a field
    monic, and polynomials over `Integer` have positive leading coefficient),
    and `gcd` uses Gauss's lemma and primitive pseudo-remainder sequences.
- **`EuclideanDomain :a`**:
  Adds a degree/norm measure `(euclidean-degree x)` returning `Integer` and
  Euclidean division with remainder (`quotrem`, `quot`, `rem`). Enables
  `(extended-gcd a b)`, which returns `(values g s t)` satisfying Bézout's
  identity $g = \gcd(a, b) = sa + tb$. Implemented by `Integer`,
  `Complex Integer`, and `Polynomial :k` over an exact field `:k` with `Eq`.
- **`QuotRem :a`**:
  Supplies `quot`, `rem`, and `quotrem` without promising that multiplication
  and division reconstruct exactly.
- **`Remainder :a`**:
  Adds floored division (`div`, `mod`, `divmod`).
- **`Integral :int`**:
  Ordered integer types that convert to `Integer` via `to-integer`.

For example, `U8` multiplies modulo 256; $16 \cdot 16 = 0$ in this ring.
To multiply two bytes modulo 251, widen the **operands**, not their product:

```lisp
(coalton
  (let ((a (the U8 200)))
    (coalton/xmath/modular:mod-mul (math:to-integer a) (math:to-integer a) 251)))
;; => 91
```

`Reciprocable` alone promises neither exactness nor an inverse for every
nonzero element. A nonzero dual number with zero primal part is not a unit.
Use `DivisionRing` when any nonzero pivot must be invertible, `Field` when
multiplication must also commute, and `CharacteristicZero` when nonzero
integers must stay nonzero. `Fraction` satisfies all three; `Bit` is an
exact field of characteristic two. Neither `F64` nor a polynomial with `F64`
coefficients provides exact domain arithmetic. For numerical row reduction,
`coalton/xmath/matrix:rref-with` accepts an explicit zero test but still picks
the first admissible row. To solve a square `F64` system, use
[`solve-pivoted` or `solve-pivoted-vector`](#solving-a-square-floating-point-system).

Integration only needs rational scalar factors: `RationalScalars` can represent
them exactly or with rounding. Its exact refinement `RationalAlgebra` does
not require division by arbitrary coefficients: $\mathbb{Q}[t]$, for example,
allows integration of polynomials in another variable even though $t$ is not
invertible. Formal elementary recurrences additionally need commuting coefficients.

---

## Extended Mathematics (`coalton/xmath`)

For applications in scientific computing, symbolic algebra, automatic
differentiation, and exact geometry, load the `"coalton/xmath"` ASDF system:

```lisp
(ql:quickload "coalton/xmath")
```

`coalton/xmath` provides:

- **`coalton/xmath/polynomial`**: Univariate and recursive multivariate
  polynomials ($R[x]$ and $R[x][y]\cdots$), including polynomial GCDs,
  resultants, and square-free factorization. `mul-low` and `pow-low`
  compute only terms of degree below an exclusive bound, without division.
  This bounds the output, not how many input coefficients are known.
  `map-coefficients` can change the coefficient type: the function must
  send zero to zero, since a polynomial may omit trailing zeros.
- **`coalton/xmath/polynomial-factor`**: [Complete univariate factorization](#factoring-a-polynomial-completely)
  over finite fields, the integers, and the rationals.
- **`coalton/xmath/number-field`**: [Arithmetic in a number field](#working-in-a-number-field),
  including trace, norm, and minimal polynomials.
- **`coalton/xmath/ratio`**: Reduced fractions over any GCD domain (such as
  rational functions $p(x)/q(x)$ and Gaussian rationals), along with partial
  fraction decomposition and Hermite reduction for symbolic rational integration.
- **`coalton/xmath/power-series`**: [Lazy formal power series](#formal-and-analytic-power-series)
  $\sum_{n=0}^{\infty} a_n x^n$ with algebraic, transcendental, and calculus
  operations, composition, and Lagrange series reversion.
- **`coalton/xmath/matrix`**: Dense matrices over semirings, rings, GCD domains,
  and fields, supporting fraction-free determinants and characteristic
  polynomials, linear system solving, and Gram–Schmidt orthogonalization.
  A matrix always has a concrete shape. `+` and `*` check the operand shapes,
  and `==` compares dimensions as well as entries. Use `zero-matrix` and
  `identity-matrix` instead of bare `zero`, `one`, or a matrix literal.
  `mat-sub`, `mat-neg`, `mat-pow`, and `adjoint` need no dimensionless
  constants; `zero-matrix?` tests the entries of any shape.
- **`coalton/xmath/semiring-graph`**: [Weighted graphs and automata](#weighted-graphs-and-automata),
  including exact-length walks and all-pairs closure.
- **`coalton/xmath/normal-form`**, **`coalton/xmath/lattice`**, and
  **`coalton/xmath/pslq`**: [Hermite and Smith normal forms](#hermite-and-smith-normal-forms),
  [LLL lattice reduction](#lll-lattice-reduction), and
  [integer relations with PSLQ](#integer-relations-with-pslq).
- **`coalton/xmath/differential`**: Differential rings, Wronskians, linear
  differential operators $A[\partial; \, '\,]$, and power-series solutions of
  linear ordinary differential equations.
- **`coalton/xmath/groebner`**: Sparse multivariate polynomials under standard
  monomial orderings and Buchberger's algorithm for reduced Gröbner bases.
- **`coalton/xmath/modular`**: Modular arithmetic, the Chinese Remainder Theorem
  over Euclidean domains, and Lagrange polynomial interpolation.
- **`coalton/xmath/integer-factorization`**: [Integer factorization and primality](#integer-factorization-and-primality)
  with distinct results for proofs and probable primes.
- **`coalton/xmath/quotient`** and **`coalton/xmath/finite-field`**:
  [Residue rings and finite fields](#residue-rings-and-finite-fields), including
  polynomial extensions and exact number-theoretic transforms.
- **`coalton/xmath/recurrence`**: Padé rational approximants, Berlekamp–Massey
  recurrence synthesis, fast linear recurrence evaluation, difference calculus,
  and Gosper's algorithm for indefinite hypergeometric summation.
- **`coalton/xmath/quaternion`**: Hamilton's quaternions
  $w + x\mathbf{i} + y\mathbf{j} + z\mathbf{k}$ and 3D spatial rotations.
- **`coalton/xmath/clifford-algebra`**: [Clifford products and their metrics](#clifford-products-and-their-metrics).
  Compute with multivector coordinates and a runtime metric, or use ordinary
  multiplication in a fixed geometric algebra.
- **`coalton/xmath/real-algebraic`**: Exact real algebraic numbers represented by
  defining polynomials and certified isolating intervals.
- **`coalton/xmath/dual`** and **`coalton/xmath/hyperdual`**: Algebraic dual
  numbers and [forward-mode automatic differentiation](#forward-mode-differentiation).
- **`coalton/xmath/big-float`**, **`coalton/xmath/dyadic`**, and
  **`coalton/xmath/computable-reals`**: Arbitrary-precision floating-point,
  dyadic rationals $m \cdot 2^k$, and constructive real arithmetic.
- **`coalton/xmath/fft`**: Fast Fourier transforms over rings with roots of
  unity.

## Advanced Topics and Examples

After loading `"coalton/xmath"`, evaluate this setup once at the Lisp REPL.
The short names below are local to the example package; `nf` refers to matrix
normal forms and `nfield` to algebraic number fields.

```lisp
(cl:defpackage #:advanced-math-examples
  (:use #:coalton #:coalton-prelude)
  (:local-nicknames (#:mat #:coalton/xmath/matrix)
                    (#:dual #:coalton/xmath/dual)
                    (#:gb #:coalton/xmath/groebner)
                    (#:sg #:coalton/xmath/semiring-graph)
                    (#:qr #:coalton/xmath/quotient)
                    (#:ff #:coalton/xmath/finite-field)
                    (#:cliff #:coalton/xmath/clifford-algebra)
                    (#:vec #:coalton/vector)
                    (#:ifact #:coalton/xmath/integer-factorization)
                    (#:poly #:coalton/xmath/polynomial)
                    (#:ps #:coalton/xmath/power-series)
                    (#:factor #:coalton/xmath/polynomial-factor)
                    (#:nfield #:coalton/xmath/number-field)
                    (#:nf #:coalton/xmath/normal-form)
                    (#:lattice #:coalton/xmath/lattice)
                    (#:pslq #:coalton/xmath/pslq)
                    (#:ra #:coalton/xmath/real-algebraic)
                    (#:cr #:coalton/xmath/computable-reals)))
(cl:in-package #:advanced-math-examples)
(named-readtables:in-readtable coalton:coalton)
```

### Refining an exact linear system

The solutions of $x+2y=3$ over the rationals are $(3,0)+t(-2,1)$.
`solve-affine` returns this particular point and basis, or `None` when
the equations are inconsistent. To impose $y=1$ without re-solving the
first equation, evaluate the new row on the point and each direction:

```lisp
(coalton
  (progn
    (let a = (mat:from-rows [[(the Fraction 1) 2]]))
    (let (Tuple point basis) = (unwrap (mat:solve-affine a [3])))
    (let y = (fn (v) (coalton/list:nth 1 v)))
    (mat:impose-row
      (fn (u v s) (coalton/list:zipWith (fn (ui vi) (- ui (* vi s))) u v))
      (- (y point) 1) point (map (fn (v) #[v (y v)]) basis))))
;; => (Some #[[1 1] []])
```

An empty basis means the solution is unique. `impose-row` removes the
first direction on which the row is nonzero and preserves the order of
the others. The subtraction callback lets the same operation work on
other representations: for polynomials over a field, use
`(fn (u v s) (- u (scale s v)))`. With a non-mutating callback the old
space remains available, including when the new row is inconsistent.

### Solving a square floating-point system

The first coefficient below is nonzero, but dividing by it would magnify
roundoff. `solve-pivoted-vector` exchanges the rows before eliminating:

```lisp
(coalton
  (let ((a (mat:from-rows [[1.0d-20 1] [1 1]])))
    (mat:solve-pivoted-vector 1.0d-12 a [1 2])))
;; => (Ok #[(1.0d0 1.0d0) 0.0d0])
```

The first argument is a dimensionless tolerance you choose, finite and in
$[0,1)$. For each nonzero row of $A$, the solver divides the entire equation
by the largest absolute coefficient in that row. In each column it then chooses
the largest remaining pivot magnitude. If that magnitude is at most the tolerance,
it returns `(Err (mat:SmallPivot k))` for zero-based column $k$, not an exact rank.
Zero tolerance rejects only a computed zero pivot.

The second value in `Tuple` is the **absolute residual** $\|Ax-b\|_\infty$,
computed in `F64` using the original inputs. It does not divide by $\|b\|$:
a successful solve with $b=0$ gives the zero vector and residual zero. Even
the zero residual above is rounded ($1+10^{-20}$ rounds to $1$); it does
not certify the solution or bound its error. For multiple right-hand sides,
`(mat:solve-pivoted tolerance a b)` takes their columns as a matrix and
reports the largest of their residuals. Neither function changes its inputs.
Both return an error for mismatched dimensions, an invalid tolerance, or
non-finite entries or arithmetic (including overflow in the residual).

### Forward-mode differentiation

Use `Dual` for algebra. Equality and hashing include both coefficients, so
`(dual:Dual 0 1)` is nonzero: a polynomial with this leading coefficient
retains its degree. There is no default ordering on dual numbers.

Use `AD` to differentiate an ordinary scalar calculation. It wraps `Dual`
without changing its runtime representation, but comparisons and hashing
inspect only the primal value. `d-x` differentiates the branch that runs;
it does not check that the function is differentiable at a branch boundary.
If a callback was explicitly typed `Dual :a -> Dual :a`, change its
signature to `AD :a -> AD :a`, or seed the algebraic calculation directly
with `(dual:dual-part (f (dual:Dual x one)))`.

```lisp
(coalton (dual:d-x (fn (x) (if (< x 0) (neg (* x x)) (* x x))) -3))
;; => 6
```

A zero test inside a library can affect the propagated tangent even when the
scalar function is smooth. Constructing a constant sparse polynomial and
evaluating it gives back its coefficient. The empty exponent list below
denotes the constant monomial:

```lisp
(coalton-toplevel
  (define (sparse-identity x)
    (gb:mpoly-evaluate (gb:mpoly [#[x []]]) [])))

(coalton (dual:d-x sparse-identity (the Fraction 0))) ; => 0
(coalton (dual:dual-part (sparse-identity (dual:Dual (the Fraction 0) 1)))) ; => 1
```

With `AD`, the sparse constructor sees a zero primal and drops the term,
including its tangent. With `Dual`, the coefficient is the nonzero
infinitesimal, so it survives and gives the derivative of the identity.

`d-x-map` calls the function once with a unit tangent and extracts the
derivative at each position of the result. The result constructor can be any
`Functor`, not just `List`:

```lisp
(coalton (the (List Integer)
           (dual:d-x-map (fn (x) [(* x x) (* x (* x x))]) 3)))
;; => (6 27)

(coalton (dual:d-x-map (fn (x) (if (> x 0) (Some (* x x)) None)) 3))
;; => (Some 6)
```

`Hyperdual` in `coalton/xmath/hyperdual` uses nested `AD` values so that
second and mixed partials follow the same primal branches. For algebraic
equality on all four coefficients, use `Dual (Dual :a)` instead.

### Formal and analytic power series

A `PowerSeries` supplies a coefficient for every degree. There is no `Eq`
instance: $x^{16}$ and $0$ agree in their first 16 coefficients, but their
derivatives do not. `(ps:series-approx-equal? n f g)` asks whether
$f\equiv g\pmod{x^n}$, using **coefficient equality**, not a floating-point
tolerance. For coefficientwise arithmetic, the Cauchy product, and integer
literals no series equality is needed.

In $R[[x]]$, a denominator $g$ is invertible exactly when $g(0)$ is a
unit of $R$. Ordinary division computes $f g^{-1}$, with the inverse on
the **right** even if coefficients do not commute. Thus $x/x$ is not an
ordinary division. To cancel $x^v$, use `(ps:series-divide-through m f g)`.
It searches degrees $0$ through $m$ **inclusive**, requires the first
nonzero denominator coefficient to be a unit, and rejects a numerator of
smaller valuation. If both prefixes vanish, the valuation is still unknown;
the operation signals an error rather than declaring $g=0$. Here the
coefficient zero test must recognize algebraic zero; a tolerance or an
equality that compares only part of a coefficient is not a valuation test.

For example, the Catalan generating function
$C=(1-\sqrt{1-4x})/(2x)$ needs exactly one degree of cancellation.
Its square root has constant term one and needs no scalar root operation:

```lisp
(coalton
  (let ((x (the (ps:PowerSeries Fraction) ps:series-var)))
    (let ((r (ps:series-sqrt (- 1 (* 4 x)))))
      (ps:series-prefix 7 (ps:series-divide-through 1 (- 1 r) (* 2 x))))))
;; => (1 1 2 5 14 42 132)
```

The ordinary elementary functions instead start at the **scalar center**
$c=f(0)$. For example, $\exp(1+x)=e+ex+ex^2/2+\cdots$ and
$\ln(2+x)=\ln 2+x/2-x^2/8+\cdots$:

```lisp
(coalton
  (let ((x (the (ps:PowerSeries F64) ps:series-var)))
    (values (ps:series-prefix 3 (exp (+ 1 x)))
            (ps:series-prefix 3 (ln (+ 2 x))))))
;; => approximately (2.71828 2.71828 1.35914), (0.69315 0.5 -0.125)
```

Higher coefficients follow from differential equations. For $E=\exp(f)$,
$E_0=\exp(c)$ and $n E_n=\sum_{k=1}^n k f_k E_{n-k}$. For a root $r^m=f$,
the scalar root picks the branch and $m f r'=f'r$ determines the rest.
These are local expansions: $\ln(f)$ and nontrivial roots require a unit
center, $\arcsin$ is singular at $\pm1$, and $\log_b(f)$ needs $\ln(b(0))$
invertible. A singular center such as $\sqrt{x^2}$ is not a request to
search the input for a special cancellation. Out-of-domain scalar values
and rounding have the meaning of the coefficient type.

Over $\mathbb Q$, or even $\mathbb Q[t]$, no scalar transcendental
functions are needed for **normalized** expansions. For $u(0)=0$ use
`ps:series-exp`, `series-sin`, `series-cos`, `series-tan`, `series-asin`,
`series-atan`, or the hyperbolic functions `series-sinh`, `series-cosh`,
`series-tanh`, `series-asinh`, and `series-atanh`. For $a(0)=1$ use
`ps:series-ln`, `series-sqrt`, `series-nth-root`, or `series-pow`. For
example, the logarithm integrates $a'/a$ starting at zero; the inverse
of $a$ needs no division of coefficients because $a(0)=1$. An $\arccos$
at zero, in contrast, would require $\pi/2$ in the coefficient ring.

### Weighted graphs and automata

From vertex 0 to vertex 2, the direct edge costs 9. The two-edge route
through vertex 1 costs $4+(-1)=3$. Min-plus weights let us ask both questions
of the same graph:

```lisp
(coalton
  (let ((routes (sg:graph 3 [(sg:Edge 0 1 (sg:MinFinite 4))
                             (sg:Edge 1 2 (sg:MinFinite -1))
                             (sg:Edge 0 2 (sg:MinFinite 9))])))
    (Tuple (mat:entry (sg:walks-of-length 1 routes) 0 2)
           (mat:entry (sg:all-pairs-closure routes) 0 2))))
;; => #[(MinFinite 9) (MinFinite 3)]
```

A missing route is `MinNoPath`; a route that can pass through a negative
cycle is `MinUnbounded`. With integer weights, multiplication instead
multiplies along a walk and addition sums over alternatives. For a finite
word, an automaton counts only walks whose labels match:

```lisp
(coalton
  (let ((machine (sg:automaton [(the Integer 1) 0]
                   [(sg:Transition 0 #\a 1 2) (sg:Transition 0 #\a 1 3)
                    (sg:Transition 1 #\b 1 4)]
                   [0 1])))
    (values (sg:word-weight machine [#\a #\b])
            (sg:word-weight machine [#\b #\a]))))
;; => 20, 0: (2 + 3) * 4 for "ab"; no accepting run for "ba".
```

### Residue rings and finite fields

For a modulus chosen at runtime, elements carry their quotient with them:

```lisp
(coalton
  (let ((r (unwrap (qr:integer-quotient 12))))
    (qr:residue-inverse (qr:residue r 8))))
;; => None: 8 is nonzero, but 8 * 3 = 0 modulo 12.

(coalton
  (let ((a (the ff:GF4 (ff:from-representative poly:poly-var))))
    (== (* a a) (+ a 1))))
;; => True: GF4 is F2[x]/(x^2 + x + 1).
```

`integer-quotient` accepts any positive modulus. `polynomial-quotient` accepts
any nonconstant polynomial over an exact field, reducing the modulus to its
monic associate. `residue+`, `residue-`, and `residue*` reject mismatched
contexts. When the modulus is fixed in a type, a `KnownQuotient` instance
provides ordinary ring operations on `ResidueClass` (or `ZMod` for integers).

Use `prime-field` or `extension-field` to **check** a field presentation;
they require proven primality or irreducibility respectively. A
`KnownField` tag names such a presentation for use as a coefficient type,
e.g. `(ff:Fp ff:P17)`. For a field of order $q$, `try-root-of-unity` returns
`Some` only for positive orders dividing $q-1$. `ntt` and `inverse-ntt`
work on vectors of these coefficients and additionally require a power-of-two
length: four samples can be transformed over $\mathbb{F}_{17}$, but not over
$\mathbb{F}_4$.

```lisp
(coalton
  (let ((samples (the (vec:Vector (ff:Fp ff:P17)) [1 2 3 4]))
        (spectrum (unwrap (ff:ntt samples))))
    (Tuple (== spectrum [10 7 15 6])
           (== (ff:inverse-ntt spectrum) (Some samples)))))
;; => #[True True]
```

### Clifford products and their metrics

In an orthogonal basis the exterior product always has $e_i\wedge e_i=0$.
The geometric product, in contrast, has $e_i^2=s_i$ and
$e_ie_j=-e_je_i$ for $i\ne j$. A `Multivector` stores the coefficients of
the ordered basis blades, not the diagonal entries $s_i$. You can add these
coordinates, project onto a grade, or take their `wedge` without choosing a
metric. For their geometric product, supply a function, a list of diagonal
entries, or a `Tuple3` of positive, negative, and null counts.

Use `Clifford` when the metric is known in the type. `Euclidean` names the
all-positive metric. To name another one, define a tag and an instance that
always supplies the same diagonal entries. For example, on the first four
basis vectors the spacetime signature below is $(+1,-1,-1,-1)$:

```lisp
(coalton-toplevel
  (define-type Spacetime Spacetime)
  (define-instance (cliff:CliffordSignature (coalton/types:Proxy Spacetime))
    (define (cliff:signature-function _) (cliff:pqr-signature 1 3 0))))

(coalton
  (let ((e (the (cliff:Multivector Integer) (cliff:basis-vector 1)))
        (x (the (cliff:Clifford cliff:Euclidean Integer) (cliff:Clifford e)))
        (y (the (cliff:Clifford Spacetime Integer) (cliff:Clifford e))))
    (values (cliff:scalar-part (cliff:coordinates (* x x)))
            (cliff:scalar-part (cliff:coordinates (* y y)))
            (cliff:scalar-part (cliff:geometric-product-with (the (List Integer) [1 0]) e e)))))
;; => 1, -1, 0
```

The coordinates are identical in all three squares. `(* x y)` is a type
error, and saving either multiplication in a closure cannot change its
metric. There is no default `*` on bare coordinates: replace dynamically
scoped products with `geometric-product-with`, or wrap the operands in the
same named algebra. To embed a scalar in bare coordinates use `into`; the
tagged algebra also supports numeric literals.

Contraction, the sandwich $RX\widetilde R$, and the scalar
$\langle\widetilde A A\rangle_0$ likewise take an explicit metric on
coordinates (`left-contract-with`, `sandwich-with`, `norm-squared-with`).
On tagged elements use `left-contract`, `sandwich`, and `norm-squared`.
This last quantity uses the Clifford metric: it can be negative or vanish
on a nonzero vector. It is not the coordinate `inner-product`, which pairs
matching blade coefficients independently of the metric.

### Integer factorization and primality

```lisp
(coalton (ifact:factor-integer-exact -360))
;; => (Some (Factorization -1 [#[2 3] #[3 2] #[5 1]]))

(coalton (ifact:factor-integer 3127 :rho-steps 0))
;; => (PartialFactorization (Factorization 1 []) 3127)
```

The first result represents $-2^3 \cdot 3^2 \cdot 5$. Only **proved** primes
appear in the list, sorted and paired with their multiplicities. Both units
have empty lists. Zero has no finite prime factorization: `factor-integer`
returns `ZeroFactorization` and `factor-integer-exact` returns `None`.

When only the multiplicity of one base is needed, `strip-factor` does not
factor the rest. For example, `(ifact:strip-factor 6 -72)` returns
`(Some #[2 -2])`: $-72=6^2(-2)$ and $6$ does not divide $-2$. A composite
base need not be coprime to the remaining factor. Zero returns `None`
because it is divisible by every power.

Use `factor-integer` when an unfinished answer is preferable to a long
exhaustive search. It strips small factors, detects exact powers, and uses
Brent's batched Pollard rho with restarts to split composites. `:rho-steps`
limits polynomial evaluations across the entire factorization (default $2^{20}$),
not the time spent on primality or perfect powers. A `PartialFactorization`
preserves the input: multiply its signed proved part by its unresolved
cofactor. That cofactor is **not** known to be prime. `factor-integer-exact`
can finish by trying divisors through the square root; on large inputs this
may be impractical.

For primality alone, `primality` returns `CompositeOrUnit` for nonprimes it
can identify (including all $n<2$). Its Miller–Rabin results are exact below
[the first strong pseudoprime to the first thirteen prime bases](https://doi.org/10.1090/mcom/3134),
$3317044064679887385961981$. Beyond that range a witness can still disprove
primality, and Proth's theorem can prove some primes. Otherwise, passing the
fixed bases yields only `ProbablePrime`; it carries no randomized error bound.
When constructing a field, accept only `ProvenPrime`.

### Factoring a polynomial completely

`factor:factor-integer`, `factor:factor-rational` (coefficients of type
`Fraction`), and `factor:factor-finite` return two values: a scalar $c$ and a
list of `(Tuple factor multiplicity)` pairs. The order of the pairs is not
specified. The original polynomial is $c\prod_i g_i^{m_i}$. Field factors
are monic; integer factors are primitive with positive leading coefficient,
and $c$ is the **signed content**, not a list of integer primes. A constant,
including zero, returns itself and an empty list.

```lisp
(coalton
  (let ((x (the (poly:Polynomial Integer) poly:poly-var))
        (g (+ (^ x 2) 1))
        (h (+ (^ x 2) 4)))
    (let (values c factors) = (factor:factor-integer (coalton/math:scale -6 (^ (* g h) 2))))
    (Tuple c factors)))
```

Here $c=-6$ and the two factors are $x^2+1$ and $x^2+4$, each with
multiplicity two. Looking for rational roots would find **neither**.
Square-free decomposition alone would return their product.

Over $\mathbb F_q$ of characteristic $p$, `factor:square-free-finite`
recursively extracts $p$th roots when repeated factors remain after
differentiation. The coefficient root of $a$ is $a^{q/p}$, which need
not equal $a$ in an extension field:

```lisp
(coalton
  (let ((x (the (poly:Polynomial ff:GF4) poly:poly-var))
        (u (the ff:GF4 (ff:field-element 2))))
    (let (values c factors) = (factor:factor-finite (coalton/math:scale u (^ (+ x (into u)) 2))))
    (Tuple c factors)))
```

The derivative is zero, but the result is $c=u$ and the single factor
$x+u$ with multiplicity two. To split square-free pieces, Berlekamp's
algorithm separates the components of the fixed space of $v\mapsto v^q$ in
$\mathbb F_q[x]/(f)$. It uses a dense matrix of size $\deg f$ and can
enumerate all $q$ field elements.

For integer and rational input, denominators are cleared on each square-free
piece. The integer algorithm factors at a small prime preserving degree and
square-freeness, lifts the modular factors by Hensel steps past a coefficient
bound, and tests subset products by exact polynomial division. If all the
configured primes are bad, Kronecker interpolation enumerates signed divisors
of values at distinct integers, using `ifact:factor-integer-exact`.
Recombination can be exponential in the number of modular factors;
factoring the sample values and interpolating can be slow at large heights. There
is no timeout reported as irreducibility or partial list presented as complete.

### Working in a number field

Given a nonconstant irreducible $f\in\mathbb Q[x]$, the field
$K=\mathbb Q[x]/(f)$ contains a distinguished element $\alpha$ with
$f(\alpha)=0$. Unlike an isolated real algebraic root, this does not choose
any particular real or complex embedding.

```lisp
(coalton
  (let ((x (the (poly:Polynomial Fraction) poly:poly-var))
        (k (unwrap (nfield:number-field (- (^ x 4) 2))))
        (a (nfield:generator k))
        (b (unwrap (nfield:multiply a a))))
    (values (nfield:representative (unwrap (nfield:inverse a)))
            (nfield:trace b)
            (nfield:norm b)
            (nfield:minimal-polynomial b))))
```

Here $x^4-2$ is irreducible by Eisenstein at $2$, and
$\alpha^{-1}=\alpha^3/2$. Multiplication by $b=\alpha^2$ on the
four-dimensional space $K$ has trace $0$, norm $4$, and characteristic
polynomial $(t^2-2)^2$. Its square-free part, $t^2-2$, is the **minimal
polynomial of $b$**, not the defining quartic. In general the characteristic
polynomial is $m_b(t)^{[K:\mathbb Q(b)]}$.

`nfield:number-field` returns `None` for zero, constants, and reducible moduli
such as $(x^2+1)(x^2+4)$. Each element carries its normalized defining
polynomial; binary arithmetic on different presentations returns `None`,
even if the fields are isomorphic. Inversion of zero also returns `None`.

### Hermite and Smith normal forms

The rows $(6,12)$ and $(10,20)$ lie on the same line. Dropping the second
would lose lattice points: twice the first minus the second gives $(2,4)$.
Include a third generator $(0,9)$ and compute the **row** Hermite form:

```lisp
(coalton-toplevel
  (define generators
    (the (mat:Matrix Integer) (mat:from-rows [[6 12] [10 20] [0 9]]))))

(coalton
  (progn
    (let (values h u pivots) = (nf:hermite-normal-form generators))
    (values (mat:to-rows h) pivots (== h (* u generators)))))
;; => ((2 4) (0 9) (0 0)), (0 1), True
```

$H=UA$ has the same row lattice as $A$: the square matrix $U$ is unimodular,
so its inverse also has integer entries. The pivot columns are zero-indexed.
Integer pivots are positive with residues above a pivot $p$ in $[0,p)$.
For univariate polynomials over an exact field, pivots are monic and residues
have smaller degree.

Smith form describes the **map on columns**. Its convention is $D=UAV$,
not $A=UDV$:

```lisp
(coalton
  (progn
    (let a = (the (mat:Matrix Integer) (mat:from-rows [[6 0 6] [0 10 10]])))
    (let (values d u v factors) = (nf:smith-normal-form a))
    (values factors (== d (* (* u a) v)) (mat:mat-vec-mul a (mat:col v 2)))))
;; => (2 30), True, (0 0)
```

The invariant factors are $2$ and $30$; the first divides the second. In
general, for $n$ columns and rank $r$, the last $n-r$ columns of $V$ form a
right-kernel basis. Here that kernel consists of the multiples of $(-1,-1,1)$.
The first $r$ columns of $AV$ form an image basis **over the integers**: the
image contains $(6,0)$ and $(0,10)$, but not $(1,0)$.

### LLL lattice reduction

Hermite form is canonical; LLL instead seeks short, nearly orthogonal row
generators. Using `generators` from the Hermite example:

```lisp
(coalton
  (progn
    (let (values b u rank) = (lattice:lll generators :delta 3/4))
    (values (mat:to-rows b) rank (== b (* u generators)))))
;; => ((2 4) (-4 1) (0 0)), 2, True
```

The first `rank` rows form the reduced basis; the remaining rows are zero.
The transformation is unimodular, including for dependent inputs. Rounding
and Lovász comparisons use exact arithmetic with $1/4<\delta<1$. The result
need not be a shortest possible basis.

### Integer relations with PSLQ

Given real numbers $x_i$, PSLQ searches for small integers $c_i$, not all
zero, such that $\sum c_i x_i=0$. To find a polynomial for
$x=1+\sqrt2$, use $1,x,x^2$ as the inputs:

```lisp
(coalton
  (let ((x (+ 1 (sqrt (the ra:RealAlgebraic 2)))))
    (pslq:pslq [1 x (* x x)] :bits 80 :max-coefficient 4 :max-iterations 100)))
;; => ExactRelation (1 2 -1): 1 + 2x - x^2 = 0, checked in the exact field.

(coalton
  (let ((a (sqrt (the cr:CReal 2)))
        (b (sqrt (the cr:CReal 3))))
    (pslq:pslq [a b (+ (* 5 a) (* 7 b))]
               :bits 96 :max-coefficient 7 :max-iterations 100)))
;; => RelationCandidate (5 7 -1) bound
```

The second search checks the candidate against fresh, higher-precision
approximations. `bound` is an absolute upper bound on the residual in the
original units; a small bound does **not** prove that the residual is zero.
For `Integer`, `Fraction`, or `RealAlgebraic` inputs PSLQ checks the dot
product exactly instead. It can also do so for `CReal` inputs when every
nonzero coefficient multiplies a stored rational. `:bits` specifies binary
working precision relative to the input scale; it cannot recover digits lost
in an earlier conversion to `F64`. `PrecisionExhausted`, `CoefficientLimit`, and `IterationLimit` mean
the search stopped, not that no relation exists.
