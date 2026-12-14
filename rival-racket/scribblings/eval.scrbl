#lang scribble/manual

@title{Real Computation}

Rival's main use case is to evaluate real-number expressions to
correctly-rounded floating-point outputs. To do so, you first compile
your real-number expression to a "rival machine", and then apply that
machine to specific inputs.

@section{Supported Real-Number Operation}

Rival supports a simple language of real-number expressions containing
variables, rational literals, common mathematical functions, and
common mathematical constants:

@racketgrammar*[
  #:literals (real? symbol?)
  [rival-expr?
   variable
   literal
   (constant)
   (operator rival-expr ...)
   ((unit-operator literal) rival-expr)]
  [variable symbol?]
  [literal real?]
  [constant TRUE FALSE PI E INFINITY NAN]
  [operator
   (code:line + - neg * / fma fabs)
   (code:line sqrt cbrt pow2 hypot)
   (code:line exp exp2 expm1 pow)
   (code:line log log2 log10 log1p logb)
   (code:line sin cos tan asin acos atan atan2)
   (code:line sinh cosh tanh asinh acosh atanh)
   (code:line erf erfc lgamma tgamma)
   (code:line fmod remainder rint round ceil floor trunc)
   (code:line fmin fmax copysign fdim)
   (code:line < <= > >= == !=)
   (code:line if and or not)
   (code:line assert error)]
  [unit-operator sinu cosu tanu]]
   
Expressions largely follow the semantics of @code{math.h}, not Racket,
when it comes to, for example, the order of arguments to
@racket[atan2] or the naming of the exponential function.

Some inputs are invalid to some operations, such as division by zero,
square roots of negative numbers, and similar. For @code{pow}, Rival
considers @code{(pow 0 x)} valid for non-negative @code{x}, and
@code{(pow x y)} invalid for negative @code{x} and non-integer
@code{y}. In general these conventions again follow those in
@code{math.h}. Colloquially we say that these expressions "throw" on
invalid points, though note that internally Rival uses error intervals
to soundly track whether an input is invalid or not.
   
Expressions that mix boolean and real-number operations must
type-check in the expected way, and variables must have consistent
types. Rival does not perform typechecking; that is a user
responsibility, and Rival may return undefined results if passed
ill-typed formulas.

The @racket[assert] and @racket[error] operators need additional
explanation; these control the definition of a "valid" input to an
expression. The @racket[assert] function takes in a boolean input and
returns a boolean output. If the input is false, @racket[assert]
throws. Its output is always true. @racket[error] has the opposite
behavior. This function never throws, and instead returns true if its
argument throws and false if it doesn't.

@racket[assert] and @racket[error] can be used to model constructs like
preconditions, tests, @code{try}/@code{catch} blocks, and others.

@section{Intervals}

@defstruct*[ival
  ([lo (or/c bigfloat? boolean?)]
   [hi (or/c bigfloat? boolean?)])]{
An interval with endpoints @racket[lo] and @racket[hi].
The general analysis API accepts the same endpoint values as @racket[rival-apply]:
strings, exact or inexact real numbers, booleans, and @racket[bigfloat?]
values. The @racket[rival-analyze/mpfr] and @racket[rival-analyze/f64]
variants require bigfloat and flonum endpoints, respectively.
For boolean intervals returned by @racket[rival-analyze], a true
@racket[lo] means definite failure; otherwise, a true @racket[hi]
means possible failure.
}

@section{Compiling Real Expressions}

To define the floating-point format that Rival is supposed to compute
the output in, you provide a "discretization".

@defstruct*[discretization
  ([type symbol?]
   [target integer?]
   [convert (-> (or/c bigfloat? boolean?) T)])]{
A discretization represents some subset of the real numbers
  (for example, @racket[flonum?]).
The @racket[type] is a symbol indicating the output type:
  @racket['bool], @racket['f32], or @racket['f64].
The @racket[target] describes
  the @racket[bf-precision] needed
  to exactly represent a value in the subset,
  and the @racket[convert] function converts
  a bigfloat value to a value in the subset.
}

The typical use case is evaluating an expression to double-precision
floating-point:

@deftogether[(
  @defthing[flonum-discretization discretization?]
  @defthing[boolean-discretization discretization?]
)]{
Use @racket[flonum-discretization] to evaluate expressions
to double precision and @racket[boolean-discretization] to evaluate
boolean expressions.
}

Once you have the appropriate discretization, you can compile your
real expression using @racket[rival-compile].

@defproc[(rival-machine? [v any/c]) boolean?]{
  Returns @racket[#t] if @racket[v] is a compiled rival machine,
  as returned by @racket[rival-compile].
}

@defproc[
  (rival-compile
    [exprs (listof rival-expr?)]
    [vars (listof symbol?)]
    [discretizations (listof discretization)])
  rival-machine?]{
@racket[exprs] is a list of real-number expressions, using the grammar described above.
@racket[vars] is a list of the free variables of these expressions.
An empty @racket[vars] list can be provided if the expressions have no free variables.
@racket[discretizations] is a list of discretizations to use,
  one per expression. @racket[exprs] and @racket[discretizations] must be the same length.
Returns a @racket[rival-machine?], an opaque type that can be passed to
  @racket[rival-apply] to evaluate the compiled real expression
  on a specific point.
}

Internally, @racket[rival-compile] translates the @racket[exprs]
directly into a shared register machine. Instructions are reused as
expressions are translated, so a compact expression DAG remains compact
during compilation. @racket[rival-compile] is fairly slow, so the ideal
use case for Rival is to compile a function once and then apply it to
multiple points.

Common subexpressions within and across the expressions passed to
@racket[rival-compile] are identified and eliminated during compilation.
This makes Rival ideal for evaluating large families of related
expressions, a feature that is heavily used in
@hyperlink["https://herbie.uwplse.org"]{Herbie}. Note that each expression
can use a different discretization.

@section{Evaluating Real Expressions}

Once a real expression has been compiled to a @racket[rival-machine?], it
can be evaluated at specific input points using @racket[rival-apply].

@defproc[
  (rival-apply
    [machine rival-machine?]
    [point (vectorof (or/c real? string? bigfloat? boolean?))]
    [hints (or/c rival-hints? #f) #f]
    [#:partial? partial? any/c #f])
  (vectorof (or/c T 'invalid))]{
Evaluates the compiled real expression on an input point represented
as a vector of typed Rival values. @racket[point] must be the same length as
the list @racket[vars] passed to @racket[rival-compile]. The output
is a vector of output values of the same length as the @racket[exprs]
passed to @racket[rival-compile]. Moreover, the output values are
the same types @racket[T] as used in the corresponding @racket[discretization].
The optional @racket[hints] argument, if provided, can be obtained
from @racket[rival-analyze-with-hints] and may improve performance.

Native results are transferred as MPFR values at their full working precision.
Racket makes independent bigfloat copies and calls each discretization's
@racket[convert] procedure to obtain the final output. The supplied bigfloat is
an interval endpoint whose rounding to the compiled output type has converged;
it is not guaranteed to round correctly to an arbitrary different type.
Conversion procedures must agree with the discretization's @racket[type].

If the @racket[point] is an invalid input to at least one of the
@racket[exprs] passed to @racket[rival-compile], @racket[rival-apply]
raises @racket[exn:rival:invalid]. If Rival is unable to evaluate 
at least one of the @racket[exprs] on the @racket[point],
@racket[rival-apply] raises @racket[exn:rival:unsamplable].

If @racket[partial?] is true, @racket[rival-apply] keeps the results of
valid expressions when other expressions are totally invalid. Invalid
output positions contain @racket['invalid], and
@racket[exn:rival:invalid] is raised only when every output is invalid.
Pass @racket[#:partial? #t] to @racket[rival-analyze-with-hints] too
when analysis must use this policy.
}

@defproc[
  (rival-apply/mpfr
    [machine rival-machine?]
    [point (vectorof bigfloat?)]
    [hints (or/c rival-hints? #f) #f]
    [#:partial? partial? any/c #f])
  (vectorof (or/c bigfloat? 'invalid))]{
Like @racket[rival-apply], but accepts only bigfloat inputs and uses the native
MPFR input API. Each valid output is an unconverted bigfloat endpoint at its
full working precision; invalid outputs are @racket['invalid] when
@racket[#:partial? #t] permits them. The discretization's @racket[convert]
procedure is not called. Returned bigfloats are independent copies and remain
valid across later calls to the machine. Convergence still uses the compiled
discretization; the bigfloat is not necessarily correctly rounded to an
arbitrary different output type.
}

@defproc[
  (rival-apply/f64
    [machine rival-machine?]
    [point (vectorof (or/c flonum? boolean?))]
    [hints (or/c rival-hints? #f) #f]
    [#:partial? partial? any/c #f])
  (vectorof (or/c flonum? boolean? 'invalid))]{
Like @racket[rival-apply], but the point is a vector of flonums and booleans,
and each output is a flonum for an @racket['f64] or @racket['f32]
discretization and a boolean for a @racket['bool] discretization. A flonum
argument is loaded exactly; infinities and NaN are invalid inputs, as their
bigfloat counterparts are. Rival rounds each output to nearest in its
discretization's type and never calls the discretization's @racket[convert].
Where @racket[convert] also rounds to nearest, as in
@racket[flonum-discretization] and @racket[boolean-discretization],
@racket[rival-apply/f64] returns the same values and raises the same
exceptions as @racket[rival-apply] given the same point as bigfloats.
@racket[partial?] behaves as in @racket[rival-apply].
}

@deftogether[(
  @defstruct*[(exn:rival exn:fail) ()]
  @defstruct*[(exn:rival:invalid exn:rival) ([pt (vectorof (or/c bigfloat? flonum? boolean?))])]
  @defstruct*[(exn:rival:unsamplable exn:rival) ([pt (vectorof (or/c bigfloat? flonum? boolean?))])]
)]{}

Note that @racket[rival-apply] will only return a result if it can prove
that it has correctly-rounded the output, and it will only throw an
@racket[exn:rival:invalid] exception if it can prove that at least
one of the output expressions in the @racket[machine] throws on the
given input. In all other cases

Internally, @racket[rival-apply] executes the register machine stored
in @racket[machine] repeatedly, at ever-higher @racket[bf-precision],
until the output intervals are narrow enough to correctly round in the
requested @racket[discretization]. The precision is chosen through a
fairly-sophisticated process that can execute different operations in
different precisions to maximize performance. Caching avoids
re-executing instructions whose precision needs haven't changed.

@deftogether[(
  @defparam[*rival-max-precision* precision natural? #:value 10000]
  @defparam[*rival-max-iterations* iterations natural? #:value 5]
)]

Sets the maximum precision used by Rival internally and the maximum
iterations performed by Rival before raising the
@racket[exn:rival:unsamplable] error. Note that Rival will stop at
whichever of @racket[*rival-max-precision*] or
@racket[*rival-max-iterations*] is hit first. For example, Rival may
execute the maximum number of iterations before reaching the maximum
precision, or choose to use a precision over the maximum before
reaching the maximum number of iterations. The default values are
likely sufficient for most use cases.

@defproc[
  (rival-analyze
    [machine rival-machine?]
    [input-ranges (vectorof ival?)]
    [#:partial? partial? any/c #f])
  ival?]{
Returns a boolean @racket[ival?] describing all-outputs-required failure over
the supplied @racket[input-ranges], using the endpoint interpretation
described above.
}

@defproc[
  (rival-analyze/mpfr
    [machine rival-machine?]
    [input-ranges (vectorof ival?)]
    [#:partial? partial? any/c #f])
  ival?]{
Like @racket[rival-analyze], but accepts only @racket[bigfloat?]
endpoints and passes them directly to Rival's MPFR API.
}

@defproc[
  (rival-analyze/f64
    [machine rival-machine?]
    [input-ranges (vectorof ival?)]
    [#:partial? partial? any/c #f])
  ival?]{
Like @racket[rival-analyze], but accepts only @racket[flonum?]
endpoints and uses Rival's f64 API.
}

@defproc[
  (rival-analyze-with-hints
    [machine rival-machine?]
    [input-ranges (vectorof ival?)]
    [hints (or/c rival-hints? #f) #f]
    [#:partial? partial? any/c #f])
  (list/c ival? (or/c rival-hints? #f) boolean?)]{
Like @racket[rival-analyze], but also returns hints for reuse and
a convergence flag. The result is a list of three values: the analysis
result (a boolean @racket[ival?]), an opaque @racket[rival-hints?]
value (or @racket[#f]) that can be passed to subsequent calls to
@racket[rival-analyze-with-hints] or @racket[rival-apply], and a
boolean indicating whether the analysis converged.
}

@defproc[
  (rival-analyze-with-hints/mpfr
    [machine rival-machine?]
    [input-ranges (vectorof ival?)]
    [hints (or/c rival-hints? #f) #f]
    [#:partial? partial? any/c #f])
  (list/c ival? (or/c rival-hints? #f) boolean?)]{
The MPFR-endpoint counterpart of @racket[rival-analyze-with-hints].
}

@defproc[
  (rival-analyze-with-hints/f64
    [machine rival-machine?]
    [input-ranges (vectorof ival?)]
    [hints (or/c rival-hints? #f) #f]
    [#:partial? partial? any/c #f])
  (list/c ival? (or/c rival-hints? #f) boolean?)]{
The f64-endpoint counterpart of @racket[rival-analyze-with-hints].
}

@defproc[(rival-hints? [v any/c]) boolean?]{
Returns @racket[#t] if @racket[v] is an opaque analysis hints value,
as returned by @racket[rival-analyze-with-hints].
}

The advantage of @racket[rival-analyze] over @racket[rival-apply] is that
it applies to whole ranges of input points and is much faster.
