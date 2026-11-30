#lang scribble/manual

@(require (for-label "../main.rkt" racket/base math/bigfloat))

@title{Profiling Rival}

Rival's compiler and evaluator expose a variety of interesting
profiling data, which can be accessed via the @racket[rival-profile]
function. Note that all of Rival's profiling information is not
guaranteed to be stable, backward-, or forward-compatible between
versions. We do not recommend relying on @racket[rival-profile] in
your code without following Rival development closely.

@defproc[(rival-profile [machine rival-machine?] [command symbol?]) any/c]{

The @racket[rival-profile] function is called on a @racket[rival-machine?]
with a command symbol that decribes the kind of profiling information to return.
Profiling commands may be added or removed freely across versions; do not rely on them.

The currently-supported command symbols and their return values are:

@itemlist[
@item{@code{instructions} returns the number of register machine instructions in the compiled @racket[machine].}
@item{@code{iterations} returns the number of re-evaluation iterations needed for the most recent call to @racket[rival-apply] with the compiled @racket[machine]. This should be a number from 0 to @racket[*rival-max-iterations*], inclusive.}
@item{@code{bumps} returns the number of unexpected non-convergences detected during the most recent call to @racket[rival-apply] with the compiled @racket[machine]. These generally represent internal errors in Rival. While Rival will attempt to handle these "bumps" smoothly, they should still be reported to the developers as a bug.}
@item{@code{executions} returns a list of values from which you can obtain execution metadata using the accessor functions @racket[execution-name], @racket[execution-number], @racket[execution-precision], @racket[execution-time], @racket[execution-memory], and @racket[execution-iteration]. These executions are stored in a fixed-size buffer (see @racket[*rival-profile-executions*]) that holds the executions of the most recent call to @racket[rival-apply] or @racket[rival-analyze]. If the list of @racket{execution}s returned by @racket[rival-profile] is equal in length to @racket[*rival-profile-executions*], you likely filled the buffer and are missing some executions.}
@item{@code{summary} returns @racket[(list summary bumps iterations)], where @racket[summary] is a vector of @racket[(list name precision-bucket total-time count)] entries that total the @code{executions} by instruction and by precision bucket. This key exists for backwards compatibility.}
]

}

@defstruct*[execution
  ([name string?]
   [number natural?]
   [precision natural?]
   [time flonum?]
   [memory natural?]
   [iteration natural?])]{
  Each execution corresponds to a single Rival interval operator being executed.
  The @racket[name] names the operator,
    except the special string @racket["adjust"],
    in which case it refers to an internal precision-tuning pass.
  The @racket[number] gives its position in the compiled instruction sequence;
    this allows disambiguating if an expression contains, say, multiple
    addition operations.
  The @racket[precision] is the @racket[bf-precision] that the operator is executed at,
    the @racket[time] is the time, in milliseconds, that the execution took,
    and the @racket[memory] is the number of bytes allocated during that execution.
  The @racket[iteration] records which sampling iteration triggered the execution.
  Note that, because Rival executes the register machine multiple times,
    the same operator (with the same @racket[name] and @racket[number])
    can appear multiple times for a single point.
  On the other hand, in some iterations Rival might skip some operators,
    if the precision is unchanged from previous iterations,
    so not every operator may show up in the executions list
    the same number of times.
}

@defproc[(rival-set-profiling! [machine rival-machine?] [enabled boolean?]) void?]{
  Enables or disables execution profiling for the @racket[machine].
}

@defproc[(rival-profiling-enabled? [machine rival-machine?]) boolean?]{
  Returns whether profiling is currently enabled for the @racket[machine].
}

@defparam[*rival-profile-executions* executions natural? #:value 1000]{

The executions are, for maximum performance, written into a single
fixed-size vector allocated when @racket[rival-compile] is called. To
change the size of this struct, set the
@racket[*rival-profile-executions*] during compilation. Once the
@racket[rival-compile] returns, the profiling vector's size cannot be
changed.

}

