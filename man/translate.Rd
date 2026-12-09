\name{translate}
\alias{translate}
\title{Translate an R function into C++}
\usage{
translate(
  f,
  types_f = NULL,
  output = "R",
  derivative = NULL,
  verbose = FALSE,
  getsource = FALSE,
  debug = TRUE
)
}
\arguments{
  \item{f}{An R function to be translated into C++. Argument types are declared
    with an \code{argtypes(...)} block as the first statement of its body, and
    the return type optionally with \code{returntype(...)} right after it; see
    the Details section.}
  \item{types_f}{A helper function that declares custom struct types via
    \code{new_type()}, for use as argument types, variable types, or slot
    types inside \code{f}. Optional; defaults to \code{NULL}. See the
    Details section.}
  \item{output}{Controls what is returned:
    \itemize{
      \item \code{"R"} (default): an R function wrapping the compiled C++.
      \item \code{"XPtr"}: an external pointer to the compiled C++ function.
    }}
  \item{derivative}{When derivatives are required one can set here the mode of the automatic differentiation:
    \itemize{
      \item \code{NULL} (default): You don't require any derivatives.
      \item \code{"forward"} Determine the derivatives via forward automatic differentiation.
      \item \code{"reverse"} Determine the derivatives via reverse automatic differentiation.
    }}
  \item{verbose}{Logical. If \code{TRUE}, prints output from the compilation process.}
  \item{getsource}{Logical. If \code{TRUE}, returns the generated C++ source code as a string instead of compiling it.}
  \item{debug}{Logical. Defaults to \code{TRUE}. When \code{TRUE}, a runtime
    error is reported as \code{"In '<statement>': <message>"}, naming the
    specific line of translated code that failed. Set to \code{FALSE} to get
    the plain, unattributed message instead.}
}
\value{
  Depending on \code{output}:
  \itemize{
    \item \emph{R}: an R function that directly calls the compiled C++ code.
    \item \emph{XPtr}: an external pointer (class \code{"XPtr"}) to the compiled C++ function.
  }
}
\description{
  \code{translate()} compiles an R function into C++ code using the
  \emph{ast2ast} expression template library. The result can be called
  directly from R (default) or returned as an external pointer. The C++
  source code can also be retrieved without compilation.
}
\details{
  \subsection{Supported functions}{
    The following R constructs are currently supported:
    \enumerate{
      \item Assignment: \code{=}, \code{<-}, and \code{$} (struct field access/assignment)
      \item Allocation: \code{vector}, \code{matrix}, \code{array}, \code{rep}, \code{logical},
        \code{integer}, \code{numeric}
      \item Object info: \code{length}, \code{dim}, \code{nrow}, \code{ncol}
      \item Arithmetic: \code{+}, \code{-}, \code{*}, \code{/}, \code{\%\%}, \code{\%/\%}, \code{\%*\%}, \code{^}
      \item Indexing: \code{[]}, \code{[[]]}, and \code{at()} (an alias for \code{[[]]})
      \item Math: \code{sin}, \code{asin}, \code{sinh}, \code{cos}, \code{acos}, \code{cosh},
        \code{tan}, \code{atan}, \code{tanh}, \code{sqrt}, \code{abs}, \code{sign}, \code{log}, \code{exp},
        \code{floor}, \code{ceiling}, \code{trunc}, \code{round}
      \item Reductions: \code{sum}, \code{prod}, \code{mean}, \code{max}, \code{min}, \code{which.max},
        \code{which.min}, \code{which}, \code{all}, \code{any}
      \item Vector transforms: \code{rev}, \code{sort}, \code{cumsum}
      \item Matrix margins: \code{colSums}, \code{rowSums}, \code{colMeans}, \code{rowMeans}
      \item Selection: \code{ifelse}
      \item Linear algebra: \code{t}, \code{chol}, \code{crossprod}, \code{tcrossprod}, \code{diag},
        \code{get_diag}, \code{solve}, \code{backsolve}, \code{forwardsolve}, \code{rbind}, \code{cbind}
      \item Root finding / least squares: \code{uniroot}, \code{nnls}
      \item Functionals (take an \code{fn()}): \code{map}, \code{Reduce}, \code{Filter}, \code{apply}
      \item Optimizers / derivatives of an \code{fn()}: \code{jacobian}, \code{jacobian_sparse},
        \code{jacobian_banded}, \code{lbfgsb}, \code{pso}
      \item Sampling: \code{nuts}, \code{nuts_options}, see below
      \item Random numbers: \code{mersenne_twister}, \code{normal}, \code{uniform}, \code{draw},
        \code{sample}, \code{sample_int}, \code{dnorm}, \code{dunif}, see below
      \item Casts: \code{as.numeric}, \code{as.integer}, \code{as.logical}
      \item Sequences: \code{seq_len}, \code{seq_along}
      \item Concatenation: \code{c}
      \item Control flow: \code{for}, \code{while}, \code{repeat}, \code{next}, \code{break},
        \code{if}, \code{else if}, \code{else}
      \item Comparison: \code{==}, \code{!=}, \code{>}, \code{<}, \code{>=}, \code{<=}
      \item Logical ops: \code{&&}, \code{||}, \code{&}, \code{|}, \code{!}
      \item Printing: \code{print}
      \item Errors: \code{stop}
      \item Return: \code{return}
      \item Catmull–Rom spline: \code{cmr}
      \item Sequence operator: \code{:}
      \item Helpers: \code{is.na}, \code{is.nan}, \code{is.finite}, \code{is.infinite}
      \item Explicit typing: \code{type()}
      \item Derivative functions in forward mode: \code{seed}, \code{unseed}, and \code{get_dot}
      \item Derivative functions in reverse mode: \code{deriv}
      \item Inner functions: \code{fn()}, see below
      \item Custom types: \code{new_type()}, see below
      \item Layouts (names): \code{new_layout()}, \code{new_mat_layout()}, \code{new_array_layout()},
        \code{new_collection_layout()}, see below
    }
    Types are static in C++ and cannot be changed within the function. Each type consists of a base data type and a data structure:
    \itemize{
      \item Base types: \code{logical}, \code{integer} (or \code{int}), \code{double}
      \item Structures: \code{scalar}, \code{vector} (or \code{vec}), \code{matrix} (or \code{mat})
    }

    Types are usually inferred automatically. Users may annotate explicitly, for example:
    \preformatted{
      a |> type(logical)      # scalar logical
      b |> type(vec(int))     # integer vector
      c |> type(mat(double))  # double matrix
    }
    Scalars in ast2ast differ from R: in R, scalars are length-1 vectors, but in C++ they are true scalars and cannot be subset.
  }
  \subsection{Argument types}{
    Arguments default to \code{matrix(double)} if \code{f}'s body has no
    \code{argtypes(...)} block. To override, make \code{argtypes(...)} the first
    statement of the body, one \code{type()} annotation per argument:
    \preformatted{
      f <- function(a, b, c) {
        argtypes(
          a |> type(borrow_vec(double)) |> ref(),
          b |> type(borrow_mat(double)) |> ref() |> const(),
          c |> type(double) |> ref()
        )
        # ... body ...
      }
    }
    Supported extensions for arguments:
    \itemize{
      \item \code{borrow_vec}, \code{borrow_mat}, \code{borrow_array}: pass inputs by reference,
        modifying them in place. Passed to an inner function expecting \code{vec}/\code{mat}/\code{array}
        they are copied (with a warning); a mutable \code{ref()} parameter requires the borrowed type.
      \item \code{const()}: disallow modification of inputs.
      \item \code{ref()}: pass by reference; changes persist after the call. Works for inner
        functions, and for the arguments of \code{f} only with \code{output = "XPtr"}.
    }
  }
  \subsection{Return type}{
    The return type is normally inferred from \code{f}'s body. To declare it
    explicitly, add \code{returntype(...)} directly after \code{argtypes(...)}
    (or as the first statement if there is no \code{argtypes(...)}):
    \preformatted{
      f <- function(x) {
        argtypes(x |> type(vec(double)))
        returntype(double)
        return(sum(x))
      }
    }
    When given, every \code{return} in \code{f} is checked against the
    declared type instead of being inferred, for both \code{output = "R"} and
    \code{output = "XPtr"}. Use \code{returntype(void)} for a function with no
    return value.
  }
  \subsection{Inner functions}{
    Functions can be defined inside \code{f} with \code{fn()}, which takes three
    positional parts: \code{argtypes(...)} (argument types, same form as the outer
    \code{argtypes(...)} block), \code{return(...)} (the return type), and a
    \code{\{ \}} block (the function body; the braces are optional for a single
    statement). Inner functions may call each other, including recursively, and
    can be passed as values to functions expecting one, such as
    \code{uniroot()}. A non-\code{const()} parameter only binds to a bare
    variable at the call site, not to an arbitrary expression (e.g. \code{x + 1});
    declare the parameter \code{const()} to accept expressions.
    \preformatted{
      factorial <- fn(
        argtypes(a |> type(int) |> const()),
        return(int),
        {
          if (a == 1L) return(a) else return(a * factorial(a - 1L))
        }
      )
    }
    \code{uniroot(f, interval, tol, maxiter)} takes a function of a single
    \code{double} returning a \code{double} (or two arguments if a fifth,
    extra-data argument is supplied to \code{uniroot}), and returns a struct
    with fields \code{root}, \code{f_root}, \code{iter}, and \code{estim_prec}.
    \code{nnls(A, b)} solves the non-negative least squares problem and
    returns the solution vector.
  }
  \subsection{Functionals}{
    These take an \code{fn()} as their first argument:
    \itemize{
      \item \code{map(f, x, ...)}: apply \code{f} element-wise over the given
        vectors (scalars broadcast). The result shape follows \code{f}'s return
        type: scalar gives a vector, vector a matrix, matrix/array an array,
        \code{new_type} a \code{collection}.
      \item \code{pmap(f, ncores, x, ...)}: like \code{map}, but the elements
        are processed in parallel. \code{ncores} is a scalar int or double,
        clamped to the number of available cores. \code{f} may not call
        functions that use the R API internally (currently \code{lbfgsb}).
        Not available with \code{derivative = "forward"}/\code{"reverse"}.
      \item \code{Reduce(f, x)}: left fold seeded with \code{x[[1]]};
        \code{f} is \code{fn(acc, elem) -> acc}.
      \item \code{Filter(f, x)}: keep the elements of vector \code{x} for which
        \code{f(elem)} is \code{TRUE}.
      \item \code{apply(f, MARGIN, x)}: function first (unlike base R). \code{x}
        is a matrix, \code{MARGIN} is 1 (rows) or 2 (columns), \code{f} maps a
        vector to a scalar or vector.
    }
  }
  \subsection{Optimizers and Jacobians}{
    \itemize{
      \item \code{jacobian(f, x[, data][, colouring])}: the \code{m}-by-\code{n} Jacobian at
        \code{x} of \code{f}, which maps a double vector to a double vector.
        Requires \code{derivative = "forward"} or \code{"reverse"}.
        The optional \code{colouring} (forward mode only) computes columns that share
        no row in one sweep:
        \itemize{
          \item \code{colouring = "static", n = <integer literal>}: the sparsity pattern
            of \code{f} is derived at translation time for \code{length(x) == n}.
          \item \code{colouring = "runtime"}: the pattern is recorded at every call
            from one reverse-mode run of \code{f}; \code{f} has to be a named function.
        }
      \item \code{jacobian_sparse(f, x[, data], colouring = ...)}: like \code{jacobian},
        but only the entries of the sparsity pattern are computed and stored
        (CSC, 0-based, as SUNDIALS' \code{SUNMatrix_Sparse}). Fields:
        \code{$m}, \code{$n}, \code{$indexptrs}, \code{$indexvals}, \code{$data}.
      \item \code{jacobian_banded(f, x[, data], colouring = ...)}: square Jacobian
        stored as LAPACK band matrix (as SUNDIALS' \code{SUNMatrix_Band}):
        \code{A(i, j)} at \code{data[j * ldim + mu + i - j]} (0-based),
        \code{ldim = mu + ml + 1}. Fields: \code{$n}, \code{$mu}, \code{$ml},
        \code{$ldim}, \code{$data}.
    }
    \code{jacobian_sparse} and \code{jacobian_banded} need the sparsity pattern, so
    \code{colouring} is required and only forward mode is supported. Both are returned
    to R as a \code{Matrix::dgCMatrix} (package \pkg{Matrix} has to be installed).
    \itemize{
      \item \code{lbfgsb(f, x, lower, upper, maxit, factr, pgtol, lmm[, data])}:
        bound-constrained L-BFGS-B (own C++ implementation, same arguments and
        convergence codes as \code{optim(method = "L-BFGS-B")}). \code{f} maps a double
        vector to a scalar double. Under \code{derivative = "forward"}/\code{"reverse"}
        the gradient is exact (via \code{jacobian}); otherwise it is a
        central-difference approximation. Returns a struct with \code{$par},
        \code{$value}, \code{$convergence}, \code{$counts}.
      \item \code{pso(f, lower, upper, ngen, npop, error_threshold, global, seed[, data])}:
        derivative-free particle-swarm optimisation. \code{f} maps a double
        vector to a scalar double; \code{seed} seeds pso's own Mersenne-Twister
        RNG; returns the best parameter vector found.
    }
    For \code{lbfgsb} and \code{pso} the optional trailing \code{data} argument
    (any non-function, non-character value) is passed to \code{f} unchanged as a
    second argument.
  }
  \subsection{Sampling}{
    \itemize{
      \item \code{nuts(f, theta0, n_warmup, n_samples, n_chains, seed, options = nuts_options()[, data])}:
        No-U-Turn sampler. \code{f} maps a double vector (and optionally \code{data})
        to the log posterior density; the gradient comes from reverse AD. Warmup
        tunes the step size and a diagonal mass matrix (as Stan). A solver failure
        inside \code{f} (\code{cvode}, \code{ida}) counts as divergent transition.
        Returns a struct with \code{$draws} (\code{n_samples x n_chains x length(theta0)}),
        \code{$lp}, \code{$accept_stat}, \code{$treedepth}, \code{$n_leapfrog},
        \code{$divergent}, \code{$step_size}, \code{$inv_metric}.
      \item \code{nuts_options(max_treedepth = 10L, target_accept = 0.8, step_size = 1,
        adapt_mass = TRUE, n_threads = 1L)}: every argument is optional; the draws
        do not depend on \code{n_threads}.
    }
    See \code{vignette("Sampling", package = "ast2ast")}.
  }
  \subsection{Random numbers}{
    There is no global seed. Engines and distributions are objects; the numbers
    equal those of R after \code{set.seed(seed)} with the default \code{RNGkind()}.
    \itemize{
      \item \code{mersenne_twister(seed)}: random number engine.
      \item \code{normal(engine, mean = 0, sd = 1)}, \code{uniform(engine, min = 0, max = 1)}:
        distributions. Each stores a copy of \code{engine}; the parameters and
        \code{engine$seed} are read-only fields.
      \item \code{draw(dist, n)}: \code{n} numbers as \code{rnorm(n, mean, sd)} /
        \code{runif(n, min, max)}; advances the engine of \code{dist}.
      \item \code{sample(engine, x, size, replace, prob)},
        \code{sample_int(engine, n, size, replace, prob)}: as R's \code{sample} /
        \code{sample.int}; advance \code{engine}.
      \item \code{dnorm(x, mean, sd, log)}, \code{dunif(x, min, max, log)}: densities,
        differentiable in forward and reverse mode.
    }
    \preformatted{
      f <- function() {
        d <- normal(mersenne_twister(1L))
        draw(d, 10L)   # set.seed(1); rnorm(10)
      }
    }
    Notes:
    \itemize{
      \item Distributions created from the same engine produce the same stream;
        mixing distributions is not identical to R, where all share one stream.
      \item Pass engines and distributions to inner functions with \code{ref()};
        a copy repeats the draws in the caller (warning at translation time).
      \item C++ does not fix the evaluation order of function arguments, so
        \code{c(draw(d, 2L), draw(d, 2L))} may differ from R; assign each draw
        to a variable first.
      \item Engines and distributions cannot be passed from or returned to R.
    }
    See \code{vignette("RandomNumbers", package = "ast2ast")}.
  }
  \subsection{Custom types}{
    User-defined struct types are declared in a \code{types_f} helper function
    (passed to \code{translate()} via \code{types_f =}) and created with
    \code{new_type()} and \code{slots()}:
    \preformatted{
      types_f <- function() {
        new_type(Point, slots(x |> type(double), y |> type(double)))
      }
    }
    On the R side, a value of a custom type is a named list with a matching
    \code{class} attribute, e.g. \code{structure(list(x = 1, y = 2), class = "Point")}.
    Fields are read and written with \code{$}, including chained access such
    as \code{s$circles[[1L]]$center$x}. A slot may itself be a custom type
    (nested structs) or \code{collection(TypeName)}, a vector of a custom
    type; allocate one locally with \code{vector(mode = "TypeName", n)}.
  }
  \subsection{Named vectors and layouts}{
    Layouts attach names to vectors, matrices, arrays and collections. They are
    declared in \code{types_f}; each names argument is an R expression,
    \code{NULL} (no names) or an existing \code{new_layout()}:
    \preformatted{
      types_f <- function() {
        new_layout(State, double, names = c("prey", "pred"))
        new_mat_layout(Result, double, rownames = c("t0", "t1"), colnames = State)
        new_array_layout(Cube, double, dimnames = list(c("a", "b"), NULL, c("t1", "t2")))
        new_type(Point, slots(x |> type(double), y |> type(double)))
        new_collection_layout(Pts, Point, names = c("p1", "p2"))
      }
    }
    Used as types \code{named_vec(State)} / \code{named_borrow_vec(State)},
    \code{named_mat} / \code{named_borrow_mat}, \code{named_array} /
    \code{named_borrow_array} and \code{named_collection}. Name indices such as
    \code{y[["pred"]]} or \code{m[["t1", "pred"]]} (also mixed with numbers) are
    resolved to integer indices at translation time; a typo is an error with a
    suggestion. Names of R arguments are checked and returned objects carry
    their names. \code{vector("State")} or a declaration
    (\code{res |> type(named_vec(State))}) allocates one entry per name,
    \code{vector("State", n)} allocates \code{n} entries.
  }
  \subsection{Derivatives}{
    \code{ast2ast} supports automatic differentiation (AD) in two modes: forward
    and reverse. The mode is selected via the \code{derivative} argument of
    \code{translate()}.
    \itemize{
      \item \code{derivative = "forward"} enables forward-mode AD.
      \item \code{derivative = "reverse"} enables reverse-mode AD.
    }
    The AD system is intentionally low-level and explicit: derivative
    computations are assembled from a small set of primitive building blocks
    (\code{seed}, \code{unseed}, \code{get_dot}, \code{deriv}), which keeps the
    interface transparent and close to the generated C++ code. A built-in
    \code{jacobian(f, x)} is also provided for the common case (see
    \emph{Optimizers and Jacobians} above); it is itself implemented on top of
    those primitives.
    \subsection{Forward mode}{
    In forward mode, derivatives are propagated alongside values. The following
    functions are available:
    \itemize{
      \item \code{seed(x, i)}: marks the \code{i}-th component of \code{x} as the
        active direction (sets its derivative to 1).
      \item \code{unseed(x, i)}: resets the derivative state of the \code{i}-th
        component.
      \item \code{get_dot(y)}: extracts the derivative (dot) values of \code{y}.
    }
    A typical pattern is to loop over input dimensions, seed one component at a
    time, evaluate the function, extract derivatives using \code{get_dot()}, and
    assemble the Jacobian manually.
    }
    \subsection{Reverse mode}{
    In reverse mode, derivatives are accumulated by backpropagation from outputs
    to inputs. The function
    \itemize{
      \item \code{deriv(y, x)}
    }
    computes the Jacobian of \code{y} with respect to \code{x}. This call must
    appear explicitly in the translated function. Reverse mode is particularly
    efficient when the number of outputs is small relative to the number of inputs.
    }
    \subsection{Design philosophy}{
    Derivative computation in \code{ast2ast} is explicit by design. The full control
    flow (including loops, seeding, unseeding, and accumulation) is visible in the
    user code and translated directly into C++. This makes the generated code easy
    to inspect, reason about, and modify, and avoids hidden performance costs.
    \strong{Important:} The \code{derivative} argument only enables the AD
    infrastructure. It does not automatically differentiate your function. You
    must explicitly call \code{seed()}, \code{unseed()}, \code{get_dot()}, or
    \code{deriv()} inside your function, depending on the chosen mode.
    }
  }
  \strong{Note:} The generated C++ mimics R semantics closely but not exactly.
  Always validate compiled functions against the original R implementation before
  using in production. See the vignette \emph{Detailed Documentation} for a
  full comparison, and \emph{InformationForPackageAuthors} for internals.
}
\examples{
\dontrun{
# Hello World
# ----------------------------------------------------------------
f <- function() {
  print("Hello World!")
}
f_cpp <- ast2ast::translate(f)
f_cpp()

# Derivatives
# ----------------------------------------------------------------
f <- function(y, x) {
  y[[1L]] <- x[[1L]] * x[[2L]]
  y[[2L]] <- x[[1L]] + x[[2L]]*x[[2L]]
  jac <- deriv(y, x)
  return(jac)
}
fcpp_reverse <- ast2ast::translate(f, derivative = "reverse")
y <- c(0, 0)
x <- c(2, 3)
fcpp_reverse(y, x)

f <- function(y, x) {
  jac <- matrix(0.0, length(y), length(x))
  for (i in 1L:length(x)) {
    seed(x, i)
    y[[1L]] <- x[[1L]] * x[[2L]]
    y[[2L]] <- x[[1L]] + x[[2L]]*x[[2L]]
    d <- get_dot(y)
    jac[TRUE, i] <- d
    unseed(x, i)
  }
  return(jac)
}
fcpp_forward <- ast2ast::translate(f, derivative = "forward")
fcpp_forward(y, x)

# Bubble sort (using [[ for scalars)
# ----------------------------------------------------------------
bubble <- function(a) {
  size <- length(a)
  for (i in 1:size) {
    for (j in 1:(size - 1)) {
      if (a[[j]] > a[[j + 1]]) {
        temp <- a[[j]]
        a[[j]] <- a[[j + 1]]
        a[[j + 1]] <- temp
      }
    }
  }
  return(a)
}
bubble_cpp <- ast2ast::translate(bubble)
bubble_cpp(runif(10))

# Fibonacci sequence
# ----------------------------------------------------------------
fib <- function(n = 10) {
  f <- integer(n)
  f[[1L]] <- 1L
  f[[2L]] <- 1L
  for (i in 3L:n) {
    f[i] <- f[i-1L] + f[i-2L]
  }
  return(f)
}
fib_cpp <- ast2ast::translate(fib)
fib_cpp(10)

# Custom types
# ----------------------------------------------------------------
types_f <- function() {
  new_type(Point, slots(x |> type(double), y |> type(double)))
}
f <- function(p) {
  argtypes(p |> type(Point))
  p$x <- p$x + 1
  return(p)
}
fcpp <- ast2ast::translate(f, types_f = types_f)
p <- structure(list(x = 1, y = 2), class = "Point")
fcpp(p)

# Inner functions and uniroot
# ----------------------------------------------------------------
f <- function(interval) {
  argtypes(interval |> type(vec(double)))
  g <- fn(
    argtypes(x |> type(double)),
    return(double),
    {
      return(x^2 - 4)
    }
  )
  res <- uniroot(g, interval, 1e-10, 1000)
  return(res$root)
}
fcpp <- ast2ast::translate(f)
fcpp(c(0, 10))

# External pointer interface
# ----------------------------------------------------------------
f <- function() {
  print("Hello World from C++")
}
ptr <- ast2ast::translate(f, output = "XPtr")

# Call from C++ side
Rcpp::sourceCpp(code = "
  #include <Rcpp.h>
  typedef void (*fp)();
  // [[Rcpp::export]]
  void call_fct(Rcpp::XPtr<fp> inp) {
    fp f = *inp;
    f();
  }")
call_fct(ptr)

}}
