# Cheat sheet

ast2ast (version \>= 1.0, on CRAN) translates an R function to C++ and
compiles it. Install with `install.packages("ast2ast")`; a C++20
toolchain is needed (Rtools on Windows, Xcode command-line tools on
macOS).

## Translate

``` r
f <- function(x, n) {
  argtypes(
    x |> type(vec(double)),
    n |> type(int)
  )
  returntype(double)        # optional
  s <- 0
  for (i in 1L:n) s <- s + x[[i]]
  return(s)
}
fcpp <- translate(f)
fcpp(c(1, 2, 3), 3L)        # 3L, not 3
```

``` r
translate(f,
  types_f    = NULL,        # function declaring new_type / layouts
  output     = "R",         # or "XPtr" (external pointer for C++)
  derivative = NULL,        # or "forward" / "reverse"
  verbose    = FALSE,       # print compiler output
  getsource  = FALSE,       # TRUE: return the C++ code, no compile
  debug      = TRUE         # FALSE: no R line in runtime errors
)
make_package(files, entry_points, package_dir = ".")  # into a package
```

## Types

| Annotation | Meaning |
|----|----|
| `type(double)`, `type(int)`, `type(logical)` | scalar |
| `type(vec(double))` | vector |
| `type(mat(double))` | matrix |
| `type(array(double))` | n-dimensional array |
| `type(borrow_vec(double))` | R argument without copy; changes visible in R |
| `\|> const()` | read-only |
| `\|> ref()` | inner function argument by reference |
| `type(Point)` | struct declared with `new_type()` in `types_f` |
| `type(collection(Point))` | vector of structs |
| `type(named_vec(State))` | vector with names from `new_layout()` |
| `type(fn(...))` | function as value |

- Also `borrow_mat(double)`, `borrow_array(double)`.
- First statement: `argtypes(...)`; without it every argument is
  `mat(double)`.
- Local variables: inferred; annotate with `x |> type(vec(int))`.
- Types are static: a variable cannot change its type.
- Scalars are real scalars, not length-1 vectors.

## Differences to R

- No access to the enclosing environment: pass everything as argument.
- No recycling: `c(1, 2, 3, 4) + c(10, 20)` is an error.
- `int` arguments need integers: `f(3L)`, and `1L:n` in loops.
- `Inf`, `NaN`, `NA` only inside [`c()`](https://rdrr.io/r/base/c.html):
  `y <- c(-Inf)`.
- Subsetting keeps dimensions (as `drop = FALSE`).
- Not supported: `NULL`, strings (except names), complex numbers, lists
  (use `new_type`), S3/S4, `...`, environments, `<<-`, calls to R
  functions or packages.

See
[`vignette("DifferencesToR")`](https://konrad1991.github.io/ast2ast/articles/DifferencesToR.md).

## Supported

- **Control flow:** `for`, `while`, `repeat`, `if`/`else`,
  [`break`](https://rdrr.io/r/base/Control.html),
  [`next`](https://rdrr.io/r/base/Control.html), `return`, `stop`,
  `print`
- **Allocation:** `vector`, `numeric`, `integer`, `logical`, `matrix`,
  `array`, `rep`, `c`, `:`, `seq_len`, `seq_along`
- **Subsetting:** `[`, `[[`, `at()`, `$` (structs)
- **Info:** `length`, `dim`, `nrow`, `ncol`, `is.na`, `is.nan`,
  `is.finite`, `is.infinite`
- **Math:** `+ - * / ^ %% %/%`, comparisons, `& | && || !`, `sin` …
  `tanh`, `sqrt`, `abs`, `sign`, `exp`, `log`, `floor`, `ceiling`,
  `trunc`, `round`
- **Reductions:** `sum`, `prod`, `mean`, `min`, `max`, `which`,
  `which.min`, `which.max`, `all`, `any`, `cumsum`, `rev`, `sort`,
  `colSums`, `rowSums`, `colMeans`, `rowMeans`, `ifelse`
- **Casts:** `as.numeric`, `as.integer`, `as.logical`
- **Linear algebra:** `t`, `%*%`, `crossprod`, `tcrossprod`, `solve`,
  `chol`, `det`, `backsolve`, `forwardsolve`, `diag`, `get_diag`,
  `rbind`, `cbind`
- **Functionals:** `map(f, x, ...)`, `pmap(f, ncores, x, ...)`,
  `Reduce(f, x)`, `Filter(f, x)`, `apply(f, MARGIN, x)` (function first)
- **Numerics:** `uniroot`, `nnls`, `lbfgsb`, `pso`, `cmr` (spline)
- **ODE/DAE:** `cvode`, `ida`, `cvode_options`, `ida_options`
- **Random numbers:** `mersenne_twister`, `normal`, `uniform`, `draw`,
  `sample`, `sample_int`, `dnorm`, `dunif`
- **Sampling:** `nuts`, `nuts_options`

## Inner functions

``` r
f <- function(x) {
  argtypes(x |> type(vec(double)))
  sq <- function(a) {
    argtypes(a |> type(double) |> const())
    returntype(double)       # required for inner functions
    a * a
  }
  return(map(sq, x))
}
```

- A non-`const()` parameter only accepts a bare variable, not `x + 1`.
- Inner functions can call each other and recurse.
- The older form `sq <- fn(argtypes(...), return(double), { ... })`
  still works.

## Structs and layouts

``` r
types_f <- function() {
  new_type(Point, slots(x |> type(double), y |> type(double)))
  new_layout(State, double, names = c("prey", "pred"))
}
f <- function(p, s) {
  argtypes(p |> type(Point), s |> type(named_vec(State)))
  return(p$x + s[["pred"]])
}
fcpp <- translate(f, types_f = types_f)
fcpp(structure(list(x = 1, y = 2), class = "Point"),
     c(prey = 3, pred = 4))
```

## Derivatives

| Function | Result | Needs `translate(derivative = )` |
|----|----|----|
| `jacobian(f, x[, data])` | m x n Jacobian | `"forward"` or `"reverse"` |
| `jacobian_sparse(f, x, colouring = )` | sparse Jacobian | `"forward"` |
| `jacobian_banded(f, x, colouring = )` | banded Jacobian | `"forward"` |
| `gradient(f, x[, data])` | gradient of scalar `f` | no (`f` a named inner function) |
| `value_and_gradient(f, x[, data])` | `$value`, `$gradient` | no |
| `hessian(f, x[, data])` | Hessian | no |
| `hvp(f, x, v[, data])` | Hessian times `v` | no |
| `deriv(y, x)` | Jacobian of `y` w.r.t. `x` | `"reverse"` |
| `seed(x, i)`, `get_dot(y)`, `unseed(x, i)` | forward mode by hand | `"forward"` |

``` r
g <- function(x) {
  argtypes(x |> type(vec(double)))
  rosen <- function(x) {
    argtypes(x |> type(vec(double)))
    returntype(double)
    100 * (x[[2L]] - x[[1L]]^2)^2 + (1 - x[[1L]])^2
  }
  return(gradient(rosen, x))
}
translate(g)(c(1, 2))
```

## ODE / DAE

``` r
f <- function(theta, times) {
  argtypes(theta |> type(vec(double)), times |> type(vec(double)))
  rhs <- function(t, y, ydot, p) {
    argtypes(
      t    |> type(double) |> ref(),
      y    |> type(borrow_vec(double)) |> ref(),
      ydot |> type(borrow_vec(double)) |> ref(),
      p    |> type(vec(double)) |> ref()
    )
    returntype(void)
    ydot[[1L]] <- -p[[1L]] * y[[1L]]
  }
  return(cvode(rhs, c(1), times, theta, cvode_options(reltol = 1e-8)))
}
```

- `cvode(rhs, y0, times, params, options, jac)` returns a
  `length(times) x length(y0)` matrix.
- `ida(res, y0, yp0, times, params, id, options, jac)`; residual
  `res(t, y, yp, r, p)`.
- Differentiable w.r.t. `y0` and `params` (forward or adjoint
  sensitivities, `cvode_options(sensitivity = "auto")`).

## Optimisation, roots, sampling

``` r
uniroot(f, interval, tol, maxiter[, data])  # $root $f_root $iter $estim_prec
nnls(A, b)
lbfgsb(f, x, lower, upper, maxit, factr, pgtol, lmm[, data])  # $par $value
pso(f, lower, upper, ngen, npop, error_threshold, global, seed[, data])
nuts(f, theta0, n_warmup, n_samples, n_chains, seed,
     nuts_options()[, data])                 # $draws, $divergent, ...
```

## Random numbers

``` r
e <- mersenne_twister(42L)
d <- normal(e, 0, 1)
x <- draw(d, 10L)     # same as set.seed(42); rnorm(10)
```

No global seed; pass engines and distributions to inner functions with
`ref()`.

## More

[`?translate`](https://konrad1991.github.io/ast2ast/reference/translate.md),
[`vignette("FAQ")`](https://konrad1991.github.io/ast2ast/articles/FAQ.md),
[`vignette("DetailedDocumentation")`](https://konrad1991.github.io/ast2ast/articles/DetailedDocumentation.md),
[`vignette("MemoryModel")`](https://konrad1991.github.io/ast2ast/articles/MemoryModel.md),
<https://konrad1991.github.io/ast2ast/>.
