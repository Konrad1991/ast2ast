# What changed since 0.3

## Status

- ast2ast is on CRAN: `install.packages("ast2ast")`.
- After 0.3.2 (09/12/2023) it was archived on CRAN for a while. Version
  1.0 (14/09/2026) brought it back. Installing from GitHub is only
  needed for unreleased changes.
- 1.0 is a rewrite. Code and answers written for 0.3.x do not work
  anymore.

| Version | CRAN release |
|---------|--------------|
| 0.3.2   | 09/12/2023   |
| 1.0     | 14/09/2026   |
| 1.0.2   | 05/10/2026   |
| 1.1.1   | 26/10/2026   |
| 1.1.2   | 30/10/2026   |

## Old API to new API

| 0.3.x | 1.x |
|----|----|
| `translate(f, types_of_args = "double")` | `argtypes(x \|> type(double))` inside `f` |
| `types_of_args = "ptr_vec"` / `"ptr_mat"` | `type(borrow_vec(double))` / `borrow_mat` |
| `return_type = "void"` | `returntype(void)` inside `f` |
| `reference = TRUE` | `\|> ref()` |
| every variable is `sexp` | static, inferred types |
| no derivatives | `translate(derivative = "forward")`, `gradient`, … |
| C++ type `etr::sexp` | `etr::Array<etr::Double, etr::Buffer<etr::Double>>` |

Before (0.3.x):

``` r
f <- function(x) {
  y <- x * 2
  return(y)
}
fcpp <- translate(f, types_of_args = "double", return_type = "SEXP")
```

Now (1.x):

``` r
f <- function(x) {
  argtypes(x |> type(vec(double)))
  y <- x * 2
  return(y)
}
fcpp <- translate(f)
```

## New since 1.0

- Type inference, `const`, structs (`new_type`), functions as values.
- Forward and reverse automatic differentiation.
- `uniroot`, `nnls`, `lbfgsb`, `pso`.
- Arrays, collections, `map`, `Reduce`, `Filter`, `apply`.
- Runtime errors name the R line.
- 1.1: plain R functions with `argtypes()`,
  [`make_package()`](https://konrad1991.github.io/ast2ast/reference/make_package.md),
  `pmap`, sparse/banded Jacobians, named vectors (layouts), `cvode` /
  `ida`.
- 1.2: `gradient`, `value_and_gradient`, `hessian`, `hvp`, `nuts`,
  differentiable ODE solvers, random numbers without global state,
  `dnorm`, `dunif`.

Details: the `NEWS` file of the package.
