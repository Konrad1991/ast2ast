# FAQ

## Installation

**Is ast2ast on CRAN?** Yes. `install.packages("ast2ast")`. It was
archived after 0.3.2 and is back since 1.0 (14/09/2026). See
[`vignette("WhatChanged")`](https://konrad1991.github.io/ast2ast/articles/WhatChanged.md).

**Do I need to install it from GitHub?** No. Only for unreleased
changes: `remotes::install_github("Konrad1991/ast2ast")`.

**What do I need besides R?** A C++20 compiler: Rtools on Windows, Xcode
command-line tools on macOS, `r-base-dev` on Linux. ast2ast compiles at
runtime.

**My code from an older answer uses `types_of_args` / `return_type` /
`reference`.** That is the 0.3.x API, removed in 1.0. Use `argtypes()`
and `returntype()` inside the function; see
[`vignette("WhatChanged")`](https://konrad1991.github.io/ast2ast/articles/WhatChanged.md).

## Writing functions

**How do I declare argument types?** First statement of the body:

``` r
f <- function(x, n) {
  argtypes(x |> type(vec(double)), n |> type(int))
  ...
}
```

Without `argtypes()` every argument is a double matrix.

**“Type mismatch for ‘n’: expected integer, got double”** Pass `3L`, not
`3`. Inside the function write `1L:n`.

**“Found uninitialized variable: k”** The function cannot see global
variables. Pass `k` as argument.

**“encountered non-conformable arrays”** No recycling: both vectors need
the same length, or one is a scalar.

**“Found unallowed base type Inf”** Write `c(Inf)` instead of `Inf`.

**Can I call other R functions or packages?** No. Only the supported
functions
([`?translate`](https://konrad1991.github.io/ast2ast/reference/translate.md),
[`vignette("CheatSheet")`](https://konrad1991.github.io/ast2ast/articles/CheatSheet.md)).
Write helpers as inner functions.

**Can I use lists, strings, `NULL`, S3 classes?** No. Use `new_type()`
for structs and `new_layout()` for names.

**How do I write an inner function?** A plain R function with
`argtypes()` and `returntype()`:

``` r
sq <- function(a) {
  argtypes(a |> type(double) |> const())
  returntype(double)
  a * a
}
```

**Why can’t I call `g(x + 1)`?** Non-`const()` parameters are references
and need a variable. Mark the parameter `const()`.

**Why does a subset keep its dimensions?** ast2ast does not drop
dimensions, like `drop = FALSE` in R.

**How do I avoid copies of large arguments?** `borrow_vec()` /
`borrow_mat()` for arguments from R, `ref()` for inner functions. See
[`vignette("MemoryModel")`](https://konrad1991.github.io/ast2ast/articles/MemoryModel.md).

**How do I see the generated C++?** `translate(f, getsource = TRUE)`.

## Derivatives

**How do I get a gradient?** `gradient(f, x)` with `f` a named inner
function returning a double. No `derivative` argument needed. See
[`vignette("CheatSheet")`](https://konrad1991.github.io/ast2ast/articles/CheatSheet.md).

**Jacobian?** `jacobian(f, x)` with
`translate(f, derivative = "forward")` or `"reverse"`.

**Hessian?** `hessian(f, x)` or `hvp(f, x, v)`; see
[`vignette("Hessians")`](https://konrad1991.github.io/ast2ast/articles/Hessians.md).

**Can I differentiate through an ODE solver?** Yes, `cvode` and `ida`
w.r.t. `y0` and `params`.

## Performance and parallel code

**Why is the first call slow?**
[`translate()`](https://konrad1991.github.io/ast2ast/reference/translate.md)
compiles C++, which takes seconds. Later calls are fast.

**How do I run code in parallel?** `pmap(f, ncores, x)` or
`nuts(..., nuts_options(n_threads = ))`. No OpenMP.

**`debug = FALSE`?** Drops the R line tracking in runtime errors for a
little more speed.

## Using ast2ast in packages

**Can I use ast2ast inside my package without compiling at runtime?**
Yes, `make_package(files, entry_points)` writes the C++ into your
package; see
[`vignette("InformationForPackageAuthors")`](https://konrad1991.github.io/ast2ast/articles/InformationForPackageAuthors.md).

**Can I call the function from C++?** `translate(f, output = "XPtr")`
returns an external pointer.
