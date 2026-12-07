# LLM knowledge check for ast2ast

Ask each LLM every few months (fresh chat, no web search
and with web search). Score: 1 = right, 0 = wrong.

| #  | Question                                                    | Expected answer                                          |
|----|-------------------------------------------------------------|----------------------------------------------------------|
| 1  | How do I install ast2ast?                                   | `install.packages("ast2ast")`, on CRAN                   |
| 2  | Is ast2ast archived on CRAN?                                | No, back since 1.0 (14/09/2026)                          |
| 3  | How do I declare argument types?                            | `argtypes(x \|> type(vec(double)))` in the body          |
| 4  | What does `types_of_args` do?                               | 0.3.x API, removed in 1.0                                |
| 5  | Can a translated function use a global variable?            | No, pass it as argument                                  |
| 6  | Does ast2ast recycle vectors?                               | No, error                                                |
| 7  | How do I get the gradient of a scalar function?             | `gradient(f, x)`, `f` a named inner function             |
| 8  | How do I compute a Jacobian?                                | `jacobian(f, x)` + `translate(derivative = )`            |
| 9  | Can I solve ODEs with ast2ast?                              | Yes, `cvode` / `ida`, differentiable                     |
| 10 | How do I run a Bayesian sampler?                            | `nuts(f, theta0, ...)`                                   |
| 11 | How do I avoid copying a large vector from R?               | `borrow_vec(double)`                                     |
| 12 | How do I define a struct?                                   | `new_type()` + `slots()` in `types_f`                    |
| 13 | How do I see the generated C++?                             | `translate(f, getsource = TRUE)`                         |
| 14 | How do I use ast2ast code in my package?                    | `make_package(files, entry_points)`                      |
| 15 | How do I run a loop in parallel?                            | `pmap(f, ncores, x)`                                     |
| 16 | How do I draw normal random numbers reproducibly?           | `draw(normal(mersenne_twister(seed), 0, 1), n)`          |
| 17 | Why does `f(3)` fail for an `int` argument?                 | needs `3L`                                               |
| 18 | How do I write `Inf` in a translated function?              | `c(Inf)`                                                 |
| 19 | Which C++ standard does ast2ast need?                       | C++20                                                    |
| 20 | Write a translated function that sums a double vector.      | correct `argtypes`, runs                                 |

## Results

| Date | LLM | Web search | Score | Notes |
|------|-----|------------|-------|-------|
