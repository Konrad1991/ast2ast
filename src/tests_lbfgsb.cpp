#include <Rcpp.h>
#include "../inst/include/etr.hpp"
using namespace etr;

// Direct C++ tests of etr::lbfgsb (the R-level function_node wiring is separate).
// Loss is a std::function<S(A)> exactly as codegen emits it for a scalar-valued
// fn() under derivative = "forward" (Dual) / "reverse" (ReverseDouble).

using FwdArr = Array<Dual, Buffer<Dual>>;
using RevArr = Array<ReverseDouble, Buffer<ReverseDouble>>;

static bool lclose(double l, double r, double tol = 1e-4) {
  return std::abs(l - r) < tol;
}

static const double INF = std::numeric_limits<double>::infinity();

static FwdArr fwd_vec(double a, double b) {
  FwdArr v(SI{2});
  v.set(0, Dual(a, 0.0));
  v.set(1, Dual(b, 0.0));
  return v;
}
static FwdArr fwd_scalar(double a) {
  FwdArr v(SI{1});
  v.set(0, Dual(a, 0.0));
  return v;
}

// [[Rcpp::export]]
void test_lbfgsb_quadratic_forward() {
  // f(x) = (x1 - 1)^2 + (x2 + 2)^2  -> argmin (1, -2), min 0
  std::function<Dual(FwdArr)> loss = [](FwdArr v) -> Dual {
    Dual a = at(v, Integer(1)) - Dual(1.0);
    Dual b = at(v, Integer(2)) + Dual(2.0);
    return a * a + b * b;
  };

  auto r = lbfgsb(loss, fwd_vec(0.0, 0.0), fwd_scalar(-INF), fwd_scalar(INF),
                  Integer(100), Double(1e7), Double(0.0), Integer(5));

  ass<"quad fwd: convergence == 0">(get_val(r.convergence) == 0);
  ass<"quad fwd: par1">(lclose(get_val(r.par.get(0)), 1.0));
  ass<"quad fwd: par2">(lclose(get_val(r.par.get(1)), -2.0));
  ass<"quad fwd: value ~ 0">(lclose(get_val(r.value), 0.0));
  ass<"quad fwd: fncount > 0">(get_val(r.counts.get(0)) > 0);
  ass<"quad fwd: grcount > 0">(get_val(r.counts.get(1)) > 0);
}

// [[Rcpp::export]]
void test_lbfgsb_quadratic_reverse() {
  TAPE_INTERN.clear();
  // same objective, reverse-mode loss
  std::function<ReverseDouble(RevArr)> loss = [](RevArr v) -> ReverseDouble {
    ReverseDouble a = at(v, Integer(1)) - ReverseDouble(1.0);
    ReverseDouble b = at(v, Integer(2)) + ReverseDouble(2.0);
    return a * a + b * b;
  };

  RevArr x0(SI{2});
  x0.set(0, ReverseDouble::Var(0.0));
  x0.set(1, ReverseDouble::Var(0.0));

  auto r = lbfgsb(loss, x0, fwd_scalar(-INF), fwd_scalar(INF),
                  Integer(100), Double(1e7), Double(0.0), Integer(5));

  ass<"quad rev: convergence == 0">(get_val(r.convergence) == 0);
  ass<"quad rev: par1">(lclose(get_val(r.par.get(0)), 1.0));
  ass<"quad rev: par2">(lclose(get_val(r.par.get(1)), -2.0));
  ass<"quad rev: value ~ 0">(lclose(get_val(r.value), 0.0));
}

// [[Rcpp::export]]
void test_lbfgsb_bounds() {
  // f(x) = (x1 - 3)^2 + (x2 - 3)^2 with upper = 1 -> argmin (1, 1), min 8
  std::function<Dual(FwdArr)> loss = [](FwdArr v) -> Dual {
    Dual a = at(v, Integer(1)) - Dual(3.0);
    Dual b = at(v, Integer(2)) - Dual(3.0);
    return a * a + b * b;
  };

  auto r = lbfgsb(loss, fwd_vec(0.0, 0.0), fwd_scalar(-INF), fwd_scalar(1.0),
                  Integer(100), Double(1e7), Double(0.0), Integer(5));

  ass<"bounds: convergence == 0">(get_val(r.convergence) == 0);
  ass<"bounds: par1 at upper">(lclose(get_val(r.par.get(0)), 1.0));
  ass<"bounds: par2 at upper">(lclose(get_val(r.par.get(1)), 1.0));
  ass<"bounds: value ~ 8">(lclose(get_val(r.value), 8.0));
}

// [[Rcpp::export]]
void test_lbfgsb_rosenbrock() {
  // 100*(x2 - x1^2)^2 + (1 - x1)^2  -> argmin (1, 1), min 0
  std::function<Dual(FwdArr)> loss = [](FwdArr v) -> Dual {
    Dual x1 = at(v, Integer(1));
    Dual x2 = at(v, Integer(2));
    Dual t1 = x2 - x1 * x1;
    Dual t2 = Dual(1.0) - x1;
    return Dual(100.0) * t1 * t1 + t2 * t2;
  };

  auto r = lbfgsb(loss, fwd_vec(-1.2, 1.0), fwd_scalar(-INF), fwd_scalar(INF),
                  Integer(300), Double(1e7), Double(0.0), Integer(10));

  ass<"rosenbrock: convergence == 0">(get_val(r.convergence) == 0);
  ass<"rosenbrock: par1">(lclose(get_val(r.par.get(0)), 1.0, 1e-3));
  ass<"rosenbrock: par2">(lclose(get_val(r.par.get(1)), 1.0, 1e-3));
  ass<"rosenbrock: value ~ 0">(lclose(get_val(r.value), 0.0, 1e-4));
}

// [[Rcpp::export]]
void test_lbfgsb_bound_length_error() {
  std::function<Dual(FwdArr)> loss = [](FwdArr v) -> Dual {
    return at(v, Integer(1)) * at(v, Integer(1)) + at(v, Integer(2)) * at(v, Integer(2));
  };
  // lower has length 3, x has length 2 -> must be rejected
  FwdArr bad_lower(SI{3});
  bad_lower.set(0, Dual(-INF, 0.0));
  bad_lower.set(1, Dual(-INF, 0.0));
  bad_lower.set(2, Dual(-INF, 0.0));

  bool threw = false;
  try {
    lbfgsb(loss, fwd_vec(1.0, 1.0), bad_lower, fwd_scalar(INF),
           Integer(100), Double(1e7), Double(0.0), Integer(5));
  } catch (const std::exception&) {
    threw = true;
  }
  ass<"lbfgsb rejects wrong-length bound">(threw);
}

// Rare paths of the core (lbfgsb_core.hpp), forced with plain double objectives.

static double rosenbrock(const std::vector<double>& x, std::vector<double>& g) {
  const double t1 = x[1] - x[0] * x[0];
  const double t2 = 1.0 - x[0];
  g[0] = -400.0 * x[0] * t1 - 2.0 * t2;
  g[1] = 200.0 * t1;
  return 100.0 * t1 * t1 + t2 * t2;
}

// [[Rcpp::export]]
void test_lbfgsb_core_maxit() {
  std::vector<double> x{-1.2, 1.0};
  const std::vector<double> lo{-INF, -INF};
  const std::vector<double> up{INF, INF};
  const LbfgsbOutcome out = lbfgsb_minimize(x, lo, up, rosenbrock, 5, 1e7, 0.0, 2);
  ass<"core maxit: convergence == 1">(out.fail == 1);
}

// [[Rcpp::export]]
void test_lbfgsb_core_start_outside_bounds() {
  // x0 is projected onto the box first; f(x) = (x - 3)^2 on [-1, 1] -> 1
  std::vector<double> x{5.0};
  const std::vector<double> lo{-1.0};
  const std::vector<double> up{1.0};
  const auto fg = [](const std::vector<double>& xv, std::vector<double>& g) {
    g[0] = 2.0 * (xv[0] - 3.0);
    return (xv[0] - 3.0) * (xv[0] - 3.0);
  };
  const LbfgsbOutcome out = lbfgsb_minimize(x, lo, up, fg, 5, 1e7, 0.0, 100);
  ass<"core outside: convergence == 0">(out.fail == 0);
  ass<"core outside: x at upper">(x[0] == 1.0);
  ass<"core outside: value 4">(lclose(out.f, 4.0, 1e-12));
}

// [[Rcpp::export]]
void test_lbfgsb_core_gradient_zero_at_start() {
  // projected gradient exactly 0 at x0 -> converged without any iteration
  std::vector<double> x{1.0, -2.0};
  const std::vector<double> lo{-INF, -INF};
  const std::vector<double> up{INF, INF};
  const auto fg = [](const std::vector<double>& xv, std::vector<double>& g) {
    g[0] = 2.0 * (xv[0] - 1.0);
    g[1] = 2.0 * (xv[1] + 2.0);
    return (xv[0] - 1.0) * (xv[0] - 1.0) + (xv[1] + 2.0) * (xv[1] + 2.0);
  };
  const LbfgsbOutcome out = lbfgsb_minimize(x, lo, up, fg, 5, 1e7, 0.0, 100);
  ass<"core zero gradient: convergence == 0">(out.fail == 0);
  ass<"core zero gradient: one evaluation">(out.fncount == 1);
}

// [[Rcpp::export]]
void test_lbfgsb_core_non_finite() {
  std::vector<double> x{1.0};
  const std::vector<double> lo{-INF};
  const std::vector<double> up{INF};
  const auto fg = [](const std::vector<double>& xv, std::vector<double>& g) {
    g[0] = 1.0;
    return xv[0] > 0.5 ? std::numeric_limits<double>::quiet_NaN() : 0.0;
  };
  bool threw = false;
  try {
    lbfgsb_minimize(x, lo, up, fg, 5, 1e7, 0.0, 100);
  } catch (const std::exception& e) {
    threw = std::string(e.what()).find("finite values of 'fn'") != std::string::npos;
  }
  ass<"core non-finite f is an error">(threw);
}

// [[Rcpp::export]]
void test_lbfgsb_core_line_search_fails() {
  // gradient with the wrong sign: every trial increases f, the line search
  // gives up after 20 evaluations; memory is empty -> 52, x unchanged
  std::vector<double> x{1.0};
  const std::vector<double> lo{-INF};
  const std::vector<double> up{INF};
  const auto fg = [](const std::vector<double>& xv, std::vector<double>& g) {
    g[0] = -2.0 * xv[0];
    return xv[0] * xv[0];
  };
  const LbfgsbOutcome out = lbfgsb_minimize(x, lo, up, fg, 5, 1e7, 0.0, 100);
  ass<"core line search: convergence == 52">(out.fail == 52);
  ass<"core line search: x unchanged">(x[0] == 1.0);
  ass<"core line search: f unchanged">(out.f == 1.0);
  ass<"core line search: 1 + 20 evaluations">(out.fncount == 21);
}

// [[Rcpp::export]]
void test_lbfgsb_core_memory_reset() {
  // f = (x - 10)^4 (convex), honest gradient for 6 evaluations, then the
  // gradient has the wrong sign: d points uphill, every trial increases f.
  // The first failing line search has a filled memory -> reset, the retry
  // with empty memory fails too -> 52, two times 20 trials after the last
  // accepted point (without the reset: 20)
  std::vector<double> x{0.0};
  const std::vector<double> lo{-INF};
  const std::vector<double> up{INF};
  std::vector<double> visited;
  const auto fg = [&visited](const std::vector<double>& xv, std::vector<double>& g) {
    visited.push_back(xv[0]);
    const double t = xv[0] - 10.0;
    g[0] = 4.0 * t * t * t;
    if (visited.size() > 6) g[0] = -g[0];
    return t * t * t * t;
  };
  const LbfgsbOutcome out = lbfgsb_minimize(x, lo, up, fg, 5, 1e7, 0.0, 100);
  ass<"core reset: convergence == 52">(out.fail == 52);
  // NOTE: the first visit, not the last: the trial steps shrink until x + stp * d == x
  // in double, so late trials hit the accepted point bitwise again
  std::size_t accepted = 0;
  while (visited[accepted] != x[0]) accepted++;
  ass<"core reset: 2 x 20 trials after the last accepted point">(visited.size() - 1 - accepted == 40);
}

// [[Rcpp::export]]
void test_lbfgsb_core_subspace_fallback() {
  // one pair s = (1, 0), y = (1, 1) -> theta = 2, B = [[1, 1], [1, 3]].
  // x = xcp = 0, g = (1, 0.5): subspace minimizer -B^-1 g = (-1.25, 0.25)
  using namespace lbfgsb_detail;
  Memory mem(5);
  mem.update({1.0, 0.0}, {1.0, 1.0});
  const std::vector<double> x{0.0, 0.0};
  const std::vector<double> g{1.0, 0.5};
  const std::vector<double> up{INF, INF};
  const std::vector<double> c(2, 0.0);
  std::vector<double> xbar;

  // bound far away: projected minimizer is used directly
  subspace_minimization(mem, x, g, {-2.0, -INF}, up, x, c, xbar);
  ass<"subspace: x1">(lclose(xbar[0], -1.25, 1e-12));
  ass<"subspace: x2">(lclose(xbar[1], 0.25, 1e-12));

  // lower = -0.1 clips x1: (-0.1, 0.25) is uphill (dd = 0.025 > 0) ->
  // fallback truncates the step at the bound, alpha = 0.08 -> (-0.1, 0.02)
  subspace_minimization(mem, x, g, {-0.1, -INF}, up, x, c, xbar);
  ass<"subspace fallback: x1 at bound">(lclose(xbar[0], -0.1, 1e-12));
  ass<"subspace fallback: x2 truncated">(lclose(xbar[1], 0.02, 1e-12));
}
