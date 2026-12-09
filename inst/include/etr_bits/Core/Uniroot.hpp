#ifndef UNIROOT_ETR_HPP
#define UNIROOT_ETR_HPP

// uniroot(f, interval, tol, maxiter[, data]): root of f in [lower, upper], via Brent's
// method (bisection + inverse quadratic interpolation, safeguarded).
// Requires f(lower) and f(upper) to have opposite sign. NA in either bound,
// or an NA returned by f at any evaluated point, poisons the whole result --
// same convention as chol/solve.
//
// Unlike Newton-Raphson, the current best guess is never allowed to leave
// the bracket -- that alone guarantees convergence without a derivative.
// Each iteration first tries a fast step: secant (like Newton, but the
// slope comes from two function values instead of an analytic derivative)
// once two points are available, inverse quadratic interpolation (fit a
// quadratic through the last three (x, f(x)) points and solve it for
// f == 0) once three are available. If that step would land outside the
// shrinking bracket, or isn't shrinking it fast enough, it's rejected and a
// plain bisection step is taken instead -- so the method converges at least
// as fast as bisection, typically faster.

namespace etr {

// This is a plain rewrite of R_zeroin2 (R's own src/library/stats/src/zeroin.c,
// the Forsythe/Malcolm/Moler netlib algorithm) -- not a call into R's
// non-API symbol, a fresh port of the same formulas.
//
// The iteration itself is factored into uniroot_core, parameterized over
// `eval` (how to compute f at a candidate point), so it's written once and
// shared by both the plain f(h) form and the f(h, extra) form below --
// fn() bodies in the DSL only see their own arguments and other fn()s, not
// arbitrary outer locals, so an equation that needs more than the variable
// being solved for has no closure to fall back on and has to receive that
// extra data as a genuine second argument instead.
template<typename Eval>
inline Double uniroot_core(
  Double ax,
  Double bx,
  Double fa,
  Double fb,
  Eval&& eval,
  Double& Tol,
  Integer& Maxit) {

  const double EPSILON = std::numeric_limits<double>::epsilon();

  Double a = ax;
  Double b = bx;
  Double c = a;
  Double fc = fa;
  Double tol = Tol;
  int maxit = get_val(Maxit) + 1;

  /* First test if we have found a root at an endpoint */
  if (fa == Double(0.0)) {
    Tol = 0.0;
    Maxit = 0;
    return a;
  }
  if (fb == Double(0.0)) {
    Tol = 0.0;
    Maxit = 0;
    return b;
  }

  while(maxit--) {
    // Distance from the last but one to the last approximation
    Double prev_step = b - a;
    Double tol_act; // Actual tolerance
    Double p; // Interpolation step
    Double q; // lated in the from p /q; division operations is delayed until the last moment
    Double new_step; // step at this iteration

    // swap data for be to be the best approximation
    if (abs(fc) < abs(fb)) {
      a = b;
      b = c;
      c = a;
      fa = fb;
      fb = fc;
      fc = fa;
    }
    tol_act = Double(2.0) * EPSILON * abs(b) + tol / Double(2.0);
    new_step = (c - b) / Double(2.0);

    if (abs(new_step) <= tol_act || fb == Double(0.0)) {
      Maxit = Maxit - Integer(maxit);
      Tol = abs(c - b);
      return b; // Acceptable approximation is found
    }

    // Decide if the interpolation can be tried
    if (abs(prev_step) >= tol_act && // If prev_step was large enough
        abs(fa) > abs(fb) // and was in true direction
    ) { // interpolation may be tried
      Double t1;
      Double cb;
      Double t2;
      cb = c - b;
      if (a == c) { // If we have only two distinct points linear interpolation
        t1 = fb / fa;
        p = cb * t1;
        q = Double(1.0) - t1;
      } else { // quadratic inverse interpolation
        q = fa / fc;
        t1 = fb / fc;
        t2 = fb / fa;
        p = t2 * (cb * q * (q - t1) - (b - a)*(t1- Double(1.0)) );
        q = (q - Double(1.0)) * (t1 - Double(1.0)) * (t2 - Double(1.0));
      }

      // p was calculated with the opposite sign make p possitive and assign possible minus to q
      if (p > Double(0.0)) { 
        q = -q;
      } else {
        p = -p;
      }

      // If b + p/q falls in [b,c]
      if (p < (Double(0.75) * cb * q - abs(tol_act * q) / Double(2.0)) &&
          p < abs(prev_step*q/Double(2.0)) ) { // and isn't too large
        new_step = p / q; // it is accepted, if p/q is too large then the bisection procedure can reduce [b,c] range to more extent
      }
    }

    if (abs(new_step) < tol_act) { // Adjust the step to be not less than tolerance
      if (new_step > Double(0.0)) {
        new_step = tol_act;
      } else {
        new_step = -tol_act;
      }
    }
    // save the previous approximation
    a = b;
    fa = fb;
    b = b + new_step;
    fb = eval(b); // do step to a new approximation
    if (std::isnan(fb.val)) {
      Maxit = Integer(-1);
      return Double::NA();
    }

    if ( (fb > Double(0.0) && fc > Double(0.0)) ||
         (fb < Double(0.0) && fc < Double(0.0)) ) {
      // Adjust c for it to have a sign opposite to that of b
      c = a;
      fc = fa;
    }

  }

  // failed
  Tol = abs(c - b);
  Maxit = Integer(-1);
  return b;
}

// Implicit function theorem: f(x(p), p) = 0 gives dx/dp = -(df/dp) / (df/dx),
// so the iterations themselves are never differentiated.
// NOTE: two Newton steps with a fixed slope. Reverse: the second one makes
// hessian() exact. Forward: it removes the rounding error of the slope, which
// is a difference of two dot parts.
template<typename T, typename F>
inline T uniroot_add_derivative(Double root, const F& f) {
  if constexpr (IsDual<T>) {
    const double slope = f(Dual(root.val, 1.0)).dot - f(Dual(root.val, 0.0)).dot;
    ass<"uniroot: the derivative of f at the root is zero, the root is not differentiable">(slope != 0.0);
    double dot = 0.0;
    for (int step = 0; step < 2; step++) dot -= f(Dual(root.val, dot)).dot / slope;
    return Dual(root.val, dot);
  } else if constexpr (IsReverseDouble<T>) {
    double slope = 0.0;
    {
      auto& tape = TAPE_INTERN;
      TapeGuard guard(tape);
      const ReverseDouble x = ReverseDouble::Var(root.val);
      const ReverseDouble y = f(x);
      if (y.id >= static_cast<int>(guard.start)) {
        std::fill(tape.adj.begin() + static_cast<std::ptrdiff_t>(guard.start), tape.adj.end(), 0.0);
        tape.adj[static_cast<std::size_t>(y.id)] = 1.0;
        tape.reverse_range(tape.size(), guard.start);
        slope = tape.adj[static_cast<std::size_t>(x.id)];
      }
    }
    ass<"uniroot: the derivative of f at the root is zero, the root is not differentiable">(slope != 0.0);
    ReverseDouble x(root);
    for (int step = 0; step < 2; step++) x = x - f(x) / ReverseDouble(slope);
    return x;
  } else {
    return root;
  }
}

template<typename T>
struct uniroot_result{
  T root;
  etr::Double f_root;
  etr::Integer iter;
  etr::Double estim_prec;
#ifndef STANDALONE_ETR
  explicit uniroot_result(SEXP arg) :
    root(etr::SEXP2Scalar<T>(etr::checked_elt(arg, "root", 4, "uniroot_result"))),
    f_root(etr::SEXP2Scalar<etr::Double>(etr::checked_elt(arg, "f_root", 4, "uniroot_result"))),
    iter(etr::SEXP2Scalar<etr::Integer>(etr::checked_elt(arg, "iter", 4, "uniroot_result"))),
    estim_prec(etr::SEXP2Scalar<etr::Double>(etr::checked_elt(arg, "estim_prec", 4, "uniroot_result"))) {}
  SEXP to_SEXP() const {
    SEXP res = PROTECT(Rf_allocVector(VECSXP, 4));
    SET_VECTOR_ELT(res, 0, etr::Cast(root));
    SET_VECTOR_ELT(res, 1, etr::Cast(f_root));
    SET_VECTOR_ELT(res, 2, etr::Cast(iter));
    SET_VECTOR_ELT(res, 3, etr::Cast(estim_prec));
    SEXP names = PROTECT(Rf_allocVector(STRSXP, 4));
    SET_STRING_ELT(names, 0, Rf_mkChar("root"));
    SET_STRING_ELT(names, 1, Rf_mkChar("f_root"));
    SET_STRING_ELT(names, 2, Rf_mkChar("iter"));
    SET_STRING_ELT(names, 3, Rf_mkChar("estim_prec"));
    Rf_setAttrib(res, R_NamesSymbol, names);
    Rf_setAttrib(res, R_ClassSymbol, Rf_mkString("uniroot_result"));
    UNPROTECT(2);
    return res;
  }
#endif // !STANDALONE_ETR
  uniroot_result() = default;
  uniroot_result(const uniroot_result&) = default;
  uniroot_result(uniroot_result&&) noexcept = default;
  uniroot_result& operator=(const uniroot_result&) = default;
  uniroot_result& operator=(uniroot_result&&) noexcept = default;
  // needed by structs with a uniroot_result slot, see create_constructor_converting
  template<typename Other>
  uniroot_result(const uniroot_result<Other>& o) :
    root(o.root), f_root(o.f_root), iter(o.iter), estim_prec(o.estim_prec) {}

  template<typename F>
  void visit_ad_leaves(F& f) { etr::visit_ad_leaves(root, f); }

  static uniroot_result NA() {
    uniroot_result r;
    r.root = T::NA();
    r.f_root = Double::NA();
    r.iter = Integer::NA();
    r.estim_prec = Double::NA();
    return r;
  }
};

template<typename T>
inline void print(const uniroot_result<T>& x) {
  PRINT_STREAM << "uniroot_result" << std::endl;
  PRINT_STREAM << "  root: " << x.root << std::endl;
  PRINT_STREAM << "  f_root: " << x.f_root << std::endl;
  PRINT_STREAM << "  iter: " << x.iter << std::endl;
  PRINT_STREAM << "  estim_prec: " << x.estim_prec << std::endl;
}

// f: (x[, data]) -> double. `data` is unconstrained (scalar, vector, matrix,
// or a new_type struct) and lets an equation depend on more than the variable
// being solved for: fn() bodies in the DSL only see their own arguments and
// other fn()s.
template<typename T, typename... Data, typename B> requires (IsArray<Decayed<B>>)
inline uniroot_result<T> uniroot(const std::function<T(T, Data...)>& f, const B& boundaries,
                                 Double tol, Integer maxit, const Data&... data) {
  const auto f_data = [&](const T& x) { return f(x, data...); };
  const auto f_value = [&](Double x) {
    if constexpr (IsReverseDouble<T>) {
      TapeGuard guard(TAPE_INTERN);
      return Double(f_data(T(x)));
    } else {
      return Double(f_data(T(x)));
    }
  };

  uniroot_result<T> res;
  // TODO: argument extendInt of uniroot
  Double lower = boundaries.get(0);
  Double upper = boundaries.get(1);

  if (lower.isNA() || upper.isNA()) return uniroot_result<T>::NA();

  Double fa = f_value(lower);
  Double fb = f_value(upper);
  if (std::isnan(fa.val) || std::isnan(fb.val)) return uniroot_result<T>::NA();
  // Same check as R's own uniroot(): only bad if same strict sign -- a root
  // exactly at one endpoint (product == 0) is fine, uniroot_core returns
  // it immediately itself. Unlike R's uniroot() (which errors here, left to
  // the caller's tryCatch), this returns NA gracefully instead of throwing
  // -- callers doing a per-datapoint root search in a loop (e.g. profiling
  // out a free-host concentration across a titration series) need a
  // not-bracketed point to just poison that one result, not abort the
  // whole translated function.
  if (fa.val * fb.val > 0.0) return uniroot_result<T>::NA();

  const Double root = uniroot_core(lower, upper, fa, fb, f_value, tol, maxit);
  if (root.isNA()) return uniroot_result<T>::NA();
  res.root = uniroot_add_derivative<T>(root, f_data);
  res.f_root = f_value(root);
  res.iter = maxit;
  res.estim_prec = tol;
  return res;
}

// translated fns are functors: forward as the matching std::function
template<typename F, typename... Rest> requires (!IsStdFunction<F>)
inline auto uniroot(const F& f, const Rest&... rest) {
  return uniroot(as_std_function(f), rest...);
}

} // namespace etr

#endif
