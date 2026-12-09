#ifndef LBFGSB_ETR_HPP
#define LBFGSB_ETR_HPP

// lbfgsb(f, x, lower, upper, maxit, factr, pgtol, lmm): bound-constrained
// L-BFGS-B (lbfgsb_core.hpp). f is a translated fn() taking a double vector
// and returning a scalar double. Gradient: etr::jacobian under derivative =
// "forward"/"reverse", central differences otherwise.

#include "lbfgsb_core.hpp"

namespace etr {

struct lbfgsb_result {
  Array<Double, Buffer<Double>> par;
  etr::Double value;
  etr::Integer convergence;
  Array<Integer, Buffer<Integer>> counts;

#ifndef STANDALONE_ETR
  explicit lbfgsb_result(SEXP arg) :
    par(etr::checked_elt(arg, "par", 4, "lbfgsb_result")),
    value(etr::SEXP2Scalar<etr::Double>(etr::checked_elt(arg, "value", 4, "lbfgsb_result"))),
    convergence(etr::SEXP2Scalar<etr::Integer>(etr::checked_elt(arg, "convergence", 4, "lbfgsb_result"))),
    counts(etr::checked_elt(arg, "counts", 4, "lbfgsb_result")) {}

  SEXP to_SEXP() const {
    SEXP res = PROTECT(Rf_allocVector(VECSXP, 4));
    SET_VECTOR_ELT(res, 0, etr::Cast(par));
    SET_VECTOR_ELT(res, 1, etr::Cast(value));
    SET_VECTOR_ELT(res, 2, etr::Cast(convergence));
    SET_VECTOR_ELT(res, 3, etr::Cast(counts));
    SEXP names = PROTECT(Rf_allocVector(STRSXP, 4));
    SET_STRING_ELT(names, 0, Rf_mkChar("par"));
    SET_STRING_ELT(names, 1, Rf_mkChar("value"));
    SET_STRING_ELT(names, 2, Rf_mkChar("convergence"));
    SET_STRING_ELT(names, 3, Rf_mkChar("counts"));
    Rf_setAttrib(res, R_NamesSymbol, names);
    Rf_setAttrib(res, R_ClassSymbol, Rf_mkString("lbfgsb_result"));
    UNPROTECT(2);
    return res;
  }
#endif // !STANDALONE_ETR

  lbfgsb_result() = default;
  lbfgsb_result(const lbfgsb_result&) = default;
  lbfgsb_result(lbfgsb_result&&) noexcept = default;
  lbfgsb_result& operator=(const lbfgsb_result&) = default;
  lbfgsb_result& operator=(lbfgsb_result&&) noexcept = default;

  static lbfgsb_result NA() {
    lbfgsb_result r;
    r.value = Double::NA();
    r.convergence = Integer::NA();
    return r;
  }
};

inline void print(const lbfgsb_result& x) {
  PRINT_STREAM << "lbfgsb_result" << std::endl;
  PRINT_STREAM << "  par:";
  for (std::size_t i = 0; i < x.par.size(); i++) PRINT_STREAM << " " << x.par.get(i);
  PRINT_STREAM << std::endl;
  PRINT_STREAM << "  value: " << x.value << std::endl;
  PRINT_STREAM << "  convergence: " << x.convergence << std::endl;
}

// Rebuild the AD input vector from the raw doubles each call. Under reverse mode
// the tape has to be cleared first -- lbfgsb calls this hundreds of times and
// each call re-records the objective, so without clear() the tape grows without
// bound and the cached node ids from earlier calls would go stale.
template<typename A>
inline A lbfgsb_make_x(const std::vector<double>& par) {
  using VT = typename ExtractDataType<Decayed<A>>::value_type;
  A x(SI{par.size()});
  for (std::size_t i = 0; i < par.size(); i++) {
    if constexpr (IsReverseDouble<VT>) {
      x.set(i, ReverseDouble::Var(par[i]));
    } else if constexpr (IsDual<VT>) {
      x.set(i, Dual(par[i], 0.0));
    } else {
      x.set(i, par[i]);
    }
  }
  return x;
}

template<typename S, typename A>
inline double lbfgsb_value_and_gradient(const std::function<S(A)>& loss,
                                        const std::vector<double>& par, std::vector<double>& grad) {
  using VT = typename ExtractDataType<Decayed<A>>::value_type;
  const std::size_t n = par.size();
  if constexpr (IsReverseDouble<VT>) TAPE_INTERN.clear();
  const double f = get_val(loss(lbfgsb_make_x<A>(par)));
  if constexpr (IsReverseDouble<VT> || IsDual<VT>) {
    if constexpr (IsReverseDouble<VT>) TAPE_INTERN.clear();
    A x = lbfgsb_make_x<A>(par);
    auto jac = jacobian(loss, x); // 1 x n (scalar-output jacobian)
    for (std::size_t i = 0; i < n; i++) grad[i] = get_val(jac.get(i));
  } else {
    A x = lbfgsb_make_x<A>(par);
    for (std::size_t i = 0; i < n; i++) {
      const double xi = par[i];
      const double h  = 1e-3 * std::max(std::abs(xi), 1.0);
      x.set(i, xi + h); const double fp = get_val(loss(x));
      x.set(i, xi - h); const double fm = get_val(loss(x));
      x.set(i, xi);
      grad[i] = (fp - fm) / (2.0 * h);
    }
  }
  return f;
}

// lower/upper: length 1 (broadcast) or length(x); non-finite on a side => that
// side is unbounded.
template<typename B>
inline double lbfgsb_bound(const B& b, std::size_t i, std::size_t n, const char* which) {
  if constexpr (IsArray<Decayed<B>>) {
    const std::size_t m = b.size();
    ass(m == 1 || m == n,
        std::string("lbfgsb: '") + which + "' must have length 1 or length(x)");
    return get_val(b.get(m == 1 ? std::size_t{0} : i));
  } else {
    return get_val(b);
  }
}

template<typename S, typename A, typename XV, typename LO, typename UP,
         typename MI, typename FA, typename PG, typename LM>
inline lbfgsb_result lbfgsb(const std::function<S(A)>& loss,
                            const XV& x0, const LO& lower, const UP& upper,
                            const MI& maxit, const FA& factr,
                            const PG& pgtol, const LM& lmm) {
  const std::size_t n = x0.size();
  ass<"lbfgsb: x must have length >= 1">(n >= 1);

  std::vector<double> xv(n);
  std::vector<double> lo(n);
  std::vector<double> up(n);
  for (std::size_t i = 0; i < n; i++) {
    xv[i] = get_val(x0.get(i));
    lo[i] = lbfgsb_bound(lower, i, n, "lower");
    up[i] = lbfgsb_bound(upper, i, n, "upper");
  }

  const auto fg = [&loss](const std::vector<double>& par, std::vector<double>& grad) {
    return lbfgsb_value_and_gradient(loss, par, grad);
  };
  const LbfgsbOutcome out = lbfgsb_minimize(xv, lo, up, fg,
                                            static_cast<int>(get_val(lmm)),
                                            static_cast<double>(get_val(factr)),
                                            static_cast<double>(get_val(pgtol)),
                                            static_cast<int>(get_val(maxit)));
  if (out.fail != 0) warn(false, out.message);

  lbfgsb_result res;
  Array<Double, Buffer<Double>> par_out(SI{n});
  par_out.dim = Dim{n};
  for (std::size_t i = 0; i < n; i++) par_out.set(i, Double(xv[i]));
  res.par = par_out;
  res.value = Double(out.f);
  res.convergence = Integer(out.fail);

  // as R: one evaluation computes f and the gradient
  Array<Integer, Buffer<Integer>> counts(SI{2});
  counts.dim = Dim{2};
  counts.set(0, Integer(out.fncount));
  counts.set(1, Integer(out.fncount));
  res.counts = counts;
  return res;
}

// lbfgsb(f, ..., data): f takes (x, data). Bind data into a one-arg loss and
// delegate -- the value/gradient evaluation and the internal jacobian stay one-argument.
template<typename S, typename A, typename D, typename XV, typename LO, typename UP,
         typename MI, typename FA, typename PG, typename LM, typename DArg>
inline lbfgsb_result lbfgsb(const std::function<S(A, D)>& loss,
                            const XV& x0, const LO& lower, const UP& upper,
                            const MI& maxit, const FA& factr,
                            const PG& pgtol, const LM& lmm, const DArg& data) {
  std::function<S(A)> wrapped =
    [&loss, &data](const A& xv) -> S { return loss(xv, data); };
  return lbfgsb(wrapped, x0, lower, upper, maxit, factr, pgtol, lmm);
}

// translated fns are functors: S/A are deduced from the matching std::function
template<typename F, typename... Rest> requires (!IsStdFunction<F>)
inline lbfgsb_result lbfgsb(const F& loss, const Rest&... rest) {
  return lbfgsb(as_std_function(loss), rest...);
}

} // namespace etr

#endif
