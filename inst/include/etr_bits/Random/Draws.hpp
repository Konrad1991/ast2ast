#ifndef DRAWS_ETR_HPP
#define DRAWS_ETR_HPP

#include <climits>
#include <vector>
#include "Density.hpp"
#include "nmath/random.hpp"

namespace etr {

namespace draw_internally {

using density_internally::IsMissingDensityArgument;
using density_internally::element;
using density_internally::length_of;
using density_internally::value_of;

// R's resultLength: a scalar is the count, a vector its length
template <typename N> inline std::size_t result_length(const N& n) {
  if constexpr (IsScalarLike<Decayed<N>>) {
    const double count = value_of(n);
    ass<"invalid arguments: n has to be a non-negative number">(!std::isnan(count) && count >= 0);
    return static_cast<std::size_t>(count);
  } else {
    return n.size();
  }
}

// R's random1/2/3 without the conversion: count draws, parameters recycled;
// an empty parameter gives NA everywhere (marked by any_empty)
struct draw_values {
  std::vector<double> values;
  bool any_empty = false;
};
template <typename E, typename F, typename... Args>
inline draw_values draw_raw(E& engine, std::size_t count, F&& f, const Args&... args) {
  draw_values out;
  out.values.resize(count);
  const std::size_t lengths[] = {length_of(args)...};
  for (const std::size_t length : lengths) out.any_empty = out.any_empty || length == 0;
  for (std::size_t i = 0; i < count; i++) {
    out.values[i] = out.any_empty ? nmath::nan_value : f(engine, value_of(element(args, i))...);
  }
  return out;
}

// NaN -> NA with warning. Integer results: R switches to double above INT_MAX, here they become NA.
template <typename Result> inline auto to_result(const draw_values& drawn) {
  const std::size_t count = drawn.values.size();
  auto res = createRVec<Result>(Integer(static_cast<int>(count)));
  bool na_produced = drawn.any_empty && count > 0;
  for (std::size_t i = 0; i < count; i++) {
    const double value = drawn.values[i];
    if constexpr (std::is_same_v<Result, Integer>) {
      if (std::isnan(value) || value > INT_MAX || value <= INT_MIN) {
        na_produced = true;
        res.set(i, Integer::NA());
      } else {
        res.set(i, Integer(static_cast<int>(value)));
      }
    } else {
      if (std::isnan(value)) na_produced = true;
      res.set(i, Double(drawn.any_empty ? na_real() : value));
    }
  }
  warn<"NAs produced">(!na_produced);
  return res;
}

template <typename Result, typename E, typename N, typename F, typename... Args>
inline auto draw_recycled(E& engine, const N& n, F&& f, const Args&... args) {
  return to_result<Result>(draw_raw(engine, result_length(n), f, args...));
}

// parameter i of a recycled vector, as R's arithmetic recycles it
template <typename A> inline double recycled_value(const A& a, std::size_t i) {
  return length_of(a) == 0 ? nmath::nan_value : value_of(element(a, i));
}

} // namespace draw_internally

template <typename E, typename N, typename M, typename S>
inline auto normal_draws(E&& engine, const N& n, const M& mean, const S& sd) {
  return draw_internally::draw_recycled<Double>(engine, n, [](auto& e, double m, double s) {
    return nmath::normal_random(e, m, s);
  }, mean, sd);
}

template <typename E, typename N, typename A, typename B>
inline auto uniform_draws(E&& engine, const N& n, const A& min, const B& max) {
  return draw_internally::draw_recycled<Double>(engine, n, [](auto& e, double a, double b) {
    return nmath::uniform_random(e, a, b);
  }, min, max);
}

template <typename E, typename N, typename R>
inline auto exponential_draws(E&& engine, const N& n, const R& rate) {
  return draw_internally::draw_recycled<Double>(engine, n, [](auto& e, double r) {
    return nmath::exponential_random(e, 1 / r);
  }, rate);
}

template <typename E, typename N, typename A, typename R, typename S>
inline auto gamma_draws(E&& engine, const N& n, const A& shape, const R& rate, const S& scale) {
  constexpr bool missing_rate = draw_internally::IsMissingDensityArgument<R>;
  constexpr bool missing_scale = draw_internally::IsMissingDensityArgument<S>;
  static_assert(missing_rate || missing_scale, "rgamma: specify rate or scale but not both");
  auto with_scale = [](auto& e, double a, double s) { return nmath::gamma_random(e, a, s); };
  auto with_rate = [](auto& e, double a, double r) { return nmath::gamma_random(e, a, 1 / r); };
  if constexpr (!missing_scale) {
    return draw_internally::draw_recycled<Double>(engine, n, with_scale, shape, scale);
  } else if constexpr (!missing_rate) {
    return draw_internally::draw_recycled<Double>(engine, n, with_rate, shape, rate);
  } else {
    return draw_internally::draw_recycled<Double>(engine, n, with_scale, shape, Double(1.0));
  }
}

// with ncp: R's R-level code; all n draws of the first part come before the second
template <typename E, typename N, typename A, typename B, typename C>
inline auto beta_draws(E&& engine, const N& n, const A& shape1, const B& shape2, const C& ncp) {
  if constexpr (draw_internally::IsMissingDensityArgument<C>) {
    return draw_internally::draw_recycled<Double>(engine, n, [](auto& e, double a, double b) {
      return nmath::beta_random(e, a, b);
    }, shape1, shape2);
  } else {
    // X <- rchisq(n, 2 * shape1, ncp = ncp); X / (X + rchisq(n, 2 * shape2))
    const std::size_t count = draw_internally::result_length(n);
    auto x = draw_internally::draw_raw(engine, count, [](auto& e, double a, double c) {
      return nmath::noncentral_chi_squared_random(e, 2 * a, c);
    }, shape1, ncp);
    const auto y = draw_internally::draw_raw(engine, count, [](auto& e, double b) {
      return nmath::chi_squared_random(e, 2 * b);
    }, shape2);
    for (std::size_t i = 0; i < count; i++) x.values[i] = x.values[i] / (x.values[i] + y.values[i]);
    x.any_empty = x.any_empty || y.any_empty;
    return draw_internally::to_result<Double>(x);
  }
}

template <typename E, typename N, typename D, typename C>
inline auto chi_squared_draws(E&& engine, const N& n, const D& df, const C& ncp) {
  if constexpr (draw_internally::IsMissingDensityArgument<C>) {
    return draw_internally::draw_recycled<Double>(engine, n, [](auto& e, double d) {
      return nmath::chi_squared_random(e, d);
    }, df);
  } else {
    return draw_internally::draw_recycled<Double>(engine, n, [](auto& e, double d, double c) {
      return nmath::noncentral_chi_squared_random(e, d, c);
    }, df, ncp);
  }
}

template <typename E, typename N, typename D, typename C>
inline auto t_draws(E&& engine, const N& n, const D& df, const C& ncp) {
  if constexpr (draw_internally::IsMissingDensityArgument<C>) {
    return draw_internally::draw_recycled<Double>(engine, n, [](auto& e, double d) {
      return nmath::t_random(e, d);
    }, df);
  } else {
    // rnorm(n, ncp) / sqrt(rchisq(n, df) / df)
    const std::size_t count = draw_internally::result_length(n);
    auto z = draw_internally::draw_raw(engine, count, [](auto& e, double c) {
      return nmath::normal_random(e, c, 1.0);
    }, ncp);
    const auto w = draw_internally::draw_raw(engine, count, [](auto& e, double d) {
      return nmath::chi_squared_random(e, d);
    }, df);
    for (std::size_t i = 0; i < count; i++) {
      z.values[i] = z.values[i] / std::sqrt(w.values[i] / draw_internally::recycled_value(df, i));
    }
    z.any_empty = z.any_empty || w.any_empty;
    return draw_internally::to_result<Double>(z);
  }
}

template <typename E, typename N, typename D1, typename D2, typename C>
inline auto f_draws(E&& engine, const N& n, const D1& df1, const D2& df2, const C& ncp) {
  if constexpr (draw_internally::IsMissingDensityArgument<C>) {
    return draw_internally::draw_recycled<Double>(engine, n, [](auto& e, double m, double k) {
      return nmath::f_random(e, m, k);
    }, df1, df2);
  } else {
    // (rchisq(n, df1, ncp = ncp) / df1) / (rchisq(n, df2) / df2)
    const std::size_t count = draw_internally::result_length(n);
    auto x = draw_internally::draw_raw(engine, count, [](auto& e, double m, double c) {
      return nmath::noncentral_chi_squared_random(e, m, c);
    }, df1, ncp);
    const auto y = draw_internally::draw_raw(engine, count, [](auto& e, double k) {
      return nmath::chi_squared_random(e, k);
    }, df2);
    for (std::size_t i = 0; i < count; i++) {
      x.values[i] = (x.values[i] / draw_internally::recycled_value(df1, i)) /
                    (y.values[i] / draw_internally::recycled_value(df2, i));
    }
    x.any_empty = x.any_empty || y.any_empty;
    return draw_internally::to_result<Double>(x);
  }
}

template <typename E, typename N, typename M, typename K, typename D>
inline auto hypergeometric_draws(E&& engine, const N& nn, const M& m, const K& n, const D& k) {
  return draw_internally::draw_recycled<Integer>(engine, nn, [](auto& e, double white, double black, double drawn) {
    return nmath::hypergeometric_random(e, white, black, drawn);
  }, m, n, k);
}

template <typename E, typename N, typename M, typename K>
inline auto wilcoxon_draws(E&& engine, const N& nn, const M& m, const K& n) {
  return draw_internally::draw_recycled<Integer>(engine, nn, [](auto& e, double first, double second) {
    return nmath::wilcoxon_random(e, first, second);
  }, m, n);
}

template <typename E, typename N, typename K>
inline auto signed_rank_draws(E&& engine, const N& nn, const K& n) {
  return draw_internally::draw_recycled<Integer>(engine, nn, [](auto& e, double count) {
    return nmath::signed_rank_random(e, count);
  }, n);
}

// R's do_rmultinom: integer matrix, one column per draw
template <typename E, typename N, typename S, typename P>
inline auto multinomial_draws(E&& engine, const N& n, const S& size, const P& prob) {
  using draw_internally::element;
  using draw_internally::value_of;
  const double n_value = value_of(n), size_value = value_of(size);
  ass<"rmultinom: invalid first argument 'n'">(!std::isnan(n_value) && n_value >= 0);
  ass<"rmultinom: invalid second argument 'size'">(!std::isnan(size_value) && size_value >= 0);
  const std::size_t k = draw_internally::length_of(prob);
  std::vector<double> p(k);
  double sum = 0.0;
  int positive = 0;
  for (std::size_t i = 0; i < k; i++) {
    p[i] = value_of(element(prob, i));
    ass<"rmultinom: NA in probability vector">(std::isfinite(p[i]));
    ass<"rmultinom: negative probability">(p[i] >= 0.0);
    if (p[i] > 0.0) {
      positive++;
      sum += p[i];
    }
  }
  ass<"rmultinom: no positive probabilities">(positive > 0);
  for (std::size_t i = 0; i < k; i++) p[i] /= sum;
  const std::size_t columns = static_cast<std::size_t>(static_cast<int>(n_value));
  Array<Integer, Buffer<Integer, RBufferTrait>> res(SI{k * columns});
  res.dim = Dim{k, columns};
  std::vector<int> counts(k);
  for (std::size_t j = 0; j < columns; j++) {
    nmath::multinomial_random(engine, static_cast<int>(size_value), p, counts.data());
    for (std::size_t i = 0; i < k; i++) res.set(j * k + i, Integer(counts[i]));
  }
  return res;
}

template <typename E, typename N, typename M, typename S>
inline auto lognormal_draws(E&& engine, const N& n, const M& meanlog, const S& sdlog) {
  return draw_internally::draw_recycled<Double>(engine, n, [](auto& e, double m, double s) {
    return nmath::lognormal_random(e, m, s);
  }, meanlog, sdlog);
}

template <typename E, typename N, typename M, typename S>
inline auto logistic_draws(E&& engine, const N& n, const M& location, const S& scale) {
  return draw_internally::draw_recycled<Double>(engine, n, [](auto& e, double m, double s) {
    return nmath::logistic_random(e, m, s);
  }, location, scale);
}

template <typename E, typename N, typename M, typename S>
inline auto cauchy_draws(E&& engine, const N& n, const M& location, const S& scale) {
  return draw_internally::draw_recycled<Double>(engine, n, [](auto& e, double m, double s) {
    return nmath::cauchy_random(e, m, s);
  }, location, scale);
}

template <typename E, typename N, typename K, typename S>
inline auto weibull_draws(E&& engine, const N& n, const K& shape, const S& scale) {
  return draw_internally::draw_recycled<Double>(engine, n, [](auto& e, double k, double s) {
    return nmath::weibull_random(e, k, s);
  }, shape, scale);
}

template <typename E, typename N, typename L>
inline auto poisson_draws(E&& engine, const N& n, const L& lambda) {
  return draw_internally::draw_recycled<Integer>(engine, n, [](auto& e, double l) {
    return nmath::poisson_random(e, l);
  }, lambda);
}

template <typename E, typename N, typename S, typename P>
inline auto binomial_draws(E&& engine, const N& n, const S& size, const P& prob) {
  return draw_internally::draw_recycled<Integer>(engine, n, [](auto& e, double s, double p) {
    return nmath::binomial_random(e, s, p);
  }, size, prob);
}

template <typename E, typename N, typename P>
inline auto geometric_draws(E&& engine, const N& n, const P& prob) {
  return draw_internally::draw_recycled<Integer>(engine, n, [](auto& e, double p) {
    return nmath::geometric_random(e, p);
  }, prob);
}

template <typename E, typename N, typename S, typename P, typename M>
inline auto negative_binomial_draws(E&& engine, const N& n, const S& size, const P& prob, const M& mu) {
  constexpr bool missing_prob = draw_internally::IsMissingDensityArgument<P>;
  constexpr bool missing_mu = draw_internally::IsMissingDensityArgument<M>;
  static_assert(missing_prob != missing_mu, "rnbinom: exactly one of prob and mu has to be given");
  if constexpr (missing_mu) {
    return draw_internally::draw_recycled<Integer>(engine, n, [](auto& e, double s, double p) {
      return nmath::negative_binomial_random(e, s, p);
    }, size, prob);
  } else {
    // double like R (C_rnbinom_mu is DEFRAND2_REAL)
    return draw_internally::draw_recycled<Double>(engine, n, [](auto& e, double s, double m) {
      return nmath::negative_binomial_mu_random(e, s, m);
    }, size, mu);
  }
}

} // namespace etr

#endif
