#ifndef DENSITY_ETR_HPP
#define DENSITY_ETR_HPP

#include <cfloat>
#include <cmath>
#include <limits>
#include <type_traits>
#include "Sample.hpp"
#include "nmath/densities.hpp"

namespace etr {

namespace density_internally {

template <typename T> inline double value_of(const T& s) {
  const auto sv = get_scalar_val(s);
  if (sv.isNA()) return na_real();
  return static_cast<double>(get_val(sv));
}

template <typename T> inline std::size_t length_of(const T& obj) {
  if constexpr (IsScalarLike<Decayed<T>>) {
    return 1;
  } else {
    return obj.size();
  }
}

template <typename T> inline auto element(const T& obj, std::size_t i) {
  if constexpr (IsScalarLike<Decayed<T>>) {
    return get_scalar_val(obj);
  } else {
    return get_scalar_val(obj.get(i % obj.size()));
  }
}

template <typename... Args> struct result_type_of {
  using type = Double;
};
template <typename A, typename... Rest> struct result_type_of<A, Rest...> {
  using type = common_type_t<decltype(sample_internally::data_type_of<A>()), typename result_type_of<Rest...>::type>;
};
template <typename... Args> using ResultType = typename result_type_of<Args...>::type;

// Exact value from nmath; derivatives from the log density L (constants in L can be dropped)
template <typename T, typename MakeLogDensity>
inline T with_log_derivatives(double value, bool give_log, MakeLogDensity&& make_log_density) {
  static_assert(!std::is_same_v<T, Integer> && !std::is_same_v<T, Logical>, "density: result type has to be at least Double");
  if constexpr (std::is_same_v<T, Double>) {
    return Double(value);
  } else {
    if (!std::isfinite(value) || (!give_log && value == 0.)) return T(value);
    const T log_density = make_log_density();
    if (!std::isfinite(get_val(log_density))) return T(value);
    const T delta = log_density - T(get_val(log_density));
    if (give_log) return T(value) + delta;
    return T(value) * delta.exp();
  }
}

// 0 * log(0) is NaN, but the term vanishes at the boundary of the support
template <typename T> inline T times_log(const T& factor, const T& argument) {
  if (get_val(factor) == 0. && get_val(argument) == 0.) return T(0.0);
  return T(factor * argument.log());
}
template <typename T> inline T times_log1p(const T& factor, const T& argument) {
  if (get_val(factor) == 0. && get_val(argument) == -1.) return T(0.0);
  return T(factor * log1p(argument));
}

template <typename L> inline bool log_as_bool(const L& l) {
  const auto lv = get_scalar_val(l);
  ass<"density: log has to be TRUE or FALSE">(!lv.isNA());
  return static_cast<bool>(get_val(lv));
}

template <typename... Elements> inline bool any_nan(const Elements&... elements) {
  return (std::isnan(value_of(elements)) || ...);
}

// R's math2/math3/math4: recycling to the longest argument, empty if one is empty
template <typename F, typename... Args>
inline auto apply_recycled(F&& f, const Args&... args) {
  using T = ResultType<Args...>;
  constexpr bool all_scalar = (IsScalarLike<Decayed<Args>> && ...);
  if constexpr (all_scalar) {
    const T res = f(element(args, 0)...);
    warn<"NaNs produced">(!(std::isnan(get_val(res)) && !any_nan(element(args, 0)...)));
    return res;
  } else {
    const std::size_t lengths[] = {length_of(args)...};
    std::size_t n = 0;
    bool any_empty = false;
    for (const std::size_t length : lengths) {
      n = std::max(n, length);
      any_empty = any_empty || length == 0;
    }
    if (any_empty) n = 0;
    auto res = createRVec<T>(Integer(static_cast<int>(n)));
    bool nan_produced = false;
    for (std::size_t i = 0; i < n; i++) {
      const T r = f(element(args, i)...);
      if (std::isnan(get_val(r)) && !any_nan(element(args, i)...)) nan_produced = true;
      res.set(i, r);
    }
    warn<"NaNs produced">(!nan_produced);
    return res;
  }
}

// kernel(type tag, give_log, elements...) per recycled element
template <typename Kernel, typename L, typename... Args>
inline auto recycled_density(const L& log, Kernel&& kernel, const Args&... args) {
  using T = ResultType<Args...>;
  const bool give_log = log_as_bool(log);
  return apply_recycled([&](const auto&... elements) {
    return kernel(std::type_identity<T>{}, give_log, elements...);
  }, args...);
}

// NOTE: a missing argument arrives as Logical (registry default NA)
template <typename A> inline constexpr bool IsMissingDensityArgument = std::is_same_v<Decayed<A>, Logical>;

} // namespace density_internally

template <typename X, typename M, typename S, typename L>
inline auto normal_density(const X& x, const M& mean, const S& sd, const L& log) {
  return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& mean, const auto& sd) {
    using T = typename decltype(tag)::type;
    using density_internally::value_of;
    const double value = nmath::normal_density(value_of(x), value_of(mean), value_of(sd), give_log);
    return density_internally::with_log_derivatives<T>(value, give_log, [&] {
      const T z = (T(x) - T(mean)) / T(sd);
      return -(T(sd).log()) - T(0.5) * z * z;
    });
  }, x, mean, sd);
}

// inside the support the density depends only on min and max
template <typename X, typename A, typename B, typename L>
inline auto uniform_density(const X& x, const A& min, const B& max, const L& log) {
  return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& min, const auto& max) {
    using T = typename decltype(tag)::type;
    using density_internally::value_of;
    const double value = nmath::uniform_density(value_of(x), value_of(min), value_of(max), give_log);
    return density_internally::with_log_derivatives<T>(value, give_log, [&] { return -((T(max) - T(min)).log()); });
  }, x, min, max);
}

// discrete families: x is a count, no derivative w.r.t. x
template <typename X, typename Lambda, typename L>
inline auto poisson_density(const X& x, const Lambda& lambda, const L& log) {
  return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& lambda) {
    using T = typename decltype(tag)::type;
    using density_internally::value_of;
    const double count = value_of(x);
    const double value = nmath::poisson_density(count, value_of(lambda), give_log);
    return density_internally::with_log_derivatives<T>(value, give_log, [&] {
      return T(density_internally::times_log(T(nmath::force_integer(count)), T(lambda)) - T(lambda));
    });
  }, x, lambda);
}

template <typename X, typename N, typename P, typename L>
inline auto binomial_density(const X& x, const N& size, const P& prob, const L& log) {
  return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& size, const auto& prob) {
    using T = typename decltype(tag)::type;
    using density_internally::value_of;
    const double count = value_of(x), trials = value_of(size);
    const double value = nmath::binomial_density(count, trials, value_of(prob), give_log);
    return density_internally::with_log_derivatives<T>(value, give_log, [&] {
      const double successes = nmath::force_integer(count);
      return T(density_internally::times_log(T(successes), T(prob)) +
               density_internally::times_log1p(T(nmath::force_integer(trials) - successes), T(-T(prob))));
    });
  }, x, size, prob);
}

template <typename X, typename S, typename P, typename M, typename L>
inline auto negative_binomial_density(const X& x, const S& size, const P& prob, const M& mu, const L& log) {
  constexpr bool missing_prob = density_internally::IsMissingDensityArgument<P>;
  constexpr bool missing_mu = density_internally::IsMissingDensityArgument<M>;
  static_assert(missing_prob != missing_mu, "dnbinom: exactly one of prob and mu has to be given");
  if constexpr (missing_mu) {
    return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& size, const auto& prob) {
      using T = typename decltype(tag)::type;
      using density_internally::value_of;
      const double count = value_of(x);
      const double value = nmath::negative_binomial_density(count, value_of(size), value_of(prob), give_log);
      return density_internally::with_log_derivatives<T>(value, give_log, [&] {
        const T failures(nmath::force_integer(count));
        return T(lgamma(failures + T(size)) - lgamma(T(size)) + T(size) * T(prob).log() +
                 density_internally::times_log1p(failures, T(-T(prob))));
      });
    }, x, size, prob);
  } else {
    return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& size, const auto& mu) {
      using T = typename decltype(tag)::type;
      using density_internally::value_of;
      const double count = value_of(x), size_value = value_of(size);
      const double value = nmath::negative_binomial_mu_density(count, size_value, value_of(mu), give_log);
      return density_internally::with_log_derivatives<T>(value, give_log, [&] {
        const T failures(nmath::force_integer(count));
        if (!std::isfinite(size_value)) return T(density_internally::times_log(failures, T(mu)) - T(mu));
        const T total = T(size) + T(mu);
        return T(lgamma(failures + T(size)) - lgamma(T(size)) + T(size) * (T(size) / total).log() +
                 density_internally::times_log(failures, T(T(mu) / total)));
      });
    }, x, size, mu);
  }
}

template <typename X, typename P, typename L>
inline auto geometric_density(const X& x, const P& prob, const L& log) {
  return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& prob) {
    using T = typename decltype(tag)::type;
    using density_internally::value_of;
    const double count = value_of(x);
    const double value = nmath::geometric_density(count, value_of(prob), give_log);
    return density_internally::with_log_derivatives<T>(value, give_log, [&] {
      return T(T(prob).log() + density_internally::times_log1p(T(nmath::force_integer(count)), T(-T(prob))));
    });
  }, x, prob);
}

// all arguments are counts: no derivatives
template <typename X, typename M, typename N, typename K, typename L>
inline auto hypergeometric_density(const X& x, const M& m, const N& n, const K& k, const L& log) {
  return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& m, const auto& n, const auto& k) {
    using T = typename decltype(tag)::type;
    using density_internally::value_of;
    return T(nmath::hypergeometric_density(value_of(x), value_of(m), value_of(n), value_of(k), give_log));
  }, x, m, n, k);
}

// continuous families: derivatives w.r.t. x and all parameters
template <typename X, typename R, typename L>
inline auto exponential_density(const X& x, const R& rate, const L& log) {
  return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& rate) {
    using T = typename decltype(tag)::type;
    using density_internally::value_of;
    const double value = nmath::exponential_density(value_of(x), 1 / value_of(rate), give_log);
    return density_internally::with_log_derivatives<T>(value, give_log, [&] { return T(rate).log() - T(rate) * T(x); });
  }, x, rate);
}

template <typename X, typename A, typename R, typename S, typename L>
inline auto gamma_density(const X& x, const A& shape, const R& rate, const S& scale, const L& log) {
  constexpr bool missing_rate = density_internally::IsMissingDensityArgument<R>;
  constexpr bool missing_scale = density_internally::IsMissingDensityArgument<S>;
  static_assert(missing_rate || missing_scale, "dgamma: specify rate or scale but not both");
  auto kernel = [](auto tag, bool give_log, bool is_rate, const auto& x, const auto& shape, const auto& rate_or_scale) {
    using T = typename decltype(tag)::type;
    using density_internally::value_of;
    const double scale_value = is_rate ? 1 / value_of(rate_or_scale) : value_of(rate_or_scale);
    const double value = nmath::gamma_density(value_of(x), value_of(shape), scale_value, give_log);
    return density_internally::with_log_derivatives<T>(value, give_log, [&] {
      const T scale = is_rate ? T(T(1.0) / T(rate_or_scale)) : T(rate_or_scale);
      return T(density_internally::times_log(T(T(shape) - T(1.0)), T(x)) - T(x) / scale - lgamma(T(shape)) -
               T(shape) * scale.log());
    });
  };
  const bool give_log = density_internally::log_as_bool(log);
  auto call = [&](bool is_rate, const auto& rate_or_scale) {
    using T = density_internally::ResultType<X, A, Decayed<decltype(rate_or_scale)>>;
    return density_internally::apply_recycled([&](const auto& xi, const auto& ai, const auto& ri) {
      return kernel(std::type_identity<T>{}, give_log, is_rate, xi, ai, ri);
    }, x, shape, rate_or_scale);
  };
  if constexpr (!missing_scale) {
    return call(false, scale);
  } else if constexpr (!missing_rate) {
    return call(true, rate);
  } else {
    return call(true, Double(1.0));
  }
}

template <typename X, typename A, typename B, typename L>
inline auto beta_density(const X& x, const A& shape1, const B& shape2, const L& log) {
  return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& a, const auto& b) {
    using T = typename decltype(tag)::type;
    using density_internally::value_of;
    const double value = nmath::beta_density(value_of(x), value_of(a), value_of(b), give_log);
    return density_internally::with_log_derivatives<T>(value, give_log, [&] {
      return T(density_internally::times_log(T(T(a) - T(1.0)), T(x)) +
               density_internally::times_log1p(T(T(b) - T(1.0)), T(-T(x))) - lbeta_function(T(a), T(b)));
    });
  }, x, shape1, shape2);
}

template <typename X, typename M, typename S, typename L>
inline auto lognormal_density(const X& x, const M& meanlog, const S& sdlog, const L& log) {
  return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& meanlog, const auto& sdlog) {
    using T = typename decltype(tag)::type;
    using density_internally::value_of;
    const double value = nmath::lognormal_density(value_of(x), value_of(meanlog), value_of(sdlog), give_log);
    return density_internally::with_log_derivatives<T>(value, give_log, [&] {
      const T log_x = T(x).log();
      const T z = (log_x - T(meanlog)) / T(sdlog);
      return -log_x - T(sdlog).log() - T(0.5) * z * z;
    });
  }, x, meanlog, sdlog);
}

template <typename X, typename M, typename S, typename L>
inline auto logistic_density(const X& x, const M& location, const S& scale, const L& log) {
  return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& location, const auto& scale) {
    using T = typename decltype(tag)::type;
    using density_internally::value_of;
    const double value = nmath::logistic_density(value_of(x), value_of(location), value_of(scale), give_log);
    return density_internally::with_log_derivatives<T>(value, give_log, [&] {
      // |z|: symmetric, and exp(-|z|) cannot overflow
      const T z = ((T(x) - T(location)) / T(scale)).abs();
      return T(-z - T(scale).log() - T(2.0) * log1p((-z).exp()));
    });
  }, x, location, scale);
}

template <typename X, typename M, typename S, typename L>
inline auto cauchy_density(const X& x, const M& location, const S& scale, const L& log) {
  return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& location, const auto& scale) {
    using T = typename decltype(tag)::type;
    using density_internally::value_of;
    const double value = nmath::cauchy_density(value_of(x), value_of(location), value_of(scale), give_log);
    return density_internally::with_log_derivatives<T>(value, give_log, [&] {
      const T z = (T(x) - T(location)) / T(scale);
      return T(-(T(scale).log()) - log1p(z * z));
    });
  }, x, location, scale);
}

template <typename X, typename K, typename S, typename L>
inline auto weibull_density(const X& x, const K& shape, const S& scale, const L& log) {
  return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& shape, const auto& scale) {
    using T = typename decltype(tag)::type;
    using density_internally::value_of;
    const double value = nmath::weibull_density(value_of(x), value_of(shape), value_of(scale), give_log);
    return density_internally::with_log_derivatives<T>(value, give_log, [&] {
      const T ratio = T(x) / T(scale);
      // finite density at x = 0 only for shape = 1 (exponential)
      if (get_val(ratio) == 0.) return T(T(shape).log() - T(scale).log() - ratio);
      const T log_ratio = ratio.log();
      return T(T(shape).log() - T(scale).log() + (T(shape) - T(1.0)) * log_ratio - (T(shape) * log_ratio).exp());
    });
  }, x, shape, scale);
}

template <typename X, typename N, typename C, typename L>
inline auto t_density(const X& x, const N& df, const C&, const L& log) {
  static_assert(density_internally::IsMissingDensityArgument<C>, "dt: ncp is not supported yet");
  return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& n) {
    using T = typename decltype(tag)::type;
    using density_internally::value_of;
    const double df_value = value_of(n);
    const double value = nmath::t_density(value_of(x), df_value, give_log);
    return density_internally::with_log_derivatives<T>(value, give_log, [&] {
      if (!std::isfinite(df_value)) return T(T(-0.5) * T(x) * T(x));
      const T half_plus = (T(n) + T(1.0)) * T(0.5);
      return T(lgamma(half_plus) - lgamma(T(n) * T(0.5)) - T(0.5) * T(n).log() -
               half_plus * log1p(T(x) * T(x) / T(n)));
    });
  }, x, df);
}

template <typename X, typename N, typename C, typename L>
inline auto chi_squared_density(const X& x, const N& df, const C& ncp, const L& log) {
  if constexpr (!density_internally::IsMissingDensityArgument<C>) {
    return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& n, const auto& ncp) {
      using T = typename decltype(tag)::type;
      using density_internally::value_of;
      ass<"dchisq: no derivatives with ncp">(std::is_same_v<T, Double>);
      return T(nmath::noncentral_chi_squared_density(value_of(x), value_of(n), value_of(ncp), give_log));
    }, x, df, ncp);
  } else {
    return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& n) {
      using T = typename decltype(tag)::type;
      using density_internally::value_of;
      const double value = nmath::chi_squared_density(value_of(x), value_of(n), give_log);
      return density_internally::with_log_derivatives<T>(value, give_log, [&] {
        const T half = T(n) * T(0.5);
        return T(density_internally::times_log(T(half - T(1.0)), T(x)) - T(x) * T(0.5) - lgamma(half) - half * T(nmath::ln2));
      });
    }, x, df);
  }
}

template <typename X, typename M, typename N, typename C, typename L>
inline auto f_density(const X& x, const M& df1, const N& df2, const C& ncp, const L& log) {
  if constexpr (!density_internally::IsMissingDensityArgument<C>) {
    return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& m, const auto& n,
                                                         const auto& ncp) {
      using T = typename decltype(tag)::type;
      using density_internally::value_of;
      ass<"df: no derivatives with ncp">(std::is_same_v<T, Double>);
      return T(nmath::noncentral_f_density(value_of(x), value_of(m), value_of(n), value_of(ncp), give_log));
    }, x, df1, df2, ncp);
  } else {
    return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& m, const auto& n) {
      using T = typename decltype(tag)::type;
      using density_internally::value_of;
      const double value = nmath::f_density(value_of(x), value_of(m), value_of(n), give_log);
      return density_internally::with_log_derivatives<T>(value, give_log, [&] {
        const T half_m = T(m) * T(0.5), half_n = T(n) * T(0.5);
        return T(half_m * T(m).log() + half_n * T(n).log() + density_internally::times_log(T(half_m - T(1.0)), T(x)) -
                 (half_m + half_n) * (T(n) + T(m) * T(x)).log() - lbeta_function(half_m, half_n));
      });
    }, x, df1, df2);
  }
}

template <typename X, typename A, typename B, typename C, typename L>
inline auto beta_density(const X& x, const A& shape1, const B& shape2, const C& ncp, const L& log) {
  if constexpr (!density_internally::IsMissingDensityArgument<C>) {
    return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& a, const auto& b,
                                                         const auto& ncp) {
      using T = typename decltype(tag)::type;
      using density_internally::value_of;
      ass<"dbeta: no derivatives with ncp">(std::is_same_v<T, Double>);
      return T(nmath::noncentral_beta_density(value_of(x), value_of(a), value_of(b), value_of(ncp), give_log));
    }, x, shape1, shape2, ncp);
  } else {
    return beta_density(x, shape1, shape2, log);
  }
}

// counts: no derivatives
template <typename X, typename M, typename N, typename L>
inline auto wilcoxon_density(const X& x, const M& m, const N& n, const L& log) {
  return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& m, const auto& n) {
    using T = typename decltype(tag)::type;
    using density_internally::value_of;
    return T(nmath::wilcoxon_density(value_of(x), value_of(m), value_of(n), give_log));
  }, x, m, n);
}

template <typename X, typename N, typename L>
inline auto signed_rank_density(const X& x, const N& n, const L& log) {
  return density_internally::recycled_density(log, [](auto tag, bool give_log, const auto& x, const auto& n) {
    using T = typename decltype(tag)::type;
    using density_internally::value_of;
    return T(nmath::signed_rank_density(value_of(x), value_of(n), give_log));
  }, x, n);
}

// R's dmultinom (stats/R/distn.R); derivatives w.r.t. prob
template <typename X, typename S, typename P, typename L>
inline auto multinomial_density(const X& x, const S& size, const P& prob, const L& log) {
  using T = density_internally::ResultType<X, P>;
  using density_internally::element;
  using density_internally::value_of;
  const bool give_log = density_internally::log_as_bool(log);
  const std::size_t k = density_internally::length_of(prob);
  ass<"dmultinom: x[] and prob[] must be equal length vectors.">(density_internally::length_of(x) == k);
  // long double: R's sum()
  long double probability_sum = 0;
  bool valid = true;
  for (std::size_t i = 0; i < k; i++) {
    const double p = value_of(element(prob, i));
    valid = valid && std::isfinite(p) && p >= 0;
    probability_sum += p;
  }
  const double total = static_cast<double>(probability_sum);
  ass<"dmultinom: probabilities must be finite, non-negative and not all 0">(valid && total != 0);
  std::vector<int> counts(k);
  int count_sum = 0;
  for (std::size_t i = 0; i < k; i++) {
    const double xi = value_of(element(x, i));
    ass<"dmultinom: x must not be NA">(!std::isnan(xi));
    counts[i] = static_cast<int>(xi + 0.5);
    ass<"dmultinom: 'x' must be non-negative">(counts[i] >= 0);
    count_sum += counts[i];
  }
  double size_value = count_sum;
  if constexpr (!density_internally::IsMissingDensityArgument<S>) {
    size_value = value_of(size);
    ass<"dmultinom: size != sum(x), i.e. one is wrong">(size_value == count_sum);
  }
  bool any_zero = false, impossible = false, all_zero = true;
  for (std::size_t i = 0; i < k; i++) {
    const bool zero = value_of(element(prob, i)) / total == 0;
    any_zero = any_zero || zero;
    all_zero = all_zero && zero;
    impossible = impossible || (zero && counts[i] != 0);
  }
  if (any_zero && impossible) return T(nmath::zero_value(give_log));
  if (any_zero && all_zero) return T(nmath::one_value(give_log));
  long double terms = 0;
  for (std::size_t i = 0; i < k; i++) {
    const double p = value_of(element(prob, i)) / total;
    if (p == 0) continue;
    terms += counts[i] * std::log(p) - nmath::log_gamma(counts[i] + 1.);
  }
  const double log_value = nmath::log_gamma(size_value + 1) + static_cast<double>(terms);
  const double value = give_log ? log_value : std::exp(log_value);
  return density_internally::with_log_derivatives<T>(value, give_log, [&] {
    T sum_prob(0.0);
    T log_density(0.0);
    for (std::size_t i = 0; i < k; i++) {
      sum_prob = sum_prob + T(element(prob, i));
      if (counts[i] != 0) log_density = log_density + T(static_cast<double>(counts[i])) * T(element(prob, i)).log();
    }
    return T(log_density - T(static_cast<double>(count_sum)) * sum_prob.log());
  });
}

} // namespace etr

#endif
