#ifndef PROBABILITY_ETR_HPP
#define PROBABILITY_ETR_HPP

#include "Density.hpp"
#include "nmath/probability.hpp"

namespace etr {

namespace probability_internally {

using density_internally::value_of;

// value + first * delta + second / 2 * delta^2, delta = inner - value of inner:
// exactly value, with first and second derivatives of f(inner)
template <typename T> inline T compose(double value, double first, double second, const T& inner) {
  if (!std::isfinite(value) || !std::isfinite(first) || !std::isfinite(second)) return T(value);
  const T delta = inner - T(get_val(inner));
  return T(value) + T(first) * delta + T(0.5 * second) * delta * delta;
}

template <typename T, typename Q, typename M, typename S>
inline T pnorm_scalar(const Q& q, const M& mean, const S& sd, bool lower_tail, bool log_p) {
  const double q_value = value_of(q), mean_value = value_of(mean), sd_value = value_of(sd);
  const double value = nmath::normal_cdf(q_value, mean_value, sd_value, lower_tail, log_p);
  if constexpr (std::is_same_v<T, Double>) {
    return Double(value);
  } else {
    if (!(sd_value > 0) || !std::isfinite(sd_value) || !std::isfinite(value)) return T(value);
    const double z = (q_value - mean_value) / sd_value;
    if (!std::isfinite(z)) return T(value);
    double first, second;
    if (!log_p) {
      const double density = nmath::normal_density(z, 0., 1., false);
      first = lower_tail ? density : -density;
      second = lower_tail ? -z * density : z * density;
    } else {
      // density / probability of the tail, from logs: stable far out in the tail
      const double ratio = std::exp(nmath::normal_density(z, 0., 1., true) - value);
      first = lower_tail ? ratio : -ratio;
      second = lower_tail ? -z * ratio - ratio * ratio : z * ratio - ratio * ratio;
    }
    return compose(value, first, second, T((T(q) - T(mean)) / T(sd)));
  }
}

template <typename T, typename Q, typename L, typename S>
inline T plogis_scalar(const Q& q, const L& location, const S& scale, bool lower_tail, bool log_p) {
  const double q_value = value_of(q), location_value = value_of(location), scale_value = value_of(scale);
  const double value = nmath::logistic_cdf(q_value, location_value, scale_value, lower_tail, log_p);
  if constexpr (std::is_same_v<T, Double>) {
    return Double(value);
  } else {
    if (!(scale_value > 0) || !std::isfinite(scale_value) || !std::isfinite(value)) return T(value);
    const double z = (q_value - location_value) / scale_value;
    if (!std::isfinite(z)) return T(value);
    const double sigmoid = 1 / (1 + std::exp(-z));
    const double complement = 1 / (1 + std::exp(z));
    const double slope = sigmoid * complement;
    double first, second;
    if (!log_p) {
      first = lower_tail ? slope : -slope;
      second = lower_tail ? slope * (complement - sigmoid) : -slope * (complement - sigmoid);
    } else {
      first = lower_tail ? complement : -sigmoid;
      second = -slope;
    }
    return compose(value, first, second, T((T(q) - T(location)) / T(scale)));
  }
}

template <typename T, typename P, typename L, typename S>
inline T qlogis_scalar(const P& p, const L& location, const S& scale, bool lower_tail, bool log_p) {
  const double p_value = value_of(p), location_value = value_of(location), scale_value = value_of(scale);
  const double value = nmath::logistic_quantile(p_value, location_value, scale_value, lower_tail, log_p);
  if constexpr (std::is_same_v<T, Double>) {
    return Double(value);
  } else {
    if (!std::isfinite(value) || !(scale_value >= 0)) return T(value);
    const double logit = nmath::logistic_logit(p_value, lower_tail, log_p);
    double first, second;
    if (!log_p) {
      const double p_complement = 1. - p_value;
      first = 1. / (p_value * p_complement);
      second = (2. * p_value - 1.) / (p_value * p_value * p_complement * p_complement);
    } else {
      const double probability = std::exp(p_value);
      first = 1. / (1. - probability);
      second = probability / ((1. - probability) * (1. - probability));
    }
    if (!lower_tail) {
      first = -first;
      second = -second;
    }
    // location + scale * logit: the same operations as R, so the value stays exact
    return T(location) + T(scale) * compose(logit, first, second, T(p));
  }
}

template <typename F> inline bool flag_as_bool(const F& f) {
  const auto value = get_scalar_val(f);
  ass<"lower.tail and log.p have to be TRUE or FALSE">(!value.isNA());
  return static_cast<bool>(get_val(value));
}

} // namespace probability_internally

template <typename Q, typename M, typename S, typename LT, typename LP>
inline auto normal_cdf(const Q& q, const M& mean, const S& sd, const LT& lower_tail, const LP& log_p) {
  using T = density_internally::ResultType<Q, M, S>;
  const bool lower = probability_internally::flag_as_bool(lower_tail);
  const bool log_scale = probability_internally::flag_as_bool(log_p);
  return density_internally::apply_recycled([lower, log_scale](const auto& qi, const auto& mi, const auto& si) {
    return probability_internally::pnorm_scalar<T>(qi, mi, si, lower, log_scale);
  }, q, mean, sd);
}

template <typename Q, typename L, typename S, typename LT, typename LP>
inline auto logistic_cdf(const Q& q, const L& location, const S& scale, const LT& lower_tail, const LP& log_p) {
  using T = density_internally::ResultType<Q, L, S>;
  const bool lower = probability_internally::flag_as_bool(lower_tail);
  const bool log_scale = probability_internally::flag_as_bool(log_p);
  return density_internally::apply_recycled([lower, log_scale](const auto& qi, const auto& li, const auto& si) {
    return probability_internally::plogis_scalar<T>(qi, li, si, lower, log_scale);
  }, q, location, scale);
}

template <typename P, typename L, typename S, typename LT, typename LP>
inline auto logistic_quantile(const P& p, const L& location, const S& scale, const LT& lower_tail, const LP& log_p) {
  using T = density_internally::ResultType<P, L, S>;
  const bool lower = probability_internally::flag_as_bool(lower_tail);
  const bool log_scale = probability_internally::flag_as_bool(log_p);
  return density_internally::apply_recycled([lower, log_scale](const auto& pi, const auto& li, const auto& si) {
    return probability_internally::qlogis_scalar<T>(pi, li, si, lower, log_scale);
  }, p, location, scale);
}

// log(sum(exp(x))) shifted by max(x); max gets no derivative because its derivative cancels
template <typename X> inline auto logsumexp(const X& x) {
  using T = common_type_t<decltype(sample_internally::data_type_of<X>()), Double>;
  const std::size_t n = density_internally::length_of(x);
  double maximum = nmath::negative_infinity;
  bool has_nan = false;
  for (std::size_t i = 0; i < n; i++) {
    const auto xi = density_internally::element(x, i);
    if (xi.isNA()) return T::NA();
    const double v = static_cast<double>(get_val(xi));
    if (std::isnan(v)) has_nan = true; else if (v > maximum) maximum = v;
  }
  if (has_nan) return T(nmath::nan_value);
  if (!std::isfinite(maximum)) return T(maximum);
  T sum(0.0);
  for (std::size_t i = 0; i < n; i++) {
    sum = sum + (T(density_internally::element(x, i)) - T(maximum)).exp();
  }
  return T(maximum) + sum.log();
}

} // namespace etr

#endif
