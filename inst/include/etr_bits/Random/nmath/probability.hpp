#ifndef NMATH_PROBABILITY_ETR_HPP
#define NMATH_PROBABILITY_ETR_HPP

#include "dpq.hpp"

// Ports of pnorm.c (pnorm5, pnorm_both), plogis.c (log1pexp, plogis), qlogis.c.
namespace etr {
namespace nmath {

constexpr double sqrt_32 = 5.656854249492380195206754896838;

// R's pnorm_both: tail 0 = lower, 1 = upper, 2 = both
inline void normal_cdf_both(double x, double& cumulative, double& complement, int tail, bool log_p) {
  static constexpr double a[5] = {
    2.2352520354606839287,
    161.02823106855587881,
    1067.6894854603709582,
    18154.981253343561249,
    0.065682337918207449113
  };
  static constexpr double b[4] = {
    47.20258190468824187,
    976.09855173777669322,
    10260.932208618978205,
    45507.789335026729956
  };
  static constexpr double c[9] = {
    0.39894151208813466764,
    8.8831497943883759412,
    93.506656132177855979,
    597.27027639480026226,
    2494.5375852903726711,
    6848.1904505362823326,
    11602.651437647350124,
    9842.7148383839780218,
    1.0765576773720192317e-8
  };
  static constexpr double d[8] = {
    22.266688044328115691,
    235.38790178262499861,
    1519.377599407554805,
    6485.558298266760755,
    18615.571640885098091,
    34900.952721145977266,
    38912.003286093271411,
    19685.429676859990727
  };
  static constexpr double p[6] = {
    0.21589853405795699,
    0.1274011611602473639,
    0.022235277870649807,
    0.001421619193227893466,
    2.9112874951168792e-5,
    0.02307344176494017303
  };
  static constexpr double q[5] = {
    1.28426009614491121,
    0.468238212480865118,
    0.0659881378689285515,
    0.00378239633202758244,
    7.29751555083966205e-5
  };

  if (std::isnan(x)) {
    cumulative = complement = x;
    return;
  }
  const double eps = DBL_EPSILON * 0.5;
  const bool lower = tail != 1;
  const bool upper = tail != 0;
  double numerator, denominator, temp, x_squared;

  // R's do_del: exp(-X^2 / 2) split into an exact and a small part
  auto tail_from_ratio = [&](double X) {
    x_squared = std::ldexp(std::trunc(std::ldexp(X, 4)), -4);
    const double delta = (X - x_squared) * (X + x_squared);
    if (log_p) {
      cumulative = (-x_squared * std::ldexp(x_squared, -1)) - std::ldexp(delta, -1) + std::log(temp);
      if ((lower && x > 0.) || (upper && x <= 0.)) {
        complement = std::log1p(-std::exp(-x_squared * std::ldexp(x_squared, -1)) *
                                std::exp(-std::ldexp(delta, -1)) * temp);
      }
    } else {
      cumulative = std::exp(-x_squared * std::ldexp(x_squared, -1)) * std::exp(-std::ldexp(delta, -1)) * temp;
      complement = 1.0 - cumulative;
    }
  };
  auto swap_tail = [&]() {
    if (x > 0.) {
      temp = cumulative;
      if (lower) cumulative = complement;
      complement = temp;
    }
  };

  const double y = std::fabs(x);
  if (y <= 0.67448975) {
    if (y > eps) {
      x_squared = x * x;
      numerator = a[4] * x_squared;
      denominator = x_squared;
      for (int i = 0; i < 3; ++i) {
        numerator = (numerator + a[i]) * x_squared;
        denominator = (denominator + b[i]) * x_squared;
      }
    } else {
      numerator = denominator = 0.0;
    }
    temp = x * (numerator + a[3]) / (denominator + b[3]);
    if (lower) cumulative = 0.5 + temp;
    if (upper) complement = 0.5 - temp;
    if (log_p) {
      if (lower) cumulative = std::log(cumulative);
      if (upper) complement = std::log(complement);
    }
  } else if (y <= sqrt_32) {
    numerator = c[8] * y;
    denominator = y;
    for (int i = 0; i < 7; ++i) {
      numerator = (numerator + c[i]) * y;
      denominator = (denominator + d[i]) * y;
    }
    temp = (numerator + c[7]) / (denominator + d[7]);
    tail_from_ratio(y);
    swap_tail();
  } else if ((log_p && y < 1e170) || (lower && -38.4674 < x && x < 8.2924) ||
             (upper && -8.2924 < x && x < 38.4674)) {
    x_squared = 1.0 / (x * x);
    numerator = p[5] * x_squared;
    denominator = x_squared;
    for (int i = 0; i < 4; ++i) {
      numerator = (numerator + p[i]) * x_squared;
      denominator = (denominator + q[i]) * x_squared;
    }
    temp = x_squared * (numerator + p[4]) / (denominator + q[4]);
    temp = (one_over_sqrt_2pi - temp) / y;
    tail_from_ratio(x);
    swap_tail();
  } else {
    if (x > 0) {
      cumulative = one_value(log_p);
      complement = zero_value(log_p);
    } else {
      cumulative = zero_value(log_p);
      complement = one_value(log_p);
    }
  }
}

// R's pnorm5
inline double normal_cdf(double x, double mu, double sigma, bool lower_tail, bool log_p) {
  if (std::isnan(x) || std::isnan(mu) || std::isnan(sigma)) return x + mu + sigma;
  if (!std::isfinite(x) && mu == x) return nan_value;
  if (sigma <= 0) {
    if (sigma < 0) return nan_value;
    return (x < mu) ? tail_zero(lower_tail, log_p) : tail_one(lower_tail, log_p);
  }
  const double z = (x - mu) / sigma;
  if (!std::isfinite(z)) return (x < mu) ? tail_zero(lower_tail, log_p) : tail_one(lower_tail, log_p);
  double cumulative, complement;
  normal_cdf_both(z, cumulative, complement, lower_tail ? 0 : 1, log_p);
  return lower_tail ? cumulative : complement;
}

// R's qnorm5 (Wichura AS241 + asymptotic expansion for radius > 27)
inline double normal_quantile(double p, double mu, double sigma, bool lower_tail, bool log_p) {
  constexpr double sqrt2 = 1.414213562373095048801688724210;
  if (std::isnan(p) || std::isnan(mu) || std::isnan(sigma)) return p + mu + sigma;
  if (const auto boundary = probability_boundaries(p, negative_infinity, positive_infinity, lower_tail, log_p)) {
    return *boundary;
  }
  if (sigma < 0) return nan_value;
  if (sigma == 0) return mu;

  const double probability = log_p ? (lower_tail ? std::exp(p) : -std::expm1(p))
                                   : (lower_tail ? p : (0.5 - p + 0.5));
  const double centered = probability - 0.5;
  double radius, value;
  if (std::fabs(centered) <= .425) {
    radius = .180625 - centered * centered;
    value =
        centered * (((((((radius * 2509.0809287301226727 +
                   33430.575583588128105) * radius + 67265.770927008700853) * radius +
                 45921.953931549871457) * radius + 13731.693765509461125) * radius +
               1971.5909503065514427) * radius + 133.14166789178437745) * radius +
             3.387132872796366608)
        / (((((((radius * 5226.495278852854561 +
                 28729.085735721942674) * radius + 39307.89580009271061) * radius +
               21213.794301586595867) * radius + 5394.1960214247511077) * radius +
             687.1870074920579083) * radius + 42.313330701600911252) * radius + 1.);
    return mu + sigma * value;
  }
  double log_probability;
  if (log_p && ((lower_tail && centered <= 0) || (!lower_tail && centered > 0))) {
    log_probability = p;
  } else {
    const double complement = log_p ? (lower_tail ? -std::expm1(p) : std::exp(p))
                                    : (lower_tail ? (0.5 - p + 0.5) : p);
    log_probability = std::log((centered > 0) ? complement : probability);
  }
  radius = std::sqrt(-log_probability);
  if (radius <= 5.) {
    radius += -1.6;
    value = (((((((radius * 7.7454501427834140764e-4 +
               .0227238449892691845833) * radius + .24178072517745061177) *
             radius + 1.27045825245236838258) * radius +
            3.64784832476320460504) * radius + 5.7694972214606914055) *
          radius + 4.6303378461565452959) * radius +
         1.42343711074968357734)
        / (((((((radius *
                 1.05075007164441684324e-9 + 5.475938084995344946e-4) *
                radius + .0151986665636164571966) * radius +
               .14810397642748007459) * radius + .68976733498510000455) *
             radius + 1.6763848301838038494) * radius +
            2.05319162663775882187) * radius + 1.);
  } else if (radius <= 27) {
    radius += -5.;
    value = (((((((radius * 2.01033439929228813265e-7 +
               2.71155556874348757815e-5) * radius +
              .0012426609473880784386) * radius + .026532189526576123093) *
            radius + .29656057182850489123) * radius +
           1.7848265399172913358) * radius + 5.4637849111641143699) *
         radius + 6.6579046435011037772)
        / (((((((radius *
                 2.04426310338993978564e-15 + 1.4215117583164458887e-7) *
                radius + 1.8463183175100546818e-5) * radius +
               7.868691311456132591e-4) * radius + .0148753612908506148525)
             * radius + .13692988092273580531) * radius +
            .59983220655588793769) * radius + 1.);
  } else if (radius >= 6.4e8) {
    value = radius * sqrt2;
  } else {
    const double minus_two_log = -std::ldexp(log_probability, 1);
    double x_squared = minus_two_log - std::log(two_pi * minus_two_log);
    if (radius < 36000.) {
      x_squared = minus_two_log - std::log(two_pi * x_squared) - 2. / (2. + x_squared);
      if (radius < 840.) {
        x_squared = minus_two_log - std::log(two_pi * x_squared) +
                    2 * std::log1p(-(1 - 1 / (4 + x_squared)) / (2. + x_squared));
        if (radius < 109.) {
          x_squared = minus_two_log - std::log(two_pi * x_squared) +
                      2 * std::log1p(-(1 - (1 - 5 / (6 + x_squared)) / (4. + x_squared)) / (2. + x_squared));
          if (radius < 55.) {
            x_squared = minus_two_log - std::log(two_pi * x_squared) +
                        2 * std::log1p(-(1 - (1 - (5 - 9 / (8. + x_squared)) / (6. + x_squared)) / (4. + x_squared)) /
                                       (2. + x_squared));
          }
        }
      }
    }
    value = std::sqrt(x_squared);
  }
  if (centered < 0.0) value = -value;
  return mu + sigma * value;
}

// log(1 + exp(x)) without overflow (R's log1pexp)
inline double log1p_exp(double x) {
  if (x <= 18.) return std::log1p(std::exp(x));
  if (x > 33.3) return x;
  return x + std::exp(-x);
}

// R's plogis
inline double logistic_cdf(double x, double location, double scale, bool lower_tail, bool log_p) {
  if (std::isnan(x) || std::isnan(location) || std::isnan(scale)) return x + location + scale;
  if (scale <= 0.0) return nan_value;
  x = (x - location) / scale;
  if (std::isnan(x)) return nan_value;
  if (!std::isfinite(x)) return x > 0 ? tail_one(lower_tail, log_p) : tail_zero(lower_tail, log_p);
  if (log_p) return -log1p_exp(lower_tail ? -x : x);
  return 1 / (1 + std::exp(lower_tail ? -x : x));
}

// logit of p as qlogis computes it (before location and scale)
inline double logistic_logit(double p, bool lower_tail, bool log_p) {
  if (log_p) return lower_tail ? p - log_one_minus_exp(p) : log_one_minus_exp(p) - p;
  return std::log(lower_tail ? (p / (1. - p)) : ((1. - p) / p));
}

// R's qlogis
inline double logistic_quantile(double p, double location, double scale, bool lower_tail, bool log_p) {
  if (std::isnan(p) || std::isnan(location) || std::isnan(scale)) return p + location + scale;
  if (const auto boundary = probability_boundaries(p, negative_infinity, positive_infinity, lower_tail, log_p)) {
    return *boundary;
  }
  if (scale < 0.) return nan_value;
  if (scale == 0.) return location;
  return location + scale * logistic_logit(p, lower_tail, log_p);
}

} // namespace nmath
} // namespace etr

#endif
