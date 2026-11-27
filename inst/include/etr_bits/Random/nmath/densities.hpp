#ifndef NMATH_DENSITIES_ETR_HPP
#define NMATH_DENSITIES_ETR_HPP

#include <algorithm>
#include <vector>
#include "special.hpp"

// Ports of R's nmath d*.c: dnorm, dunif, dpois, dbinom, dnbinom, dgeom, dhyper,
// dexp, dgamma, dbeta, dlnorm, dlogis, dcauchy, dweibull, dt, dchisq, df.
namespace etr {
namespace nmath {

// R's dnorm4
inline double normal_density(double x, double mu, double sigma, bool give_log) {
  if (std::isnan(x) || std::isnan(mu) || std::isnan(sigma)) return x + mu + sigma;
  if (sigma < 0) return nan_value;
  if (!std::isfinite(sigma)) return zero_value(give_log);
  if (!std::isfinite(x) && mu == x) return nan_value;
  if (sigma == 0) return (x == mu) ? positive_infinity : zero_value(give_log);
  x = (x - mu) / sigma;
  if (!std::isfinite(x)) return zero_value(give_log);
  x = std::fabs(x);
  if (x >= 2 * std::sqrt(DBL_MAX)) return zero_value(give_log);
  if (give_log) return -(ln_sqrt_2pi + 0.5 * x * x + std::log(sigma));
  if (x < 5) return one_over_sqrt_2pi * std::exp(-0.5 * x * x) / sigma;
  if (x > std::sqrt(-2 * ln2 * (DBL_MIN_EXP + 1 - DBL_MANT_DIG))) return 0.;
  const double x_high = std::ldexp(std::nearbyint(std::ldexp(x, 16)), -16);
  const double x_low = x - x_high;
  return one_over_sqrt_2pi / sigma * (std::exp(-0.5 * x_high * x_high) * std::exp((-0.5 * x_low - x_high) * x_low));
}

// R's dunif
inline double uniform_density(double x, double a, double b, bool give_log) {
  if (std::isnan(x) || std::isnan(a) || std::isnan(b)) return x + a + b;
  if (b <= a) return nan_value;
  if (a <= x && x <= b) return give_log ? -std::log(b - a) : 1. / (b - a);
  return zero_value(give_log);
}

// (1 + x)^y, accurate for |x| << 1 (R's pow1p)
inline double power_one_plus(double x, double y) {
  if (std::isnan(y)) return (x == 0) ? 1. : y;
  if (0 <= y && y == std::trunc(y) && y <= 4.) {
    switch (static_cast<int>(y)) {
    case 0: return 1;
    case 1: return x + 1.;
    case 2: return x * (x + 2.) + 1.;
    case 3: return x * (x * (x + 3.) + 3.) + 1.;
    case 4: return x * (x * (x * (x + 4.) + 6.) + 4.) + 1.;
    }
  }
  // volatile: the compiler must not fold (x + 1) - 1 back to x
  volatile double x_plus_one = x + 1., x_back = x_plus_one - 1.;
  if (x_back == x || std::fabs(x) > 0.5 || std::isnan(x)) return std::pow(x_plus_one, y);
  return std::exp(y * std::log1p(x));
}

// R's dpois_raw
inline double poisson_density_raw(double x, double lambda, bool give_log) {
  constexpr double x_large = 2.86111748575702815380240589208115399625e+307;
  if (lambda == 0) return (x == 0) ? one_value(give_log) : zero_value(give_log);
  if (!std::isfinite(lambda)) return zero_value(give_log);
  if (x < 0) return zero_value(give_log);
  if (x <= lambda * DBL_MIN) return exp_value(-lambda, give_log);
  if (lambda < x * DBL_MIN) {
    if (!std::isfinite(x)) return zero_value(give_log);
    return exp_value(-lambda + x * std::log(lambda) - log_gamma(x + 1), give_log);
  }
  double high, low;
  binomial_deviance_extended(x, lambda, high, low);
  low += stirling_error(x);
  const bool large_x = (x >= x_large);
  const double r = large_x ? sqrt_2pi * std::sqrt(x) : two_pi * x;
  return give_log ? -low - high - (large_x ? std::log(r) : 0.5 * std::log(r))
                  : std::exp(-low) * std::exp(-high) / (large_x ? r : std::sqrt(r));
}

// R's dpois
inline double poisson_density(double x, double lambda, bool give_log) {
  if (std::isnan(x) || std::isnan(lambda)) return x + lambda;
  if (lambda < 0) return nan_value;
  if (warn_non_integer(x)) return zero_value(give_log);
  if (x < 0 || !std::isfinite(x)) return zero_value(give_log);
  return poisson_density_raw(force_integer(x), lambda, give_log);
}

// R's dbinom_raw
inline double binomial_density_raw(double x, double n, double p, double q, bool give_log) {
  if (p == 0) return (x == 0) ? one_value(give_log) : zero_value(give_log);
  if (q == 0) return (x == n) ? one_value(give_log) : zero_value(give_log);
  if (x == 0) {
    if (n == 0) return one_value(give_log);
    if (p > q) return give_log ? n * std::log(q) : std::pow(q, n);
    return give_log ? n * std::log1p(-p) : power_one_plus(-p, n);
  }
  if (x == n) {
    if (p > q) return give_log ? n * std::log1p(-q) : power_one_plus(-q, n);
    return give_log ? n * std::log(p) : std::pow(p, n);
  }
  if (x < 0 || x > n) return zero_value(give_log);
  if (!std::isfinite(n)) {
    if (std::isfinite(x)) return zero_value(give_log);
    n = DBL_MAX;
  }
  const double log_coefficient = stirling_error(n) - stirling_error(x) - stirling_error(n - x) -
                                 binomial_deviance(x, n * p) - binomial_deviance(n - x, n * q);
  const double log_factor = ln_2pi + std::log(x) + std::log1p(-x / n);
  return exp_value(log_coefficient - 0.5 * log_factor, give_log);
}

// R's dbinom
inline double binomial_density(double x, double n, double p, bool give_log) {
  if (std::isnan(x) || std::isnan(n) || std::isnan(p)) return x + n + p;
  if (p < 0 || p > 1 || is_negative_or_non_integer(n)) return nan_value;
  if (warn_non_integer(x)) return zero_value(give_log);
  if (x < 0 || !std::isfinite(x)) return zero_value(give_log);
  return binomial_density_raw(force_integer(x), force_integer(n), p, 1 - p, give_log);
}

// x (x - 1) / (2 size) without overflow
inline double half_falling_square_over(double x, double size) {
  return (x < std::sqrt(DBL_MAX)) ? std::ldexp(x * (x - 1), -1) / size : x * (std::ldexp(x, -1) / size);
}

// R's dnbinom
inline double negative_binomial_density(double x, double size, double prob, bool give_log) {
  if (std::isnan(x) || std::isnan(size) || std::isnan(prob)) return x + size + prob;
  if (prob <= 0 || prob > 1 || size < 0) return nan_value;
  if (warn_non_integer(x)) return zero_value(give_log);
  if (x < 0 || !std::isfinite(x)) return zero_value(give_log);
  x = force_integer(x);
  if (x == 0) {
    if (size == 0) return one_value(give_log);
    return give_log ? size * std::log(prob) : std::pow(prob, size);
  }
  if (!std::isfinite(size)) size = DBL_MAX;
  if (x < 1e-10 * size) {
    return exp_value(size * std::log(prob) + x * (std::log(size) + std::log1p(-prob)) -
                     log_gamma_one_plus(x) + std::log1p(half_falling_square_over(x, size)), give_log);
  }
  const double p = give_log ? (x < size ? std::log1p(-x / (size + x)) : std::log(size / (size + x)))
                            : size / (size + x);
  const double answer = binomial_density_raw(size, x + size, prob, 1 - prob, give_log);
  return give_log ? p + answer : p * answer;
}

// R's dnbinom_mu
inline double negative_binomial_mu_density(double x, double size, double mu, bool give_log) {
  if (std::isnan(x) || std::isnan(size) || std::isnan(mu)) return x + size + mu;
  if (mu < 0 || size < 0) return nan_value;
  if (warn_non_integer(x)) return zero_value(give_log);
  if (x < 0 || !std::isfinite(x)) return zero_value(give_log);
  if (x == 0 && size == 0) return one_value(give_log);
  x = force_integer(x);
  if (!std::isfinite(size)) return poisson_density_raw(x, mu, give_log);
  if (x == 0) {
    return exp_value(size * (size < mu ? std::log(size / (size + mu)) : std::log1p(-mu / (size + mu))), give_log);
  }
  if (x < 1e-10 * size) {
    const double p = (size < mu ? std::log(size / (1 + size / mu)) : std::log(mu / (1 + mu / size)));
    return exp_value(x * p - mu - log_gamma_one_plus(x) + std::log1p(half_falling_square_over(x, size)), give_log);
  }
  const double p = give_log ? (x < size ? std::log1p(-x / (size + x)) : std::log(size / (size + x)))
                            : size / (size + x);
  const double answer = binomial_density_raw(size, x + size, size / (size + mu), mu / (size + mu), give_log);
  return give_log ? p + answer : p * answer;
}

// R's dgeom
inline double geometric_density(double x, double p, bool give_log) {
  if (std::isnan(x) || std::isnan(p)) return x + p;
  if (p <= 0 || p > 1) return nan_value;
  if (warn_non_integer(x)) return zero_value(give_log);
  if (x < 0 || !std::isfinite(x) || p == 0) return zero_value(give_log);
  x = force_integer(x);
  const double probability = binomial_density_raw(0., x, p, 1 - p, give_log);
  return give_log ? std::log(p) + probability : p * probability;
}

// R's dhyper: r white, b black, n drawn
inline double hypergeometric_density(double x, double r, double b, double n, bool give_log) {
  if (std::isnan(x) || std::isnan(r) || std::isnan(b) || std::isnan(n)) return x + r + b + n;
  if (is_negative_or_non_integer(r) || is_negative_or_non_integer(b) || is_negative_or_non_integer(n) || n > r + b) {
    return nan_value;
  }
  if (x < 0) return zero_value(give_log);
  if (warn_non_integer(x)) return zero_value(give_log);
  x = force_integer(x);
  r = force_integer(r);
  b = force_integer(b);
  n = force_integer(n);
  if (n < x || r < x || n - x > b) return zero_value(give_log);
  if (n == 0) return (x == 0) ? one_value(give_log) : zero_value(give_log);
  const double p = n / (r + b);
  const double q = (r + b - n) / (r + b);
  const double first = binomial_density_raw(x, r, p, q, give_log);
  const double second = binomial_density_raw(n - x, b, p, q, give_log);
  const double third = binomial_density_raw(n, r + b, p, q, give_log);
  return give_log ? first + second - third : first * second / third;
}

// R's dexp (scale = 1 / rate, as R's dexp passes it)
inline double exponential_density(double x, double scale, bool give_log) {
  if (std::isnan(x) || std::isnan(scale)) return x + scale;
  if (scale <= 0.0) return nan_value;
  if (x < 0.) return zero_value(give_log);
  return give_log ? (-x / scale) - std::log(scale) : std::exp(-x / scale) / scale;
}

// R's dgamma
inline double gamma_density(double x, double shape, double scale, bool give_log) {
  if (std::isnan(x) || std::isnan(shape) || std::isnan(scale)) return x + shape + scale;
  if (shape < 0 || scale <= 0) return nan_value;
  if (x < 0) return zero_value(give_log);
  if (shape == 0) return (x == 0) ? positive_infinity : zero_value(give_log);
  if (x == 0) {
    if (shape < 1) return positive_infinity;
    if (shape > 1) return zero_value(give_log);
    return give_log ? -std::log(scale) : 1 / scale;
  }
  if (shape < 1) {
    const double probability = poisson_density_raw(shape, x / scale, give_log);
    return give_log ? probability + (std::isfinite(shape / x) ? std::log(shape / x) : std::log(shape) - std::log(x))
                    : probability * shape / x;
  }
  const double probability = poisson_density_raw(shape - 1, x / scale, give_log);
  return give_log ? probability - std::log(scale) : probability / scale;
}

// R's dbeta
inline double beta_density(double x, double a, double b, bool give_log) {
  if (std::isnan(x) || std::isnan(a) || std::isnan(b)) return x + a + b;
  if (a < 0 || b < 0) return nan_value;
  if (x < 0 || x > 1) return zero_value(give_log);
  if (a == 0 || b == 0 || !std::isfinite(a) || !std::isfinite(b)) {
    if (a == 0 && b == 0) return (x == 0 || x == 1) ? positive_infinity : zero_value(give_log);
    if (a == 0 || a / b == 0) return (x == 0) ? positive_infinity : zero_value(give_log);
    if (b == 0 || b / a == 0) return (x == 1) ? positive_infinity : zero_value(give_log);
    return (x == 0.5) ? positive_infinity : zero_value(give_log);
  }
  if (x == 0) {
    if (a > 1) return zero_value(give_log);
    if (a < 1) return positive_infinity;
    return scale_value(b, give_log);
  }
  if (x == 1) {
    if (b > 1) return zero_value(give_log);
    if (b < 1) return positive_infinity;
    return scale_value(a, give_log);
  }
  double log_value_;
  if (a <= 2 || b <= 2) {
    log_value_ = (a - 1) * std::log(x) + (b - 1) * std::log1p(-x) - log_beta(a, b);
  } else {
    log_value_ = std::log(a + b - 1) + binomial_density_raw(a - 1, a + b - 2, x, 1 - x, true);
  }
  return exp_value(log_value_, give_log);
}

// R's dlnorm
inline double lognormal_density(double x, double meanlog, double sdlog, bool give_log) {
  if (std::isnan(x) || std::isnan(meanlog) || std::isnan(sdlog)) return x + meanlog + sdlog;
  if (sdlog < 0) return nan_value;
  if (!std::isfinite(x) && std::log(x) == meanlog) return nan_value;
  if (sdlog == 0) return (std::log(x) == meanlog) ? positive_infinity : zero_value(give_log);
  if (x <= 0) return zero_value(give_log);
  const double y = (std::log(x) - meanlog) / sdlog;
  return give_log ? -(ln_sqrt_2pi + 0.5 * y * y + std::log(x * sdlog))
                  : one_over_sqrt_2pi * std::exp(-0.5 * y * y) / (x * sdlog);
}

// R's dlogis
inline double logistic_density(double x, double location, double scale, bool give_log) {
  if (std::isnan(x) || std::isnan(location) || std::isnan(scale)) return x + location + scale;
  if (scale <= 0.0) return nan_value;
  x = std::fabs((x - location) / scale);
  const double e = std::exp(-x);
  const double f = 1.0 + e;
  return give_log ? -(x + std::log(scale * f * f)) : e / (scale * f * f);
}

// R's dcauchy
inline double cauchy_density(double x, double location, double scale, bool give_log) {
  if (std::isnan(x) || std::isnan(location) || std::isnan(scale)) return x + location + scale;
  if (scale <= 0) return nan_value;
  const double y = (x - location) / scale;
  return give_log ? -std::log(pi * scale * (1. + y * y)) : 1. / (pi * scale * (1. + y * y));
}

// R's dweibull
inline double weibull_density(double x, double shape, double scale, bool give_log) {
  if (std::isnan(x) || std::isnan(shape) || std::isnan(scale)) return x + shape + scale;
  if (shape <= 0 || scale <= 0) return nan_value;
  if (x < 0) return zero_value(give_log);
  if (!std::isfinite(x)) return zero_value(give_log);
  if (x == 0 && shape < 1) return positive_infinity;
  const double power_minus_one = std::pow(x / scale, shape - 1);
  const double power = power_minus_one * (x / scale);
  return give_log ? -power + std::log(shape * power_minus_one / scale)
                  : shape * power_minus_one * std::exp(-power) / scale;
}

// R's dt (central)
inline double t_density(double x, double n, bool give_log) {
  if (std::isnan(x) || std::isnan(n)) return x + n;
  if (n <= 0) return nan_value;
  if (!std::isfinite(x)) return zero_value(give_log);
  if (!std::isfinite(n)) return normal_density(x, 0., 1., give_log);
  const double t = -binomial_deviance(n / 2., (n + 1) / 2.) + stirling_error((n + 1) / 2.) - stirling_error(n / 2.);
  const double x_squared_over_n = x * x / n;
  double absolute_x = 0., log_root, u;
  const bool large = (x_squared_over_n > 1. / DBL_EPSILON);
  if (large) {
    absolute_x = std::fabs(x);
    log_root = std::log(absolute_x) - std::log(n) / 2.;
    u = n * log_root;
  } else if (x_squared_over_n > 0.2) {
    log_root = std::log(1 + x_squared_over_n) / 2.;
    u = n * log_root;
  } else {
    log_root = std::log1p(x_squared_over_n) / 2.;
    u = -binomial_deviance(n / 2., (n + x * x) / 2.) + x * x / 2.;
  }
  if (give_log) return t - u - (ln_sqrt_2pi + log_root);
  const double inverse_root = (large ? std::sqrt(n) / absolute_x : std::exp(-log_root));
  return std::exp(t - u) * one_over_sqrt_2pi * inverse_root;
}

// R's dchisq (central)
inline double chi_squared_density(double x, double df, bool give_log) {
  return gamma_density(x, df / 2., 2., give_log);
}

// R's df (central)
inline double f_density(double x, double m, double n, bool give_log) {
  if (std::isnan(x) || std::isnan(m) || std::isnan(n)) return x + m + n;
  if (m <= 0 || n <= 0) return nan_value;
  if (x < 0.) return zero_value(give_log);
  if (x == 0.) return m > 2 ? zero_value(give_log) : (m == 2 ? one_value(give_log) : positive_infinity);
  if (!std::isfinite(m) && !std::isfinite(n)) return (x == 1.) ? positive_infinity : zero_value(give_log);
  if (!std::isfinite(n)) return gamma_density(x, m / 2, 2. / m, give_log);
  if (m > 1e14) {
    const double density = gamma_density(1. / x, n / 2, 2. / n, give_log);
    return give_log ? density - 2 * std::log(x) : density / (x * x);
  }
  double f = 1. / (n + x * m);
  const double q = n * f;
  const double p = x * m * f;
  double density;
  if (m >= 2) {
    f = m * q / 2;
    density = binomial_density_raw((m - 2) / 2, (m + n - 2) / 2, p, q, give_log);
  } else {
    f = m * m * q / (2 * p * (m + n));
    density = binomial_density_raw(m / 2, (m + n) / 2, p, q, give_log);
  }
  return give_log ? std::log(f) + density : f * density;
}

// R's dnbeta
inline double noncentral_beta_density(double x, double a, double b, double ncp, bool give_log) {
  constexpr double eps = 1.e-15;
  if (std::isnan(x) || std::isnan(a) || std::isnan(b) || std::isnan(ncp)) return x + a + b + ncp;
  if (ncp < 0 || a <= 0 || b <= 0) return nan_value;
  if (!std::isfinite(a) || !std::isfinite(b) || !std::isfinite(ncp)) return nan_value;
  if (x < 0 || x > 1) return zero_value(give_log);
  if (ncp == 0) return beta_density(x, a, b, give_log);

  const double half_ncp = std::ldexp(ncp, -1);
  const double scaled_x = half_ncp * x;
  const double d = std::ldexp(scaled_x - a - 1, -1);
  double discriminant = d * d + scaled_x * (a + b) - a;
  int k_maximum;
  if (discriminant <= 0) {
    k_maximum = 0;
  } else {
    discriminant = std::ceil(d + std::sqrt(discriminant));
    k_maximum = (discriminant > 0) ? static_cast<int>(discriminant) : 0;
  }
  // long double: R's LDOUBLE
  long double term = beta_density(x, a + k_maximum, b, true);
  long double log_scale = poisson_density_raw(k_maximum, half_ncp, true);
  if (x == 0. || !std::isfinite(static_cast<double>(term)) || !std::isfinite(static_cast<double>(log_scale))) {
    return exp_value(static_cast<double>(log_scale + term), give_log);
  }
  log_scale += term;
  long double sum = term = 1.;
  long double q;
  double k = k_maximum;
  while (k > 0 && term > sum * eps) {
    k--;
    q = (k + 1) * (k + a) / (k + a + b) / scaled_x;
    term *= q;
    sum += term;
  }
  term = 1.;
  k = k_maximum;
  do {
    q = scaled_x * (k + a + b) / (k + a) / (k + 1);
    k++;
    term *= q;
    sum += term;
  } while (term > sum * eps);
  return exp_value(static_cast<double>(log_scale + std::log(sum)), give_log);
}

// R's dnchisq
inline double noncentral_chi_squared_density(double x, double df, double ncp, bool give_log) {
  constexpr double eps = 5e-15;
  if (std::isnan(x) || std::isnan(df) || std::isnan(ncp)) return x + df + ncp;
  if (!std::isfinite(df) || !std::isfinite(ncp) || ncp < 0 || df < 0) return nan_value;
  if (x < 0) return zero_value(give_log);
  if (x == 0 && df < 2.) return positive_infinity;
  if (ncp == 0) return (df > 0) ? chi_squared_density(x, df, give_log) : zero_value(give_log);
  if (x == positive_infinity) return zero_value(give_log);

  const double half_ncp = 0.5 * ncp;
  double i_maximum = std::ceil((-(2 + df) + std::sqrt((2 - df) * (2 - df) + 4 * ncp * x)) / 4);
  if (i_maximum < 0) i_maximum = 0;
  double df_middle = 0, middle;
  if (std::isfinite(i_maximum)) {
    df_middle = df + 2 * i_maximum;
    middle = poisson_density_raw(i_maximum, half_ncp, false) * chi_squared_density(x, df_middle, false);
  } else {
    middle = 0;
  }
  if (middle == 0) {
    if (give_log || ncp > 1000.) {
      const double total = df + ncp, factor = total / (total + ncp);
      return chi_squared_density(x * factor, total * factor, give_log);
    }
    return zero_value(give_log);
  }
  long double sum = middle;
  long double term = middle;
  double degrees = df_middle, i = i_maximum, q;
  const double scaled_x = x * half_ncp;
  do {
    i++;
    q = scaled_x / i / degrees;
    degrees += 2;
    term *= q;
    sum += term;
  } while (q >= 1 || term * q > (1 - q) * eps || term > 1e-10 * sum);
  term = middle;
  degrees = df_middle;
  i = i_maximum;
  while (i != 0) {
    degrees -= 2;
    q = i * degrees / scaled_x;
    i--;
    term *= q;
    sum += term;
    if (q < 1 && term * q <= (1 - q) * eps) break;
  }
  return scale_value(static_cast<double>(sum), give_log);
}

// R's dnf
inline double noncentral_f_density(double x, double df1, double df2, double ncp, bool give_log) {
  if (std::isnan(x) || std::isnan(df1) || std::isnan(df2) || std::isnan(ncp)) return x + df2 + df1 + ncp;
  if (df1 <= 0. || df2 <= 0. || ncp < 0) return nan_value;
  if (x < 0.) return zero_value(give_log);
  if (!std::isfinite(ncp)) return nan_value;
  if (!std::isfinite(df1) && !std::isfinite(df2)) return (x == 1.) ? positive_infinity : zero_value(give_log);
  if (!std::isfinite(df2)) return df1 * noncentral_chi_squared_density(x * df1, df1, ncp, give_log);
  if (df1 > 1e14 && ncp < 1e7) {
    const double f = 1 + ncp / df1;
    const double z = gamma_density(1. / x / f, df2 / 2, 2. / df2, give_log);
    return give_log ? z - 2 * std::log(x) - std::log(f) : z / (x * x) / f;
  }
  const double y = (df1 / df2) * x;
  const double z = noncentral_beta_density(y / (1 + y), df1 / 2., df2 / 2., ncp, give_log);
  return give_log ? z + std::log(df1) - std::log(df2) - 2 * std::log1p(y)
                  : z * (df1 / df2) / (1 + y) / (1 + y);
}

// R's cwilcox with a local cache instead of R's static one: counts[i][j][k], -1 = not computed
struct wilcoxon_counts {
  std::vector<std::vector<std::vector<double>>> counts;
  explicit wilcoxon_counts(int largest) : counts(largest + 1, std::vector<std::vector<double>>(largest + 1)) {}

  double count(int k, int m, int n) {
    const int u = m * n;
    if (k < 0 || k > u) return 0;
    const int c = u / 2;
    if (k > c) k = u - k;
    const int i = m < n ? m : n;
    const int j = m < n ? n : m;
    if (j == 0) return (k == 0);
    if (j > 0 && k < j) return count(k, i, k);
    std::vector<double>& cache = counts[i][j];
    if (cache.empty()) cache.assign(c + 1, -1);
    if (cache[k] < 0) cache[k] = count(k - j, i - 1, j) + count(k, i, j - 1);
    return cache[k];
  }
};

// R's dwilcox
inline double wilcoxon_density(double x, double m, double n, bool give_log) {
  if (std::isnan(x) || std::isnan(m) || std::isnan(n)) return x + m + n;
  m = force_integer(m);
  n = force_integer(n);
  if (m <= 0 || n <= 0) return nan_value;
  if (is_non_integer(x)) return zero_value(give_log);
  x = force_integer(x);
  if ((x < 0) || (x > m * n)) return zero_value(give_log);
  const int m_int = static_cast<int>(m), n_int = static_cast<int>(n), x_int = static_cast<int>(x);
  wilcoxon_counts cache(m_int > n_int ? m_int : n_int);
  const double count = cache.count(x_int, m_int, n_int);
  return give_log ? std::log(count) - log_binomial_coefficient(m + n, n) : count / binomial_coefficient(m + n, n);
}

// R's dsignrank (csignrank with a local table)
inline double signed_rank_density(double x, double n, bool give_log) {
  if (std::isnan(x) || std::isnan(n)) return x + n;
  n = force_integer(n);
  if (n <= 0) return nan_value;
  if (is_non_integer(x)) return zero_value(give_log);
  x = force_integer(x);
  if ((x < 0) || (x > (n * (n + 1) / 2))) return zero_value(give_log);
  const int n_int = static_cast<int>(n);
  const int u = n_int * (n_int + 1) / 2;
  const int c = u / 2;
  int k = static_cast<int>(x);
  if (k > c) k = u - k;
  double count = 1.;
  if (n_int != 1) {
    std::vector<double> table(c + 1, 0.);
    table[0] = 1.;
    if (c >= 1) table[1] = 1.;
    for (int j = 2; j < n_int + 1; ++j) {
      const int end = std::min(j * (j + 1) / 2, c);
      for (int i = end; i >= j; --i) table[i] += table[i - j];
    }
    count = table[k];
  }
  return exp_value(std::log(count) - n * ln2, give_log);
}

} // namespace nmath
} // namespace etr

#endif
