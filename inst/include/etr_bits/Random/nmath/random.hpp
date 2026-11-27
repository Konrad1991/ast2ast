#ifndef NMATH_RANDOM_ETR_HPP
#define NMATH_RANDOM_ETR_HPP

#include <climits>
#include <vector>
#include "probability.hpp"

// Ports of R's nmath r*.c, templated on the engine (engine.runif() = R's unif_rand()).
// R's static variables only cache setup values computed from the parameters;
// here they are recomputed per draw, which gives the same numbers and is thread safe.
// Coefficient names (b1, c0, q1, ...) follow the published algorithms as in R.
namespace etr {
namespace nmath {

// R's norm_rand with normal.kind = "Inversion" (snorm.c)
template <typename Engine> inline double standard_normal_random(Engine& engine) {
  constexpr double big = 134217728; // 2^27
  double u = engine.runif();
  u = static_cast<int>(big * u) + engine.runif();
  return normal_quantile(u / big, 0.0, 1.0, true, false);
}

// R's exp_rand (sexp.c)
template <typename Engine> inline double standard_exponential_random(Engine& engine) {
  static constexpr double q[] = {
    0.6931471805599453, 0.9333736875190459, 0.9888777961838675, 0.9984959252914960,
    0.9998292811061389, 0.9999833164100727, 0.9999985691438767, 0.9999998906925558,
    0.9999999924734159, 0.9999999995283275, 0.9999999999728814, 0.9999999999985598,
    0.9999999999999289, 0.9999999999999968, 0.9999999999999999, 1.0000000000000000
  };
  double a = 0.;
  double u = engine.runif();
  while (u <= 0. || u >= 1.) u = engine.runif();
  for (;;) {
    u += u;
    if (u > 1.) break;
    a += q[0];
  }
  u -= 1.;
  if (u <= q[0]) return a + u;
  int i = 0;
  double u_star = engine.runif(), u_minimum = u_star;
  do {
    u_star = engine.runif();
    if (u_minimum > u_star) u_minimum = u_star;
    i++;
  } while (u > q[i]);
  return a + u_minimum * q[0];
}

// R's rnorm
template <typename Engine> inline double normal_random(Engine& engine, double mu, double sigma) {
  if (std::isnan(mu) || !std::isfinite(sigma) || sigma < 0.) return nan_value;
  if (sigma == 0. || !std::isfinite(mu)) return mu;
  return mu + sigma * standard_normal_random(engine);
}

// R's runif
template <typename Engine> inline double uniform_random(Engine& engine, double a, double b) {
  if (!std::isfinite(a) || !std::isfinite(b) || b < a) return nan_value;
  if (a == b) return a;
  double u;
  do { u = engine.runif(); } while (u <= 0 || u >= 1);
  return a + (b - a) * u;
}

// R's rexp (scale = 1 / rate)
template <typename Engine> inline double exponential_random(Engine& engine, double scale) {
  if (!std::isfinite(scale) || scale <= 0.0) {
    if (scale == 0.) return 0.;
    return nan_value;
  }
  return scale * standard_exponential_random(engine);
}

// R's rgamma (Ahrens & Dieter 1974 GS for a < 1, 1982 GD for a >= 1)
template <typename Engine> inline double gamma_random(Engine& engine, double a, double scale) {
  constexpr double sqrt32 = 5.656854;
  constexpr double exp_minus_one = 0.36787944117144232159;
  constexpr double q1 = 0.04166669, q2 = 0.02083148, q3 = 0.00801191, q4 = 0.00144121,
                   q5 = -7.388e-5, q6 = 2.4511e-4, q7 = 2.424e-4;
  constexpr double a1 = 0.3333333, a2 = -0.250003, a3 = 0.2000062, a4 = -0.1662921,
                   a5 = 0.1423657, a6 = -0.1367177, a7 = 0.1233795;
  if (std::isnan(a) || std::isnan(scale)) return nan_value;
  if (a <= 0.0 || scale <= 0.0) {
    if (scale == 0. || a == 0.) return 0.;
    return nan_value;
  }
  if (!std::isfinite(a) || !std::isfinite(scale)) return positive_infinity;

  if (a < 1.) {
    const double e = 1.0 + exp_minus_one * a;
    double x;
    for (;;) {
      const double p = e * engine.runif();
      if (p >= 1.0) {
        x = -std::log((e - p) / a);
        if (standard_exponential_random(engine) >= (1.0 - a) * std::log(x)) break;
      } else {
        x = std::exp(std::log(p) / a);
        if (standard_exponential_random(engine) >= x) break;
      }
    }
    return scale * x;
  }

  const double s2 = a - 0.5;
  const double s = std::sqrt(s2);
  const double d = sqrt32 - s * 12.0;

  double t = standard_normal_random(engine);
  double x = s + 0.5 * t;
  const double result = x * x;
  if (t >= 0.0) return scale * result;

  double u = engine.runif();
  if (d * u <= t * t * t) return scale * result;

  const double r = 1.0 / a;
  const double q0 = ((((((q7 * r + q6) * r + q5) * r + q4) * r + q3) * r + q2) * r + q1) * r;
  double b, si, c;
  if (a <= 3.686) {
    b = 0.463 + s + 0.178 * s2;
    si = 1.235;
    c = 0.195 / s - 0.079 + 0.16 * s;
  } else if (a <= 13.022) {
    b = 1.654 + 0.0076 * s2;
    si = 1.68 / s + 0.275;
    c = 0.062 / s + 0.024;
  } else {
    b = 1.77;
    si = 0.75;
    c = 0.1515 / s;
  }
  auto quotient = [&](double t_value) {
    const double v = t_value / (s + s);
    if (std::fabs(v) <= 0.25) {
      return q0 + 0.5 * t_value * t_value * ((((((a7 * v + a6) * v + a5) * v + a4) * v + a3) * v + a2) * v + a1) * v;
    }
    return q0 - s * t_value + 0.25 * t_value * t_value + (s2 + s2) * std::log(1.0 + v);
  };
  if (x > 0.0) {
    if (std::log(1.0 - u) <= quotient(t)) return scale * result;
  }
  for (;;) {
    const double e = standard_exponential_random(engine);
    u = engine.runif();
    u = u + u - 1.0;
    if (u < 0.0) {
      t = b - si * e;
    } else {
      t = b + si * e;
    }
    if (t >= -0.71874483771719) {
      const double q = quotient(t);
      if (q > 0.0) {
        const double w = std::expm1(q);
        if (c * std::fabs(u) <= w * std::exp(e - 0.5 * t * t)) break;
      }
    }
  }
  x = s + 0.5 * t;
  return scale * x * x;
}

// R's rbeta (Cheng 1978 BB and BC)
template <typename Engine> inline double beta_random(Engine& engine, double aa, double bb) {
  constexpr double exponent_maximum = DBL_MAX_EXP * ln2;
  if (std::isnan(aa) || std::isnan(bb) || aa < 0. || bb < 0.) return nan_value;
  if (!std::isfinite(aa) && !std::isfinite(bb)) return 0.5;
  if (aa == 0. && bb == 0.) return (engine.runif() < 0.5) ? 0. : 1.;
  if (!std::isfinite(aa) || bb == 0.) return 1.0;
  if (!std::isfinite(bb) || aa == 0.) return 0.0;

  const double a = minimum(aa, bb);
  const double b = maximum(aa, bb);
  const double alpha = a + b;
  double u1, u2, v, w, z;
  auto v_w_from_u1 = [&](double beta, double factor) {
    v = beta * std::log(u1 / (1.0 - u1));
    if (v <= exponent_maximum) {
      w = factor * std::exp(v);
      if (!std::isfinite(w)) w = DBL_MAX;
    } else {
      w = DBL_MAX;
    }
  };

  if (a <= 1.0) {
    const double beta = 1.0 / a;
    const double delta = 1.0 + b - a;
    const double k1 = delta * (0.0138889 + 0.0416667 * a) / (b * beta - 0.777778);
    const double k2 = 0.25 + (0.5 + 0.25 / delta) * a;
    for (;;) {
      u1 = engine.runif();
      u2 = engine.runif();
      if (u1 < 0.5) {
        const double y = u1 * u2;
        z = u1 * y;
        if (0.25 * u2 + z - y >= k1) continue;
      } else {
        z = u1 * u1 * u2;
        if (z <= 0.25) {
          v_w_from_u1(beta, b);
          break;
        }
        if (z >= k2) continue;
      }
      v_w_from_u1(beta, b);
      if (alpha * (std::log(alpha / (a + w)) + v) - 1.3862944 >= std::log(z)) break;
    }
    return (aa == a) ? a / (a + w) : w / (a + w);
  }

  const double beta = std::sqrt((alpha - 2.0) / (2.0 * a * b - alpha));
  const double gamma = a + 1.0 / beta;
  double r, t = 0;
  do {
    u1 = engine.runif();
    u2 = engine.runif();
    v_w_from_u1(beta, a);
    z = u1 * u1 * u2;
    r = gamma * v - 1.3862944;
    const double s = a + r - w;
    if (s + 2.609438 >= 5.0 * z) break;
    t = std::log(z);
    if (s > t) break;
  } while (r + alpha * std::log(alpha / (b + w)) < t);
  return (aa != a) ? b / (b + w) : w / (b + w);
}

template <typename Engine> inline double chi_squared_random(Engine& engine, double df) {
  if (!std::isfinite(df) || df < 0.0) return nan_value;
  return gamma_random(engine, df / 2.0, 2.0);
}

template <typename Engine> inline double t_random(Engine& engine, double df) {
  if (std::isnan(df) || df <= 0.0) return nan_value;
  if (!std::isfinite(df)) return standard_normal_random(engine);
  const double numerator = standard_normal_random(engine);
  return numerator / std::sqrt(chi_squared_random(engine, df) / df);
}

template <typename Engine> inline double f_random(Engine& engine, double n1, double n2) {
  if (std::isnan(n1) || std::isnan(n2) || n1 <= 0. || n2 <= 0.) return nan_value;
  const double v1 = std::isfinite(n1) ? (chi_squared_random(engine, n1) / n1) : 1;
  const double v2 = std::isfinite(n2) ? (chi_squared_random(engine, n2) / n2) : 1;
  return v1 / v2;
}

template <typename Engine> inline double lognormal_random(Engine& engine, double meanlog, double sdlog) {
  if (std::isnan(meanlog) || !std::isfinite(sdlog) || sdlog < 0.) return nan_value;
  return std::exp(normal_random(engine, meanlog, sdlog));
}

template <typename Engine> inline double logistic_random(Engine& engine, double location, double scale) {
  if (std::isnan(location) || !std::isfinite(scale)) return nan_value;
  if (scale == 0. || !std::isfinite(location)) return location;
  const double u = engine.runif();
  return location + scale * std::log(u / (1. - u));
}

template <typename Engine> inline double cauchy_random(Engine& engine, double location, double scale) {
  if (std::isnan(location) || !std::isfinite(scale) || scale < 0) return nan_value;
  if (scale == 0. || !std::isfinite(location)) return location;
  return location + scale * std::tan(pi * engine.runif());
}

template <typename Engine> inline double weibull_random(Engine& engine, double shape, double scale) {
  if (!std::isfinite(shape) || !std::isfinite(scale) || shape <= 0. || scale <= 0.) {
    if (scale == 0.) return 0.;
    return nan_value;
  }
  return scale * std::pow(-std::log(engine.runif()), 1.0 / shape);
}

// R's rpois (Ahrens & Dieter 1982)
template <typename Engine> inline double poisson_random(Engine& engine, double mu) {
  constexpr double a0 = -0.5, a1 = 0.3333333, a2 = -0.2500068, a3 = 0.2000118,
                   a4 = -0.1661269, a5 = 0.1421878, a6 = -0.1384794, a7 = 0.1250060;
  constexpr double one_7 = 0.1428571428571428571;
  constexpr double one_12 = 0.0833333333333333333;
  constexpr double one_24 = 0.0416666666666666667;
  static constexpr double factorial[10] = {1., 1., 2., 6., 24., 120., 720., 5040., 40320., 362880.};

  if (!std::isfinite(mu) || mu < 0) return nan_value;
  if (mu <= 0.) return 0.;

  if (mu < 10.) {
    // inversion with the table of cumulative probabilities
    const int m = std::max(1, static_cast<int>(mu));
    int l = 0;
    double cumulative[36];
    double p0, p, q;
    q = p0 = p = std::exp(-mu);
    for (;;) {
      const double u = engine.runif();
      if (u <= p0) return 0.;
      if (l != 0) {
        for (int k = (u <= 0.458) ? 1 : std::min(l, m); k <= l; k++) {
          if (u <= cumulative[k]) return static_cast<double>(k);
        }
        if (l == 35) continue;
      }
      l++;
      for (int k = l; k <= 35; k++) {
        p *= mu / k;
        q += p;
        cumulative[k] = q;
        if (u <= q) return static_cast<double>(k);
      }
      l = 35;
    }
  }

  const double s = std::sqrt(mu);
  const double d = 6. * mu * mu;
  const double big_l = std::floor(mu - 1.1484);
  double pois = -1., fk = 0., difmuk = 0., u = 0.;

  const double g = mu + s * standard_normal_random(engine);
  if (g >= 0.) {
    pois = std::floor(g);
    if (pois >= big_l) return pois;
    fk = pois;
    difmuk = mu - fk;
    u = engine.runif();
    if (d * u >= difmuk * difmuk * difmuk) return pois;
  }

  const double omega = one_over_sqrt_2pi / s;
  const double b1 = one_24 / mu;
  const double b2 = 0.3 * b1 * b1;
  const double c3 = one_7 * b1 * b2;
  const double c2 = b2 - 15. * c3;
  const double c1 = b1 - 6. * b2 + 45. * c3;
  const double c0 = 1. - b1 + 3. * b2 - 15. * c3;
  const double c = 0.1069 / mu;

  // R's 'subroutine' F
  double px, py, fx, fy;
  auto step_f = [&]() {
    if (pois < 10) {
      px = -mu;
      py = std::pow(mu, pois) / factorial[static_cast<int>(pois)];
    } else {
      double del = one_12 / fk;
      del = del * (1. - 4.8 * del * del);
      const double v = difmuk / fk;
      if (std::fabs(v) <= 0.25) {
        px = fk * v * v * (((((((a7 * v + a6) * v + a5) * v + a4) * v + a3) * v + a2) * v + a1) * v + a0) - del;
      } else {
        px = fk * std::log(1. + v) - difmuk - del;
      }
      py = one_over_sqrt_2pi / std::sqrt(fk);
    }
    double x = (0.5 - difmuk) / s;
    x *= x;
    fx = -0.5 * x;
    fy = omega * (((c3 * x + c2) * x + c1) * x + c0);
  };

  if (g >= 0.) {
    step_f();
    if (fy - u * fy <= py * std::exp(px - fx)) return pois;
  }
  for (;;) {
    const double e = standard_exponential_random(engine);
    u = 2 * engine.runif() - 1.;
    const double t = 1.8 + ((u >= 0) ? std::fabs(e) : -std::fabs(e));
    if (t > -0.6744) {
      pois = std::floor(mu + s * t);
      fk = pois;
      difmuk = mu - fk;
      step_f();
      if (c * std::fabs(u) <= py * std::exp(px + e) - fy * std::exp(fx + e)) break;
    }
  }
  return pois;
}

// R's rbinom (Kachitvichyanukul & Schmeiser 1988 BTPE)
template <typename Engine> inline double binomial_random(Engine& engine, double n_input, double pp) {
  if (!std::isfinite(n_input)) return nan_value;
  double r = force_integer(n_input);
  if (r != n_input) return nan_value;
  if (!std::isfinite(pp) || r < 0 || pp < 0. || pp > 1.) return nan_value;
  if (r == 0 || pp == 0.) return 0;
  if (pp == 1.) return r;
  // R switches to qbinom here, which is not ported yet
  if (r >= INT_MAX) return nan_value;

  const int n = static_cast<int>(r);
  const double p = minimum(pp, 1. - pp);
  const double q = 1. - p;
  const double np = n * p;
  r = p / q;
  const double g = r * (n + 1);
  int ix;

  if (np < 30.0) {
    const double qn = power_integer(q, n);
    for (;;) {
      ix = 0;
      double f = qn;
      double u = engine.runif();
      bool found = false;
      for (;;) {
        if (u < f) {
          found = true;
          break;
        }
        if (ix > 110) break;
        u -= f;
        ix++;
        f *= (g / ix - r);
      }
      if (found) break;
    }
  } else {
    const double ffm = np + p;
    const int m = static_cast<int>(ffm);
    const double fm = m;
    const double npq = np * q;
    const double p1 = static_cast<int>(2.195 * std::sqrt(npq) - 4.6 * q) + 0.5;
    const double xm = fm + 0.5;
    const double xl = xm - p1;
    const double xr = xm + p1;
    const double c = 0.134 + 20.5 / (15.3 + fm);
    double al = (ffm - xl) / (ffm - xl * p);
    const double xll = al * (1.0 + 0.5 * al);
    al = (xr - ffm) / (xr * q);
    const double xlr = al * (1.0 + 0.5 * al);
    const double p2 = p1 * (1.0 + c + c);
    const double p3 = p2 + c / xll;
    const double p4 = p3 + c / xlr;
    for (;;) {
      const double u = engine.runif() * p4;
      double v = engine.runif();
      if (u <= p1) {
        ix = static_cast<int>(xm - p1 * v + u);
        break;
      }
      if (u <= p2) {
        const double x = xl + (u - p1) / c;
        v = v * c + 1.0 - std::fabs(xm - x) / p1;
        if (v > 1.0 || v <= 0.) continue;
        ix = static_cast<int>(x);
      } else {
        if (u > p3) {
          ix = static_cast<int>(xr - std::log(v) / xlr);
          if (ix > n) continue;
          v = v * (u - p3) * xlr;
        } else {
          ix = static_cast<int>(xl + std::log(v) / xll);
          if (ix < 0) continue;
          v = v * (u - p2) * xll;
        }
      }
      const int k = std::abs(ix - m);
      if (k <= 20 || k >= npq / 2 - 1) {
        double f = 1.0;
        if (m < ix) {
          for (int i = m + 1; i <= ix; i++) f *= (g / i - r);
        } else if (m != ix) {
          for (int i = ix + 1; i <= m; i++) f /= (g / i - r);
        }
        if (v <= f) break;
      } else {
        const double amaxp = (k / npq) * ((k * (k / 3. + 0.625) + 0.1666666666666) / npq + 0.5);
        const double ynorm = -k * k / (2.0 * npq);
        const double alv = std::log(v);
        if (alv < ynorm - amaxp) break;
        if (alv <= ynorm + amaxp) {
          const double x1 = ix + 1;
          const double f1 = fm + 1.0;
          const double z = n + 1 - fm;
          const double w = n - ix + 1.0;
          const double z2 = z * z, x2 = x1 * x1, f2 = f1 * f1, w2 = w * w;
          if (alv <= xm * std::log(f1 / x1) + (n - m + 0.5) * std::log(z / w) + (ix - m) * std::log(w * p / (x1 * q)) +
                     (13860.0 - (462.0 - (132.0 - (99.0 - 140.0 / f2) / f2) / f2) / f2) / f1 / 166320.0 +
                     (13860.0 - (462.0 - (132.0 - (99.0 - 140.0 / z2) / z2) / z2) / z2) / z / 166320.0 +
                     (13860.0 - (462.0 - (132.0 - (99.0 - 140.0 / x2) / x2) / x2) / x2) / x1 / 166320.0 +
                     (13860.0 - (462.0 - (132.0 - (99.0 - 140.0 / w2) / w2) / w2) / w2) / w / 166320.) {
            break;
          }
        }
      }
    }
  }
  if (pp > 0.5) ix = n - ix;
  return static_cast<double>(ix);
}

template <typename Engine> inline double geometric_random(Engine& engine, double p) {
  if (!std::isfinite(p) || p <= 0 || p > 1) return nan_value;
  return poisson_random(engine, standard_exponential_random(engine) * ((1 - p) / p));
}

template <typename Engine> inline double negative_binomial_random(Engine& engine, double size, double prob) {
  if (!std::isfinite(prob) || std::isnan(size) || size <= 0 || prob <= 0 || prob > 1) return nan_value;
  if (!std::isfinite(size)) size = DBL_MAX / 2.;
  return (prob == 1) ? 0 : poisson_random(engine, gamma_random(engine, size, (1 - prob) / prob));
}

template <typename Engine> inline double negative_binomial_mu_random(Engine& engine, double size, double mu) {
  if (!std::isfinite(mu) || std::isnan(size) || size <= 0 || mu < 0) return nan_value;
  if (!std::isfinite(size)) size = DBL_MAX / 2.;
  return (mu == 0) ? 0 : poisson_random(engine, gamma_random(engine, size, mu / size));
}

// R's rnchisq
template <typename Engine> inline double noncentral_chi_squared_random(Engine& engine, double df, double lambda) {
  if (std::isnan(df) || !std::isfinite(lambda) || df < 0. || lambda < 0.) return nan_value;
  if (lambda == 0.) return (df == 0.) ? 0. : gamma_random(engine, df / 2., 2.);
  double r = poisson_random(engine, lambda / 2.);
  if (r > 0.) r = chi_squared_random(engine, 2. * r);
  if (df > 0.) r += gamma_random(engine, df / 2., 2.);
  return r;
}

// log(i!) for rhyper (R's afc)
inline double log_factorial_approximation(int i) {
  static constexpr double table[8] = {
    0.0, 0.0, 0.69314718055994530941723212145817, 1.79175946922805500081247735838070,
    3.17805383034794561964694160129705, 4.78749174278204599424770093452324,
    6.57925121201010099506017829290394, 8.52516136106541430016553103634712
  };
  if (i < 0) return -1;
  if (i <= 7) return table[i];
  const double di = i, i2 = di * di;
  return (di + 0.5) * std::log(di) - di + ln_sqrt_2pi + (0.0833333333333333 - 0.00277777777777778 / i2) / di;
}

// R's rhyper (Kachitvichyanukul & Schmeiser 1985: HIN and H2PE)
template <typename Engine> inline double hypergeometric_random(Engine& engine, double nn1in, double nn2in, double kkin) {
  if (!std::isfinite(nn1in) || !std::isfinite(nn2in) || !std::isfinite(kkin)) return nan_value;
  nn1in = force_integer(nn1in);
  nn2in = force_integer(nn2in);
  kkin = force_integer(kkin);
  if (nn1in < 0 || nn2in < 0 || kkin < 0 || kkin > nn1in + nn2in) return nan_value;
  if (nn1in >= INT_MAX || nn2in >= INT_MAX || kkin >= INT_MAX) {
    if (kkin == 1.) return binomial_random(engine, kkin, nn1in / (nn1in + nn2in));
    // R uses qhyper here, which is not ported yet
    return nan_value;
  }
  const int nn1 = static_cast<int>(nn1in), nn2 = static_cast<int>(nn2in), kk = static_cast<int>(kkin);
  const double total = nn1 + static_cast<double>(nn2);
  const int n1 = nn1 <= nn2 ? nn1 : nn2;
  const int n2 = nn1 <= nn2 ? nn2 : nn1;
  const int k = (static_cast<double>(kk) + kk >= total) ? static_cast<int>(total - kk) : kk;
  const int m = static_cast<int>((k + 1.) * (n1 + 1.) / (total + 2.));
  const int minjx = std::max(0, k - n2);
  const int maxjx = std::min(n1, k);
  auto afc = log_factorial_approximation;
  int ix;

  if (minjx == maxjx) {
    ix = maxjx;
  } else if (m - minjx < 10) {
    constexpr double scale = 1e25;
    constexpr double con = 57.5646273248511421;
    const double lw = (k < n2) ? afc(n2) + afc(n1 + n2 - k) - afc(n2 - k) - afc(n1 + n2)
                               : afc(n1) + afc(k) - afc(k - n2) - afc(n1 + n2);
    const double w = std::exp(lw + con);
    if (w <= 0.) return nan_value;
    for (;;) {
      double p = w;
      ix = minjx;
      double u = engine.runif() * scale;
      bool restart = false;
      while (u > p) {
        u -= p;
        p *= (static_cast<double>(n1) - ix) * (k - ix);
        ix++;
        p = p / ix / (n2 - k + ix);
        if (ix > maxjx) {
          restart = true;
          break;
        }
      }
      if (!restart) break;
    }
  } else {
    const double s = std::sqrt((total - k) * k * n1 * n2 / (total - 1) / total / total);
    const double d = static_cast<int>(1.5 * s) + .5;
    const double xl = m - d + .5;
    const double xr = m + d + .5;
    const double a = afc(m) + afc(n1 - m) + afc(k - m) + afc(n2 - k + m);
    const double kl = std::exp(a - afc(static_cast<int>(xl)) - afc(static_cast<int>(n1 - xl)) -
                               afc(static_cast<int>(k - xl)) - afc(static_cast<int>(n2 - k + xl)));
    const double kr = std::exp(a - afc(static_cast<int>(xr - 1)) - afc(static_cast<int>(n1 - xr + 1)) -
                               afc(static_cast<int>(k - xr + 1)) - afc(static_cast<int>(n2 - k + xr - 1)));
    const double lamdl = -std::log(xl * (n2 - k + xl) / (n1 - xl + 1) / (k - xl + 1));
    const double lamdr = -std::log((n1 - xr + 1) * (k - xr + 1) / xr / (n2 - k + xr));
    const double p1 = d + d;
    const double p2 = p1 + kl / lamdl;
    const double p3 = p2 + kr / lamdr;
    bool reject = true;
    int n_uv = 0;
    do {
      const double u = engine.runif() * p3;
      double v = engine.runif();
      n_uv++;
      if (n_uv >= 10000) return nan_value;
      if (u < p1) {
        ix = static_cast<int>(xl + u);
      } else if (u <= p2) {
        ix = static_cast<int>(xl + std::log(v) / lamdl);
        if (ix < minjx) continue;
        v = v * (u - p1) * lamdl;
      } else {
        ix = static_cast<int>(xr - std::log(v) / lamdr);
        if (ix > maxjx) continue;
        v = v * (u - p2) * lamdr;
      }
      if (m < 100 || ix <= 50) {
        double f = 1.0;
        if (m < ix) {
          for (int i = m + 1; i <= ix; i++) f = f * (n1 - i + 1) * (k - i + 1) / (n2 - k + i) / i;
        } else if (m > ix) {
          for (int i = ix + 1; i <= m; i++) f = f * i * (n2 - k + i) / (n1 - i + 1) / (k - i + 1);
        }
        if (v <= f) reject = false;
      } else {
        constexpr double deltal = 0.0078;
        constexpr double deltau = 0.0034;
        const double y = ix, y1 = y + 1.0, ym = y - m, yn = n1 - y + 1.0, yk = k - y + 1.0, nk = n2 - k + y1;
        const double r = -ym / y1, s2 = ym / yn, t = ym / yk, e = -ym / nk;
        const double g = yn * yk / (y1 * nk) - 1.0;
        const double dg = (g < 0.0) ? 1. + g : 1.;
        const double gu = g * (1.0 + g * (-0.5 + g / 3.0));
        const double gl = gu - .25 * (g * g * g * g) / dg;
        const double xm = m + 0.5, xn = n1 - m + 0.5, xk = k - m + 0.5, nm = n2 - k + xm;
        const double ub = y * gu - m * gl + deltau + xm * r * (1. + r * (-0.5 + r / 3.0)) +
                          xn * s2 * (1. + s2 * (-0.5 + s2 / 3.0)) + xk * t * (1. + t * (-0.5 + t / 3.0)) +
                          nm * e * (1. + e * (-0.5 + e / 3.0));
        const double alv = std::log(v);
        if (alv > ub) {
          reject = true;
        } else {
          double dr = xm * (r * r * r * r);
          if (r < 0.) dr /= (1.0 + r);
          double ds = xn * (s2 * s2 * s2 * s2);
          if (s2 < 0.0) ds /= (1.0 + s2);
          double dt = xk * (t * t * t * t);
          if (t < 0.0) dt /= (1.0 + t);
          double de = nm * (e * e * e * e);
          if (e < 0.0) de /= (1.0 + e);
          if (alv < ub - 0.25 * (dr + ds + dt + de) + (y + m) * (gl - gu) - deltal) {
            reject = false;
          } else {
            reject = !(alv <= (a - afc(ix) - afc(n1 - ix) - afc(k - ix) - afc(n2 - k + ix)));
          }
        }
      }
    } while (reject);
  }

  if (static_cast<double>(kk) + kk >= total) {
    ix = (nn1 > nn2) ? kk - nn2 + ix : nn1 - ix;
  } else if (nn1 > nn2) {
    ix = kk - ix;
  }
  return ix;
}

// R's rwilcox
template <typename Engine> inline double wilcoxon_random(Engine& engine, double m, double n) {
  if (std::isnan(m) || std::isnan(n)) return m + n;
  m = force_integer(m);
  n = force_integer(n);
  if ((m < 0) || (n < 0)) return nan_value;
  if ((m == 0) || (n == 0)) return 0;
  double r = 0.0;
  int k = static_cast<int>(m + n);
  std::vector<int> x(k);
  for (int i = 0; i < k; i++) x[i] = i;
  for (int i = 0; i < n; i++) {
    const int j = static_cast<int>(engine.unif_index(static_cast<std::size_t>(k)));
    r += x[j];
    x[j] = x[--k];
  }
  return r - n * (n - 1) / 2;
}

// R's rsignrank
template <typename Engine> inline double signed_rank_random(Engine& engine, double n) {
  if (std::isnan(n)) return n;
  n = force_integer(n);
  if (n < 0) return nan_value;
  if (n == 0) return 0;
  double r = 0.0;
  const int k = static_cast<int>(n);
  for (int i = 0; i < k;) r += (++i) * std::floor(engine.runif() + 0.5);
  return r;
}

// R's rmultinom: prob already normalised (FixupProb), counts gets K entries
template <typename Engine>
inline void multinomial_random(Engine& engine, int n, const std::vector<double>& prob, int* counts) {
  const int k_total = static_cast<int>(prob.size());
  long double probability_total = 0.;
  for (int k = 0; k < k_total; k++) {
    probability_total += prob[k];
    counts[k] = 0;
  }
  if (n == 0) return;
  if (k_total == 1 && probability_total == 0.) return;
  for (int k = 0; k < k_total - 1; k++) {
    if (prob[k] != 0.) {
      const double pp = static_cast<double>(prob[k] / probability_total);
      counts[k] = (pp < 1.) ? static_cast<int>(binomial_random(engine, static_cast<double>(n), pp)) : n;
      n -= counts[k];
    } else {
      counts[k] = 0;
    }
    if (n <= 0) return;
    probability_total -= prob[k];
  }
  counts[k_total - 1] = n;
}

} // namespace nmath
} // namespace etr

#endif
