#ifndef NMATH_DPQ_ETR_HPP
#define NMATH_DPQ_ETR_HPP

#include <cfloat>
#include <cmath>
#include <cstdio>
#include <limits>
#include <optional>
#include <string>

// Header-only port of R's nmath (~/Documents/r-source/src/nmath, R 4.6).
// NOTE: names differ from R's on purpose: Rmath.h #defines beta, choose, digamma, dpois, ...
namespace etr {
namespace nmath {

constexpr double nan_value = std::numeric_limits<double>::quiet_NaN();
constexpr double positive_infinity = std::numeric_limits<double>::infinity();
constexpr double negative_infinity = -std::numeric_limits<double>::infinity();

constexpr double pi = 3.141592653589793238462643383280;
constexpr double two_pi = 6.283185307179586476925286766559;
constexpr double ln2 = 0.693147180559945309417232121458;
constexpr double log10_2 = 0.301029995663981195213738894724;
constexpr double ln_2pi = 1.837877066409345483560659472811;
constexpr double ln_sqrt_2pi = 0.918938533204672741780329736406;
constexpr double ln_sqrt_pi_half = 0.225791352644727432363097614947;
constexpr double one_over_sqrt_2pi = 0.398942280401432677939946059934;
constexpr double sqrt_2pi = 2.50662827463100050241576528481104525301;

// R's fmax2 / fmin2: NaN propagates, unlike std::fmax
inline double maximum(double x, double y) {
  if (std::isnan(x) || std::isnan(y)) return x + y;
  return (x < y) ? y : x;
}
inline double minimum(double x, double y) {
  if (std::isnan(x) || std::isnan(y)) return x + y;
  return (x < y) ? x : y;
}

inline double force_integer(double x) { return std::nearbyint(x); }

inline bool is_non_integer(double x) {
  return std::fabs(x - force_integer(x)) > 1e-9 * maximum(1., std::fabs(x));
}

inline bool is_negative_or_non_integer(double x) { return x < 0. || is_non_integer(x); }

inline std::string format_number(const char* format, double x) {
  char buffer[64];
  std::snprintf(buffer, sizeof(buffer), format, x);
  return buffer;
}

// R_D_nonint_check: the caller returns zero_value(give_log) when true
inline bool warn_non_integer(double x) {
  if (!is_non_integer(x)) return false;
  warn(false, "non-integer x = " + format_number("%f", x));
  return true;
}

// R's R_pow_di (main/arithmetic.c)
inline double power_integer(double x, int n) {
  double result = 1.0;
  if (std::isnan(x)) return x;
  if (n != 0) {
    if (!std::isfinite(x)) return std::pow(x, static_cast<double>(n));
    const bool is_negative = n < 0;
    if (is_negative) n = -n;
    for (;;) {
      if (n & 01) result *= x;
      if (n >>= 1) x *= x; else break;
    }
    if (is_negative) result = 1. / result;
  }
  return result;
}

// R's sinpi fallback (cospi.c); exact for x = k/2
inline double sin_pi(double x) {
  if (std::isnan(x)) return x;
  if (!std::isfinite(x)) return nan_value;
  x = std::fmod(x, 2.);
  if (x <= -1) x += 2.; else if (x > 1.) x -= 2.;
  if (x == 0. || x == 1.) return 0.;
  if (x == 0.5) return 1.;
  if (x == -0.5) return -1.;
  return std::sin(pi * x);
}

// dpq.h; log_p doubles as give_log for densities
inline double zero_value(bool log_p) { return log_p ? negative_infinity : 0.; }  // R_D__0
inline double one_value(bool log_p) { return log_p ? 0. : 1.; }                 // R_D__1
inline double tail_zero(bool lower_tail, bool log_p) {                         // R_DT_0
  return lower_tail ? zero_value(log_p) : one_value(log_p);
}
inline double tail_one(bool lower_tail, bool log_p) {                          // R_DT_1
  return lower_tail ? one_value(log_p) : zero_value(log_p);
}
inline double half_value(bool log_p) { return log_p ? -ln2 : 0.5; }             // R_D_half

inline double lower_value(double p, bool lower_tail) {                         // R_D_Lval
  return lower_tail ? p : (0.5 - p + 0.5);
}
inline double complement_value(double p, bool lower_tail) {                    // R_D_Cval
  return lower_tail ? (0.5 - p + 0.5) : p;
}

inline double scale_value(double x, bool log_p) { return log_p ? std::log(x) : x; }   // R_D_val
inline double unscale_value(double p, bool log_p) { return log_p ? std::exp(p) : p; } // R_D_qIv
inline double exp_value(double x, bool log_p) { return log_p ? x : std::exp(x); }     // R_D_exp
inline double log_value(double p, bool log_p) { return log_p ? p : std::log(p); }     // R_D_log
inline double log_complement_value(double p, bool log_p) {                            // R_D_Clog
  return log_p ? std::log1p(-p) : (0.5 - p + 0.5);
}

// log(1 - exp(x)), R_Log1_Exp
inline double log_one_minus_exp(double x) {
  return x > -ln2 ? std::log(-std::expm1(x)) : std::log1p(-std::exp(x));
}
inline double log_complement_exp_value(double x, bool log_p) {                 // R_D_LExp
  return log_p ? log_one_minus_exp(x) : std::log1p(-x);
}

inline double tail_value(double x, bool lower_tail, bool log_p) {             // R_DT_val
  return lower_tail ? scale_value(x, log_p) : log_complement_value(x, log_p);
}
inline double tail_complement_value(double x, bool lower_tail, bool log_p) {  // R_DT_Cval
  return lower_tail ? log_complement_value(x, log_p) : scale_value(x, log_p);
}

inline double tail_probability(double p, bool lower_tail, bool log_p) {       // R_DT_qIv
  return log_p ? (lower_tail ? std::exp(p) : -std::expm1(p)) : lower_value(p, lower_tail);
}
inline double tail_complement_probability(double p, bool lower_tail, bool log_p) { // R_DT_CIv
  return log_p ? (lower_tail ? -std::expm1(p) : std::exp(p)) : complement_value(p, lower_tail);
}

inline double tail_log_probability(double p, bool lower_tail, bool log_p) {   // R_DT_log
  return lower_tail ? log_value(p, log_p) : log_complement_exp_value(p, log_p);
}
inline double tail_log_complement_probability(double p, bool lower_tail, bool log_p) { // R_DT_Clog
  return lower_tail ? log_complement_exp_value(p, log_p) : log_value(p, log_p);
}

inline bool is_invalid_probability(double p, bool log_p) {                    // R_Q_P01_check
  return (log_p && p > 0) || (!log_p && (p < 0 || p > 1));
}

// R_Q_P01_boundaries: a value means the quantile function returns it directly
inline std::optional<double> probability_boundaries(double p, double left, double right,
                                                    bool lower_tail, bool log_p) {
  if (log_p) {
    if (p > 0) return nan_value;
    if (p == 0) return lower_tail ? right : left;
    if (p == negative_infinity) return lower_tail ? left : right;
  } else {
    if (p < 0 || p > 1) return nan_value;
    if (p == 0) return lower_tail ? left : right;
    if (p == 1) return lower_tail ? right : left;
  }
  return std::nullopt;
}

// R_D_fexp / R_D_rtxp (C. Loader's density helpers)
inline double scaled_exp_value(double f, double x, bool give_log) {
  return give_log ? -0.5 * std::log(f) + x : std::exp(x) / std::sqrt(f);
}
inline double root_scaled_exp_value(double rf, double x, bool give_log) {
  return give_log ? -std::log(rf) + x : std::exp(x) / rf;
}

} // namespace nmath
} // namespace etr

#endif
