#ifndef DISTRIBUTIONS_ETR_HPP
#define DISTRIBUTIONS_ETR_HPP

#include <cmath>
#include <limits>
#include "MersenneTwister.hpp"
#include "Sample.hpp"
#include "Density.hpp"
#include "Probability.hpp"

namespace etr {

// slots (mean, sd, min, max) are Double; the engine is not a slot
template <typename Engine> struct normal_distribution {
  Engine engine;
  Double mean;
  Double sd;
  normal_distribution() : mean(0.0), sd(1.0) {}
  template <typename M, typename S>
  normal_distribution(const Engine& engine_, const M& mean_, const S& sd_)
      : engine(engine_), mean(static_cast<double>(get_val(mean_))), sd(static_cast<double>(get_val(sd_))) {}

  // R's norm_rand() with normal.kind = "Inversion" (nmath/snorm.c)
  double norm_rand() {
    constexpr double big = 134217728; // 2^27
    double u1 = engine.runif();
    u1 = static_cast<int>(big * u1) + engine.runif();
    return nmath::normal_quantile(u1 / big, 0.0, 1.0, true, false);
  }
  // R's rnorm(mu, sigma) (nmath/rnorm.c)
  double draw_one() {
    const double mu = get_val(mean);
    const double sigma = get_val(sd);
    if (std::isnan(mu) || !std::isfinite(sigma) || sigma < 0.) return std::numeric_limits<double>::quiet_NaN();
    if (sigma == 0. || !std::isfinite(mu)) return mu;
    return mu + sigma * norm_rand();
  }
};

template <typename Engine> struct uniform_distribution {
  Engine engine;
  Double min;
  Double max;
  uniform_distribution() : min(0.0), max(1.0) {}
  template <typename L, typename U>
  uniform_distribution(const Engine& engine_, const L& min_, const U& max_)
      : engine(engine_), min(static_cast<double>(get_val(min_))), max(static_cast<double>(get_val(max_))) {}

  // R's runif(a, b) (nmath/runif.c)
  double draw_one() {
    const double a = get_val(min);
    const double b = get_val(max);
    if (!std::isfinite(a) || !std::isfinite(b) || b < a) return std::numeric_limits<double>::quiet_NaN();
    if (a == b) return a;
    double u;
    do { u = engine.runif(); } while (u <= 0 || u >= 1);
    return a + (b - a) * u;
  }
};

using normal = normal_distribution<mersenne_twister>;
using uniform = uniform_distribution<mersenne_twister>;

template <typename S> inline mersenne_twister make_mersenne_twister(const S& seed) {
  const double s = static_cast<double>(get_val(seed));
  ass<"mersenne_twister: seed has to be a finite number">(std::isfinite(s));
  return mersenne_twister(static_cast<int>(s));
}
template <typename M = Double, typename S = Double>
inline normal make_normal(const mersenne_twister& engine, const M& mean = Double(0.0), const S& sd = Double(1.0)) {
  return normal(engine, mean, sd);
}
template <typename L = Double, typename U = Double>
inline uniform make_uniform(const mersenne_twister& engine, const L& min = Double(0.0), const U& max = Double(1.0)) {
  return uniform(engine, min, max);
}

// Dist&&: draws advance the engine of a named distribution, temporaries are fine too
template <typename Dist, typename N> inline auto draw(Dist&& dist, const N& n) {
  auto res = createRVec<Double>(n);
  for (std::size_t i = 0; i < res.size(); i++) {
    res.set(i, Double(dist.draw_one()));
  }
  return res;
}

} // namespace etr

#endif
