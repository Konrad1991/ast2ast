#ifndef DISTRIBUTIONS_ETR_HPP
#define DISTRIBUTIONS_ETR_HPP

#include <cmath>
#include <limits>
#include "MersenneTwister.hpp"
#include "Sample.hpp"
#include "Density.hpp"
#include "Probability.hpp"
#include "nmath/random.hpp"
#include "Draws.hpp"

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

  double draw_one() { return nmath::normal_random(engine, get_val(mean), get_val(sd)); }
};

template <typename Engine> struct uniform_distribution {
  Engine engine;
  Double min;
  Double max;
  uniform_distribution() : min(0.0), max(1.0) {}
  template <typename L, typename U>
  uniform_distribution(const Engine& engine_, const L& min_, const U& max_)
      : engine(engine_), min(static_cast<double>(get_val(min_))), max(static_cast<double>(get_val(max_))) {}

  double draw_one() { return nmath::uniform_random(engine, get_val(min), get_val(max)); }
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
