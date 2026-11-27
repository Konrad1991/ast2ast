#ifndef NMATH_SPECIAL_ETR_HPP
#define NMATH_SPECIAL_ETR_HPP

#include "dpq.hpp"

// Ports of chebyshev.c, lgammacor.c, gamma.c, lgamma.c, pgamma.c (logcf, log1pmx, lgamma1p),
// stirlerr.c, bd0.c, lbeta.c, beta.c, choose.c, polygamma.c.
namespace etr {
namespace nmath {

inline double chebyshev_evaluate(double x, const double* coefficients, const int count) {
  if (count < 1 || count > 1000) return nan_value;
  if (x < -1.1 || x > 1.1) return nan_value;
  const double two_x = x * 2;
  double before_previous = 0, previous = 0, current = 0;
  for (int i = 1; i <= count; i++) {
    before_previous = previous;
    previous = current;
    current = two_x * previous - before_previous + coefficients[count - i];
  }
  return (current - before_previous) * 0.5;
}

// log(gamma(x)) - Stirling's approximation, x >= 10
inline double log_gamma_correction(double x) {
  static constexpr double chebyshev_coefficients[15] = {
    +.1666389480451863247205729650822e+0,
    -.1384948176067563840732986059135e-4,
    +.9810825646924729426157171547487e-8,
    -.1809129475572494194263306266719e-10,
    +.6221098041892605227126015543416e-13,
    -.3399615005417721944303330599666e-15,
    +.2683181998482698748957538846666e-17,
    -.2868042435334643284144622399999e-19,
    +.3962837061046434803679306666666e-21,
    -.6831888753985766870111999999999e-23,
    +.1429227355942498147573333333333e-24,
    -.3547598158101070547199999999999e-26,
    +.1025680058010470912000000000000e-27,
    -.3401102254316748799999999999999e-29,
    +.1276642195630062933333333333333e-30
  };
  constexpr int coefficient_count = 5;
  constexpr double x_big = 94906265.62425156;
  if (x < 10) return nan_value;
  if (x < x_big) {
    const double ten_over_x = 10 / x;
    return chebyshev_evaluate(ten_over_x * ten_over_x * 2 - 1, chebyshev_coefficients, coefficient_count) / x;
  }
  return 1 / (x * 12);
}

inline double stirling_error(double n);

// R's gammafn
inline double gamma_function(double x) {
  static constexpr double chebyshev_coefficients[42] = {
    +.8571195590989331421920062399942e-2,
    +.4415381324841006757191315771652e-2,
    +.5685043681599363378632664588789e-1,
    -.4219835396418560501012500186624e-2,
    +.1326808181212460220584006796352e-2,
    -.1893024529798880432523947023886e-3,
    +.3606925327441245256578082217225e-4,
    -.6056761904460864218485548290365e-5,
    +.1055829546302283344731823509093e-5,
    -.1811967365542384048291855891166e-6,
    +.3117724964715322277790254593169e-7,
    -.5354219639019687140874081024347e-8,
    +.9193275519859588946887786825940e-9,
    -.1577941280288339761767423273953e-9,
    +.2707980622934954543266540433089e-10,
    -.4646818653825730144081661058933e-11,
    +.7973350192007419656460767175359e-12,
    -.1368078209830916025799499172309e-12,
    +.2347319486563800657233471771688e-13,
    -.4027432614949066932766570534699e-14,
    +.6910051747372100912138336975257e-15,
    -.1185584500221992907052387126192e-15,
    +.2034148542496373955201026051932e-16,
    -.3490054341717405849274012949108e-17,
    +.5987993856485305567135051066026e-18,
    -.1027378057872228074490069778431e-18,
    +.1762702816060529824942759660748e-19,
    -.3024320653735306260958772112042e-20,
    +.5188914660218397839717833550506e-21,
    -.8902770842456576692449251601066e-22,
    +.1527474068493342602274596891306e-22,
    -.2620731256187362900257328332799e-23,
    +.4496464047830538670331046570666e-24,
    -.7714712731336877911703901525333e-25,
    +.1323635453126044036486572714666e-25,
    -.2270999412942928816702313813333e-26,
    +.3896418998003991449320816639999e-27,
    -.6685198115125953327792127999999e-28,
    +.1146998663140024384347613866666e-28,
    -.1967938586345134677295103999999e-29,
    +.3376448816585338090334890666666e-30,
    -.5793070335782135784625493333333e-31
  };
  constexpr int coefficient_count = 22;
  constexpr double x_min = -170.5674972726612;
  constexpr double x_max = 171.61447887182298;
  constexpr double x_small = 2.2474362225598545e-308;
  constexpr double relative_precision = 1.490116119384765696e-8;

  if (std::isnan(x)) return x;
  if (x == 0 || (x < 0 && x == std::round(x))) return nan_value;

  double absolute_x = std::fabs(x), value;
  if (absolute_x <= 10) {
    int shift = static_cast<int>(x);
    if (x < 0) --shift;
    const double fraction = x - shift;
    --shift;
    value = chebyshev_evaluate(fraction * 2 - 1, chebyshev_coefficients, coefficient_count) + .9375;
    if (shift == 0) return value;
    if (shift < 0) {
      warn<"full precision may not have been achieved in 'gammafn'">(
        !(x < -0.5 && std::fabs(x - static_cast<int>(x - 0.5) / x) < relative_precision));
      if (fraction < x_small) {
        warn<"value out of range in 'gammafn'">(false);
        return x > 0 ? positive_infinity : negative_infinity;
      }
      shift = -shift;
      for (int i = 0; i < shift; i++) value /= (x + i);
      return value;
    }
    for (int i = 1; i <= shift; i++) value *= (fraction + i);
    return value;
  }
  if (x > x_max) return positive_infinity;
  if (x < x_min) return 0.;
  if (absolute_x <= 50 && absolute_x == static_cast<int>(absolute_x)) {
    value = 1.;
    for (int i = 2; i < absolute_x; i++) value *= i;
  } else {
    const bool is_half_integer = 2 * absolute_x == static_cast<int>(2 * absolute_x);
    value = std::exp((absolute_x - 0.5) * std::log(absolute_x) - absolute_x + ln_sqrt_2pi +
                     (is_half_integer ? stirling_error(absolute_x) : log_gamma_correction(absolute_x)));
  }
  if (x > 0) return value;
  warn<"full precision may not have been achieved in 'gammafn'">(
    !(std::fabs((x - static_cast<int>(x - 0.5)) / x) < relative_precision));
  const double sin_pi_x = sin_pi(absolute_x);
  if (sin_pi_x == 0) {
    warn<"value out of range in 'gammafn'">(false);
    return positive_infinity;
  }
  return -pi / (absolute_x * sin_pi_x * value);
}

// R's lgammafn_sign; gamma_sign may be nullptr
inline double log_gamma_with_sign(double x, int* gamma_sign) {
  constexpr double x_max = 2.5327372760800758e+305;
  constexpr double relative_precision = 1.490116119384765625e-8;
  if (gamma_sign != nullptr) *gamma_sign = 1;
  if (std::isnan(x)) return x;
  if (gamma_sign != nullptr && x < 0 && std::fmod(std::floor(-x), 2.) == 0) *gamma_sign = -1;
  if (x <= 0 && x == std::trunc(x)) return positive_infinity;

  const double absolute_x = std::fabs(x);
  if (absolute_x < 1e-306) return -std::log(absolute_x);
  if (absolute_x <= 10) return std::log(std::fabs(gamma_function(x)));
  if (absolute_x > x_max) return positive_infinity;
  if (x > 0) {
    if (x > 1e17) return x * (std::log(x) - 1.);
    if (x > 4934720.) return ln_sqrt_2pi + (x - 0.5) * std::log(x) - x;
    return ln_sqrt_2pi + (x - 0.5) * std::log(x) - x + log_gamma_correction(x);
  }
  const double sin_pi_x = std::fabs(sin_pi(absolute_x));
  if (sin_pi_x == 0) return nan_value;
  const double result = ln_sqrt_pi_half + (x - 0.5) * std::log(absolute_x) - x - std::log(sin_pi_x) -
                        log_gamma_correction(absolute_x);
  warn<"full precision may not have been achieved in 'lgamma'">(
    !(std::fabs((x - std::trunc(x - 0.5)) * result / x) < relative_precision));
  return result;
}

inline double log_gamma(double x) { return log_gamma_with_sign(x, nullptr); }

// sum_{k=0}^Inf x^k/(start+k*increment), continued fraction (R's logcf)
inline double log_continued_fraction(double x, double start, double increment, double tolerance) {
  constexpr double scale_factor = 1.157920892373162e+77; // 2^256
  double step_even = 2 * increment;
  double step_odd = start + increment;
  double offset = step_odd + increment;
  double numerator_odd = step_odd;
  double denominator_odd = start * (step_odd - start * x);
  double denominator_even = increment * increment * x;
  double numerator_even = offset * step_odd - denominator_even;
  denominator_even = offset * denominator_odd - start * denominator_even;
  while (std::fabs(numerator_even * denominator_odd - numerator_odd * denominator_even) >
         std::fabs(tolerance * denominator_odd * denominator_even)) {
    double term = step_odd * step_odd * x;
    step_odd += increment;
    offset += increment;
    numerator_odd = offset * numerator_even - term * numerator_odd;
    denominator_odd = offset * denominator_even - term * denominator_odd;

    term = step_even * step_even * x;
    step_even += increment;
    offset += increment;
    numerator_even = offset * numerator_odd - term * numerator_even;
    denominator_even = offset * denominator_odd - term * denominator_even;

    if (std::fabs(denominator_even) > scale_factor) {
      numerator_odd /= scale_factor;
      denominator_odd /= scale_factor;
      numerator_even /= scale_factor;
      denominator_even /= scale_factor;
    } else if (std::fabs(denominator_even) < 1 / scale_factor) {
      numerator_odd *= scale_factor;
      denominator_odd *= scale_factor;
      numerator_even *= scale_factor;
      denominator_even *= scale_factor;
    }
  }
  return numerator_even / denominator_even;
}

// log(1 + x) - x, accurate for small x (R's log1pmx)
inline double log1p_minus_x(double x) {
  constexpr double minimum_argument = -0.79149064;
  if (x > 1 || x < minimum_argument) return std::log1p(x) - x;
  const double ratio = x / (2 + x), ratio_squared = ratio * ratio;
  if (std::fabs(x) < 1e-2) {
    constexpr double two = 2;
    return ratio * ((((two / 9 * ratio_squared + two / 7) * ratio_squared + two / 5) * ratio_squared + two / 3) *
                      ratio_squared - x);
  }
  constexpr double tolerance = 1e-14;
  return ratio * (2 * ratio_squared * log_continued_fraction(ratio_squared, 3, 2, tolerance) - x);
}

// log(gamma(a + 1)), accurate for small a (R's lgamma1p)
inline double log_gamma_one_plus(double a) {
  if (std::fabs(a) >= 0.5) return log_gamma(a + 1);
  constexpr double euler_constant = 0.5772156649015328606065120900824024;
  constexpr int coefficient_count = 40;
  // (zeta(i + 2) - 1) / (i + 2)
  static constexpr double zeta_coefficients[40] = {
    0.3224670334241132182362075833230126e-0,
    0.6735230105319809513324605383715000e-1,
    0.2058080842778454787900092413529198e-1,
    0.7385551028673985266273097291406834e-2,
    0.2890510330741523285752988298486755e-2,
    0.1192753911703260977113935692828109e-2,
    0.5096695247430424223356548135815582e-3,
    0.2231547584535793797614188036013401e-3,
    0.9945751278180853371459589003190170e-4,
    0.4492623673813314170020750240635786e-4,
    0.2050721277567069155316650397830591e-4,
    0.9439488275268395903987425104415055e-5,
    0.4374866789907487804181793223952411e-5,
    0.2039215753801366236781900709670839e-5,
    0.9551412130407419832857179772951265e-6,
    0.4492469198764566043294290331193655e-6,
    0.2120718480555466586923135901077628e-6,
    0.1004322482396809960872083050053344e-6,
    0.4769810169363980565760193417246730e-7,
    0.2271109460894316491031998116062124e-7,
    0.1083865921489695409107491757968159e-7,
    0.5183475041970046655121248647057669e-8,
    0.2483674543802478317185008663991718e-8,
    0.1192140140586091207442548202774640e-8,
    0.5731367241678862013330194857961011e-9,
    0.2759522885124233145178149692816341e-9,
    0.1330476437424448948149715720858008e-9,
    0.6422964563838100022082448087644648e-10,
    0.3104424774732227276239215783404066e-10,
    0.1502138408075414217093301048780668e-10,
    0.7275974480239079662504549924814047e-11,
    0.3527742476575915083615072228655483e-11,
    0.1711991790559617908601084114443031e-11,
    0.8315385841420284819798357793954418e-12,
    0.4042200525289440065536008957032895e-12,
    0.1966475631096616490411045679010286e-12,
    0.9573630387838555763782200936508615e-13,
    0.4664076026428374224576492565974577e-13,
    0.2273736960065972320633279596737272e-13,
    0.1109139947083452201658320007192334e-13
  };
  constexpr double zeta_tail = 0.2273736845824652515226821577978691e-12;
  constexpr double tolerance = 1e-14;
  double series = zeta_tail * log_continued_fraction(-a / 2, coefficient_count + 2, 1, tolerance);
  for (int i = coefficient_count - 1; i >= 0; i--) series = zeta_coefficients[i] - a * series;
  return (a * series - euler_constant) * a - log1p_minus_x(a);
}

// (c[0] - (c[1] - ... (c[highest - 1] - c[highest] / n²) ... / n²) / n²) / n, as R nests it
inline double stirling_series(double n, double n_squared, int highest) {
  static constexpr double coefficients[17] = {
    0.083333333333333333333,       // 1/12
    0.00277777777777777777778,     // 1/360
    0.00079365079365079365079365,  // 1/1260
    0.000595238095238095238095238, // 1/1680
    0.0008417508417508417508417508,// 1/1188
    0.0019175269175269175269175262,// 691/360360
    0.0064102564102564102564102561,// 1/156
    0.029550653594771241830065352, // 3617/122400
    0.17964437236883057316493850,  // 43867/244188
    1.3924322169059011164274315,   // 174611/125400
    13.402864044168391994478957,   // 77683/5796
    156.84828462600201730636509,   // 236364091/1506960
    2193.1033333333333333333333,   // 657931/300
    36108.771253724989357173269,   // 3392780147/93960
    691472.26885131306710839498,   // 1723168255201/2492028
    15238221.539407416192283370,   // 7709321041217/505920
    382900751.39141414141414141    // 151628697551/396
  };
  double result = coefficients[highest];
  for (int j = highest - 1; j >= 0; j--) result = coefficients[j] - result / n_squared;
  return result / n;
}

// log(n!) - log(sqrt(2*pi*n)*(n/e)^n)  (R's stirlerr)
inline double stirling_error(double n) {
  static constexpr double exact_values_at_halves[31] = {
    0.0,
    0.1534264097200273452913848,
    0.0810614667953272582196702,
    0.0548141210519176538961390,
    0.0413406959554092940938221,
    0.03316287351993628748511048,
    0.02767792568499833914878929,
    0.02374616365629749597132920,
    0.02079067210376509311152277,
    0.01848845053267318523077934,
    0.01664469118982119216319487,
    0.01513497322191737887351255,
    0.01387612882307074799874573,
    0.01281046524292022692424986,
    0.01189670994589177009505572,
    0.01110455975820691732662991,
    0.010411265261972096497478567,
    0.009799416126158803298389475,
    0.009255462182712732917728637,
    0.008768700134139385462952823,
    0.008330563433362871256469318,
    0.007934114564314020547248100,
    0.007573675487951840794972024,
    0.007244554301320383179543912,
    0.006942840107209529865664152,
    0.006665247032707682442354394,
    0.006408994188004207068439631,
    0.006171712263039457647532867,
    0.005951370112758847735624416,
    0.005746216513010115682023589,
    0.005554733551962801371038690
  };
  if (n <= 23.5) {
    const double twice_n = n + n;
    if (n <= 15. && (twice_n == static_cast<int>(twice_n))) return exact_values_at_halves[static_cast<int>(twice_n)];
    if (n <= 5.25) {
      if (n >= 1.) {
        // NOTE: libm lgamma as in R (bit identity); its signgam write is harmless
        const double log_n = std::log(n);
        return std::lgamma(n) + n * (1 - log_n) + std::ldexp(log_n - ln_2pi, -1);
      }
      return log_gamma_one_plus(n) - (n + 0.5) * std::log(n) + n - ln_sqrt_2pi;
    }
    const double n_squared = n * n;
    if (n > 12.8) return stirling_series(n, n_squared, 6);
    if (n > 12.3) return stirling_series(n, n_squared, 7);
    if (n > 8.9) return stirling_series(n, n_squared, 8);
    if (n > 7.3) return stirling_series(n, n_squared, 10);
    if (n > 6.6) return stirling_series(n, n_squared, 12);
    if (n > 6.1) return stirling_series(n, n_squared, 14);
    return stirling_series(n, n_squared, 16);
  }
  const double n_squared = n * n;
  if (n > 15.7e6) return stirling_series(n, n_squared, 0);
  if (n > 6180) return stirling_series(n, n_squared, 1);
  if (n > 205) return stirling_series(n, n_squared, 2);
  if (n > 86) return stirling_series(n, n_squared, 3);
  if (n > 27) return stirling_series(n, n_squared, 4);
  return stirling_series(n, n_squared, 5);
}

// x * log(x / mean) + mean - x  (R's bd0)
inline double binomial_deviance(double x, double mean) {
  if (!std::isfinite(x) || !std::isfinite(mean) || mean == 0.0) return nan_value;
  if (std::fabs(x - mean) < 0.1 * (x + mean)) {
    const double difference = x - mean;
    double ratio = difference / (x + mean);
    if ((difference != 0.0) && (ratio == 0.0)) {
      const double x_quarter = std::ldexp(x, -2), mean_quarter = std::ldexp(mean, -2);
      ratio = (x_quarter - mean_quarter) / (x_quarter + mean_quarter);
    }
    double half_sum = std::ldexp(difference, -1) * ratio;
    if (std::fabs(std::ldexp(half_sum, 1)) < DBL_MIN) return std::ldexp(half_sum, 1);
    double term = x * ratio;
    ratio *= ratio;
    for (int j = 1; j < 1000; j++) {
      term *= ratio;
      const double previous = half_sum;
      half_sum += term / ((j << 1) + 1);
      if (half_sum == previous) return std::ldexp(half_sum, 1);
    }
    warn<"bd0: Taylor series failed to converge in 1000 iterations">(false);
  }
  const double log_ratio = std::isfinite(x / mean) ? std::log(x / mean) : (std::log(x) - std::log(mean));
  return (x > mean) ? x * (log_ratio - 1.) + mean : x * log_ratio + mean - x;
}

// log(2048/1024), ..., log(1024/1024) split into four 23 bit parts (bd0.c)
inline constexpr float log_scale_table[128 + 1][4] = {
  { +0x1.62e430p-1, -0x1.05c610p-29, -0x1.950d88p-54, +0x1.d9cc02p-79 },
  { +0x1.5ee02cp-1, -0x1.6dbe98p-25, -0x1.51e540p-50, +0x1.2bfa48p-74 },
  { +0x1.5ad404p-1, +0x1.86b3e4p-26, +0x1.9f6534p-50, +0x1.54be04p-74 },
  { +0x1.570124p-1, -0x1.9ed750p-25, -0x1.f37dd0p-51, +0x1.10b770p-77 },
  { +0x1.5326e4p-1, -0x1.9b9874p-25, -0x1.378194p-49, +0x1.56feb2p-74 },
  { +0x1.4f4528p-1, +0x1.aca70cp-28, +0x1.103e74p-53, +0x1.9c410ap-81 },
  { +0x1.4b5bd8p-1, -0x1.6a91d8p-25, -0x1.8e43d0p-50, -0x1.afba9ep-77 },
  { +0x1.47ae54p-1, -0x1.abb51cp-25, +0x1.19b798p-51, +0x1.45e09cp-76 },
  { +0x1.43fa00p-1, -0x1.d06318p-25, -0x1.8858d8p-49, -0x1.1927c4p-75 },
  { +0x1.3ffa40p-1, +0x1.1a427cp-25, +0x1.151640p-53, -0x1.4f5606p-77 },
  { +0x1.3c7c80p-1, -0x1.19bf48p-34, +0x1.05fc94p-58, -0x1.c096fcp-82 },
  { +0x1.38b320p-1, +0x1.6b5778p-25, +0x1.be38d0p-50, -0x1.075e96p-74 },
  { +0x1.34e288p-1, +0x1.d9ce1cp-25, +0x1.316eb8p-49, +0x1.2d885cp-73 },
  { +0x1.315124p-1, +0x1.c2fc60p-29, -0x1.4396fcp-53, +0x1.acf376p-78 },
  { +0x1.2db954p-1, +0x1.720de4p-25, -0x1.d39b04p-49, -0x1.f11176p-76 },
  { +0x1.2a1b08p-1, -0x1.562494p-25, +0x1.a7863cp-49, +0x1.85dd64p-73 },
  { +0x1.267620p-1, +0x1.3430e0p-29, -0x1.96a958p-56, +0x1.f8e636p-82 },
  { +0x1.23130cp-1, +0x1.7bebf4p-25, +0x1.416f1cp-52, -0x1.78dd36p-77 },
  { +0x1.1faa34p-1, +0x1.70e128p-26, +0x1.81817cp-50, -0x1.c2179cp-76 },
  { +0x1.1bf204p-1, +0x1.3a9620p-28, +0x1.2f94c0p-52, +0x1.9096c0p-76 },
  { +0x1.187ce4p-1, -0x1.077870p-27, +0x1.655a80p-51, +0x1.eaafd6p-78 },
  { +0x1.1501c0p-1, -0x1.406cacp-25, -0x1.e72290p-49, +0x1.5dd800p-73 },
  { +0x1.11cb80p-1, +0x1.787cd0p-25, -0x1.efdc78p-51, -0x1.5380cep-77 },
  { +0x1.0e4498p-1, +0x1.747324p-27, -0x1.024548p-51, +0x1.77a5a6p-75 },
  { +0x1.0b036cp-1, +0x1.690c74p-25, +0x1.5d0cc4p-50, -0x1.c0e23cp-76 },
  { +0x1.077070p-1, -0x1.a769bcp-27, +0x1.452234p-52, +0x1.6ba668p-76 },
  { +0x1.04240cp-1, -0x1.a686acp-27, -0x1.ef46b0p-52, -0x1.5ce10cp-76 },
  { +0x1.00d22cp-1, +0x1.fc0e10p-25, +0x1.6ee034p-50, -0x1.19a2ccp-74 },
  { +0x1.faf588p-2, +0x1.ef1e64p-27, -0x1.26504cp-54, -0x1.b15792p-82 },
  { +0x1.f4d87cp-2, +0x1.d7b980p-26, -0x1.a114d8p-50, +0x1.9758c6p-75 },
  { +0x1.ee1414p-2, +0x1.2ec060p-26, +0x1.dc00fcp-52, +0x1.f8833cp-76 },
  { +0x1.e7e32cp-2, -0x1.ac796cp-27, -0x1.a68818p-54, +0x1.235d02p-78 },
  { +0x1.e108a0p-2, -0x1.768ba4p-28, -0x1.f050a8p-52, +0x1.00d632p-82 },
  { +0x1.dac354p-2, -0x1.d3a6acp-30, +0x1.18734cp-57, -0x1.f97902p-83 },
  { +0x1.d47424p-2, +0x1.7dbbacp-31, -0x1.d5ada4p-56, +0x1.56fcaap-81 },
  { +0x1.ce1af0p-2, +0x1.70be7cp-27, +0x1.6f6fa4p-51, +0x1.7955a2p-75 },
  { +0x1.c7b798p-2, +0x1.ec36ecp-26, -0x1.07e294p-50, -0x1.ca183cp-75 },
  { +0x1.c1ef04p-2, +0x1.c1dfd4p-26, +0x1.888eecp-50, -0x1.fd6b86p-75 },
  { +0x1.bb7810p-2, +0x1.478bfcp-26, +0x1.245b8cp-50, +0x1.ea9d52p-74 },
  { +0x1.b59da0p-2, -0x1.882b08p-27, +0x1.31573cp-53, -0x1.8c249ap-77 },
  { +0x1.af1294p-2, -0x1.b710f4p-27, +0x1.622670p-51, +0x1.128578p-76 },
  { +0x1.a925d4p-2, -0x1.0ae750p-27, +0x1.574ed4p-51, +0x1.084996p-75 },
  { +0x1.a33040p-2, +0x1.027d30p-29, +0x1.b9a550p-53, -0x1.b2e38ap-78 },
  { +0x1.9d31c0p-2, -0x1.5ec12cp-26, -0x1.5245e0p-52, +0x1.2522d0p-79 },
  { +0x1.972a34p-2, +0x1.135158p-30, +0x1.a5c09cp-56, +0x1.24b70ep-80 },
  { +0x1.911984p-2, +0x1.0995d4p-26, +0x1.3bfb5cp-50, +0x1.2c9dd6p-75 },
  { +0x1.8bad98p-2, -0x1.1d6144p-29, +0x1.5b9208p-53, +0x1.1ec158p-77 },
  { +0x1.858b58p-2, -0x1.1b4678p-27, +0x1.56cab4p-53, -0x1.2fdc0cp-78 },
  { +0x1.7f5fa0p-2, +0x1.3aaf48p-27, +0x1.461964p-51, +0x1.4ae476p-75 },
  { +0x1.79db68p-2, -0x1.7e5054p-26, +0x1.673750p-51, -0x1.a11f7ap-76 },
  { +0x1.744f88p-2, -0x1.cc0e18p-26, -0x1.1e9d18p-50, -0x1.6c06bcp-78 },
  { +0x1.6e08ecp-2, -0x1.5d45e0p-26, -0x1.c73ec8p-50, +0x1.318d72p-74 },
  { +0x1.686c80p-2, +0x1.e9b14cp-26, -0x1.13bbd4p-50, -0x1.efeb1cp-78 },
  { +0x1.62c830p-2, -0x1.a8c70cp-27, -0x1.5a1214p-51, -0x1.bab3fcp-79 },
  { +0x1.5d1bdcp-2, -0x1.4fec6cp-31, +0x1.423638p-56, +0x1.ee3feep-83 },
  { +0x1.576770p-2, +0x1.7455a8p-26, -0x1.3ab654p-50, -0x1.26be4cp-75 },
  { +0x1.5262e0p-2, -0x1.146778p-26, -0x1.b9f708p-52, -0x1.294018p-77 },
  { +0x1.4c9f08p-2, +0x1.e152c4p-26, -0x1.dde710p-53, +0x1.fd2208p-77 },
  { +0x1.46d2d8p-2, +0x1.c28058p-26, -0x1.936284p-50, +0x1.9fdd68p-74 },
  { +0x1.41b940p-2, +0x1.cce0c0p-26, -0x1.1a4050p-50, +0x1.bc0376p-76 },
  { +0x1.3bdd24p-2, +0x1.d6296cp-27, +0x1.425b48p-51, -0x1.cddb2cp-77 },
  { +0x1.36b578p-2, -0x1.287ddcp-27, -0x1.2d0f4cp-51, +0x1.38447ep-75 },
  { +0x1.31871cp-2, +0x1.2a8830p-27, +0x1.3eae54p-52, -0x1.898136p-77 },
  { +0x1.2b9304p-2, -0x1.51d8b8p-28, +0x1.27694cp-52, -0x1.fd852ap-76 },
  { +0x1.265620p-2, -0x1.d98f3cp-27, +0x1.a44338p-51, -0x1.56e85ep-78 },
  { +0x1.211254p-2, +0x1.986160p-26, +0x1.73c5d0p-51, +0x1.4a861ep-75 },
  { +0x1.1bc794p-2, +0x1.fa3918p-27, +0x1.879c5cp-51, +0x1.16107cp-78 },
  { +0x1.1675ccp-2, -0x1.4545a0p-26, +0x1.c07398p-51, +0x1.f55c42p-76 },
  { +0x1.111ce4p-2, +0x1.f72670p-37, -0x1.b84b5cp-61, +0x1.a4a4dcp-85 },
  { +0x1.0c81d4p-2, +0x1.0c150cp-27, +0x1.218600p-51, -0x1.d17312p-76 },
  { +0x1.071b84p-2, +0x1.fcd590p-26, +0x1.a3a2e0p-51, +0x1.fe5ef8p-76 },
  { +0x1.01ade4p-2, -0x1.bb1844p-28, +0x1.db3cccp-52, +0x1.1f56fcp-77 },
  { +0x1.fa01c4p-3, -0x1.12a0d0p-29, -0x1.f71fb0p-54, +0x1.e287a4p-78 },
  { +0x1.ef0adcp-3, +0x1.7b8b28p-28, -0x1.35bce4p-52, -0x1.abc8f8p-79 },
  { +0x1.e598ecp-3, +0x1.5a87e4p-27, -0x1.134bd0p-51, +0x1.c2cebep-76 },
  { +0x1.da85d8p-3, -0x1.df31b0p-27, +0x1.94c16cp-57, +0x1.8fd7eap-82 },
  { +0x1.d0fb80p-3, -0x1.bb5434p-28, -0x1.ea5640p-52, -0x1.8ceca4p-77 },
  { +0x1.c765b8p-3, +0x1.e4d68cp-27, +0x1.5b59b4p-51, +0x1.76f6c4p-76 },
  { +0x1.bdc46cp-3, -0x1.1cbb50p-27, +0x1.2da010p-51, +0x1.eb282cp-75 },
  { +0x1.b27980p-3, -0x1.1b9ce0p-27, +0x1.7756f8p-52, +0x1.2ff572p-76 },
  { +0x1.a8bed0p-3, -0x1.bbe874p-30, +0x1.85cf20p-56, +0x1.b9cf18p-80 },
  { +0x1.9ef83cp-3, +0x1.2769a4p-27, -0x1.85bda0p-52, +0x1.8c8018p-79 },
  { +0x1.9525a8p-3, +0x1.cf456cp-27, -0x1.7137d8p-52, -0x1.f158e8p-76 },
  { +0x1.8b46f8p-3, +0x1.11b12cp-30, +0x1.9f2104p-54, -0x1.22836ep-78 },
  { +0x1.83040cp-3, +0x1.2379e4p-28, +0x1.b71c70p-52, -0x1.990cdep-76 },
  { +0x1.790ed4p-3, +0x1.dc4c68p-28, -0x1.910ac8p-52, +0x1.dd1bd6p-76 },
  { +0x1.6f0d28p-3, +0x1.5cad68p-28, +0x1.737c94p-52, -0x1.9184bap-77 },
  { +0x1.64fee8p-3, +0x1.04bf88p-28, +0x1.6fca28p-52, +0x1.8884a8p-76 },
  { +0x1.5c9400p-3, +0x1.d65cb0p-29, -0x1.b2919cp-53, +0x1.b99bcep-77 },
  { +0x1.526e60p-3, -0x1.c5e4bcp-27, -0x1.0ba380p-52, +0x1.d6e3ccp-79 },
  { +0x1.483bccp-3, +0x1.9cdc7cp-28, -0x1.5ad8dcp-54, -0x1.392d3cp-83 },
  { +0x1.3fb25cp-3, -0x1.a6ad74p-27, +0x1.5be6b4p-52, -0x1.4e0114p-77 },
  { +0x1.371fc4p-3, -0x1.fe1708p-27, -0x1.78864cp-52, -0x1.27543ap-76 },
  { +0x1.2cca10p-3, -0x1.4141b4p-28, -0x1.ef191cp-52, +0x1.00ee08p-76 },
  { +0x1.242310p-3, +0x1.3ba510p-27, -0x1.d003c8p-51, +0x1.162640p-76 },
  { +0x1.1b72acp-3, +0x1.52f67cp-27, -0x1.fd6fa0p-51, +0x1.1a3966p-77 },
  { +0x1.10f8e4p-3, +0x1.129cd8p-30, +0x1.31ef30p-55, +0x1.a73e38p-79 },
  { +0x1.08338cp-3, -0x1.005d7cp-27, -0x1.661a9cp-51, +0x1.1f138ap-79 },
  { +0x1.fec914p-4, -0x1.c482a8p-29, -0x1.55746cp-54, +0x1.99f932p-80 },
  { +0x1.ed1794p-4, +0x1.d06f00p-29, +0x1.75e45cp-53, -0x1.d0483ep-78 },
  { +0x1.db5270p-4, +0x1.87d928p-32, -0x1.0f52a4p-57, +0x1.81f4a6p-84 },
  { +0x1.c97978p-4, +0x1.af1d24p-29, -0x1.0977d0p-60, -0x1.8839d0p-84 },
  { +0x1.b78c84p-4, -0x1.44f124p-28, -0x1.ef7bc4p-52, +0x1.9e0650p-78 },
  { +0x1.a58b60p-4, +0x1.856464p-29, +0x1.c651d0p-55, +0x1.b06b0cp-79 },
  { +0x1.9375e4p-4, +0x1.5595ecp-28, +0x1.dc3738p-52, +0x1.86c89ap-81 },
  { +0x1.814be4p-4, -0x1.c073fcp-28, -0x1.371f88p-53, -0x1.5f4080p-77 },
  { +0x1.6f0d28p-4, +0x1.5cad68p-29, +0x1.737c94p-53, -0x1.9184bap-78 },
  { +0x1.60658cp-4, -0x1.6c8af4p-28, +0x1.d8ef74p-55, +0x1.c4f792p-80 },
  { +0x1.4e0110p-4, +0x1.146b5cp-29, +0x1.73f7ccp-54, -0x1.d28db8p-79 },
  { +0x1.3b8758p-4, +0x1.8b1b70p-28, -0x1.20aca4p-52, -0x1.651894p-76 },
  { +0x1.28f834p-4, +0x1.43b6a4p-30, -0x1.452af8p-55, +0x1.976892p-80 },
  { +0x1.1a0fbcp-4, -0x1.e4075cp-28, +0x1.1fe618p-52, +0x1.9d6dc2p-77 },
  { +0x1.075984p-4, -0x1.4ce370p-29, -0x1.d9fc98p-53, +0x1.4ccf12p-77 },
  { +0x1.f0a30cp-5, +0x1.162a68p-37, -0x1.e83368p-61, -0x1.d222a6p-86 },
  { +0x1.cae730p-5, -0x1.1a8f7cp-31, -0x1.5f9014p-55, +0x1.2720c0p-79 },
  { +0x1.ac9724p-5, -0x1.e8ee08p-29, +0x1.a7de04p-54, -0x1.9bba74p-78 },
  { +0x1.868a84p-5, -0x1.ef8128p-30, +0x1.dc5eccp-54, -0x1.58d250p-79 },
  { +0x1.67f950p-5, -0x1.ed684cp-30, -0x1.f060c0p-55, -0x1.b1294cp-80 },
  { +0x1.494accp-5, +0x1.a6c890p-32, -0x1.c3ad48p-56, -0x1.6dc66cp-84 },
  { +0x1.22c71cp-5, -0x1.8abe2cp-32, -0x1.7e7078p-56, -0x1.ddc3dcp-86 },
  { +0x1.03d5d8p-5, +0x1.79cfbcp-31, -0x1.da7c4cp-58, +0x1.4e7582p-83 },
  { +0x1.c98d18p-6, +0x1.a01904p-31, -0x1.854164p-55, +0x1.883c36p-79 },
  { +0x1.8b31fcp-6, -0x1.356500p-30, +0x1.c3ab48p-55, +0x1.b69bdap-80 },
  { +0x1.3cea44p-6, +0x1.a352bcp-33, -0x1.8865acp-57, -0x1.48159cp-81 },
  { +0x1.fc0a8cp-7, -0x1.e07f84p-32, +0x1.e7cf6cp-58, +0x1.3a69c0p-82 },
  { +0x1.7dc474p-7, +0x1.f810a8p-31, -0x1.245b5cp-56, -0x1.a1f4f8p-80 },
  { +0x1.fe02a8p-8, -0x1.4ef988p-32, +0x1.1f86ecp-57, +0x1.20723cp-81 },
  { +0x1.ff00acp-9, -0x1.d4ef44p-33, +0x1.2821acp-63, +0x1.5a6d32p-87 },
  { 0, 0, 0, 0 }
};

// NOTE: volatile as in R's ADD1; keeps the rounding into high/low exact
inline void add_split(double value, double& high, double& low) {
  volatile double d = value;
  const double integer_part = std::floor(d + 0.5);
  const double remainder = d - integer_part;
  high += integer_part;
  low += remainder;
}

// x * log(x / mean) + (mean - x) as high + low  (R's ebd0, PR#15628)
inline void binomial_deviance_extended(double x, double mean, double& high, double& low) {
  constexpr int scale_bits = 10;
  constexpr double scale = 1u << scale_bits;
  constexpr int table_size = 128;
  low = high = 0;
  if (x == mean) return;
  if (x == 0) { high = mean; return; }
  if (mean == 0) { high = positive_infinity; return; }
  if (mean / x == positive_infinity) { high = mean; return; }

  int exponent;
  const double mantissa = std::frexp(mean / x, &exponent);
  if (ln2 * (static_cast<double>(-exponent)) > 1. + DBL_MAX / x) { high = positive_infinity; return; }

  const int index = static_cast<int>(std::floor((mantissa - 0.5) * (2 * table_size) + 0.5));
  const double scaled = std::floor(scale / (0.5 + index / (2.0 * table_size)) + 0.5);
  const double scale_factor = std::ldexp(scaled, -(exponent + scale_bits));
  if (scale_factor == positive_infinity) { high = scale_factor; return; }

  add_split(-x * log1p_minus_x((mean * scale_factor - x) / x), high, low);
  if (scale_factor == 1) return;
  for (int j = 0; j < 4; j++) {
    add_split(x * log_scale_table[index][j], high, low);
    add_split(-x * log_scale_table[0][j] * exponent, high, low);
    if (!std::isfinite(high)) { high = positive_infinity; low = 0; return; }
  }
  add_split(mean, high, low);
  add_split(-mean * scale_factor, high, low);
}

// R's lbeta
inline double log_beta(double a, double b) {
  if (std::isnan(a) || std::isnan(b)) return a + b;
  double smaller = a, larger = a;
  if (b < smaller) smaller = b;
  if (b > larger) larger = b;
  if (smaller < 0) return nan_value;
  if (smaller == 0) return positive_infinity;
  if (!std::isfinite(larger)) return negative_infinity;
  if (smaller >= 10) {
    const double correction = log_gamma_correction(smaller) + log_gamma_correction(larger) -
                              log_gamma_correction(smaller + larger);
    return std::log(larger) * -0.5 + ln_sqrt_2pi + correction +
           (smaller - 0.5) * std::log(smaller / (smaller + larger)) +
           larger * std::log1p(-smaller / (smaller + larger));
  }
  if (larger >= 10) {
    const double correction = log_gamma_correction(larger) - log_gamma_correction(smaller + larger);
    return log_gamma(smaller) + correction + smaller - smaller * std::log(smaller + larger) +
           (larger - 0.5) * std::log1p(-smaller / (smaller + larger));
  }
  if (smaller < 1e-306) return std::lgamma(smaller) + (std::lgamma(larger) - std::lgamma(smaller + larger));
  return std::log(gamma_function(smaller) * (gamma_function(larger) / gamma_function(smaller + larger)));
}

// R's beta
inline double beta_function(double a, double b) {
  constexpr double x_max = 171.61447887182298;
  if (std::isnan(a) || std::isnan(b)) return a + b;
  if (a < 0 || b < 0) return nan_value;
  if (a == 0 || b == 0) return positive_infinity;
  if (!std::isfinite(a) || !std::isfinite(b)) return 0;
  if (a + b < x_max) return (1 / gamma_function(a + b)) * gamma_function(a) * gamma_function(b);
  return std::exp(log_beta(a, b));
}

inline double log_fast_choose(double n, double k) {
  return -std::log(n + 1.) - log_beta(n - k + 1., k + 1.);
}

// less stable, but valid for n - k + 1 < 0
inline double log_fast_choose_with_sign(double n, double k, int* choose_sign) {
  const double log_gamma_rest = log_gamma_with_sign(n - k + 1., choose_sign);
  return log_gamma(n + 1.) - log_gamma(k + 1.) - log_gamma_rest;
}

inline void warn_k_rounded(double k_original, double k) {
  if (std::fabs(k - k_original) > 1e-9 * maximum(1., std::fabs(k_original))) {
    warn(false, "'k' (" + format_number("%.2f", k_original) + ") must be integer, rounded to " +
                  format_number("%.0f", k));
  }
}

// R's lchoose
inline double log_binomial_coefficient(double n, double k) {
  const double k_original = k;
  k = force_integer(k);
  if (std::isnan(n) || std::isnan(k)) return n + k;
  warn_k_rounded(k_original, k);
  if (k < 2) {
    if (k < 0) return negative_infinity;
    if (k == 0) return 0.;
    return std::log(std::fabs(n));
  }
  if (n < 0) return log_binomial_coefficient(-n + k - 1, k);
  if (!is_non_integer(n)) {
    n = force_integer(n);
    if (n < k) return negative_infinity;
    if (n - k < 2) return log_binomial_coefficient(n, n - k);
    return log_fast_choose(n, k);
  }
  if (n < k - 1) {
    int choose_sign;
    return log_fast_choose_with_sign(n, k, &choose_sign);
  }
  return log_fast_choose(n, k);
}

// R's choose
inline double binomial_coefficient(double n, double k) {
  constexpr double k_small_maximum = 30;
  double result;
  const double k_original = k;
  k = force_integer(k);
  if (std::isnan(n) || std::isnan(k)) return n + k;
  warn_k_rounded(k_original, k);
  if (k < k_small_maximum) {
    if (n - k < k && n >= 0 && !is_non_integer(n)) k = force_integer(n - k);
    if (k < 0) return 0.;
    if (k == 0) return 1.;
    result = n;
    for (int j = 2; j <= k; j++) result *= (n - j + 1) / j;
    return !is_non_integer(n) ? force_integer(result) : result;
  }
  if (n < 0) {
    result = binomial_coefficient(-n + k - 1, k);
    if (k != 2 * std::floor(k / 2.)) result = -result;
    return result;
  }
  if (!is_non_integer(n)) {
    n = force_integer(n);
    if (n < k) return 0.;
    if (n - k < k_small_maximum) return binomial_coefficient(n, n - k);
    return force_integer(std::exp(log_fast_choose(n, k)));
  }
  if (n < k - 1) {
    int choose_sign;
    result = log_fast_choose_with_sign(n, k, &choose_sign);
    return choose_sign * std::exp(result);
  }
  return std::exp(log_fast_choose(n, k));
}

// (d/dx)^order cot(x)
inline double cotangent_derivative(double x, int order) {
  if (order == 0) return std::cos(x) / std::sin(x);
  if (order == 1) return -1 / power_integer(std::sin(x), 2);
  if (order == 2) return 2 * std::cos(x) / power_integer(std::sin(x), 3);
  if (order == 3) {
    const double sine_squared = power_integer(std::sin(x), 2);
    return -2 * (3 - 2 * sine_squared) / power_integer(sine_squared, 2);
  }
  if (order == 4) {
    const double cosine = std::cos(x);
    return 8 * cosine * (power_integer(cosine, 2) + 2) / power_integer(std::sin(x), 5);
  }
  if (order == 5) {
    const double cosine_squared = power_integer(std::cos(x), 2);
    return -8 * (2 * power_integer(cosine_squared, 2) + 11 * cosine_squared + 2) / power_integer(std::sin(x), 6);
  }
  return nan_value;
}

constexpr int polygamma_order_maximum = 100;

// R's dpsifn (Amos, ACM TOMS 610): result[j] = (-1)^(k+1) / k! * psi(k, x), k = order + j
inline void psi_derivative_series(double x, int order, int scaling_mode, int count, double* result,
                                  int* underflow_count, int* error_code) {
  static constexpr double bernoulli_numbers[] = {
     1.00000000000000000e+00,
    -5.00000000000000000e-01,
     1.66666666666666667e-01,
    -3.33333333333333333e-02,
     2.38095238095238095e-02,
    -3.33333333333333333e-02,
     7.57575757575757576e-02,
    -2.53113553113553114e-01,
     1.16666666666666667e+00,
    -7.09215686274509804e+00,
     5.49711779448621554e+01,
    -5.29124242424242424e+02,
     6.19212318840579710e+03,
    -8.65802531135531136e+04,
     1.42551716666666667e+06,
    -2.72982310678160920e+07,
     6.01580873900642368e+08,
    -1.51163157670921569e+10,
     4.29614643061166667e+11,
    -1.37116552050883328e+13,
     4.88332318973593167e+14,
    -1.92965793419400681e+16
  };
  // NOTE: declared up front because the gotos below must not jump over initializations
  int i = 0, j = 0, k = 0, highest_order = 0, current_order = 0, power = 0, shift_count = 0;
  double sum = 0, term = 0, denominator = 0, shift = 0, shifted_x = 0, log_shifted_x = 0,
    series_length = 0, x_minimum = 0, exp_minus_term = 0, half_reciprocal_x = 0, leading = 0,
    stop_tolerance = 0, reciprocal_x_squared = 0, half_reciprocal_x_squared = 0, series_index = 0,
    offset = 0, shifted_term_x = 0;
  double terms[23], shift_terms[polygamma_order_maximum + 1];

  *error_code = 0;
  *underflow_count = 0;
  if (order < 0 || scaling_mode < 1 || scaling_mode > 2 || count < 1) {
    *error_code = 1;
    return;
  }
  if (x <= 0.) {
    // reflection formula, Abramowitz & Stegun 6.4.7
    if (x == std::round(x)) {
      for (j = 0; j < count; j++) result[j] = ((j + order) % 2) ? positive_infinity : nan_value;
      return;
    }
    psi_derivative_series(1. - x, order, 1, count, result, underflow_count, error_code);
    if (order > 5) {
      *error_code = 4;
      return;
    }
    x *= pi;
    double pi_power = 1., factorial = 1., alternating_sign = 1.;
    for (k = 0, j = k - order; j < count; k++, j++, alternating_sign = -alternating_sign) {
      pi_power *= pi;
      if (k >= 2) factorial *= k;
      if (j >= 0) result[j] = alternating_sign * (result[j] + pi_power / factorial * cotangent_derivative(x, k));
    }
    return;
  }

  const double log_x = std::log(x);
  if (scaling_mode == 1 && count == 1) {
    const double large = 1 / (2. * DBL_EPSILON);
    if (order == 0 && x * log_x > large) {
      result[0] = -log_x;
      return;
    } else if (order >= 1 && x > order * large) {
      result[0] = std::exp(-order * log_x) / order;
      return;
    }
  }
  constexpr int exponent_range = 1021; // imin2(-i1mach(15), i1mach(16))
  const double half_epsilon = DBL_EPSILON * 0.5;
  const double word_tolerance = maximum(half_epsilon, 0.5e-18);
  const double exponent_limit = 2.302 * (exponent_range * log10_2 - 3.0);
  const double decimal_digits = minimum(log10_2 * DBL_MANT_DIG, 18.06);
  const double digits_offset = maximum(decimal_digits, 3.0) - 3.0;
  const double threshold_intercept = 3.50 + 0.40 * digits_offset;
  const double slope = 0.21 + digits_offset * (0.0006038 * digits_offset + 0.008677);
  int active_count = count;
  for (;;) {
    highest_order = order + active_count - 1;
    current_order = highest_order;
    term = (current_order + 1) * log_x;
    if (std::fabs(term) > exponent_limit) {
      if (term <= 0.0) {
        *error_code = 2;
        return;
      }
    } else {
      if (x < word_tolerance) {
        result[0] = power_integer(x, -order - 1);
        if (active_count != 1) {
          for (k = 1; k < active_count; k++) result[k] = result[k - 1] / x;
        }
        if (order == 0 && scaling_mode == 2) result[0] += log_x;
        return;
      }
      const double threshold = threshold_intercept + slope * current_order;
      x_minimum = static_cast<int>(threshold) + 1;
      if (order != 0) {
        const double exponent_argument = minimum(0., (-2.302 * decimal_digits - minimum(0.0, log_x)) / order);
        const double scaled_exp = std::exp(exponent_argument);
        const double distance = (std::fabs(exponent_argument) < 1.0e-3) ? -exponent_argument : 1. - scaled_exp;
        series_length = x * distance / scaled_exp;
        if (x_minimum - x > 7.0 && series_length < 15.0) break;
      }
      shifted_x = x;
      log_shifted_x = log_x;
      shift = 0.0;
      if (x < x_minimum) {
        const int integer_part = static_cast<int>(x);
        shift = x_minimum - integer_part;
        shifted_x = x + shift;
        log_shifted_x = std::log(shifted_x);
      }
      term = current_order * log_shifted_x;
      const double twice_log = log_shifted_x + log_shifted_x;
      const double log_sum = term + log_shifted_x;
      const double largest = maximum(std::fabs(term), maximum(std::fabs(twice_log), std::fabs(log_sum)));
      if (largest <= exponent_limit) goto asymptotic_expansion;
    }
    active_count--;
    result[active_count] = 0.;
    if (active_count == 0) return;
  }
  {
    // direct series for large orders
    const int term_count = static_cast<int>(series_length) + 1;
    power = order + 1;
    term = std::exp(-((order + 1) * log_x));
    sum = term;
    denominator = x;
    for (i = 1; i <= term_count; i++) {
      denominator += 1.;
      terms[i] = std::pow(denominator, static_cast<double>(-power));
      sum += terms[i];
    }
    result[0] = sum;
    if (order == 0 && scaling_mode == 2) result[0] = sum + log_x;
    if (active_count != 1) {
      const double tolerance = word_tolerance / 5.0;
      for (j = 1; j < active_count; j++) {
        term /= x;
        sum = term;
        const double term_tolerance = term * tolerance;
        denominator = x;
        for (i = 1; i <= term_count; i++) {
          denominator += 1.;
          terms[i] /= denominator;
          sum += terms[i];
          if (terms[i] < term_tolerance) break;
        }
        result[j] = sum;
      }
    }
    return;
  }

asymptotic_expansion:
  exp_minus_term = std::exp(-term);
  half_reciprocal_x = 0.5 / shifted_x;
  leading = half_reciprocal_x;
  stop_tolerance = word_tolerance * half_reciprocal_x;
  if (highest_order != 0) leading = half_reciprocal_x + 1.0 / current_order;
  reciprocal_x_squared = 1.0 / (shifted_x * shifted_x);
  half_reciprocal_x_squared = 0.5 * reciprocal_x_squared;
  term = (current_order + 1) * half_reciprocal_x_squared;
  sum = term * bernoulli_numbers[2];
  if (std::fabs(sum) >= stop_tolerance) {
    series_index = 2.0;
    for (k = 4; k <= 22; k++) {
      term = term * ((series_index + current_order + 1) / (series_index + 1.0)) *
             ((series_index + current_order) / (series_index + 2.0)) * reciprocal_x_squared;
      terms[k] = term * bernoulli_numbers[k - 1];
      if (std::fabs(terms[k]) < stop_tolerance) break;
      sum += terms[k];
      series_index += 2.;
    }
  }
  sum = (sum + leading) * exp_minus_term;
  if (shift != 0.0) {
    shift_count = static_cast<int>(shift);
    power = highest_order + 1;
    if (shift_count > polygamma_order_maximum) {
      *error_code = 3;
      return;
    }
    if (highest_order == 0) goto recurrence_order_zero;
    offset = shift - 1.0;
    shifted_term_x = x + offset;
    for (i = 1; i <= shift_count; i++) {
      shift_terms[i] = std::pow(shifted_term_x, static_cast<double>(-power));
      sum += shift_terms[i];
      offset -= 1.;
      shifted_term_x = x + offset;
    }
  }
  result[active_count - 1] = sum;
  if (current_order == 0) goto finish_order_zero;

  for (j = 2; j <= active_count; j++) {
    current_order--;
    exp_minus_term *= shifted_x;
    leading = half_reciprocal_x;
    if (current_order != 0) leading = half_reciprocal_x + 1.0 / current_order;
    term = (current_order + 1) * half_reciprocal_x_squared;
    sum = term * bernoulli_numbers[2];
    if (std::fabs(sum) >= stop_tolerance) {
      series_index = 4 + current_order;
      for (k = 4; k <= 22; k++) {
        terms[k] = terms[k] * (current_order + 1) / series_index;
        if (std::fabs(terms[k]) < stop_tolerance) break;
        sum += terms[k];
        series_index += 2.;
      }
    }
    sum = (sum + leading) * exp_minus_term;
    if (shift != 0.0) {
      if (current_order == 0) goto recurrence_order_zero;
      offset = shift - 1.0;
      shifted_term_x = x + offset;
      for (i = 1; i <= shift_count; i++) {
        shift_terms[i] = shift_terms[i] * shifted_term_x;
        sum += shift_terms[i];
        offset -= 1.;
        shifted_term_x = x + offset;
      }
    }
    result[active_count - j] = sum;
    if (current_order == 0) goto finish_order_zero;
  }
  return;

recurrence_order_zero:
  // summed from the small end: avoids cancellation, PR#13714
  for (i = 1; i <= shift_count; i++) sum += 1. / (x + (shift_count - i));

finish_order_zero:
  if (scaling_mode != 2) {
    result[0] = sum - log_shifted_x;
  } else if (shifted_x != x) {
    result[0] = sum - std::log(shifted_x / x);
  }
}

// R's psigamma(x, deriv)
inline double polygamma_function(double x, double order) {
  double result;
  int underflow_count, error_code;
  if (std::isnan(x)) return x;
  order = force_integer(order);
  const int integer_order = static_cast<int>(order);
  if (integer_order > polygamma_order_maximum) {
    warn(false, "deriv = " + std::to_string(integer_order) + " > " + std::to_string(polygamma_order_maximum) +
                  " (= n_max)");
    return nan_value;
  }
  psi_derivative_series(x, integer_order, 1, 1, &result, &underflow_count, &error_code);
  if (error_code != 0) return nan_value;
  result = -result;
  for (int k = 1; k <= integer_order; k++) result *= (-k);
  return result;
}

inline double digamma_function(double x) {
  double result;
  int underflow_count, error_code;
  if (std::isnan(x)) return x;
  psi_derivative_series(x, 0, 1, 1, &result, &underflow_count, &error_code);
  if (error_code != 0) return nan_value;
  return -result;
}

inline double trigamma_function(double x) {
  double result;
  int underflow_count, error_code;
  if (std::isnan(x)) return x;
  psi_derivative_series(x, 1, 1, 1, &result, &underflow_count, &error_code);
  if (error_code != 0) return nan_value;
  return result;
}

} // namespace nmath
} // namespace etr

#endif
