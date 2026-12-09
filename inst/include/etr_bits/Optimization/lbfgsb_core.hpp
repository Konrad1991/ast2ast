#ifndef LBFGSB_CORE_ETR_HPP
#define LBFGSB_CORE_ETR_HPP

// L-BFGS-B on plain doubles (Byrd, Lu, Nocedal, Zhu 1995; subspace step as
// in version 3.0, Morales and Nocedal 2011). Same arguments, stopping rules
// and convergence codes as R's optim(method = "L-BFGS-B"), but no R API:
// workspace in std::vector, errors via ass. Thereby it can run in pmap.

#include <algorithm>
#include <cmath>
#include <limits>
#include <string>
#include <vector>

namespace etr {
namespace lbfgsb_detail {

inline double dot(const std::vector<double>& a, const std::vector<double>& b) {
  double s = 0.0;
  for (std::size_t i = 0; i < a.size(); i++) s += a[i] * b[i];
  return s;
}

// A (k x k, row-major) is overwritten by its LU factors, B (k x nrhs) by the solution
inline bool lu_solve(std::vector<double>& A, std::size_t k, std::vector<double>& B, std::size_t nrhs) {
  for (std::size_t col = 0; col < k; col++) {
    std::size_t piv = col;
    for (std::size_t r = col + 1; r < k; r++) {
      if (std::abs(A[r * k + col]) > std::abs(A[piv * k + col])) piv = r;
    }
    if (A[piv * k + col] == 0.0) return false;
    if (piv != col) {
      for (std::size_t j = 0; j < k; j++) std::swap(A[col * k + j], A[piv * k + j]);
      for (std::size_t j = 0; j < nrhs; j++) std::swap(B[col * nrhs + j], B[piv * nrhs + j]);
    }
    for (std::size_t r = col + 1; r < k; r++) {
      const double fac = A[r * k + col] / A[col * k + col];
      for (std::size_t j = col; j < k; j++) A[r * k + j] -= fac * A[col * k + j];
      for (std::size_t j = 0; j < nrhs; j++) B[r * nrhs + j] -= fac * B[col * nrhs + j];
    }
  }
  for (std::size_t row = k; row-- > 0;) {
    for (std::size_t j = 0; j < nrhs; j++) {
      double s = B[row * nrhs + j];
      for (std::size_t q = row + 1; q < k; q++) s -= A[row * k + q] * B[q * nrhs + j];
      B[row * nrhs + j] = s / A[row * k + row];
    }
  }
  return true;
}

// compact form of the quasi-Newton matrix: B = theta I - W M W^T, W = [Y, theta S]
struct Memory {
  std::size_t m;
  std::vector<std::vector<double>> S; // oldest first
  std::vector<std::vector<double>> Y;
  double theta = 1.0;
  std::vector<double> M; // 2k x 2k, row-major

  explicit Memory(std::size_t m_) : m(m_) {}

  std::size_t k() const { return S.size(); }

  void reset() {
    S.clear();
    Y.clear();
    theta = 1.0;
    M.clear();
  }

  void row(std::size_t i, std::vector<double>& out) const {
    const std::size_t kk = k();
    for (std::size_t j = 0; j < kk; j++) {
      out[j] = Y[j][i];
      out[kk + j] = theta * S[j][i];
    }
  }

  std::vector<double> Wt(const std::vector<double>& v) const {
    const std::size_t kk = k();
    std::vector<double> res(2 * kk);
    for (std::size_t j = 0; j < kk; j++) {
      res[j] = dot(Y[j], v);
      res[kk + j] = theta * dot(S[j], v);
    }
    return res;
  }

  std::vector<double> Mv(const std::vector<double>& v) const {
    const std::size_t k2 = v.size();
    std::vector<double> res(k2, 0.0);
    for (std::size_t a = 0; a < k2; a++) {
      for (std::size_t b = 0; b < k2; b++) res[a] += M[a * k2 + b] * v[b];
    }
    return res;
  }

  // M^-1 = [[-D, L^T], [L, theta S^T S]], D = diag(s_i^T y_i), L_ij = s_i^T y_j (i > j)
  void update(std::vector<double> s, std::vector<double> y) {
    if (k() == m) {
      S.erase(S.begin());
      Y.erase(Y.begin());
    }
    theta = dot(y, y) / dot(s, y);
    S.push_back(std::move(s));
    Y.push_back(std::move(y));
    const std::size_t kk = k();
    const std::size_t k2 = 2 * kk;
    std::vector<double> Minv(k2 * k2, 0.0);
    for (std::size_t i = 0; i < kk; i++) {
      for (std::size_t j = 0; j < kk; j++) {
        const double sy = dot(S[i], Y[j]);
        if (i == j) {
          Minv[i * k2 + i] = -sy;
        } else if (i > j) {
          Minv[(kk + i) * k2 + j] = sy;
          Minv[j * k2 + kk + i] = sy;
        }
        Minv[(kk + i) * k2 + kk + j] = theta * dot(S[i], S[j]);
      }
    }
    M.assign(k2 * k2, 0.0);
    for (std::size_t a = 0; a < k2; a++) M[a * k2 + a] = 1.0;
    if (!lu_solve(Minv, k2, M, k2)) reset();
  }
};

inline double projected_gradient_norm(const std::vector<double>& x, const std::vector<double>& g,
                                      const std::vector<double>& lo, const std::vector<double>& up) {
  double res = 0.0;
  for (std::size_t i = 0; i < x.size(); i++) {
    double gi = g[i];
    if (gi < 0.0 && std::isfinite(up[i])) {
      gi = std::max(x[i] - up[i], gi);
    } else if (gi > 0.0 && std::isfinite(lo[i])) {
      gi = std::min(x[i] - lo[i], gi);
    }
    res = std::max(res, std::abs(gi));
  }
  return res;
}

// generalized Cauchy point: first local minimizer of the quadratic model along
// the projected steepest descent path. c = W^T (xcp - x), needed by the subspace step.
inline void cauchy_point(const Memory& mem, const std::vector<double>& x, const std::vector<double>& g,
                         const std::vector<double>& lo, const std::vector<double>& up,
                         std::vector<double>& xcp, std::vector<double>& c) {
  const std::size_t n = x.size();
  const std::size_t k2 = 2 * mem.k();
  const double inf = std::numeric_limits<double>::infinity();
  const double eps = std::numeric_limits<double>::epsilon();
  std::vector<double> t(n, inf);
  std::vector<double> d(n, 0.0);
  std::vector<std::size_t> order;
  for (std::size_t i = 0; i < n; i++) {
    if (g[i] < 0.0 && std::isfinite(up[i])) {
      t[i] = (x[i] - up[i]) / g[i];
    } else if (g[i] > 0.0 && std::isfinite(lo[i])) {
      t[i] = (x[i] - lo[i]) / g[i];
    }
    if (t[i] != 0.0) d[i] = -g[i];
    if (t[i] > 0.0 && t[i] < inf) order.push_back(i);
  }
  std::sort(order.begin(), order.end(), [&t](std::size_t a, std::size_t b) { return t[a] < t[b]; });

  xcp = x;
  c.assign(k2, 0.0);
  double f1 = -dot(d, d);
  if (f1 == 0.0) return;
  std::vector<double> p = mem.Wt(d);
  double f2 = -mem.theta * f1 - dot(p, mem.Mv(p));
  const double f2_org = f2;
  double dtm = -f1 / f2;
  double told = 0.0;
  std::vector<double> wb(k2);
  for (const std::size_t b : order) {
    const double dt = t[b] - told;
    if (dtm < dt) break;
    xcp[b] = d[b] > 0.0 ? up[b] : lo[b];
    const double zb = xcp[b] - x[b];
    const double gb = g[b];
    for (std::size_t j = 0; j < k2; j++) c[j] += dt * p[j];
    mem.row(b, wb);
    const std::vector<double> Mwb = mem.Mv(wb);
    f1 += dt * f2 + gb * gb + mem.theta * gb * zb - gb * dot(Mwb, c);
    f2 -= mem.theta * gb * gb + 2.0 * gb * dot(Mwb, p) + gb * gb * dot(Mwb, wb);
    f2 = std::max(eps * f2_org, f2);
    for (std::size_t j = 0; j < k2; j++) p[j] += gb * wb[j];
    d[b] = 0.0;
    told = t[b];
    dtm = -f1 / f2;
  }
  dtm = std::max(dtm, 0.0);
  told += dtm;
  for (std::size_t i = 0; i < n; i++) {
    if (d[i] != 0.0) xcp[i] = x[i] + told * d[i];
  }
  for (std::size_t j = 0; j < k2; j++) c[j] += dtm * p[j];
}

// minimizes the model over the variables not at a bound at xcp (direct primal
// method, Sherman-Morrison-Woodbury for the reduced matrix)
inline void subspace_minimization(const Memory& mem, const std::vector<double>& x, const std::vector<double>& g,
                                  const std::vector<double>& lo, const std::vector<double>& up,
                                  const std::vector<double>& xcp, const std::vector<double>& c,
                                  std::vector<double>& xbar) {
  const std::size_t n = x.size();
  const std::size_t kk = mem.k();
  const std::size_t k2 = 2 * kk;
  const double theta = mem.theta;
  xbar = xcp;
  std::vector<std::size_t> free_vars;
  for (std::size_t i = 0; i < n; i++) {
    const bool at_lower = std::isfinite(lo[i]) && xcp[i] <= lo[i];
    const bool at_upper = std::isfinite(up[i]) && xcp[i] >= up[i];
    if (!at_lower && !at_upper) free_vars.push_back(i);
  }
  if (free_vars.empty()) return;

  const std::size_t nf = free_vars.size();
  const std::vector<double> Mc = mem.Mv(c);
  std::vector<double> wi(k2);
  std::vector<double> du(nf);
  std::vector<double> v(k2, 0.0);
  std::vector<double> A(k2 * k2, 0.0);
  for (std::size_t f = 0; f < nf; f++) {
    const std::size_t i = free_vars[f];
    mem.row(i, wi);
    const double r = g[i] + theta * (xcp[i] - x[i]) - dot(wi, Mc);
    du[f] = -r / theta;
    for (std::size_t a = 0; a < k2; a++) {
      v[a] += wi[a] * r;
      for (std::size_t b = 0; b < k2; b++) A[a * k2 + b] += wi[a] * wi[b];
    }
  }
  if (kk > 0) {
    v = mem.Mv(v);
    std::vector<double> N(k2 * k2);
    for (std::size_t a = 0; a < k2; a++) {
      for (std::size_t b = 0; b < k2; b++) {
        double s = 0.0;
        for (std::size_t q = 0; q < k2; q++) s += mem.M[a * k2 + q] * A[q * k2 + b];
        N[a * k2 + b] = (a == b ? 1.0 : 0.0) - s / theta;
      }
    }
    if (!lu_solve(N, k2, v, 1)) return;
    for (std::size_t f = 0; f < nf; f++) {
      mem.row(free_vars[f], wi);
      du[f] -= dot(wi, v) / (theta * theta);
    }
  }

  for (std::size_t f = 0; f < nf; f++) {
    const std::size_t i = free_vars[f];
    xbar[i] = std::min(std::max(xcp[i] + du[f], lo[i]), up[i]);
  }
  double dd = 0.0;
  for (std::size_t i = 0; i < n; i++) dd += (xbar[i] - x[i]) * g[i];
  if (dd <= 0.0) return;

  // NOTE: the projected point is no descent direction: fall back to the
  // step of version 2.x, truncated at the first bound
  double alpha = 1.0;
  for (std::size_t f = 0; f < nf; f++) {
    const std::size_t i = free_vars[f];
    if (du[f] < 0.0 && std::isfinite(lo[i])) {
      alpha = std::min(alpha, (lo[i] - xcp[i]) / du[f]);
    } else if (du[f] > 0.0 && std::isfinite(up[i])) {
      alpha = std::min(alpha, (up[i] - xcp[i]) / du[f]);
    }
  }
  alpha = std::max(alpha, 0.0);
  for (std::size_t f = 0; f < nf; f++) {
    const std::size_t i = free_vars[f];
    xbar[i] = xcp[i] + alpha * du[f];
  }
}

// safeguarded step of More and Thuente (MINPACK-2 dcstep)
inline void line_search_step(double& stx, double& fx, double& dx, double& sty, double& fy, double& dy,
                             double& stp, double fp, double dp, bool& brackt,
                             double stpmin, double stpmax) {
  const double sgnd = dp * (dx / std::abs(dx));
  double stpf;
  if (fp > fx) {
    const double theta = 3.0 * (fx - fp) / (stp - stx) + dx + dp;
    const double s = std::max({std::abs(theta), std::abs(dx), std::abs(dp)});
    double gamma = s * std::sqrt((theta / s) * (theta / s) - (dx / s) * (dp / s));
    if (stp < stx) gamma = -gamma;
    const double p = (gamma - dx) + theta;
    const double q = ((gamma - dx) + gamma) + dp;
    const double stpc = stx + (p / q) * (stp - stx);
    const double stpq = stx + ((dx / ((fx - fp) / (stp - stx) + dx)) / 2.0) * (stp - stx);
    stpf = std::abs(stpc - stx) < std::abs(stpq - stx) ? stpc : stpc + (stpq - stpc) / 2.0;
    brackt = true;
  } else if (sgnd < 0.0) {
    const double theta = 3.0 * (fx - fp) / (stp - stx) + dx + dp;
    const double s = std::max({std::abs(theta), std::abs(dx), std::abs(dp)});
    double gamma = s * std::sqrt((theta / s) * (theta / s) - (dx / s) * (dp / s));
    if (stp > stx) gamma = -gamma;
    const double p = (gamma - dp) + theta;
    const double q = ((gamma - dp) + gamma) + dx;
    const double stpc = stp + (p / q) * (stx - stp);
    const double stpq = stp + (dp / (dp - dx)) * (stx - stp);
    stpf = std::abs(stpc - stp) > std::abs(stpq - stp) ? stpc : stpq;
    brackt = true;
  } else if (std::abs(dp) < std::abs(dx)) {
    const double theta = 3.0 * (fx - fp) / (stp - stx) + dx + dp;
    const double s = std::max({std::abs(theta), std::abs(dx), std::abs(dp)});
    double gamma = s * std::sqrt(std::max(0.0, (theta / s) * (theta / s) - (dx / s) * (dp / s)));
    if (stp > stx) gamma = -gamma;
    const double p = (gamma - dp) + theta;
    const double q = (gamma + (dx - dp)) + gamma;
    const double r = p / q;
    double stpc;
    if (r < 0.0 && gamma != 0.0) {
      stpc = stp + r * (stx - stp);
    } else if (stp > stx) {
      stpc = stpmax;
    } else {
      stpc = stpmin;
    }
    const double stpq = stp + (dp / (dp - dx)) * (stx - stp);
    if (brackt) {
      stpf = std::abs(stpc - stp) < std::abs(stpq - stp) ? stpc : stpq;
      if (stp > stx) {
        stpf = std::min(stp + 0.66 * (sty - stp), stpf);
      } else {
        stpf = std::max(stp + 0.66 * (sty - stp), stpf);
      }
    } else {
      stpf = std::abs(stpc - stp) > std::abs(stpq - stp) ? stpc : stpq;
      stpf = std::max(stpmin, std::min(stpmax, stpf));
    }
  } else {
    if (brackt) {
      const double theta = 3.0 * (fp - fy) / (sty - stp) + dy + dp;
      const double s = std::max({std::abs(theta), std::abs(dy), std::abs(dp)});
      double gamma = s * std::sqrt((theta / s) * (theta / s) - (dy / s) * (dp / s));
      if (stp > sty) gamma = -gamma;
      const double p = (gamma - dp) + theta;
      const double q = ((gamma - dp) + gamma) + dy;
      stpf = stp + (p / q) * (sty - stp);
    } else {
      stpf = stp > stx ? stpmax : stpmin;
    }
  }

  if (fp > fx) {
    sty = stp;
    fy = fp;
    dy = dp;
  } else {
    if (sgnd < 0.0) {
      sty = stx;
      fy = fx;
      dy = dx;
    }
    stx = stp;
    fx = fp;
    dx = dp;
  }
  stp = stpf;
}

// More-Thuente line search (MINPACK-2 dcsrch), tolerances as in L-BFGS-B.
// Warnings (rounding errors, xtol, stpmax) end the search like convergence.
struct LineSearch {
  static constexpr double ftol = 1e-3;
  static constexpr double gtol = 0.9;
  static constexpr double xtol = 0.1;
  static constexpr double stpmin = 0.0;
  double stpmax;
  bool brackt = false;
  int stage = 1;
  double finit = 0.0, ginit = 0.0, gtest = 0.0, width = 0.0, width1 = 0.0;
  double stx = 0.0, fx = 0.0, gx = 0.0, sty = 0.0, fy = 0.0, gy = 0.0;
  double stmin = 0.0, stmax = 0.0;

  explicit LineSearch(double stpmax_) : stpmax(stpmax_) {}

  bool start(double stp, double f, double g) {
    if (stp < stpmin || stp > stpmax || !(g < 0.0)) return false;
    finit = f;
    ginit = g;
    gtest = ftol * ginit;
    width = stpmax - stpmin;
    width1 = 2.0 * width;
    fx = fy = finit;
    gx = gy = ginit;
    stmax = stp + 4.0 * stp;
    return true;
  }

  // true: done, stp is accepted; false: evaluate at the new stp
  bool next(double& stp, double f, double g) {
    const double ftest = finit + stp * gtest;
    if (stage == 1 && f <= ftest && g >= 0.0) stage = 2;
    if (brackt && (stp <= stmin || stp >= stmax)) return true;
    if (brackt && stmax - stmin <= xtol * stmax) return true;
    if (stp == stpmax && f <= ftest && g <= gtest) return true;
    if (stp == stpmin && (f > ftest || g >= gtest)) return true;
    if (f <= ftest && std::abs(g) <= gtol * (-ginit)) return true;

    if (stage == 1 && f <= fx && f > ftest) {
      double fxm = fx - stx * gtest;
      double fym = fy - sty * gtest;
      double gxm = gx - gtest;
      double gym = gy - gtest;
      line_search_step(stx, fxm, gxm, sty, fym, gym, stp, f - stp * gtest, g - gtest,
                       brackt, stmin, stmax);
      fx = fxm + stx * gtest;
      fy = fym + sty * gtest;
      gx = gxm + gtest;
      gy = gym + gtest;
    } else {
      line_search_step(stx, fx, gx, sty, fy, gy, stp, f, g, brackt, stmin, stmax);
    }

    if (brackt) {
      if (std::abs(sty - stx) >= 0.66 * width1) stp = stx + 0.5 * (sty - stx);
      width1 = width;
      width = std::abs(sty - stx);
      stmin = std::min(stx, sty);
      stmax = std::max(stx, sty);
    } else {
      stmin = stp + 1.1 * (stp - stx);
      stmax = stp + 4.0 * (stp - stx);
    }
    stp = std::min(std::max(stp, stpmin), stpmax);
    if (brackt && (stp <= stmin || stp >= stmax || stmax - stmin <= xtol * stmax)) stp = stx;
    return false;
  }
};

} // namespace lbfgsb_detail

struct LbfgsbOutcome {
  double f;
  int fail; // as R: 0 converged, 1 maxit reached, 52 line search failed
  int fncount;
  std::string message;
};

// fg(x, g): returns f(x) and writes the gradient into g.
// lo/up: non-finite entries mean that side is unbounded.
template<typename FG>
inline LbfgsbOutcome lbfgsb_minimize(std::vector<double>& x, const std::vector<double>& lo,
                                     const std::vector<double>& up, FG&& fg, int m,
                                     double factr, double pgtol, int maxit) {
  using namespace lbfgsb_detail;
  const std::size_t n = x.size();
  const double eps = std::numeric_limits<double>::epsilon();
  ass<"lbfgsb: lmm must be >= 1">(m >= 1);
  ass<"lbfgsb: factr must be >= 0">(factr >= 0.0);
  ass<"lbfgsb: pgtol must be >= 0">(pgtol >= 0.0);

  bool constrained = false;
  bool boxed = true;
  for (std::size_t i = 0; i < n; i++) {
    const bool has_lower = std::isfinite(lo[i]);
    const bool has_upper = std::isfinite(up[i]);
    ass<"lbfgsb: lower > upper, no feasible solution">(!(has_lower && has_upper && lo[i] > up[i]));
    constrained = constrained || has_lower || has_upper;
    boxed = boxed && has_lower && has_upper;
    x[i] = std::min(std::max(x[i], lo[i]), up[i]);
  }

  int fncount = 0;
  const auto evaluate = [&](const std::vector<double>& xv, std::vector<double>& gv) {
    const double fv = fg(xv, gv);
    fncount++;
    ass<"L-BFGS-B needs finite values of 'fn'">(std::isfinite(fv));
    for (std::size_t i = 0; i < n; i++) {
      ass<"L-BFGS-B needs finite values of the gradient">(std::isfinite(gv[i]));
    }
    return fv;
  };

  std::vector<double> g(n);
  double f = evaluate(x, g);
  if (projected_gradient_norm(x, g, lo, up) <= pgtol) {
    return {f, 0, fncount, "CONVERGENCE: NORM OF PROJECTED GRADIENT <= PGTOL"};
  }

  Memory mem(static_cast<std::size_t>(m));
  int iter = 0;
  std::vector<double> xcp, c, xbar, d(n), xt(n), gt(n), s(n), y(n);

  const auto line_search = [&](double& ft) {
    const double gd = dot(g, d);
    if (!(gd < 0.0)) return false;
    double stpmax = 1e10;
    if (constrained) {
      if (iter == 0) {
        stpmax = 1.0;
      } else {
        for (std::size_t i = 0; i < n; i++) {
          if (d[i] < 0.0 && std::isfinite(lo[i])) {
            const double room = lo[i] - x[i];
            if (room >= 0.0) {
              stpmax = 0.0;
            } else if (d[i] * stpmax < room) {
              stpmax = room / d[i];
            }
          } else if (d[i] > 0.0 && std::isfinite(up[i])) {
            const double room = up[i] - x[i];
            if (room <= 0.0) {
              stpmax = 0.0;
            } else if (d[i] * stpmax > room) {
              stpmax = room / d[i];
            }
          }
        }
      }
    }
    double stp = (iter == 0 && !boxed) ? std::min(1.0 / std::sqrt(dot(d, d)), stpmax)
                                       : std::min(1.0, stpmax);
    LineSearch ls(stpmax);
    if (!ls.start(stp, f, gd)) return false;
    for (int trial = 0; trial < 20; trial++) {
      for (std::size_t i = 0; i < n; i++) xt[i] = stp == 1.0 ? xbar[i] : x[i] + stp * d[i];
      ft = evaluate(xt, gt);
      if (ls.next(stp, ft, dot(gt, d))) return true;
    }
    return false;
  };

  while (true) {
    cauchy_point(mem, x, g, lo, up, xcp, c);
    subspace_minimization(mem, x, g, lo, up, xcp, c, xbar);
    for (std::size_t i = 0; i < n; i++) d[i] = xbar[i] - x[i];

    double ft = f;
    if (!line_search(ft)) {
      if (mem.k() == 0) return {f, 52, fncount, "ABNORMAL_TERMINATION_IN_LNSRCH"};
      mem.reset();
      continue;
    }
    const double fold = f;
    for (std::size_t i = 0; i < n; i++) {
      s[i] = xt[i] - x[i];
      y[i] = gt[i] - g[i];
    }
    const double gold_s = dot(g, s);
    x.swap(xt);
    g.swap(gt);
    f = ft;

    // same order as R: the iteration limit is checked before convergence
    iter++;
    if (iter > maxit) return {f, 1, fncount, "maximum number of iterations reached"};
    if (projected_gradient_norm(x, g, lo, up) <= pgtol) {
      return {f, 0, fncount, "CONVERGENCE: NORM OF PROJECTED GRADIENT <= PGTOL"};
    }
    if (fold - f <= factr * eps * std::max({std::abs(fold), std::abs(f), 1.0})) {
      return {f, 0, fncount, "CONVERGENCE: REL_REDUCTION_OF_F <= FACTR*EPSMCH"};
    }
    if (dot(s, y) > eps * (-gold_s)) mem.update(s, y);
  }
}

} // namespace etr

#endif
