#ifndef SCALARS_ETR_H
#define SCALARS_ETR_H

#include "../Random/nmath/special.hpp"

namespace etr {

/*
-----------------------------------------------------------------------------------------------------------
Tape definition for reverse automatic differentiation
- Reverse-mode AD tape (used by ReverseDouble, defined further down with the other scalar types).
- The tape is self-contained: only primitive types, std::vector, and <cmath>.
- One tape per thread; translated functions call TAPE_INTERN.clear() at entry,
  which resets size without freeing capacity.
-----------------------------------------------------------------------------------------------------------
*/
struct from_tape_id_t {};

enum class ROp : uint8_t {
  Var, Const,
  Add, Sub, Mul, Div, Neg,
  Sin, Cos, Tan, Asin, Acos, Atan, Sinh, Cosh, Tanh,
  Exp, Log, Log10, Sqrt, Pow, Abs,
  Lgamma, Digamma, Trigamma, Log1p, Expm1,
  // A MatMul produces M*N output cells. We push M*N consecutive tape nodes
  // so downstream ops can reference any cell by tape id. The FIRST node is
  // tagged MatMul and carries the whole block's backward pass; the other
  // M*N-1 nodes are tagged BlockSlot and are no-ops in reverse(). Both
  // node kinds store block_idx (index into ReverseTape::blocks) in a[],
  // NOT a tape id.
  MatMul, BlockSlot, Chol, Solve, CrossProd, TriSolve, Det,
  // backward pass is a type-erased callback (cvode adjoint)
  Custom
};

struct ReverseTape;

struct BlockOp {
  enum class Kind : uint8_t {
    MatMul, Chol, Solve, CrossProd, TCrossProd, BackSolve, ForwardSolve, Det, Custom
  };
  Kind kind;
  std::size_t rows_a;
  std::size_t cols_a; // == rows_b
  std::size_t cols_b;
  // Per side, exactly one of {ids, vals} is populated. ids = ReverseDouble
  // input (values pulled from tape at backward time). vals = r-value input
  // (Double/Integer/Logical), copied here so backward survives the original
  // memory going out of scope.
  std::vector<int> a_ids;
  std::vector<double> a_vals;
  std::vector<int> b_ids;
  std::vector<double> b_vals;
  // Solve only: LU factors of A (column-major n x n) and pivots from the
  // forward factorization, reused by the backward pass instead of refactoring.
  // Empty for other block kinds (and for an NA-poisoned solve, which has no
  // backward pass).
  std::vector<double> lu;
  std::vector<int> ipiv;
  int out_tape_id_first{-1}; // tape id of the head node; outputs occupy [out_tape_id_first, out_tape_id_first + rows_a*cols_b)
  // Custom only: reads the output adjoints, adds to the input adjoints
  std::function<void(ReverseTape&, int out0)> backward;
  // Custom only, for HessianSweep (inputs in a_ids order):
  // tangent: input tangents -> output tangents
  // backward2: output adjoints + their tangents -> input adjoints + their tangents
  std::function<void(const std::vector<double>& in_dot, std::vector<double>& out_dot)> tangent;
  std::function<void(const std::vector<double>& out_bar, const std::vector<double>& out_bar_dot,
                     std::vector<double>& in_bar, std::vector<double>& in_bar_dot)> backward2;
};

struct ReverseTape {
  std::vector<ROp> op;
  std::vector<int> a;
  std::vector<int> b;
  std::vector<double> val;
  std::vector<double> adj;
  std::vector<uint8_t> is_na; // uint8_t on purpose — avoids vector<bool>.
  std::vector<BlockOp> blocks;

  inline std::size_t size() const noexcept { return op.size(); }

  inline void clear() noexcept {
    op.clear();
    a.clear();
    b.clear();
    val.clear();
    adj.clear();
    is_na.clear();
    blocks.clear();
  }

  // drops everything recorded after (size, nblocks); keeps capacity
  inline void rewind(std::size_t size, std::size_t nblocks) {
    op.resize(size);
    a.resize(size);
    b.resize(size);
    val.resize(size);
    adj.resize(size);
    is_na.resize(size);
    blocks.resize(nblocks);
  }

  inline void reserve(std::size_t n) {
    op.reserve(n);
    a.reserve(n);
    b.reserve(n);
    val.reserve(n);
    adj.reserve(n);
    is_na.reserve(n);
  }

  inline bool node_is_na(int i) const noexcept {
    return is_na[static_cast<std::size_t>(i)] != 0;
  }

  inline int push_node(ROp op_i, int a_i, int b_i, double v_i, bool na_i) {
    op.push_back(op_i);
    a.push_back(a_i);
    b.push_back(b_i);
    val.push_back(v_i);
    adj.push_back(0.0);
    is_na.push_back(static_cast<uint8_t>(na_i));
    return static_cast<int>(op.size() - 1);
  }

  inline int push_const(double v, bool na = false) {
    if (na) {
      v = std::numeric_limits<double>::quiet_NaN();
    }
    return push_node(ROp::Const, -1, -1, v, na);
  }

  inline int push_var(double v, bool na = false) {
    if (na) {
      v = std::numeric_limits<double>::quiet_NaN();
    }
    return push_node(ROp::Var, -1, -1, v, na);
  }

  int push_unary(ROp u, int ai) {
    if (node_is_na(ai)) {
      return push_node(u, ai, -1, std::numeric_limits<double>::quiet_NaN(), true);
    }
    const double x = val[static_cast<std::size_t>(ai)];
    double outv = 0.0;
    switch (u) {
      case ROp::Neg:   outv = -x; break;
      case ROp::Sin:   outv = std::sin(x); break;
      case ROp::Cos:   outv = std::cos(x); break;
      case ROp::Tan:   outv = std::tan(x); break;
      case ROp::Asin:  outv = std::asin(x); break;
      case ROp::Acos:  outv = std::acos(x); break;
      case ROp::Atan:  outv = std::atan(x); break;
      case ROp::Sinh:  outv = std::sinh(x); break;
      case ROp::Cosh:  outv = std::cosh(x); break;
      case ROp::Tanh:  outv = std::tanh(x); break;
      case ROp::Exp:   outv = std::exp(x); break;
      case ROp::Log:   outv = std::log(x); break;
      case ROp::Log10: outv = std::log10(x); break;
      case ROp::Sqrt:  outv = std::sqrt(x); break;
      case ROp::Abs:   outv = std::abs(x); break;
      case ROp::Lgamma:   outv = nmath::log_gamma(x); break;
      case ROp::Digamma:  outv = nmath::digamma_function(x); break;
      case ROp::Trigamma: outv = nmath::trigamma_function(x); break;
      case ROp::Log1p:    outv = std::log1p(x); break;
      case ROp::Expm1:    outv = std::expm1(x); break;
      default:
        ass<"push_unary: unsupported op">(false);
    }
    return push_node(u, ai, -1, outv, false);
  }

  int push_binary(ROp bo, int ai, int bi) {
    if (node_is_na(ai) || node_is_na(bi)) {
      return push_node(bo, ai, bi, std::numeric_limits<double>::quiet_NaN(), true);
    }
    const double x = val[static_cast<std::size_t>(ai)];
    const double y = val[static_cast<std::size_t>(bi)];
    double outv = 0.0;
    switch (bo) {
      case ROp::Add: outv = x + y; break;
      case ROp::Sub: outv = x - y; break;
      case ROp::Mul: outv = x * y; break;
      case ROp::Div: outv = x / y; break;
      case ROp::Pow: outv = std::pow(x, y); break;
      default:
        ass<"push_binary: unsupported op">(false);
    }
    return push_node(bo, ai, bi, outv, false);
  }

  // Block matrix multiply C = A * B, column-major (R convention).
  // A is rows_a x cols_a, B is cols_a x cols_b, C is rows_a x cols_b.
  // All three buffers laid out as A[m,k] = idx[k*rows_a + m], etc.
  // Per side, exactly one of {ids, vals} must be non-empty (the other empty).
  // Returns the head tape id; output cells occupy [head, head + rows_a*cols_b).
  inline int push_matmul(std::size_t rows_a, std::size_t cols_a, std::size_t cols_b,
                         std::vector<int> a_ids, std::vector<double> a_vals,
                         std::vector<int> b_ids, std::vector<double> b_vals) {
    ass<"push_matmul: A side requires exactly one of {ids, vals}">(a_ids.empty() != a_vals.empty());
    ass<"push_matmul: B side requires exactly one of {ids, vals}">(b_ids.empty() != b_vals.empty());
    const std::size_t a_size = a_ids.empty() ? a_vals.size() : a_ids.size();
    const std::size_t b_size = b_ids.empty() ? b_vals.size() : b_ids.size();
    ass<"push_matmul: A size mismatch">(a_size == rows_a * cols_a);
    ass<"push_matmul: B size mismatch">(b_size == cols_a * cols_b);
    const std::size_t out_size = rows_a * cols_b;
    const int block_idx = static_cast<int>(blocks.size());
    // Pre-scan NA per row of A and per column of B. C[i,j] is NA iff
    // any A[i,*] is NA OR any B[*,j] is NA — same poisoning rule as R's %*%.
    // For ids inputs we read the authoritative is_na flag; for vals inputs
    // we treat NaN as NA (the distinction was already lost upstream).
    std::vector<uint8_t> a_row_na(rows_a, 0);
    std::vector<uint8_t> b_col_na(cols_b, 0);
    for (std::size_t i = 0; i < rows_a; ++i) {
      for (std::size_t k = 0; k < cols_a; ++k) {
        const std::size_t idx = k * rows_a + i;
        const bool na_here = a_ids.empty() ? std::isnan(a_vals[idx]) : (is_na[static_cast<std::size_t>(a_ids[idx])] != 0);
        if (na_here) {
          a_row_na[i] = 1; break;
        }
      }
    }
    for (std::size_t j = 0; j < cols_b; ++j) {
      for (std::size_t k = 0; k < cols_a; ++k) {
        const std::size_t idx = j * cols_a + k;
        const bool na_here = b_ids.empty() ? std::isnan(b_vals[idx]) : (is_na[static_cast<std::size_t>(b_ids[idx])] != 0);
        if (na_here) {
          b_col_na[j] = 1; break;
        }
      }
    }

    // Gather (or alias) inputs into contiguous double buffers for dgemm.
    std::vector<double> a_buf;
    std::vector<double> b_buf;
    const double* a_ptr;
    if (a_ids.empty()) {
      a_ptr = a_vals.data();
    } else {
      a_buf.resize(rows_a * cols_a);
      for (std::size_t k = 0; k < a_buf.size(); ++k) {
        a_buf[k] = val[static_cast<std::size_t>(a_ids[k])];
      }
      a_ptr = a_buf.data();
    }
    const double* b_ptr;
    if (b_ids.empty()) {
      b_ptr = b_vals.data();
    } else {
      b_buf.resize(cols_a * cols_b);
      for (std::size_t k = 0; k < b_buf.size(); ++k) {
        b_buf[k] = val[static_cast<std::size_t>(b_ids[k])];
      }
      b_ptr = b_buf.data();
    }
    std::vector<double> out_vals(out_size, 0.0);
    std::vector<uint8_t> out_na(out_size, 0);
    const int Mi = static_cast<int>(rows_a);
    const int Ni = static_cast<int>(cols_b);
    const int Ki = static_cast<int>(cols_a);
    const double alpha = 1.0;
    const double beta = 0.0;
    F77_CALL(dgemm)("N", "N", &Mi, &Ni, &Ki, &alpha,
                    a_ptr, &Mi, b_ptr, &Ki, &beta,
                    out_vals.data(), &Mi FCONE FCONE);
    // Apply NA mask: overwrite poisoned cells (BLAS may have produced finite
    // garbage if the source NA was tracked only by the is_na flag).
    for (std::size_t j = 0; j < cols_b; ++j) {
      for (std::size_t i = 0; i < rows_a; ++i) {
        if (a_row_na[i] || b_col_na[j]) {
          const std::size_t out_idx = j * rows_a + i;
          out_vals[out_idx] = std::numeric_limits<double>::quiet_NaN();
          out_na[out_idx] = 1;
        }
      }
    }
    // Push the M*N output tape nodes. The first is the MatMul head (carries
    // the backward pass for the whole block); the rest are inert BlockSlot
    // markers. Both store block_idx in a[] (NOT a tape id — reverse() looks
    // it up in `blocks`).
    const int head_id = push_node(ROp::MatMul, block_idx, -1, out_vals[0], out_na[0] != 0);
    for (std::size_t k = 1; k < out_size; ++k) {
      push_node(ROp::BlockSlot, block_idx, -1, out_vals[k], out_na[k] != 0);
    }
    BlockOp blk;
    blk.kind = BlockOp::Kind::MatMul;
    blk.rows_a = rows_a;
    blk.cols_a = cols_a;
    blk.cols_b = cols_b;
    blk.a_ids = std::move(a_ids);
    blk.a_vals = std::move(a_vals);
    blk.b_ids = std::move(b_ids);
    blk.b_vals = std::move(b_vals);
    blk.out_tape_id_first = head_id;
    blocks.push_back(std::move(blk));
    return head_id;
  }

  // X is m x n (column-major). transposed=false -> XᵀX (n x n);
  // transposed=true -> XXᵀ (m x m). Single input, so only the a side is used.
  // Pushes d*d output nodes (d = n or m); first is the CrossProd head (carries
  // the block's backward), rest are inert BlockSlot markers. NA poisoning is
  // per-cell like %*%: S[i,j] is NA iff the contracted line i or j has an NA
  // (a column of X for crossprod, a row for tcrossprod). Returns the head id.
  inline int push_crossprod(std::size_t m, std::size_t n,
                            std::vector<int> a_ids, std::vector<double> a_vals,
                            bool transposed) {
    ass<"push_crossprod: requires exactly one of {ids, vals}">(a_ids.empty() != a_vals.empty());
    ass<"push_crossprod: size mismatch">((a_ids.empty() ? a_vals.size() : a_ids.size()) == m * n);
    const std::size_t d = transposed ? m : n; // output is d x d
    const int block_idx = static_cast<int>(blocks.size());

    // NA at flat (column-major) index of X.
    auto x_na = [&](std::size_t idx) {
      return a_ids.empty() ? std::isnan(a_vals[idx])
                           : (is_na[static_cast<std::size_t>(a_ids[idx])] != 0);
    };
    // Per-line NA mask of length d. crossprod line l = column l (entries
    // l*m + k); tcrossprod line l = row l (entries k*m + l).
    std::vector<uint8_t> line_na(d, 0);
    for (std::size_t l = 0; l < d; ++l) {
      const std::size_t contract = transposed ? n : m;
      for (std::size_t k = 0; k < contract; ++k) {
        const std::size_t idx = transposed ? (k * m + l) : (l * m + k);
        if (x_na(idx)) { line_na[l] = 1; break; }
      }
    }

    // Materialize X (m x n) for the forward dgemm.
    std::vector<double> x_buf;
    const double* X;
    if (a_ids.empty()) {
      X = a_vals.data();
    } else {
      x_buf.resize(m * n);
      for (std::size_t k = 0; k < x_buf.size(); ++k) x_buf[k] = val[static_cast<std::size_t>(a_ids[k])];
      X = x_buf.data();
    }

    std::vector<double> out_vals(d * d, 0.0);
    const int mi = static_cast<int>(m);
    const int ni = static_cast<int>(n);
    const double alpha = 1.0, beta = 0.0;
    if (!transposed) // C(n x n) = Xᵀ X ; contraction dim = m
      F77_CALL(dgemm)("T", "N", &ni, &ni, &mi, &alpha, X, &mi, X, &mi, &beta, out_vals.data(), &ni FCONE FCONE);
    else             // C(m x m) = X Xᵀ ; contraction dim = n
      F77_CALL(dgemm)("N", "T", &mi, &mi, &ni, &alpha, X, &mi, X, &mi, &beta, out_vals.data(), &mi FCONE FCONE);

    // Apply NA mask: S[i,j] NA iff line i or line j is NA.
    std::vector<uint8_t> out_na(d * d, 0);
    for (std::size_t j = 0; j < d; ++j) {
      for (std::size_t i = 0; i < d; ++i) {
        if (line_na[i] || line_na[j]) {
          out_vals[j * d + i] = std::numeric_limits<double>::quiet_NaN();
          out_na[j * d + i] = 1;
        }
      }
    }

    const int head_id = push_node(ROp::CrossProd, block_idx, -1, out_vals[0], out_na[0] != 0);
    for (std::size_t k = 1; k < d * d; ++k) {
      push_node(ROp::BlockSlot, block_idx, -1, out_vals[k], out_na[k] != 0);
    }
    BlockOp blk;
    blk.kind = transposed ? BlockOp::Kind::TCrossProd : BlockOp::Kind::CrossProd;
    blk.rows_a = m;
    blk.cols_a = n;
    blk.cols_b = 0;
    blk.a_ids = std::move(a_ids);
    blk.a_vals = std::move(a_vals);
    blk.out_tape_id_first = head_id;
    blocks.push_back(std::move(blk));
    return head_id;
  }

  // Cholesky R = chol(A) (upper, A = R^T R) of an n x n matrix. Pushes n*n
  // output nodes for R; the first is the Chol head (carries the block's
  // backward), the rest are inert BlockSlot markers. Any NA in A poisons the
  // whole result (a factorization with NA is undefined). Returns the head id.
  inline int push_chol(std::size_t n, std::vector<int> a_ids, std::vector<double> a_vals) {
    ass<"push_chol: requires exactly one of {ids, vals}">(a_ids.empty() != a_vals.empty());
    const std::size_t sz = n * n;
    ass<"push_chol: size mismatch">((a_ids.empty() ? a_vals.size() : a_ids.size()) == sz);

    std::vector<double> A(sz);
    bool any_na = false;
    if (a_ids.empty()) {
      for (std::size_t k = 0; k < sz; ++k) { A[k] = a_vals[k]; if (std::isnan(A[k])) any_na = true; }
    } else {
      for (std::size_t k = 0; k < sz; ++k) {
        A[k] = val[static_cast<std::size_t>(a_ids[k])];
        if (is_na[static_cast<std::size_t>(a_ids[k])]) any_na = true;
      }
    }

    std::vector<double> R(sz);
    std::vector<uint8_t> out_na(sz, 0);
    if (any_na) {
      for (std::size_t k = 0; k < sz; ++k) { R[k] = std::numeric_limits<double>::quiet_NaN(); out_na[k] = 1; }
    } else {
      R = A;
      int ni = static_cast<int>(n);
      int info = 0;
      F77_CALL(dpotrf)("U", &ni, R.data(), &ni, &info FCONE);
      ass<"chol: the matrix is not positive definite">(info == 0);
      for (std::size_t c = 0; c < n; ++c)
        for (std::size_t r = c + 1; r < n; ++r)
          R[c * n + r] = 0.0;
    }

    const int block_idx = static_cast<int>(blocks.size());
    const int head_id = push_node(ROp::Chol, block_idx, -1, R[0], out_na[0] != 0);
    for (std::size_t k = 1; k < sz; ++k) {
      push_node(ROp::BlockSlot, block_idx, -1, R[k], out_na[k] != 0);
    }
    BlockOp blk;
    blk.kind = BlockOp::Kind::Chol;
    blk.rows_a = n;
    blk.cols_a = n;
    blk.cols_b = n;
    blk.a_ids = std::move(a_ids);
    blk.a_vals = std::move(a_vals);
    blk.out_tape_id_first = head_id;
    blocks.push_back(std::move(blk));
    return head_id;
  }

  inline int push_det(std::size_t n, std::vector<int> m_ids) {
    ass<"push_det: size mismatch">(m_ids.size() == n * n);
    std::vector<double> M(n * n);
    bool any_na = false;
    for (std::size_t i = 0; i < n*n; ++i) {
      M[i] = val[static_cast<std::size_t>(m_ids[i])];
      if (is_na[static_cast<std::size_t>(m_ids[i])]) any_na = true;
    }
    ass<"det: missing or infinite values in matrix">(!any_na);
    int info = 0;
    std::vector<int> ipiv(n);
    int ni = static_cast<int>(n);
    F77_CALL(dgetrf)(&ni, &ni, M.data(), &ni, ipiv.data(), &info);
    ass<"Error in determinant: illegal argument to dgetrf">(info >= 0);
    double prod = 1.0;
    for (int i = 0; i < ni; ++i) prod *= M[i*ni + i];
    int swaps = 0;
    for (std::size_t i = 0; i < ipiv.size(); ++i) {
      if (ipiv[i] != static_cast<int>(i) + 1) swaps++;
    }
    double detv = (swaps % 2) ? -prod : prod;
    if (info > 0) detv = 0.0; // finite singular
    const int block_idx = static_cast<int>(blocks.size());
    const int head_id = push_node(ROp::Det, block_idx, -1, detv, false);
    BlockOp blk;
    blk.kind = BlockOp::Kind::Det;
    blk.rows_a = n;
    blk.cols_a = n;
    blk.cols_b = 1; // basically b is not existing for determinant
    blk.a_ids  = std::move(m_ids);
    if (info == 0) {
      blk.lu = std::move(M);
      blk.ipiv = std::move(ipiv); 
    }  // skip cache on singular
    blk.out_tape_id_first = head_id;
    blocks.push_back(std::move(blk));
    return head_id;
  }

  // X = A^-1 B, A n x n, B n x k, X n x k (column-major). Pushes n*k output
  // nodes for X; first is the Solve head (carries the block's backward), rest
  // are inert BlockSlot markers. Any NA in A or B poisons the whole result
  // (a solve with NA is undefined). Per side, exactly one of {ids, vals}.
  // Returns the head id.
  inline int push_solve(std::size_t n, std::size_t k,
                        std::vector<int> a_ids, std::vector<double> a_vals,
                        std::vector<int> b_ids, std::vector<double> b_vals) {
    ass<"push_solve: A side requires exactly one of {ids, vals}">(a_ids.empty() != a_vals.empty());
    ass<"push_solve: B side requires exactly one of {ids, vals}">(b_ids.empty() != b_vals.empty());
    ass<"push_solve: A size mismatch">((a_ids.empty() ? a_vals.size() : a_ids.size()) == n * n);
    ass<"push_solve: B size mismatch">((b_ids.empty() ? b_vals.size() : b_ids.size()) == n * k);
    const std::size_t out_size = n * k;

    std::vector<double> A(n * n);
    std::vector<double> X(out_size); // RHS B, overwritten with the solution
    bool any_na = false;
    if (a_ids.empty()) {
      for (std::size_t i = 0; i < n * n; ++i) { A[i] = a_vals[i]; if (std::isnan(A[i])) any_na = true; }
    } else {
      for (std::size_t i = 0; i < n * n; ++i) {
        A[i] = val[static_cast<std::size_t>(a_ids[i])];
        if (is_na[static_cast<std::size_t>(a_ids[i])]) any_na = true;
      }
    }
    if (b_ids.empty()) {
      for (std::size_t i = 0; i < out_size; ++i) { X[i] = b_vals[i]; if (std::isnan(X[i])) any_na = true; }
    } else {
      for (std::size_t i = 0; i < out_size; ++i) {
        X[i] = val[static_cast<std::size_t>(b_ids[i])];
        if (is_na[static_cast<std::size_t>(b_ids[i])]) any_na = true;
      }
    }

    std::vector<uint8_t> out_na(out_size, 0);
    std::vector<int> ipiv; // populated only when factorized (non-NA); cached for backward
    if (any_na) {
      for (std::size_t i = 0; i < out_size; ++i) { X[i] = std::numeric_limits<double>::quiet_NaN(); out_na[i] = 1; }
    } else {
      int ni = static_cast<int>(n), ki = static_cast<int>(k), info = 0;
      ipiv.assign(n, 0);
      F77_CALL(dgetrf)(&ni, &ni, A.data(), &ni, ipiv.data(), &info); // A overwritten with LU
      ass<"solve: matrix is exactly singular">(info == 0);
      F77_CALL(dgetrs)("N", &ni, &ki, A.data(), &ni, ipiv.data(), X.data(), &ni, &info FCONE);
      ass<"solve: triangular solve failed">(info == 0);
    }

    const int block_idx = static_cast<int>(blocks.size());
    const int head_id = push_node(ROp::Solve, block_idx, -1, X[0], out_na[0] != 0);
    for (std::size_t i = 1; i < out_size; ++i) {
      push_node(ROp::BlockSlot, block_idx, -1, X[i], out_na[i] != 0);
    }
    BlockOp blk;
    blk.kind = BlockOp::Kind::Solve;
    blk.rows_a = n;
    blk.cols_a = n;
    blk.cols_b = k;
    blk.a_ids = std::move(a_ids);
    blk.a_vals = std::move(a_vals);
    blk.b_ids = std::move(b_ids);
    blk.b_vals = std::move(b_vals);
    if (!any_na) { blk.lu = std::move(A); blk.ipiv = std::move(ipiv); } // A now holds LU
    blk.out_tape_id_first = head_id;
    blocks.push_back(std::move(blk));
    return head_id;
  }

  // X = A^-1 B with A triangular n x n (upper=true -> backsolve, R x = b;
  // upper=false -> forwardsolve, L x = b). B/X are n x k. No factorization: A
  // is already the triangular factor and is reused unchanged in the backward
  // pass. Triangularity is trusted (dtrsm ignores the other triangle), matching
  // R. Any NA in A or B poisons the whole result. Pushes n*k output nodes; the
  // first is the TriSolve head, the rest inert BlockSlot markers. Returns head id.
  inline int push_trisolve(std::size_t n, std::size_t k,
                           std::vector<int> a_ids, std::vector<double> a_vals,
                           std::vector<int> b_ids, std::vector<double> b_vals,
                           bool upper) {
    ass<"push_trisolve: A side requires exactly one of {ids, vals}">(a_ids.empty() != a_vals.empty());
    ass<"push_trisolve: B side requires exactly one of {ids, vals}">(b_ids.empty() != b_vals.empty());
    ass<"push_trisolve: A size mismatch">((a_ids.empty() ? a_vals.size() : a_ids.size()) == n * n);
    ass<"push_trisolve: B size mismatch">((b_ids.empty() ? b_vals.size() : b_ids.size()) == n * k);
    const std::size_t out_size = n * k;

    std::vector<double> A(n * n);
    std::vector<double> X(out_size); // RHS B, overwritten with the solution
    bool any_na = false;
    if (a_ids.empty()) {
      for (std::size_t i = 0; i < n * n; ++i) { A[i] = a_vals[i]; if (std::isnan(A[i])) any_na = true; }
    } else {
      for (std::size_t i = 0; i < n * n; ++i) {
        A[i] = val[static_cast<std::size_t>(a_ids[i])];
        if (is_na[static_cast<std::size_t>(a_ids[i])]) any_na = true;
      }
    }
    if (b_ids.empty()) {
      for (std::size_t i = 0; i < out_size; ++i) { X[i] = b_vals[i]; if (std::isnan(X[i])) any_na = true; }
    } else {
      for (std::size_t i = 0; i < out_size; ++i) {
        X[i] = val[static_cast<std::size_t>(b_ids[i])];
        if (is_na[static_cast<std::size_t>(b_ids[i])]) any_na = true;
      }
    }

    std::vector<uint8_t> out_na(out_size, 0);
    if (any_na) {
      for (std::size_t i = 0; i < out_size; ++i) { X[i] = std::numeric_limits<double>::quiet_NaN(); out_na[i] = 1; }
    } else {
      // dtrsm has no singularity check of its own (unlike dgetrf/dpotrf, it
      // takes no info parameter) -- a zero diagonal entry silently divides by
      // zero during substitution, so it has to be checked here explicitly.
      for (std::size_t i = 0; i < n; ++i) {
        if (upper) {
          ass<"backsolve: matrix is exactly singular (zero on the diagonal)">(A[i * n + i] != 0.0);
        } else {
          ass<"forwardsolve: matrix is exactly singular (zero on the diagonal)">(A[i * n + i] != 0.0);
        }
      }
      int ni = static_cast<int>(n), ki = static_cast<int>(k);
      const double one = 1.0;
      F77_CALL(dtrsm)("L", upper ? "U" : "L", "N", "N", &ni, &ki, &one,
                      A.data(), &ni, X.data(), &ni FCONE FCONE FCONE FCONE);
    }

    const int block_idx = static_cast<int>(blocks.size());
    const int head_id = push_node(ROp::TriSolve, block_idx, -1, X[0], out_na[0] != 0);
    for (std::size_t i = 1; i < out_size; ++i) {
      push_node(ROp::BlockSlot, block_idx, -1, X[i], out_na[i] != 0);
    }
    BlockOp blk;
    blk.kind = upper ? BlockOp::Kind::BackSolve : BlockOp::Kind::ForwardSolve;
    blk.rows_a = n;
    blk.cols_a = n;
    blk.cols_b = k;
    blk.a_ids = std::move(a_ids);
    blk.a_vals = std::move(a_vals);
    blk.b_ids = std::move(b_ids);
    blk.b_vals = std::move(b_vals);
    blk.out_tape_id_first = head_id;
    blocks.push_back(std::move(blk));
    return head_id;
  }

  // vals.size() output nodes (head Custom, rest BlockSlot); returns the head id.
  // input_ids: every output may depend on every input (sparsity walk)
  inline int push_custom(const std::vector<double>& vals, const std::vector<uint8_t>& na,
                         std::vector<int> input_ids,
                         std::function<void(ReverseTape&, int out0)> backward,
                         decltype(BlockOp::tangent) tangent = {},
                         decltype(BlockOp::backward2) backward2 = {}) {
    ass<"push_custom: no outputs">(!vals.empty() && vals.size() == na.size());
    const int block_idx = static_cast<int>(blocks.size());
    const int head_id = push_node(ROp::Custom, block_idx, -1, vals[0], na[0] != 0);
    for (std::size_t i = 1; i < vals.size(); ++i) {
      push_node(ROp::BlockSlot, block_idx, -1, vals[i], na[i] != 0);
    }
    BlockOp blk;
    blk.kind = BlockOp::Kind::Custom;
    blk.rows_a = vals.size();
    blk.cols_a = 0;
    blk.cols_b = 1;
    blk.a_ids = std::move(input_ids);
    blk.out_tape_id_first = head_id;
    blk.backward = std::move(backward);
    blk.tangent = std::move(tangent);
    blk.backward2 = std::move(backward2);
    blocks.push_back(std::move(blk));
    return head_id;
  }

  void reverse(int out) {
    std::fill(adj.begin(), adj.end(), 0.0);
    adj[static_cast<std::size_t>(out)] = 1.0;
    reverse_range(size(), 0);
  }

  // sweeps the nodes [lo, hi) backwards; adj has to be seeded by the caller
  void reverse_range(std::size_t hi, std::size_t lo) {
    for (std::size_t ii = hi; ii-- > lo;) {
      // MatMul head nodes must always fire — the head propagates adjoints
      // for ALL output cells of the block, not just its own cell.
      // Per-cell NA is handled inside the case by reading is_na per output id.
      if (is_na[ii] && op[ii] != ROp::MatMul && op[ii] != ROp::CrossProd) continue;
      const double w = adj[ii];
      const ROp op_i = op[ii];
      // NOTE: zero adjoint -> skip: a node not reaching the output would add
      // 0 * Inf = NaN (e.g. 1 / x at x = 0). Block heads read all their cells.
      if (w == 0.0 && op_i < ROp::MatMul) continue;
      const int ai = a[ii];
      const int bi = b[ii];
      switch (op_i) {
        case ROp::Add:
          adj[static_cast<std::size_t>(ai)] += w;
          adj[static_cast<std::size_t>(bi)] += w;
          break;
        case ROp::Sub:
          adj[static_cast<std::size_t>(ai)] += w;
          adj[static_cast<std::size_t>(bi)] -= w;
          break;
        case ROp::Mul:
          adj[static_cast<std::size_t>(ai)] += w * val[static_cast<std::size_t>(bi)];
          adj[static_cast<std::size_t>(bi)] += w * val[static_cast<std::size_t>(ai)];
          break;
        case ROp::Div: {
          const double x = val[static_cast<std::size_t>(ai)];
          const double y = val[static_cast<std::size_t>(bi)];
          adj[static_cast<std::size_t>(ai)] += w / y;
          adj[static_cast<std::size_t>(bi)] += w * (-x) / (y * y);
          break;
        }
        case ROp::Neg:
          adj[static_cast<std::size_t>(ai)] += -w;
          break;
        case ROp::Sin: {
          const double x = val[static_cast<std::size_t>(ai)];
          adj[static_cast<std::size_t>(ai)] += w * std::cos(x);
          break;
        }
        case ROp::Cos: {
          const double x = val[static_cast<std::size_t>(ai)];
          adj[static_cast<std::size_t>(ai)] += w * (-std::sin(x));
          break;
        }
        case ROp::Tan: {
          const double x = val[static_cast<std::size_t>(ai)];
          const double c = std::cos(x);
          adj[static_cast<std::size_t>(ai)] += w * (1.0 / (c * c));
          break;
        }
        case ROp::Asin: {
          const double x = val[static_cast<std::size_t>(ai)];
          adj[static_cast<std::size_t>(ai)] += w * (1.0 / std::sqrt(1.0 - x * x));
          break;
        }
        case ROp::Acos: {
          const double x = val[static_cast<std::size_t>(ai)];
          adj[static_cast<std::size_t>(ai)] += w * (-1.0 / std::sqrt(1.0 - x * x));
          break;
        }
        case ROp::Atan: {
          const double x = val[static_cast<std::size_t>(ai)];
          adj[static_cast<std::size_t>(ai)] += w * (1.0 / (1.0 + x * x));
          break;
        }
        case ROp::Sinh: {
          const double x = val[static_cast<std::size_t>(ai)];
          adj[static_cast<std::size_t>(ai)] += w * std::cosh(x);
          break;
        }
        case ROp::Cosh: {
          const double x = val[static_cast<std::size_t>(ai)];
          adj[static_cast<std::size_t>(ai)] += w * std::sinh(x);
          break;
        }
        case ROp::Tanh: {
          const double x = val[static_cast<std::size_t>(ai)];
          const double t = std::tanh(x);
          adj[static_cast<std::size_t>(ai)] += w * (1.0 - t * t);
          break;
        }
        case ROp::Exp:
          adj[static_cast<std::size_t>(ai)] += w * val[ii];
          break;
        case ROp::Log: {
          const double x = val[static_cast<std::size_t>(ai)];
          adj[static_cast<std::size_t>(ai)] += w * (1.0 / x);
          break;
        }
        case ROp::Log10: {
          const double x = val[static_cast<std::size_t>(ai)];
          adj[static_cast<std::size_t>(ai)] += w * (1.0 / (x * std::log(10.0)));
          break;
        }
        case ROp::Sqrt: {
          const double y = val[ii];
          adj[static_cast<std::size_t>(ai)] += w * (0.5 / y);
          break;
        }
        case ROp::Abs: {
          const double x = val[static_cast<std::size_t>(ai)];
          adj[static_cast<std::size_t>(ai)] += w * (x >= 0.0 ? 1.0 : -1.0);
          break;
        }
        case ROp::Lgamma: {
          const double x = val[static_cast<std::size_t>(ai)];
          adj[static_cast<std::size_t>(ai)] += w * nmath::digamma_function(x);
          break;
        }
        case ROp::Digamma: {
          const double x = val[static_cast<std::size_t>(ai)];
          adj[static_cast<std::size_t>(ai)] += w * nmath::trigamma_function(x);
          break;
        }
        case ROp::Trigamma: {
          const double x = val[static_cast<std::size_t>(ai)];
          adj[static_cast<std::size_t>(ai)] += w * nmath::polygamma_function(x, 2);
          break;
        }
        case ROp::Log1p: {
          const double x = val[static_cast<std::size_t>(ai)];
          adj[static_cast<std::size_t>(ai)] += w * (1.0 / (1.0 + x));
          break;
        }
        case ROp::Expm1:
          adj[static_cast<std::size_t>(ai)] += w * (val[ii] + 1.0);
          break;
        case ROp::Pow: {
          const double x = val[ai];
          const double y = val[bi];
          const double f = val[ii];
          // base adjoint: y * x^(y-1), not y*f/x  (finite at x=0 for y>=1)
          adj[ai] += w * (y * std::pow(x, y - 1.0));
          // exponent adjoint: x^y * log(x), guarded for x>0
          if (x > 0.0)
            adj[bi] += w * (f * std::log(x));
          break;
        }
        case ROp::MatMul: {
          // ai is the index into `blocks`, NOT a tape id.
          const BlockOp& blk = blocks[static_cast<std::size_t>(ai)];
          const std::size_t M = blk.rows_a;
          const std::size_t K = blk.cols_a;
          const std::size_t N = blk.cols_b;
          const std::size_t out0 = static_cast<std::size_t>(blk.out_tape_id_first);
          // dC: copy output adjoints, zeroing NA cells (NA outputs have no
          // sensitivity to inputs).
          std::vector<double> dC(M * N);
          for (std::size_t k = 0; k < M * N; ++k) {
            dC[k] = is_na[out0 + k] ? 0.0 : adj[out0 + k];
          }
          // Materialize A and B as contiguous column-major double buffers.
          std::vector<double> a_buf;
          std::vector<double> b_buf;
          const double* A_ptr;
          if (blk.a_ids.empty()) {
            A_ptr = blk.a_vals.data();
          } else {
            a_buf.resize(M * K);
            for (std::size_t k = 0; k < a_buf.size(); ++k) {
              a_buf[k] = val[static_cast<std::size_t>(blk.a_ids[k])];
            }
            A_ptr = a_buf.data();
          }
          const double* B_ptr;
          if (blk.b_ids.empty()) {
            B_ptr = blk.b_vals.data();
          } else {
            b_buf.resize(K * N);
            for (std::size_t k = 0; k < b_buf.size(); ++k) {
              b_buf[k] = val[static_cast<std::size_t>(blk.b_ids[k])];
            }
            B_ptr = b_buf.data();
          }
          const int Mi = static_cast<int>(M);
          const int Ni = static_cast<int>(N);
          const int Ki = static_cast<int>(K);
          const double one = 1.0;
          const double zero = 0.0;
          // dA = dC * Bᵀ ;   shape (M x K) = (M x N) * (N x K stored as K x N transposed)
          if (!blk.a_ids.empty()) {
            std::vector<double> dA(M * K, 0.0);
            F77_CALL(dgemm)("N", "T", &Mi, &Ki, &Ni, &one,
                            dC.data(), &Mi, B_ptr, &Ki, &zero,
                            dA.data(), &Mi FCONE FCONE);
            for (std::size_t k = 0; k < M * K; ++k) {
              adj[static_cast<std::size_t>(blk.a_ids[k])] += dA[k];
            }
          }
          // dB = Aᵀ * dC ;   shape (K x N) = (K x M stored as M x K transposed) * (M x N)
          if (!blk.b_ids.empty()) {
            std::vector<double> dB(K * N, 0.0);
            F77_CALL(dgemm)("T", "N", &Ki, &Ni, &Mi, &one,
                            A_ptr, &Mi, dC.data(), &Mi, &zero,
                            dB.data(), &Ki FCONE FCONE);
            for (std::size_t k = 0; k < K * N; ++k) {
              adj[static_cast<std::size_t>(blk.b_ids[k])] += dB[k];
            }
          }
          break;
        }
        case ROp::CrossProd: {
          // ai is the index into `blocks`. S = XᵀX (crossprod) or XXᵀ
          // (tcrossprod). Both have the same adjoint up to a transpose:
          //   crossprod  : Xbar = X (Sbar + Sbarᵀ)
          //   tcrossprod : Xbar = (Sbar + Sbarᵀ) X
          // Sbar+Sbarᵀ (not 2 Sbar): the incoming adjoint need not be symmetric.
          const BlockOp& blk = blocks[static_cast<std::size_t>(ai)];
          if (blk.a_ids.empty()) break; // constant input: no gradient
          const bool tr = (blk.kind == BlockOp::Kind::TCrossProd);
          const std::size_t m = blk.rows_a;
          const std::size_t n = blk.cols_a;
          const std::size_t d = tr ? m : n; // output is d x d
          const std::size_t out0 = static_cast<std::size_t>(blk.out_tape_id_first);

          // W = Sbar + Sbarᵀ (d x d), zeroing NA cells.
          std::vector<double> W(d * d);
          for (std::size_t c = 0; c < d; ++c) {
            for (std::size_t r = 0; r < d; ++r) {
              const double s_rc = is_na[out0 + c * d + r] ? 0.0 : adj[out0 + c * d + r];
              const double s_cr = is_na[out0 + r * d + c] ? 0.0 : adj[out0 + r * d + c];
              W[c * d + r] = s_rc + s_cr;
            }
          }
          // X (m x n) from tape values.
          std::vector<double> X(m * n);
          for (std::size_t k = 0; k < m * n; ++k) X[k] = val[static_cast<std::size_t>(blk.a_ids[k])];

          std::vector<double> Xbar(m * n, 0.0);
          const int mi = static_cast<int>(m);
          const int ni = static_cast<int>(n);
          const double one = 1.0, zero = 0.0;
          if (!tr) // Xbar(m x n) = X(m x n) W(n x n)
            F77_CALL(dgemm)("N", "N", &mi, &ni, &ni, &one, X.data(), &mi, W.data(), &ni, &zero, Xbar.data(), &mi FCONE FCONE);
          else     // Xbar(m x n) = W(m x m) X(m x n)
            F77_CALL(dgemm)("N", "N", &mi, &ni, &mi, &one, W.data(), &mi, X.data(), &mi, &zero, Xbar.data(), &mi FCONE FCONE);

          for (std::size_t k = 0; k < m * n; ++k) {
            adj[static_cast<std::size_t>(blk.a_ids[k])] += Xbar[k];
          }
          break;
        }
        case ROp::Chol: {
          // ai is the index into `blocks`. R = chol(A) (upper), A = R^T R.
          // Reverse: X = R^-1 Phi_U(Rbar R^T) R^-T, then the input adjoint is
          // strictly-upper(X + X^T) + diag(X) (dpotrf reads only the upper
          // triangle, so the lower input adjoints stay 0).
          const BlockOp& blk = blocks[static_cast<std::size_t>(ai)];
          if (blk.a_ids.empty()) break; // constant input: no gradient
          const std::size_t n = blk.rows_a;
          const std::size_t out0 = static_cast<std::size_t>(blk.out_tape_id_first);
          const std::size_t sz = n * n;

          std::vector<double> R(sz);
          for (std::size_t k = 0; k < sz; ++k) R[k] = val[out0 + k];
          // Rbar: upper triangle only (lower R is a structural zero)
          std::vector<double> M(sz, 0.0);
          for (std::size_t c = 0; c < n; ++c)
            for (std::size_t r = 0; r <= c; ++r)
              M[c * n + r] = is_na[out0 + c * n + r] ? 0.0 : adj[out0 + c * n + r];

          const int ni = static_cast<int>(n);
          const double one = 1.0, zero = 0.0;
          // M <- Rbar R^T
          std::vector<double> tmp(sz, 0.0);
          F77_CALL(dgemm)("N", "T", &ni, &ni, &ni, &one, M.data(), &ni, R.data(), &ni, &zero, tmp.data(), &ni FCONE FCONE);
          M.swap(tmp);
          // Phi_U(M): strictly-lower -> 0, diagonal halved
          for (std::size_t c = 0; c < n; ++c) {
            M[c * n + c] *= 0.5;
            for (std::size_t r = c + 1; r < n; ++r) M[c * n + r] = 0.0;
          }
          // M <- R^-1 M : solve R Y = M ; then M <- M R^-T : solve X R^T = Y
          F77_CALL(dtrsm)("L", "U", "N", "N", &ni, &ni, &one, R.data(), &ni, M.data(), &ni FCONE FCONE FCONE FCONE);
          F77_CALL(dtrsm)("R", "U", "T", "N", &ni, &ni, &one, R.data(), &ni, M.data(), &ni FCONE FCONE FCONE FCONE);
          // Abar = strictly-upper(X + X^T) + diag(X); scatter into input adjoints
          for (std::size_t c = 0; c < n; ++c) {
            for (std::size_t r = 0; r <= c; ++r) {
              const std::size_t idx = c * n + r;
              const double g = (r == c) ? M[idx] : (M[idx] + M[r * n + c]);
              if (g != 0.0) adj[static_cast<std::size_t>(blk.a_ids[idx])] += g;
            }
          }
          break;
        }
        case ROp::Det: {
          const BlockOp& blk = blocks[static_cast<std::size_t>(ai)];
          if (blk.lu.empty()) break; // singular: no cached factor, no gradient
          const std::size_t n = blk.rows_a;
          const double ybar = adj[ii];
          const double detv = val[ii];
          std::vector<double> Ainv(n*n, 0.0);
          for (std::size_t d = 0; d < n; ++d) Ainv[d*n + d] = 1.0;
          const int ni = static_cast<int>(n);
          int info = 0;
          F77_CALL(dgetrs)("T", &ni, &ni, blk.lu.data(), &ni, blk.ipiv.data(),
                           Ainv.data(), &ni, &info FCONE);
          ass<"det(backward): triangular solve failed">(info == 0);
          const double scale = ybar * detv;
          for (std::size_t k = 0; k < n*n; ++k) {
            adj[static_cast<std::size_t>(blk.a_ids[k])] += scale * Ainv[k];
          }
          break;
        }
        case ROp::Solve: {
          // ai is the index into `blocks`. X = A^-1 B (A n x n, B/X n x k).
          // Reverse: G = A^-T Xbar (solve A^T G = Xbar); then Bbar += G and
          // Abar += -G X^T.
          const BlockOp& blk = blocks[static_cast<std::size_t>(ai)];
          const bool a_tracked = !blk.a_ids.empty();
          const bool b_tracked = !blk.b_ids.empty();
          if (!a_tracked && !b_tracked) break; // both constant: no gradient
          const std::size_t n = blk.rows_a;
          const std::size_t k = blk.cols_b;
          const std::size_t out0 = static_cast<std::size_t>(blk.out_tape_id_first);

          // X (solution) from the output tape values
          std::vector<double> X(n * k);
          for (std::size_t i = 0; i < n * k; ++i) X[i] = val[out0 + i];
          // G starts as Xbar (output adjoints), zeroing NA cells
          std::vector<double> G(n * k);
          for (std::size_t i = 0; i < n * k; ++i) G[i] = is_na[out0 + i] ? 0.0 : adj[out0 + i];

          // Reuse the LU factors cached at forward time (A values are fixed
          // between forward and reverse) to solve A^T G = Xbar.
          int ni = static_cast<int>(n), ki = static_cast<int>(k), info = 0;
          F77_CALL(dgetrs)("T", &ni, &ki, blk.lu.data(), &ni, blk.ipiv.data(), G.data(), &ni, &info FCONE);
          ass<"solve(backward): triangular solve failed">(info == 0);

          // Bbar += G
          if (b_tracked) {
            for (std::size_t i = 0; i < n * k; ++i) {
              adj[static_cast<std::size_t>(blk.b_ids[i])] += G[i];
            }
          }
          // Abar += -G X^T   (n x n) = (n x k) * (n x k)^T
          if (a_tracked) {
            std::vector<double> Abar(n * n, 0.0);
            const double neg_one = -1.0, zero = 0.0;
            F77_CALL(dgemm)("N", "T", &ni, &ni, &ki, &neg_one,
                            G.data(), &ni, X.data(), &ni, &zero,
                            Abar.data(), &ni FCONE FCONE);
            for (std::size_t i = 0; i < n * n; ++i) {
              adj[static_cast<std::size_t>(blk.a_ids[i])] += Abar[i];
            }
          }
          break;
        }
        case ROp::TriSolve: {
          // ai is the index into `blocks`. X = A^-1 B with A triangular.
          // Reverse: G = A^-T Xbar (triangular solve, same UPLO, TRANSA='T');
          // then Bbar += G and Abar += triangle(-G X^T) — masked to the used
          // triangle, since the other triangle of A is never read.
          const BlockOp& blk = blocks[static_cast<std::size_t>(ai)];
          const bool a_tracked = !blk.a_ids.empty();
          const bool b_tracked = !blk.b_ids.empty();
          if (!a_tracked && !b_tracked) break; // both constant: no gradient
          const bool upper = (blk.kind == BlockOp::Kind::BackSolve);
          const std::size_t n = blk.rows_a;
          const std::size_t k = blk.cols_b;
          const std::size_t out0 = static_cast<std::size_t>(blk.out_tape_id_first);

          std::vector<double> X(n * k);
          for (std::size_t i = 0; i < n * k; ++i) X[i] = val[out0 + i];
          std::vector<double> G(n * k);
          for (std::size_t i = 0; i < n * k; ++i) G[i] = is_na[out0 + i] ? 0.0 : adj[out0 + i];

          // A (the triangular factor) from ids/vals — fixed forward->reverse.
          std::vector<double> A(n * n);
          if (blk.a_ids.empty()) A = blk.a_vals;
          else for (std::size_t i = 0; i < n * n; ++i) A[i] = val[static_cast<std::size_t>(blk.a_ids[i])];

          // G <- A^-T Xbar : solve A^T G = Xbar (same UPLO, transposed)
          int ni = static_cast<int>(n), ki = static_cast<int>(k);
          const double one = 1.0;
          F77_CALL(dtrsm)("L", upper ? "U" : "L", "T", "N", &ni, &ki, &one,
                          A.data(), &ni, G.data(), &ni FCONE FCONE FCONE FCONE);

          // Bbar += G
          if (b_tracked) {
            for (std::size_t i = 0; i < n * k; ++i) {
              adj[static_cast<std::size_t>(blk.b_ids[i])] += G[i];
            }
          }
          // Abar += triangle(-G X^T)  (n x n) = (n x k) * (n x k)^T
          if (a_tracked) {
            std::vector<double> Abar(n * n, 0.0);
            const double neg_one = -1.0, zero = 0.0;
            F77_CALL(dgemm)("N", "T", &ni, &ni, &ki, &neg_one,
                            G.data(), &ni, X.data(), &ni, &zero,
                            Abar.data(), &ni FCONE FCONE);
            for (std::size_t c = 0; c < n; ++c) {
              for (std::size_t r = 0; r < n; ++r) {
                const bool keep = upper ? (r <= c) : (r >= c);
                if (keep) adj[static_cast<std::size_t>(blk.a_ids[c * n + r])] += Abar[c * n + r];
              }
            }
          }
          break;
        }
        case ROp::Custom: {
          // copy: the callback records on this tape, blocks may reallocate
          auto backward = blocks[static_cast<std::size_t>(ai)].backward;
          backward(*this, static_cast<int>(ii));
          break;
        }
        case ROp::BlockSlot:
          // No-op — the head handles all input adjoints in one pass.
          break;
        default:
          // Var / Const: no adjoint propagation
          break;
      }
    }
  }
};

// MinGW: namespace-scope `inline thread_local` collides across Translation units
// (TLS init wrapper not weak). Hide in inline fn; macro keeps `.` syntax.
inline ReverseTape& TAPE_INTERN_ref() {
  thread_local ReverseTape instance;
  return instance;
}
#define TAPE_INTERN TAPE_INTERN_ref()

// rewinds a local recording also when an exception leaves it half written
struct TapeGuard {
  ReverseTape& tape;
  const std::size_t start;
  const std::size_t blocks_start;
  explicit TapeGuard(ReverseTape& t) : tape(t), start(t.size()), blocks_start(t.blocks.size()) {}
  TapeGuard(const TapeGuard&) = delete;
  TapeGuard& operator=(const TapeGuard&) = delete;
  ~TapeGuard() { tape.rewind(start, blocks_start); }
};

/*
--------------------------------------------------------------------------------------------------
Scalar types (First dispatch layer)
--------------------------------------------------------------------------------------------------
*/
struct Logical;
struct Integer;
struct Double;
struct Dual;
struct ReverseDouble;
struct LogicalRef;
struct IntegerRef;
struct DoubleRef;
struct DualRef;

/*
--------------------------------------------------------------------------------------------------
Casting scalar types
- from_ast_scalar converts etr::Scalars to raw C++ scalars
- to_ast_scalar converts double, int, and bool to Double, Integer, and Logical respectivly
- to_ast_scalar converts LogicalRef, IntegerRef, DoubleRef, and DualRef to
  Logical, Integer, Double, and Dual. ReverseDouble has no reference wrapper:
  a ReverseDouble is already an 8-byte handle into the tape.
--------------------------------------------------------------------------------------------------
*/
template<typename T>
struct from_ast_scalar {
  using type = T;
};
template<> struct from_ast_scalar<Double>  { using type = double;  };
template<> struct from_ast_scalar<Integer>     { using type = int; };
template<> struct from_ast_scalar<Logical>    { using type = int; };
template<> struct from_ast_scalar<ReverseDouble> { using type = double; };
template<typename T>
using from_ast_scalar_t = typename from_ast_scalar<T>::type;

template<typename T>
struct to_ast_scalar {
  using type = T;
};
template<> struct to_ast_scalar<double>  { using type = Double;  };
template<> struct to_ast_scalar<int>     { using type = Integer; };
template<> struct to_ast_scalar<bool>    { using type = Logical; };

template<> struct to_ast_scalar<LogicalRef>  { using type = Logical; };
template<> struct to_ast_scalar<IntegerRef>  { using type = Integer; };
template<> struct to_ast_scalar<DoubleRef>   { using type = Double;  };
template<> struct to_ast_scalar<DualRef>     { using type = Dual;    };

template<typename T>
using to_ast_scalar_t = typename to_ast_scalar<T>::type;

/*
--------------------------------------------------------------------------------------------------
Common type of scalar types
determine the common type of two etr::Scalars
--------------------------------------------------------------------------------------------------
*/
template<typename T>
using bare_t = std::remove_cv_t<std::remove_reference_t<T>>;

enum class ScalarRank { LogicalRef, IntegerRef, DoubleRef, DualRef, Logical, Integer, Double, Dual, ReverseDouble };

template <class T> struct scalar_rank {
  static constexpr int value = -1;
};

template<> struct scalar_rank<Logical> { static constexpr auto value = ScalarRank::Logical; };
template<> struct scalar_rank<Integer> { static constexpr auto value = ScalarRank::Integer; };
template<> struct scalar_rank<Double>  { static constexpr auto value = ScalarRank::Double; };
template<> struct scalar_rank<Dual>    { static constexpr auto value = ScalarRank::Dual; };
template<> struct scalar_rank<ReverseDouble> { static constexpr auto value = ScalarRank::ReverseDouble; }; // highest

template<typename L, typename R>
using common_scalar = std::conditional_t<
(static_cast<int>(scalar_rank<L>::value) >=
static_cast<int>(scalar_rank<R>::value)), L, R>;

template<typename L, typename R>
struct common_type {
  using type = common_scalar<
  bare_t<to_ast_scalar_t<L>>,
  bare_t<to_ast_scalar_t<R>>
  >;
};

template<typename L, typename R>
using common_type_t = typename common_type<L, R>::type;

/*
--------------------------------------------------------------------------------------------------
Concepts for sclars
- is it a scalar --> IsArith
- is it a scalar reference --> IsArithRef
- IsXY where XY can any scalar or scalar reference
--------------------------------------------------------------------------------------------------
*/
template<typename T> concept IsArith =
IS<bare_t<T>, Logical> ||
IS<bare_t<T>, Integer> ||
IS<bare_t<T>, Double> ||
IS<bare_t<T>, ReverseDouble> ||
IS<bare_t<T>, Dual>;
template <typename T> constexpr bool IsArithV = IsArith<T>;

// Concept to detect refs to scalars
template<typename T> concept IsArithRef =
IS<bare_t<T>, LogicalRef> ||
IS<bare_t<T>, IntegerRef> ||
IS<bare_t<T>, DoubleRef> ||
IS<bare_t<T>, DualRef>;
template <typename T> constexpr bool IsArithRefV = IsArithRef<T>;

template<typename T> concept IsDouble = IS<T, Double>;
template<typename T> concept IsInteger = IS<T, Integer>;
template<typename T> concept IsLogical = IS<T, Logical>;
template<typename T> concept IsDual = IS<T, Dual>;
template<typename T> concept IsReverseDouble = IS<T, ReverseDouble>;

template<typename T> concept IsDoubleRef = IS<T, DoubleRef>;
template<typename T> concept IsIntegerRef = IS<T, IntegerRef>;
template<typename T> concept IsLogicalRef = IS<T, LogicalRef>;
template<typename T> concept IsDualRef = IS<T, DualRef>;

/*
--------------------------------------------------------------------------------------------------
Check for is scalars
- is scalar like either scalar or a scalar reference
--> basically AllScalarIndices and HasNonScalarIndex are required in preserved subsetting
--------------------------------------------------------------------------------------------------
*/
template <typename T> concept IsScalarLike = requires(T t) {
typename T;
requires IsArithV<T> || IsArithRefV<T>;
};
template <typename T> concept IsScalarOrScalarRef = requires(T t) {
typename T;
requires IsArithV<T> || IsArithRefV<T>;
};
template <typename I>
concept ScalarIndex =
IsScalarLike<I> &&
!IsLogical<I> &&
!IsLogicalRef<I>;

template <typename... Args>
concept NonEmpty = (sizeof...(Args) > 0);

template <typename... Args>
concept AllScalarIndices = NonEmpty<Args...> && (ScalarIndex<Args> && ...);

template <typename... Args>
concept HasNonScalarIndex = (!ScalarIndex<Args> || ...);

// NA as in R, no flag (development/Plans/na_sentinel.md):
// integer/logical: INT_MIN; double: NaN whose low word is 1954 (R's NA_real_)
inline constexpr int NA_INT = std::numeric_limits<int>::min();
inline double na_real() {
  const std::uint64_t bits = 0x7FF00000000007A2ULL;
  double d;
  std::memcpy(&d, &bits, sizeof d);
  return d;
}
// R_IsNA; any other NaN is NaN
inline bool is_na_real(double x) {
  if (!std::isnan(x)) return false;
  std::uint64_t bits;
  std::memcpy(&bits, &x, sizeof bits);
  return (bits & 0xFFFFFFFFULL) == 1954;
}

// static_cast<int> on a NaN/Inf/out-of-range double is UB (caught by
// UBSan on CRAN's M1 check). R's as.integer() maps these to NA instead.
inline int double_to_int_na(double v) {
  if (!std::isfinite(v) ||
      v <= static_cast<double>(NA_INT) ||
      v > static_cast<double>(std::numeric_limits<int>::max())) {
    return NA_INT;
  }
  return static_cast<int>(v);
}

struct Logical {
  int val; // R's layout: 0, 1 or NA_INT
  inline operator bool() const {
    ass<"missing value where TRUE/FALSE needed">(val != NA_INT);
    return val != 0;
  }
  inline Logical();
  inline Logical(bool v);
  // NOTE: int and double too, otherwise Logical(get_val(x)) turns NA_INT into TRUE
  inline Logical(int v);
  inline Logical(double v);
  inline Logical(Integer v);
  inline Logical(Double v);
  inline Logical(Dual v);
  inline Logical(ReverseDouble v);
  inline Integer operator+(const Logical&) const;
  inline Integer operator-(const Logical&) const;
  inline Integer operator%(const Logical&) const;
  inline Integer idiv(const Logical&) const;
  inline Integer operator*(const Logical&) const;
  inline Double operator/(const Logical&) const;
  inline Double pow(const Logical&) const;
  inline Logical operator==(const Logical&) const;
  inline Logical operator<(const Logical&) const;
  inline Logical operator<=(const Logical&) const;
  inline Logical operator>(const Logical&) const;
  inline Logical operator>=(const Logical&) const;
  inline Logical operator!=(const Logical&) const;
  inline Logical operator&&(const Logical&) const;
  inline Logical operator||(const Logical&) const;
  inline Logical operator&(const Logical&) const;
  inline Logical operator|(const Logical&) const;
  inline Double sin() const;
  inline Double asin() const;
  inline Double sinh() const;
  inline Double cos() const;
  inline Double acos() const;
  inline Double cosh() const;
  inline Double tan() const;
  inline Double atan() const;
  inline Double tanh() const;
  inline Double exp() const;
  inline Double log() const;
  inline Double log10() const;
  inline Double sqrt() const;
  inline Integer abs() const;
  inline Integer operator-() const;
  inline Logical operator!() const;
  inline friend std::ostream& operator<<(std::ostream&, const Logical&);
  inline static Logical NA() { Logical x; x.val = NA_INT; return x; }
  inline bool isNA() const noexcept {
    return val == NA_INT;
  }
  template<typename T> requires IsArray<Decayed<T>> inline Logical& operator=(const T& arr) {
    ass<"You cannot assign an array with length > 1 to a scalar variable">(arr.size() == 1);
    const auto arr_val = get_scalar_val(arr.get(0));
    *this = Logical(arr_val);
    return *this;
  }
  // scalar-ref RHS: DoubleRef -> Double -> Logical would be two user conversions
  template<typename T> requires IsArithRefV<T> inline Logical& operator=(const T& r) {
    *this = Logical(get_scalar_val(r));
    return *this;
  }
};

struct Integer {
  int val; // NA_INT is NA
  inline Integer();
  inline Integer(int v);
  inline Integer(Logical v);
  inline Integer(Double v);
  inline Integer(Dual v);
  inline Integer(ReverseDouble v);
  inline Integer operator+(const Integer&) const;
  inline Integer& operator+=(const Integer& r);
  inline Integer& operator-=(const Integer& r);
  inline Integer& operator*=(const Integer& r);
  inline Integer operator-(const Integer&) const;
  inline Integer operator%(const Integer&) const;
  inline Integer idiv(const Integer&) const;
  inline Integer operator*(const Integer&) const;
  inline Double operator/(const Integer&) const;
  inline Double pow(const Integer&) const;
  inline Logical operator==(const Integer&) const;
  inline Logical operator<(const Integer&) const;
  inline Logical operator<=(const Integer&) const;
  inline Logical operator>(const Integer&) const;
  inline Logical operator>=(const Integer&) const;
  inline Logical operator!=(const Integer&) const;
  inline Logical operator&&(const Integer&) const;
  inline Logical operator||(const Integer&) const;
  inline Logical operator&(const Integer&) const;
  inline Logical operator|(const Integer&) const;
  inline Double sin() const;
  inline Double asin() const;
  inline Double sinh() const;
  inline Double cos() const;
  inline Double acos() const;
  inline Double cosh() const;
  inline Double tan() const;
  inline Double atan() const;
  inline Double tanh() const;
  inline Double exp() const;
  inline Double log() const;
  inline Double log10() const;
  inline Double sqrt() const;
  inline Integer abs() const;
  inline Integer operator-() const;
  inline Logical operator!() const;
  inline friend std::ostream& operator<<(std::ostream&, const Integer&);
  inline static Integer NA() { Integer x; x.val = NA_INT; return x; }
  inline bool isNA() const noexcept {
    return val == NA_INT;
  }
  // condition context (if/while); matches R: NA -> error, otherwise x != 0
  explicit inline operator bool() const {
    ass<"missing value where TRUE/FALSE needed">(val != NA_INT);
    return val != 0;
  }
  template<typename T> requires IsArray<Decayed<T>> inline Integer& operator=(const T& arr) {
    ass<"You cannot assign an array with length > 1 to a scalar variable">(arr.size() == 1);
    *this = Integer(get_scalar_val(arr.get(0)));
    return *this;
  }
  // scalar-ref RHS: DoubleRef -> Double -> Integer would be two user conversions
  template<typename T> requires IsArithRefV<T> inline Integer& operator=(const T& r) {
    *this = Integer(get_scalar_val(r));
    return *this;
  }
};

struct Double {
  double val; // NA is na_real()
  inline Double();
  inline Double(double v);
  inline Double(Logical v);
  inline Double(Integer v);
  inline Double(Dual v);
  inline Double(ReverseDouble v);
  inline Double operator+(const Double&) const;
  inline Double& operator+=(const Double& r);
  inline Double& operator-=(const Double& r);
  inline Double& operator*=(const Double& r);
  inline Double& operator/=(const Double& r);
  inline Double operator-(const Double&) const;
  inline Double operator%(const Double&) const;
  inline Double idiv(const Double&) const;
  inline Double operator*(const Double&) const;
  inline Double operator/(const Double&) const;
  inline Double pow(const Double&) const;
  inline Logical operator==(const Double&) const;
  inline Logical operator<(const Double&) const;
  inline Logical operator<=(const Double&) const;
  inline Logical operator>(const Double&) const;
  inline Logical operator>=(const Double&) const;
  inline Logical operator!=(const Double&) const;
  inline Logical operator&&(const Double&) const;
  inline Logical operator||(const Double&) const;
  inline Logical operator&(const Double&) const;
  inline Logical operator|(const Double&) const;
  inline Double sin() const;
  inline Double asin() const;
  inline Double sinh() const;
  inline Double cos() const;
  inline Double acos() const;
  inline Double cosh() const;
  inline Double tan() const;
  inline Double atan() const;
  inline Double tanh() const;
  inline Double exp() const;
  inline Double log() const;
  inline Double log10() const;
  inline Double sqrt() const;
  inline Double abs() const;
  inline Double operator-() const;
  inline Logical operator!() const;
  inline friend std::ostream& operator<<(std::ostream&, const Double&);
  inline static Double NA() {
    return Double(na_real());
  }
  inline static Double NaN() {
    return Double(std::numeric_limits<double>::quiet_NaN());
  }
  inline static Double Inf() {
    return Double(std::numeric_limits<double>::infinity());
  }
  inline bool isNA() const noexcept {
    return is_na_real(val);
  }
  inline bool isNaN() const noexcept {
    return std::isnan(val) && !is_na_real(val);
  }
  inline bool isFinite() const noexcept {
    return std::isfinite(val);
  }
  inline bool isInfinite() const noexcept {
    return std::isinf(val);
  }
  // condition context (if/while); matches R: NA/NaN -> error, otherwise x != 0
  explicit inline operator bool() const {
    if (std::isnan(val)) [[unlikely]] {
      ass<"missing value where TRUE/FALSE needed">(!is_na_real(val));
      ass<"argument is not interpretable as logical">(false);
    }
    return val != 0.0;
  }
  template<typename T> requires IsArray<Decayed<T>> inline Double& operator=(const T& arr) {
    ass<"You cannot assign an array with length > 1 to a scalar variable">(arr.size() == 1);
    *this = Double(get_scalar_val(arr.get(0)));
    return *this;
  }
  // scalar-ref RHS: IntegerRef -> Integer -> Double would be two user conversions
  template<typename T> requires IsArithRefV<T> inline Double& operator=(const T& r) {
    *this = Double(get_scalar_val(r));
    return *this;
  }
};

struct Dual {
  double val, dot; // NA is na_real(), in val and in dot independently
  inline Dual();
  inline Dual(double v, double d);
  inline Dual(Logical v);
  inline Dual(Integer v);
  inline Dual(Double v);
  inline Dual(ReverseDouble v);
  // Does not require a ctr for Variable. Forward and reverse mode AD cannot be mixed!
  template<typename T> requires std::is_arithmetic_v<T>
  Dual(T v);
  inline Dual operator+(const Dual&) const;
  inline Dual& operator+=(const Dual& r);
  inline Dual& operator-=(const Dual& r);
  inline Dual& operator*=(const Dual& r);
  inline Dual& operator/=(const Dual& r);
  inline Dual operator-(const Dual&) const;
  inline Dual operator%(const Dual&) const;
  inline Dual idiv(const Dual&) const;
  inline Dual operator*(const Dual&) const;
  inline Dual operator/(const Dual&) const;
  inline Dual pow(const Dual&) const;
  inline Logical operator==(const Dual&) const;
  inline Logical operator<(const Dual&) const;
  inline Logical operator<=(const Dual&) const;
  inline Logical operator>(const Dual&) const;
  inline Logical operator>=(const Dual&) const;
  inline Logical operator!=(const Dual&) const;
  inline Logical operator&&(const Dual&) const;
  inline Logical operator||(const Dual&) const;
  inline Logical operator&(const Dual&) const;
  inline Logical operator|(const Dual&) const;
  inline Dual sin() const;
  inline Dual asin() const;
  inline Dual sinh() const;
  inline Dual cos() const;
  inline Dual acos() const;
  inline Dual cosh() const;
  inline Dual tan() const;
  inline Dual atan() const;
  inline Dual tanh() const;
  inline Dual exp() const;
  inline Dual log() const;
  inline Dual log10() const;
  inline Dual sqrt() const;
  inline Dual abs() const;
  inline Dual operator-() const;
  inline Logical operator!() const;
  inline friend std::ostream& operator<<(std::ostream&, const Dual&);
  inline static Dual NA() {
    return Dual(na_real(), na_real());
  }
  inline static Dual NaN() {
    return Dual (std::numeric_limits<double>::quiet_NaN(),
                 std::numeric_limits<double>::quiet_NaN());
  }
  inline static Dual Inf() {
    return Dual(std::numeric_limits<double>::infinity(),
                std::numeric_limits<double>::infinity());
  }
  inline bool isNA() const noexcept {
    return is_na_real(val);
  }
  inline bool isNADot() const noexcept {
    return is_na_real(dot);
  }
  inline bool isNaN() const noexcept {
    return std::isnan(val) && !is_na_real(val);
  }
  inline bool isNaNDot() const noexcept {
    return std::isnan(dot) && !is_na_real(dot);
  }
  inline bool isFinite() const noexcept {
    return std::isfinite(val);
  }
  inline bool isInfinite() const noexcept {
    return std::isinf(val);
  }
  inline bool isFiniteDot() const noexcept {
    return std::isfinite(dot);
  }
  inline bool isInfiniteDot() const noexcept {
    return std::isinf(dot);
  }
  // condition context (if/while) tests the value part only; matches R
  explicit inline operator bool() const {
    if (std::isnan(val)) [[unlikely]] {
      ass<"missing value where TRUE/FALSE needed">(!is_na_real(val));
      ass<"argument is not interpretable as logical">(false);
    }
    return val != 0.0;
  }
  template<typename T> requires IsArray<Decayed<T>> inline Dual& operator=(const T& arr) {
    ass<"You cannot assign an array with length > 1 to a scalar variable">(arr.size() == 1);
    *this = Dual(get_scalar_val(arr.get(0)));
    return *this;
  }
  // scalar-ref RHS: DoubleRef -> Double -> Dual would be two user conversions
  template<typename T> requires IsArithRefV<T> inline Dual& operator=(const T& r) {
    *this = Dual(get_scalar_val(r));
    return *this;
  }
};

// Reverse-mode AD scalar. 8-byte handle into etr::TAPE_INTERN; the actual
// value/adjoint live on the tape (val[id] / adj[id]).
struct ReverseDouble {
  int  id{-1};
  uint8_t is_na{0};

  inline ReverseDouble();
  // Tag-based ctor for wrapping an existing tape id without pushing a new
  // node (used by mat_mul and other block ops to materialize result handles).
  inline ReverseDouble(from_tape_id_t, int id_, uint8_t is_na_) noexcept;
  inline ReverseDouble(bool v);
  inline ReverseDouble(int v);
  inline ReverseDouble(double v);
  inline ReverseDouble(Logical v);
  inline ReverseDouble(Integer v);
  inline ReverseDouble(Double v);
  inline ReverseDouble(Dual v);

  // An assignment `x = y` between two ReverseDouble values rebinds x.id to
  // y.id (same R let-binding semantics). A subsequent `x = y + z` pushes a
  // fresh node normally.
  ReverseDouble(const ReverseDouble&) = default;
  ReverseDouble(ReverseDouble&&) noexcept = default;
  ReverseDouble& operator=(const ReverseDouble&) = default;
  ReverseDouble& operator=(ReverseDouble&&) = default;

  static inline ReverseDouble Var(double v) {
    ReverseDouble x;
    x.is_na = 0;
    x.id = TAPE_INTERN.push_var(v, 0);
    return x;
  }
  static inline ReverseDouble NA() {
    ReverseDouble x;
    x.is_na = 1;
    x.id = TAPE_INTERN.push_const(std::numeric_limits<double>::quiet_NaN(), 1);
    return x;
  }
  static inline ReverseDouble NaN() {
    ReverseDouble x;
    x.is_na = 0;
    x.id = TAPE_INTERN.push_const(std::numeric_limits<double>::quiet_NaN(), 0);
    return x;
  }
  static inline ReverseDouble Inf() {
    ReverseDouble x;
    x.is_na = 0;
    x.id = TAPE_INTERN.push_const(std::numeric_limits<double>::infinity(), 0);
    return x;
  }

  inline double get_val_from_tape() const { return TAPE_INTERN.val [static_cast<std::size_t>(id)]; }
  inline double get_grad_from_tape() const { return TAPE_INTERN.adj [static_cast<std::size_t>(id)]; }

  inline bool isNA() const noexcept { return static_cast<bool>(is_na); }
  inline bool isNaN() const noexcept { return !static_cast<bool>(is_na) && std::isnan(get_val_from_tape()); }
  inline bool isFinite() const noexcept { return !static_cast<bool>(is_na) && std::isfinite(get_val_from_tape()); }
  inline bool isInfinite() const noexcept { return !static_cast<bool>(is_na) && !isNaN() && !std::isfinite(get_val_from_tape()); }

  // condition context (if/while); matches R: NA/NaN -> error, otherwise x != 0
  explicit inline operator bool() const {
    ass<"missing value where TRUE/FALSE needed">(!is_na);
    const double v = get_val_from_tape();
    ass<"argument is not interpretable as logical">(!std::isnan(v));
    return v != 0.0;
  }

  inline ReverseDouble unary_(ROp u) const {
    if (is_na) return NA();
    ReverseDouble out;
    out.id = TAPE_INTERN.push_unary(u, id);
    out.is_na = TAPE_INTERN.is_na[static_cast<std::size_t>(out.id)] != 0;
    return out;
  }
  inline ReverseDouble binary_(ROp bo, const ReverseDouble& r) const {
    if (is_na || r.is_na) return NA();
    ReverseDouble out;
    out.id = TAPE_INTERN.push_binary(bo, id, r.id);
    out.is_na = TAPE_INTERN.is_na[static_cast<std::size_t>(out.id)] != 0;
    return out;
  }


  inline ReverseDouble operator+(const ReverseDouble& r) const;
  inline ReverseDouble operator-(const ReverseDouble& r) const;
  inline ReverseDouble operator*(const ReverseDouble& r) const;
  inline ReverseDouble operator/(const ReverseDouble& r) const;
  inline ReverseDouble operator%(const ReverseDouble& r) const;
  inline ReverseDouble idiv(const ReverseDouble& r) const;
  inline ReverseDouble pow (const ReverseDouble& r) const;

  inline ReverseDouble& operator+=(const ReverseDouble& r);
  inline ReverseDouble& operator-=(const ReverseDouble& r);
  inline ReverseDouble& operator*=(const ReverseDouble& r);
  inline ReverseDouble& operator/=(const ReverseDouble& r);

  inline ReverseDouble operator-() const;
  inline Logical operator!() const;

  inline Logical operator==(const ReverseDouble& r) const;
  inline Logical operator<(const ReverseDouble& r) const;
  inline Logical operator<=(const ReverseDouble& r) const;
  inline Logical operator>(const ReverseDouble& r) const;
  inline Logical operator>=(const ReverseDouble& r) const;
  inline Logical operator!=(const ReverseDouble& r) const;

  inline Logical operator&&(const ReverseDouble& r) const;
  inline Logical operator||(const ReverseDouble& r) const;
  inline Logical operator&(const ReverseDouble& r) const;
  inline Logical operator|(const ReverseDouble& r) const;

  inline ReverseDouble sin() const;
  inline ReverseDouble sinh() const;
  inline ReverseDouble asin() const;
  inline ReverseDouble cos() const;
  inline ReverseDouble cosh() const;
  inline ReverseDouble acos() const;
  inline ReverseDouble tan() const;
  inline ReverseDouble tanh() const;
  inline ReverseDouble atan() const;

  inline ReverseDouble exp() const;
  inline ReverseDouble log() const;
  inline ReverseDouble log10() const;
  inline ReverseDouble sqrt() const;
  inline ReverseDouble abs() const;

  template<typename T> requires IsArray<Decayed<T>> inline ReverseDouble& operator=(const T& arr) {
    using inner = typename ExtractDataType<T>::value_type;
    ass<"You cannot assign an array with length > 1 to a scalar variable">(arr.size() == 1);
    const auto arr_val = get_scalar_val(arr.get(0));
    if constexpr (IS<inner, ReverseDouble>) {
      // Rebind to the existing tape node — same semantics as the
      // defaulted scalar operator=
      id = arr_val.id;
      is_na = arr_val.is_na;
    } else {
      // Push a fresh constant for the converted value, then rebind.
      ReverseDouble tmp(arr_val);
      id = tmp.id;
      is_na = tmp.is_na;
    }
    return *this;
  }
};

/*
Constructors for scalar values
*/
inline Logical::Logical() : val(0) {}
inline Logical::Logical(bool v) : val(v ? 1 : 0) {}
inline Logical::Logical(int v) : val(v == NA_INT ? NA_INT : (v != 0)) {}
// as.logical(NaN) is NA in R
inline Logical::Logical(double v) : val(std::isnan(v) ? NA_INT : (v != 0.0)) {}
inline Logical::Logical(Integer v) : Logical(v.val) {}
inline Logical::Logical(Double v) : Logical(v.val) {}
inline Logical::Logical(Dual v) : Logical(v.val) {}
inline Logical::Logical(ReverseDouble v)
    : val((v.is_na || std::isnan(v.get_val_from_tape())) ? NA_INT : (v.get_val_from_tape() != 0.0)) {}

inline Integer::Integer() : val(0) {}
inline Integer::Integer(int v) : val(v) {}
inline Integer::Integer(Logical v) : val(v.val) {}
inline Integer::Integer(Double v) : val(double_to_int_na(v.val)) {}
inline Integer::Integer(Dual v) : val(double_to_int_na(v.val)) {}
inline Integer::Integer(ReverseDouble v) : val(v.is_na ? NA_INT : double_to_int_na(v.get_val_from_tape())) {}

inline Double::Double() : val(0.0) {}
inline Double::Double(double v) : val(v) {}
inline Double::Double(Logical v) : val(v.val == NA_INT ? na_real() : static_cast<double>(v.val)) {}
inline Double::Double(Integer v) : val(v.val == NA_INT ? na_real() : static_cast<double>(v.val)) {}
inline Double::Double(Dual v) : val(v.val) {}
inline Double::Double(ReverseDouble v) : val(v.is_na ? na_real() : v.get_val_from_tape()) {}

inline Dual::Dual() : val(0.0), dot(0.0) {}
inline Dual::Dual(double v, double d) : val(v), dot(d) {
  if (DUAL_PROBE_ACTIVE.load(std::memory_order_relaxed)) [[unlikely]] {
    const char* none = nullptr;
    if (std::isfinite(v) && !std::isfinite(d)) DUAL_PROBE_LINE.compare_exchange_strong(none, current_line());
  }
}
inline Dual::Dual(Logical v) : val(Double(v).val), dot(0.0) {}
inline Dual::Dual(Integer v) : val(Double(v).val), dot(0.0) {}
inline Dual::Dual(Double v) : val(v.val), dot(0.0) {}
inline Dual::Dual(ReverseDouble v) : val(Double(v).val), dot(0.0) {}
template<typename T> requires std::is_arithmetic_v<T>
inline Dual::Dual(T v) : val(static_cast<double>(v)), dot(0.0) {}

inline ReverseDouble::ReverseDouble() { id = TAPE_INTERN.push_const(0.0, 0); }
inline ReverseDouble::ReverseDouble(double v) { id = TAPE_INTERN.push_const(v, 0); }
inline ReverseDouble::ReverseDouble(from_tape_id_t, int id_, uint8_t is_na_) noexcept : id(id_), is_na(is_na_) {}
inline ReverseDouble::ReverseDouble(int v)  : ReverseDouble(static_cast<double>(v)) {}
inline ReverseDouble::ReverseDouble(bool v) : ReverseDouble(v ? 1.0 : 0.0) {}
inline ReverseDouble::ReverseDouble(Logical v) {
  is_na = static_cast<uint8_t>(v.isNA());
  id = TAPE_INTERN.push_const(is_na ? 0.0 : static_cast<double>(v.val), is_na);
}
inline ReverseDouble::ReverseDouble(Integer v) {
  is_na = static_cast<uint8_t>(v.isNA());
  id = TAPE_INTERN.push_const(is_na ? 0.0 : static_cast<double>(v.val), is_na);
}
inline ReverseDouble::ReverseDouble(Double v) {
  is_na = static_cast<uint8_t>(v.isNA());
  id = TAPE_INTERN.push_const(v.val, is_na);
}
inline ReverseDouble::ReverseDouble(Dual v) {
  is_na = static_cast<uint8_t>(v.isNA());
  id = TAPE_INTERN.push_const(v.val, is_na);
}

/*
printing scalar values
*/
inline std::ostream& operator<<(std::ostream& os, const Logical& x) {
  if (x.isNA()) return os << "NA";
  if (x.val) return os << "TRUE"; else return os << "FALSE";
}
inline std::ostream& operator<<(std::ostream& os, const Integer& x) {
  if (x.isNA()) return os << "NA";
  return os << x.val;
}
inline std::ostream& operator<<(std::ostream& os, const Double& x) {
  if (x.isNA()) return os << "NA";
  if (x.isNaN()) return os << "NaN";
  if (!x.isFinite())   return os << (x.val > 0 ? "Inf" : "-Inf");
  return os << x.val;
}
inline std::ostream& operator<<(std::ostream& os, const Dual& x) {
  auto print_scalar = [&](double v, bool is_na) -> std::ostream& {
    if (is_na) return os << "NA";
    if (std::isnan(v)) return os << "NaN";
    if (!std::isfinite(v)) return os << (v > 0 ? "Inf" : "-Inf");
    return os << v;
  };
  os << "(";
  print_scalar(x.val, x.isNA());
  os << ", ";
  print_scalar(x.dot, x.isNADot());
  os << ")";
  return os;
}
inline std::ostream& operator<<(std::ostream& os, const ReverseDouble& x) {
  if (x.isNA()) return os << "NA";
  const double v = x.get_val_from_tape();
  if (std::isnan(v)) return os << "NaN";
  if (!std::isfinite(v)) return os << (v > 0 ? "Inf" : "-Inf");
  return os << v;
}

/*
Apply arithmetic and assign
*/
// INT_MIN is NA_integer_ in R, so it counts as overflow too
[[gnu::cold]] inline Integer integer_overflow_na() {
  raise_warning("NAs produced by integer overflow");
  return Integer::NA();
}
inline Integer& Integer::operator+=(const Integer& r) {
  return *this = *this + r;
}
inline Integer& Integer::operator-=(const Integer& r) {
  return *this = *this - r;
}
inline Integer& Integer::operator*=(const Integer& r) {
  return *this = *this * r;
}
// NA is a NaN: the hardware propagates it, as in R
inline Double& Double::operator+=(const Double& r) {
  val += r.val;
  return *this;
}
inline Double& Double::operator-=(const Double& r) {
  val -= r.val;
  return *this;
}
inline Double& Double::operator*=(const Double& r) {
  val *= r.val;
  return *this;
}
inline Double& Double::operator/=(const Double& r) {
  val /= r.val;
  return *this;
}
// NOTE: a NA/NaN value makes the derivative NA/NaN too (keeps NA in jacobians);
// one check on the result instead of NA flags on every operand
inline Dual dual_of(double v, double d) {
  return std::isnan(v) ? Dual(v, v) : Dual(v, d);
}
// non-finite value: derivative undefined (NaN), NA stays NA
inline Dual dual_nonfinite(double v) {
  return Dual(v, std::isnan(v) ? v : std::numeric_limits<double>::quiet_NaN());
}
inline Dual& Dual::operator+=(const Dual& r) {
  return *this = *this + r;
}
inline Dual& Dual::operator-=(const Dual& r) {
  return *this = *this - r;
}
inline Dual& Dual::operator*=(const Dual& r) {
  return *this = *this * r;
}
inline Dual& Dual::operator/=(const Dual& r) {
  return *this = *this / r;
}
inline ReverseDouble& ReverseDouble::operator+=(const ReverseDouble& r) {
  return *this = (*this + r);
}
inline ReverseDouble& ReverseDouble::operator-=(const ReverseDouble& r) {
  return *this = (*this - r);
}
inline ReverseDouble& ReverseDouble::operator*=(const ReverseDouble& r) {
  return *this = (*this * r);
}
inline ReverseDouble& ReverseDouble::operator/=(const ReverseDouble& r) {
  return *this = (*this / r);
}

/*
Arithmetic operations; binary operations
*/
// one unsigned compare: true outside [-INT_MAX, INT_MAX]; INT_MIN is NA in R
inline Integer checked_int(long long r) {
  if (static_cast<unsigned long long>(r + std::numeric_limits<int>::max()) >
      2ULL * std::numeric_limits<int>::max()) [[unlikely]] {
    return integer_overflow_na();
  }
  return Integer(static_cast<int>(r));
}
inline Integer Logical::operator+(const Logical& other) const {
  if (isNA() || other.isNA()) return Integer::NA();
  return Integer(val + other.val);
}
inline Integer Integer::operator+(const Integer& other) const {
  if (isNA() || other.isNA()) return Integer::NA();
  return checked_int(static_cast<long long>(val) + other.val);
}
inline Double Double::operator+(const Double& other) const {
  return Double(val + other.val);
}
inline Dual Dual::operator+(const Dual& other) const {
  return dual_of(val + other.val, dot + other.dot);
}
inline ReverseDouble ReverseDouble::operator+(const ReverseDouble& r) const {
  return binary_(ROp::Add, r);
}

inline Integer Logical::operator-(const Logical& other) const {
  if (isNA() || other.isNA()) return Integer::NA();
  return Integer(val - other.val);
}
inline Integer Integer::operator-(const Integer& other) const {
  if (isNA() || other.isNA()) return Integer::NA();
  return checked_int(static_cast<long long>(val) - other.val);
}
inline Double Double::operator-(const Double& other) const {
  return Double(val - other.val);
}
inline Dual Dual::operator-(const Dual& other) const {
  return dual_of(val - other.val, dot - other.dot);
}
inline ReverseDouble ReverseDouble::operator-(const ReverseDouble& r) const {
  return binary_(ROp::Sub, r);
}

// modulo: R's x %% y = x - floor(x/y) * y (result sign follows the divisor)
// NOTE: integer only; the double floor() version was ~18% of spectral_norm.R
inline int floor_mod(int x, int y) {
  const int r = x % y;
  return (r != 0 && ((r < 0) != (y < 0))) ? r + y : r;
}
inline int floor_div(int x, int y) {
  const int q = x / y;
  return (x % y != 0 && ((x < 0) != (y < 0))) ? q - 1 : q;
}
inline Integer Logical::operator%(const Logical& other) const {
  if (isNA() || other.isNA() || other.val == 0) return Integer::NA();
  return Integer(floor_mod(val, other.val));
}
inline Integer Integer::operator%(const Integer& other) const {
  if (isNA() || other.isNA() || other.val == 0) return Integer::NA();
  return Integer(floor_mod(val, other.val));
}
inline Double Double::operator%(const Double& other) const {
  return Double(val - std::floor(val / other.val) * other.val);
}
inline Dual Dual::operator%(const Dual& other) const {
  const double q = std::floor(val / other.val);
  return dual_of(val - q * other.val, dot - q * other.dot);
}
// floor(x/y) is constant under differentiation, so x %% y = x - q*y composes
// from the existing Sub/Mul tape ops -- no dedicated ROp needed.
inline ReverseDouble ReverseDouble::operator%(const ReverseDouble& r) const {
  if (is_na || r.is_na) return NA();
  const double q = std::floor(get_val_from_tape() / r.get_val_from_tape());
  return *this - ReverseDouble(q) * r;
}

// integer division: R's x %/% y = floor(x / y). A step function, so its
// derivative is 0 (Dual dot = 0, ReverseDouble emitted as a tape constant).
inline Integer Logical::idiv(const Logical& other) const {
  if (isNA() || other.isNA() || other.val == 0) return Integer::NA();
  return Integer(floor_div(val, other.val));
}
inline Integer Integer::idiv(const Integer& other) const {
  if (isNA() || other.isNA() || other.val == 0) return Integer::NA();
  return Integer(floor_div(val, other.val));
}
inline Double Double::idiv(const Double& other) const {
  return Double(std::floor(val / other.val));
}
inline Dual Dual::idiv(const Dual& other) const {
  return dual_of(std::floor(val / other.val), 0.0);
}
inline ReverseDouble ReverseDouble::idiv(const ReverseDouble& r) const {
  if (is_na || r.is_na) return NA();
  return ReverseDouble(std::floor(get_val_from_tape() / r.get_val_from_tape()));
}

inline Integer Logical::operator*(const Logical& other) const {
  if (isNA() || other.isNA()) return Integer::NA();
  return Integer(val * other.val);
}
inline Integer Integer::operator*(const Integer& other) const {
  if (isNA() || other.isNA()) return Integer::NA();
  return checked_int(static_cast<long long>(val) * other.val);
}
inline Double Double::operator*(const Double& other) const {
  return Double(val * other.val);
}
inline Dual Dual::operator*(const Dual& other) const {
  return dual_of(val * other.val, dot * other.val + val * other.dot);
}
inline ReverseDouble ReverseDouble::operator*(const ReverseDouble& r) const {
  return binary_(ROp::Mul, r);
}

inline Double Logical::operator/(const Logical& other) const {
  if (isNA() || other.isNA()) return Double::NA();
  return Double(static_cast<double>(val) / static_cast<double>(other.val));
}
inline Double Integer::operator/(const Integer& other) const {
  if (isNA() || other.isNA()) return Double::NA();
  return Double(static_cast<double>(val) / static_cast<double>(other.val));
}
inline Double Double::operator/(const Double& other) const {
  return Double(val / other.val);
}
inline Dual Dual::operator/(const Dual& other) const {
  return dual_of(val / other.val, (dot * other.val - val * other.dot) / (other.val * other.val));
}
inline ReverseDouble ReverseDouble::operator/(const ReverseDouble& r) const {
  return binary_(ROp::Div, r);
}

// R: 1^NA and NA^0 are 1; std::pow does the same for NaN
inline Double Logical::pow(const Logical& other) const {
  return Double(*this).pow(Double(other));
}
inline Double Integer::pow(const Integer& other) const {
  return Double(*this).pow(Double(other));
}
inline Double Double::pow(const Double& other) const {
  return Double(std::pow(val, other.val));
}
inline Dual Dual::pow(const Dual& other) const {
  const double f = std::pow(val, other.val);
  if (!std::isfinite(f)) return dual_nonfinite(f);
  // base term: d/dt via base = y * x^(y-1) * xdot   (no division by x)
  double d = 0.0;
  if (dot != 0.0)
    d += other.val * std::pow(val, other.val - 1.0) * dot;
  // exponent term: only when the exponent actually varies (ydot != 0)
  if (other.dot != 0.0)
    d += f * std::log(val) * other.dot;
  return Dual(f, d);
}
inline ReverseDouble ReverseDouble::pow (const ReverseDouble& r) const {
  return binary_(ROp::Pow, r);
}

/*
Comparison operators
*/
// NA or NaN on either side -> NA, as in R
inline Logical Logical::operator==(const Logical& other) const {
  if (isNA() || other.isNA()) return Logical::NA();
  return Logical(val == other.val);
}
inline Logical Integer::operator==(const Integer& other) const {
  if (isNA() || other.isNA()) return Logical::NA();
  return Logical(val == other.val);
}
inline Logical Double::operator==(const Double& other) const {
  if (std::isnan(val) || std::isnan(other.val)) return Logical::NA();
  return Logical(val == other.val);
}
inline Logical Dual::operator==(const Dual& other) const {
  if (std::isnan(val) || std::isnan(other.val)) return Logical::NA();
  return Logical(val == other.val);
}
inline Logical ReverseDouble::operator==(const ReverseDouble& r) const {
  if (is_na || r.is_na) return Logical::NA();
  return Logical{get_val_from_tape() == r.get_val_from_tape()};
}

inline Logical Logical::operator<(const Logical& other) const {
  if (isNA() || other.isNA()) return Logical::NA();
  return Logical(val < other.val);
}
inline Logical Integer::operator<(const Integer& other) const {
  if (isNA() || other.isNA()) return Logical::NA();
  return Logical(val < other.val);
}
inline Logical Double::operator<(const Double& other) const {
  if (std::isnan(val) || std::isnan(other.val)) return Logical::NA();
  return Logical(val < other.val);
}
inline Logical Dual::operator<(const Dual& other) const {
  if (std::isnan(val) || std::isnan(other.val)) return Logical::NA();
  return Logical(val < other.val);
}
inline Logical ReverseDouble::operator<(const ReverseDouble& r) const {
  if (is_na || r.is_na) return Logical::NA();
  return Logical{get_val_from_tape() <  r.get_val_from_tape()};
}

inline Logical Logical::operator<=(const Logical& other) const {
  if (isNA() || other.isNA()) return Logical::NA();
  return Logical(val <= other.val);
}
inline Logical Integer::operator<=(const Integer& other) const {
  if (isNA() || other.isNA()) return Logical::NA();
  return Logical(val <= other.val);
}
inline Logical Double::operator<=(const Double& other) const {
  if (std::isnan(val) || std::isnan(other.val)) return Logical::NA();
  return Logical(val <= other.val);
}
inline Logical Dual::operator<=(const Dual& other) const {
  if (std::isnan(val) || std::isnan(other.val)) return Logical::NA();
  return Logical(val <= other.val);
}
inline Logical ReverseDouble::operator<=(const ReverseDouble& r) const {
  if (is_na || r.is_na) return Logical::NA();
  return Logical{get_val_from_tape() <= r.get_val_from_tape()};
}

inline Logical Logical::operator>(const Logical& other) const {
  if (isNA() || other.isNA()) return Logical::NA();
  return Logical(val > other.val);
}
inline Logical Integer::operator>(const Integer& other) const {
  if (isNA() || other.isNA()) return Logical::NA();
  return Logical(val > other.val);
}
inline Logical Double::operator>(const Double& other) const {
  if (std::isnan(val) || std::isnan(other.val)) return Logical::NA();
  return Logical(val > other.val);
}
inline Logical Dual::operator>(const Dual& other) const {
  if (std::isnan(val) || std::isnan(other.val)) return Logical::NA();
  return Logical(val > other.val);
}
inline Logical ReverseDouble::operator>(const ReverseDouble& r) const {
  if (is_na || r.is_na) return Logical::NA();
  return Logical{get_val_from_tape() >  r.get_val_from_tape()};
}

inline Logical Logical::operator>=(const Logical& other) const {
  if (isNA() || other.isNA()) return Logical::NA();
  return Logical(val >= other.val);
}
inline Logical Integer::operator>=(const Integer& other) const {
  if (isNA() || other.isNA()) return Logical::NA();
  return Logical(val >= other.val);
}
inline Logical Double::operator>=(const Double& other) const {
  if (std::isnan(val) || std::isnan(other.val)) return Logical::NA();
  return Logical(val >= other.val);
}
inline Logical Dual::operator>=(const Dual& other) const {
  if (std::isnan(val) || std::isnan(other.val)) return Logical::NA();
  return Logical(val >= other.val);
}
inline Logical ReverseDouble::operator>=(const ReverseDouble& r) const {
  if (is_na || r.is_na) return Logical::NA();
  return Logical{get_val_from_tape() >= r.get_val_from_tape()};
}

inline Logical Logical::operator!=(const Logical& other) const {
  if (isNA() || other.isNA()) return Logical::NA();
  return Logical(val != other.val);
}
inline Logical Integer::operator!=(const Integer& other) const {
  if (isNA() || other.isNA()) return Logical::NA();
  return Logical(val != other.val);
}
inline Logical Double::operator!=(const Double& other) const {
  if (std::isnan(val) || std::isnan(other.val)) return Logical::NA();
  return Logical(val != other.val);
}
inline Logical Dual::operator!=(const Dual& other) const {
  if (std::isnan(val) || std::isnan(other.val)) return Logical::NA();
  return Logical(val != other.val);
}
inline Logical ReverseDouble::operator!=(const ReverseDouble& r) const {
  if (is_na || r.is_na) return Logical::NA();
  return Logical{get_val_from_tape() != r.get_val_from_tape()};
}

/*
Logical operators
*/
// R's three-valued logic: a definite FALSE operand settles && to FALSE (and
// a definite TRUE operand settles || to TRUE) regardless of whether the
// other operand is NA -- only fall back to NA when neither operand alone
// determines the result. Matches R's `&&`/`||` (?"&&": "NA is a valid
// logical object [...] If the result is undetermined, the value is NA").
inline Logical Logical::operator&&(const Logical& other) const {
  bool l_false = val == 0;
  bool r_false = other.val == 0;
  if (l_false || r_false) return Logical(false);
  if (isNA() || other.isNA()) return Logical::NA();
  return Logical(true);
}
inline Logical Integer::operator&&(const Integer& other) const {
  return Logical(*this) && Logical(other);
}
inline Logical Double::operator&&(const Double& other) const {
  return Logical(*this) && Logical(other);
}
inline Logical Dual::operator&&(const Dual& other) const {
  return Logical(*this) && Logical(other);
}
inline Logical ReverseDouble::operator&&(const ReverseDouble& r) const {
  bool l_val = get_val_from_tape() != 0.0;
  bool r_val = r.get_val_from_tape() != 0.0;
  bool l_false = !is_na && !l_val;
  bool r_false = !r.is_na && !r_val;
  if (l_false || r_false) return Logical(false);
  if (is_na || r.is_na) return Logical::NA();
  return Logical(true);
}

inline Logical Logical::operator||(const Logical& other) const {
  bool l_true = val == 1;
  bool r_true = other.val == 1;
  if (l_true || r_true) return Logical(true);
  if (isNA() || other.isNA()) return Logical::NA();
  return Logical(false);
}
inline Logical Integer::operator||(const Integer& other) const {
  return Logical(*this) || Logical(other);
}
inline Logical Double::operator||(const Double& other) const {
  return Logical(*this) || Logical(other);
}
inline Logical Dual::operator||(const Dual& other) const {
  return Logical(*this) || Logical(other);
}
inline Logical ReverseDouble::operator||(const ReverseDouble& r) const {
  bool l_val = get_val_from_tape() != 0.0;
  bool r_val = r.get_val_from_tape() != 0.0;
  bool l_true = !is_na && l_val;
  bool r_true = !r.is_na && r_val;
  if (l_true || r_true) return Logical(true);
  if (is_na || r.is_na) return Logical::NA();
  return Logical(false);
}

// R: & and | use the same NA truth table as && and || (NA & FALSE is FALSE)
inline Logical Logical::operator&(const Logical& other) const {
  return *this && other;
}
inline Logical Integer::operator&(const Integer& other) const {
  return *this && other;
}
inline Logical Double::operator&(const Double& other) const {
  return *this && other;
}
inline Logical Dual::operator&(const Dual& other) const {
  return *this && other;
}
inline Logical ReverseDouble::operator&(const ReverseDouble& r) const {
  return *this && r;
}

inline Logical Logical::operator|(const Logical& other) const {
  return *this || other;
}
inline Logical Integer::operator|(const Integer& other) const {
  return *this || other;
}
inline Logical Double::operator|(const Double& other) const {
  return *this || other;
}
inline Logical Dual::operator|(const Dual& other) const {
  return *this || other;
}
inline Logical ReverseDouble::operator|(const ReverseDouble& r) const {
  return *this || r;
}

/*
 trigonometric functions
 */
inline Double Logical::sin() const {
  if (isNA()) return Double::NA();
  return Double(std::sin(static_cast<double>(val)));
}
inline Double Integer::sin() const {
  if (isNA()) return Double::NA();
  return Double(std::sin(static_cast<double>(val)));
}
inline Double Double::sin() const {
  if (isNA()) return Double::NA();
  return Double(std::sin(val));
}
inline Dual Dual::sin() const {
  const double v = std::sin(val);
  if (std::isnan(v)) return Dual(v, v);
  return Dual(v, std::cos(val) * dot);
}
inline ReverseDouble ReverseDouble::sin() const {
  return unary_(ROp::Sin);
}

inline Double Logical::sinh() const {
  if (isNA()) return Double::NA();
  return Double(std::sinh(static_cast<double>(val)));
}
inline Double Integer::sinh() const {
  if (isNA()) return Double::NA();
  return Double(std::sinh(static_cast<double>(val)));
}
inline Double Double::sinh() const {
  if (isNA()) return Double::NA();
  return Double(std::sinh(val));
}
inline Dual Dual::sinh() const {
  const double v = std::sinh(val);
  if (std::isnan(v)) return Dual(v, v);
  return Dual(v, std::cosh(val) * dot);
}
inline ReverseDouble ReverseDouble::sinh() const {
  return unary_(ROp::Sinh);
}

inline Double Logical::asin() const {
  if (isNA()) return Double::NA();
  return Double(std::asin(static_cast<double>(val)));
}
inline Double Integer::asin() const {
  if (isNA()) return Double::NA();
  return Double(std::asin(static_cast<double>(val)));
}
inline Double Double::asin() const {
  if (isNA()) return Double::NA();
  return Double(std::asin(val));
}
inline Dual Dual::asin() const {
  const double v = std::asin(val);
  if (!std::isfinite(v)) return dual_nonfinite(v);
  return Dual(v, dot / std::sqrt(1.0 - val * val));
}
inline ReverseDouble ReverseDouble::asin() const {
  return unary_(ROp::Asin);
}

inline Double Logical::cos() const {
  if (isNA()) return Double::NA();
  return Double(std::cos(static_cast<double>(val)));
}
inline Double Integer::cos() const {
  if (isNA()) return Double::NA();
  return Double(std::cos(static_cast<double>(val)));
}
inline Double Double::cos() const {
  if (isNA()) return Double::NA();
  return Double(std::cos(val));
}
inline Dual Dual::cos() const {
  const double v = std::cos(val);
  if (std::isnan(v)) return Dual(v, v);
  return Dual(v, -std::sin(val) * dot);
}
inline ReverseDouble ReverseDouble::cos() const {
  return unary_(ROp::Cos);
}

inline Double Logical::cosh() const {
  if (isNA()) return Double::NA();
  return Double(std::cosh(static_cast<double>(val)));
}
inline Double Integer::cosh() const {
  if (isNA()) return Double::NA();
  return Double(std::cosh(static_cast<double>(val)));
}
inline Double Double::cosh() const {
  if (isNA()) return Double::NA();
  return Double(std::cosh(val));
}
inline Dual Dual::cosh() const {
  const double v = std::cosh(val);
  if (std::isnan(v)) return Dual(v, v);
  return Dual(v, std::sinh(val) * dot);
}
inline ReverseDouble ReverseDouble::cosh() const {
  return unary_(ROp::Cosh);
}

inline Double Logical::acos() const {
  if (isNA()) return Double::NA();
  return Double(std::acos(static_cast<double>(val)));
}
inline Double Integer::acos() const {
  if (isNA()) return Double::NA();
  return Double(std::acos(static_cast<double>(val)));
}
inline Double Double::acos() const {
  if (isNA()) return Double::NA();
  return Double(std::acos(val));
}
inline Dual Dual::acos() const {
  const double v = std::acos(val);
  if (!std::isfinite(v)) return dual_nonfinite(v);
  return Dual(v, -dot / std::sqrt(1.0 - val * val));
}
inline ReverseDouble ReverseDouble::acos() const {
  return unary_(ROp::Acos);
}

inline Double Logical::tan() const {
  if (isNA()) return Double::NA();
  return Double(std::tan(static_cast<double>(val)));
}
inline Double Integer::tan() const {
  if (isNA()) return Double::NA();
  return Double(std::tan(static_cast<double>(val)));
}
inline Double Double::tan() const {
  if (isNA()) return Double::NA();
  return Double(std::tan(val));
}
inline Dual Dual::tan() const {
  const double v = std::tan(val);
  if (!std::isfinite(v)) return dual_nonfinite(v);
  return Dual(v, dot / (std::cos(val) * std::cos(val)));
}
inline ReverseDouble ReverseDouble::tan() const {
  return unary_(ROp::Tan);
}

inline Double Logical::tanh() const {
  if (isNA()) return Double::NA();
  return Double(std::tanh(static_cast<double>(val)));
}
inline Double Integer::tanh() const {
  if (isNA()) return Double::NA();
  return Double(std::tanh(static_cast<double>(val)));
}
inline Double Double::tanh() const {
  if (isNA()) return Double::NA();
  return Double(std::tanh(val));
}
inline Dual Dual::tanh() const {
  const double t = std::tanh(val);
  if (std::isnan(t)) return Dual(t, t);
  return Dual(t, (1.0 - t * t) * dot);
}
inline ReverseDouble ReverseDouble::tanh() const {
  return unary_(ROp::Tanh);
}

inline Double Logical::atan() const {
  if (isNA()) return Double::NA();
  return Double(std::atan(static_cast<double>(val)));
}
inline Double Integer::atan() const {
  if (isNA()) return Double::NA();
  return Double(std::atan(static_cast<double>(val)));
}
inline Double Double::atan() const {
  if (isNA()) return Double::NA();
  return Double(std::atan(val));
}
inline Dual Dual::atan() const {
  const double v = std::atan(val);
  if (std::isnan(v)) return Dual(v, v);
  return Dual(v, dot / (1.0 + val * val));
}
inline ReverseDouble ReverseDouble::atan() const {
  return unary_(ROp::Atan);
}

/*
 other unary math functions
*/
inline Double Logical::exp() const {
  if (isNA()) return Double::NA();
  return Double(std::exp(static_cast<double>(val)));
}
inline Double Integer::exp() const {
  if (isNA()) return Double::NA();
  return Double(std::exp(static_cast<double>(val)));
}
inline Double Double::exp() const {
  if (isNA()) return Double::NA();
  return Double(std::exp(val));
}
inline Dual Dual::exp() const {
  const double v = std::exp(val);
  if (!std::isfinite(v)) return dual_nonfinite(v);
  return Dual(v, v * dot);
}
inline ReverseDouble ReverseDouble::exp() const {
  return unary_(ROp::Exp);
}

inline Double Logical::log() const {
  if (isNA()) return Double::NA();
  return Double(std::log(static_cast<double>(val)));
}
inline Double Integer::log() const {
  if (isNA()) return Double::NA();
  return Double(std::log(static_cast<double>(val)));
}
inline Double Double::log() const {
  if (isNA()) return Double::NA();
  return Double(std::log(val));
}
inline Dual Dual::log() const {
  const double v = std::log(val);
  if (!std::isfinite(v)) return dual_nonfinite(v);
  return Dual(v, dot / val);
}
inline ReverseDouble ReverseDouble::log() const {
  return unary_(ROp::Log);
}

inline Double Logical::log10() const {
  if (isNA()) return Double::NA();
  return Double(std::log10(static_cast<double>(val)));
}
inline Double Integer::log10() const {
  if (isNA()) return Double::NA();
  return Double(std::log10(static_cast<double>(val)));
}
inline Double Double::log10() const {
  if (isNA()) return Double::NA();
  return Double(std::log10(val));
}
inline Dual Dual::log10() const {
  const double v = std::log10(val);
  if (!std::isfinite(v)) return dual_nonfinite(v);
  return Dual(v, dot / (val * std::log(10.0)));
}
inline ReverseDouble ReverseDouble::log10() const {
  return unary_(ROp::Log10);
}

inline Double Logical::sqrt() const {
  if (isNA()) return Double::NA();
  return Double(std::sqrt(static_cast<double>(val)));
}
inline Double Integer::sqrt() const {
  if (isNA()) return Double::NA();
  return Double(std::sqrt(static_cast<double>(val)));
}
inline Double Double::sqrt() const {
  if (isNA()) return Double::NA();
  return Double(std::sqrt(val));
}
inline Dual Dual::sqrt() const {
  const double v = std::sqrt(val);
  if (!std::isfinite(v)) return dual_nonfinite(v);
  return Dual(v, (0.5 / v) * dot);
}
inline ReverseDouble ReverseDouble::sqrt() const {
  return unary_(ROp::Sqrt);
}

// abs: type-preserving, matching R (abs(integer) -> integer, abs(double) ->
// double), unlike sin/cos/etc. which always promote to Double.
inline Integer Logical::abs() const {
  if (isNA()) return Integer::NA();
  return Integer(std::abs(static_cast<int>(val)));
}
inline Integer Integer::abs() const {
  if (isNA()) return Integer::NA();
  return Integer(std::abs(val));
}
inline Double Double::abs() const {
  if (isNA()) return Double::NA();
  return Double(std::abs(val));
}
inline Dual Dual::abs() const {
  const double v = std::abs(val);
  if (std::isnan(v)) return Dual(v, v);
  const double s = (val >= 0.0) ? 1.0 : -1.0; // d/dx |x| = sign(x)
  return Dual(v, dot * s);
}
inline ReverseDouble ReverseDouble::abs() const {
  return unary_(ROp::Abs);
}

inline Integer Logical::operator-() const {
  if (isNA()) return Integer::NA();
  return Integer(-static_cast<int>(val));
}
inline Integer Integer::operator-() const {
  if (isNA()) return Integer::NA();
  return Integer(-val);
}
inline Double Double::operator-() const {
  return Double(-val);
}
inline Dual Dual::operator-() const {
  return dual_of(-val, -dot);
}
inline ReverseDouble ReverseDouble::operator-() const {
  if (is_na) return NA();
  ReverseDouble out;
  out.id = TAPE_INTERN.push_unary(ROp::Neg, id);
  out.is_na = TAPE_INTERN.is_na[static_cast<std::size_t>(out.id)] != 0;
  return out;
}

// unary ! : always yields Logical, matching R. !NA -> NA; zero -> TRUE,
// non-zero -> FALSE. NaN counts as NA for Double/Dual.
inline Logical Logical::operator!() const {
  if (isNA()) return Logical::NA();
  return Logical(val == 0);
}
inline Logical Integer::operator!() const {
  if (isNA()) return Logical::NA();
  return Logical(val == 0);
}
inline Logical Double::operator!() const {
  if (std::isnan(val)) return Logical::NA();
  return Logical(val == 0.0);
}
inline Logical Dual::operator!() const {
  if (std::isnan(val)) return Logical::NA();
  return Logical(val == 0.0);
}
inline Logical ReverseDouble::operator!() const {
  if (is_na) return Logical::NA();
  const double v = get_val_from_tape();
  if (std::isnan(v)) return Logical::NA();
  return Logical(v == 0.0);
}

/*
--------------------------------------------------------------------------------------------------
Second dispatch layer
- these function overloads are used when no Arrays are involved in an operation
--------------------------------------------------------------------------------------------------
*/
// unary - ================================================
template<typename O>
requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto operator-(const O& o) -> decltype(o.operator-()) {
  return o.operator-();
}
// unary ! ================================================
template<typename O>
requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto operator!(const O& o) -> decltype(o.operator!()) {
  return o.operator!();
}
// sqrt ===================================================
template<typename O>
requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto sqrt(const O& o) -> decltype(o.sqrt()) {
  return o.sqrt();
}
// exp ===================================================
template<typename O>
requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto exp(const O& o) -> decltype(o.exp()) {
  return o.exp();
}
// log ===================================================
template<typename O>
requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto log(const O& o) -> decltype(o.log()) {
  return o.log();
}
// log10 ===================================================
template<typename O>
requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto log10(const O& o) -> decltype(o.log10()) {
  return o.log10();
}
// tan/atan/tanh =========================================
template<typename O>
requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto tan(const O& o) -> decltype(o.tan()) {
  return o.tan();
}
template<typename O>
requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto atan(const O& o) -> decltype(o.atan()) {
  return o.atan();
}
template<typename O>
requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto tanh(const O& o) -> decltype(o.tanh()) {
  return o.tanh();
}
// cos/acos/cosh =========================================
template<typename O>
requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto cos(const O& o) -> decltype(o.cos()) {
  return o.cos();
}
template<typename O>
requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto acos(const O& o) -> decltype(o.acos()) {
  return o.acos();
}
template<typename O>
requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto cosh(const O& o) -> decltype(o.cosh()) {
  return o.cosh();
}
// sin/asin/sinh =========================================
template<typename O>
requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto sin(const O& o) -> decltype(o.sin()) {
  return o.sin();
}
template<typename O>
requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto asin(const O& o) -> decltype(o.asin()) {
  return o.asin();
}
template<typename O>
requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto sinh(const O& o) -> decltype(o.sinh()) {
  return o.sinh();
}

// abs ===================================================
template<typename O>
requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto abs(const O& o) -> decltype(o.abs()) {
  return o.abs();
}

// && ===================================================
template<typename L, typename R>
requires (!IsArray<L> && !IsArray<R> && IsScalarOrScalarRef<L> && IsScalarOrScalarRef<R>)
inline auto operator&&(const L& l, const R& r) -> decltype( common_type_t<L,R>(l).operator&&( common_type_t<L,R>(r) ) ) {
  using CT = common_type_t<L, R>;
  return CT(l).operator&&( CT(r) );
}

// || ===================================================
template<typename L, typename R>
requires (!IsArray<L> && !IsArray<R> && IsScalarOrScalarRef<L> && IsScalarOrScalarRef<R>)
inline auto operator||(const L& l, const R& r) -> decltype( common_type_t<L,R>(l).operator||( common_type_t<L,R>(r) ) ) {
  using CT = common_type_t<L, R>;
  return CT(l).operator||( CT(r) );
}

// != ===================================================
template<typename L, typename R>
requires (!IsArray<L> && !IsArray<R> && (IsScalarOrScalarRef<L> || IsCppArithV<L>) && (IsScalarOrScalarRef<R> || IsCppArithV<R>) )
inline auto operator!=(const L& l, const R& r) -> decltype( common_type_t<L,R>(l).operator!=( common_type_t<L,R>(r) ) ){
  using CT = common_type_t<L, R>;
  return CT(l).operator!=( CT(r) );
}
// >= ===================================================
template<typename L, typename R>
requires (!IsArray<L> && !IsArray<R> && IsScalarOrScalarRef<L> && IsScalarOrScalarRef<R>)
inline auto operator>=(const L& l, const R& r) -> decltype( common_type_t<L,R>(l).operator>=( common_type_t<L,R>(r) ) ){
  using CT = common_type_t<L, R>;
  return CT(l).operator>=( CT(r) );
}
// > ===================================================
template<typename L, typename R>
requires (!IsArray<L> && !IsArray<R> && IsScalarOrScalarRef<L> && IsScalarOrScalarRef<R>)
inline auto operator>(const L& l, const R& r) -> decltype( common_type_t<L,R>(l).operator>( common_type_t<L,R>(r) ) ){
  using CT = common_type_t<L, R>;
  return CT(l).operator>( CT(r) );
}
// <= ===================================================
template<typename L, typename R>
requires (!IsArray<L> && !IsArray<R> && IsScalarOrScalarRef<L> && IsScalarOrScalarRef<R>)
inline auto operator<=(const L& l, const R& r) -> decltype( common_type_t<L,R>(l).operator<=( common_type_t<L,R>(r) ) ){
  using CT = common_type_t<L, R>;
  return CT(l).operator<=( CT(r) );
}
// < =====================================================
template<typename L, typename R>
requires (!IsArray<L> && !IsArray<R> && IsScalarOrScalarRef<L> && IsScalarOrScalarRef<R>)
inline auto operator<(const L& l, const R& r) -> decltype( common_type_t<L,R>(l).operator<( common_type_t<L,R>(r) ) ){
  using CT = common_type_t<L, R>;
  return CT(l).operator<( CT(r) );
}
// == ===================================================
template<typename L, typename R>
requires (!IsArray<L> && !IsArray<R> && IsScalarOrScalarRef<L> && IsScalarOrScalarRef<R>)
inline auto operator==(const L& l, const R& r) -> decltype( common_type_t<L,R>(l).operator==( common_type_t<L,R>(r) ) ){
  using CT = common_type_t<L, R>;
  return CT(l).operator==( CT(r) );
}
// pow ===================================================
template<typename L, typename R>
requires (!IsArray<L> && !IsArray<R> && IsScalarOrScalarRef<L> && IsScalarOrScalarRef<R>)
inline auto pow(const L& l, const R& r) -> decltype( common_type_t<L,R>(l).pow( common_type_t<L,R>(r) ) ){
  using CT = common_type_t<L, R>;
  return CT(l).pow( CT(r) );
}
// power (scalar; ^ codegens to etr::power, not etr::pow) ===========
template<typename L, typename R>
requires (!IsArray<L> && !IsArray<R> && IsScalarOrScalarRef<L> && IsScalarOrScalarRef<R>)
inline auto power(const L& l, const R& r) -> decltype( common_type_t<L,R>(l).pow( common_type_t<L,R>(r) ) ){
  using CT = common_type_t<L, R>;
  return CT(l).pow( CT(r) );
}
// / ===================================================
template<typename L, typename R>
requires (!IsArray<L> && !IsArray<R> && IsScalarOrScalarRef<L> && IsScalarOrScalarRef<R>)
inline auto operator/(const L& l, const R& r) -> decltype( common_type_t<L,R>(l).operator/( common_type_t<L,R>(r) ) ){
  using CT = common_type_t<L, R>;
  return CT(l).operator/( CT(r) );
}
// + ===================================================
template<typename L, typename R>
requires (!IsArray<L> && !IsArray<R> && IsScalarOrScalarRef<L> && IsScalarOrScalarRef<R>)
inline auto operator+(const L& l, const R& r) -> decltype( common_type_t<L,R>(l).operator+( common_type_t<L,R>(r) ) ){
  using CT = common_type_t<L, R>;
  return CT(l).operator+( CT(r) );
}
// - ===================================================
template<typename L, typename R>
requires (!IsArray<L> && !IsArray<R> && IsScalarOrScalarRef<L> && IsScalarOrScalarRef<R>)
inline auto operator-(const L& l, const R& r) -> decltype( common_type_t<L,R>(l).operator-( common_type_t<L,R>(r) ) ){
  using CT = common_type_t<L, R>;
  return CT(l).operator-( CT(r) );
}
// * ===================================================
template<typename L, typename R>
requires (!IsArray<L> && !IsArray<R> && IsScalarOrScalarRef<L> && IsScalarOrScalarRef<R>)
inline auto operator*(const L& l, const R& r) -> decltype( common_type_t<L,R>(l).operator*( common_type_t<L,R>(r) ) ){
  using CT = common_type_t<L, R>;
  return CT(l).operator*( CT(r) );
}
// % ===================================================
template<typename L, typename R>
requires (!IsArray<L> && !IsArray<R> && IsScalarOrScalarRef<L> && IsScalarOrScalarRef<R>)
inline auto operator%(const L& l, const R& r) -> decltype( common_type_t<L,R>(l).operator%( common_type_t<L,R>(r) ) ){
  using CT = common_type_t<L, R>;
  return CT(l).operator%( CT(r) );
}
// %/% (integer division) ==============================
template<typename L, typename R>
requires (!IsArray<L> && !IsArray<R> && IsScalarOrScalarRef<L> && IsScalarOrScalarRef<R>)
inline auto idiv(const L& l, const R& r) -> decltype( common_type_t<L,R>(l).idiv( common_type_t<L,R>(r) ) ){
  using CT = common_type_t<L, R>;
  return CT(l).idiv( CT(r) );
}

/*
--------------------------------------------------------------------------------------------------
Retrieve scalar value
--------------------------------------------------------------------------------------------------
*/
template<typename T> requires IsArithV<T>    inline auto get_scalar_val(const T& t) { return t; }
template<typename T> requires IsArithRefV<T> inline auto get_scalar_val(const T& t) {
  using DecayedT = Decayed<T>;
  using RetType  = to_ast_scalar_t<DecayedT>;
  return RetType(t);
}
inline ReverseDouble get_scalar_val(const ReverseDouble& x) { return x; }

template<typename T> requires std::is_arithmetic_v<T> inline T    get_val(const T& t) { return t; }
template<typename T> requires IsArithV<T>             inline auto get_val(const T& t) { return t.val; }
template<typename T> requires IsArithRefV<T>          inline auto get_val(const T& t) { return *(t.p_val); }
inline double get_val(const ReverseDouble& x) { return x.get_val_from_tape(); }

// preserve na cast
// --------------------------------------------------------------------------------------------------
template <class Out, class In> inline Out cast_preserve_na(const In& x) {
  using InD = Decayed<In>;
  // Out Logical or Integer
  if constexpr (IsLogical<Out> || IsInteger<Out>) {
    // Inner type is logical or integer
    if constexpr (IsLogical<InD> || IsInteger<InD>) {
      if (x.isNA()) return Out::NA(); else return Out(get_val(x));
    }
    // Inner type is real
    else {
      const auto s = get_scalar_val(x);
      if (s.isNA()) {
        return Out::NA();
      } else if (s.isNaN()) {
        return Out::NA();
      } else if (s.isInfinite()) {
        return Out::NA();
      } else {
        return Out(get_val(s));
      }
    }
  }
  // Out is any real type
  else {
    // Inner type is logical or integer
    if constexpr (IsLogical<InD> || IsInteger<InD>) {
      if (x.isNA()) return Out::NA(); else return Out(get_val(x));
    }
    // Inner type is real
    else {
      const auto s = get_scalar_val(x);
      if (s.isNA()) {
        return Out::NA();
      } else if (s.isNaN()) {
        return Out::NaN();
      } else if (s.isInfinite()) {
        return Out::Inf();
      } else {
        return Out(get_val(s));
      }
    }
  }

}

/*
--------------------------------------------------------------------------------------------------
Reference scalars
basically the same as the normal scalars but storing a pointer to a value
all the operations are not defined for these classes as they are passed through the second
dispatch layer, as the second dispatch layer requires only that the objects are not arrays
and that they are either sclars or scalar references.
--------------------------------------------------------------------------------------------------
*/
struct LogicalRef {
  int* p_val;
  operator Logical() const {
    return Logical(*p_val);
  }
  // Scalar operations, delegated to the referenced value via operator Logical().
  inline Integer operator+(const Logical& o) const { return Logical(*this) + o; }
  inline Integer operator-(const Logical& o) const { return Logical(*this) - o; }
  inline Integer operator%(const Logical& o) const { return Logical(*this) % o; }
  inline Integer idiv(const Logical& o) const { return Logical(*this).idiv(o); }
  inline Integer operator*(const Logical& o) const { return Logical(*this) * o; }
  inline Double  operator/(const Logical& o) const { return Logical(*this) / o; }
  inline Double  pow(const Logical& o) const { return Logical(*this).pow(o); }
  inline Logical operator==(const Logical& o) const { return Logical(*this) == o; }
  inline Logical operator< (const Logical& o) const { return Logical(*this) <  o; }
  inline Logical operator<=(const Logical& o) const { return Logical(*this) <= o; }
  inline Logical operator> (const Logical& o) const { return Logical(*this) >  o; }
  inline Logical operator>=(const Logical& o) const { return Logical(*this) >= o; }
  inline Logical operator!=(const Logical& o) const { return Logical(*this) != o; }
  inline Logical operator&&(const Logical& o) const { return Logical(*this) && o; }
  inline Logical operator||(const Logical& o) const { return Logical(*this) || o; }
  inline Logical operator& (const Logical& o) const { return Logical(*this) &  o; }
  inline Logical operator| (const Logical& o) const { return Logical(*this) |  o; }
  inline Double sin()   const { return Logical(*this).sin(); }
  inline Double asin()  const { return Logical(*this).asin(); }
  inline Double sinh()  const { return Logical(*this).sinh(); }
  inline Double cos()   const { return Logical(*this).cos(); }
  inline Double acos()  const { return Logical(*this).acos(); }
  inline Double cosh()  const { return Logical(*this).cosh(); }
  inline Double tan()   const { return Logical(*this).tan(); }
  inline Double atan()  const { return Logical(*this).atan(); }
  inline Double tanh()  const { return Logical(*this).tanh(); }
  inline Double exp()   const { return Logical(*this).exp(); }
  inline Double log()   const { return Logical(*this).log(); }
  inline Double log10() const { return Logical(*this).log10(); }
  inline Double sqrt()  const { return Logical(*this).sqrt(); }
  inline Integer abs()  const { return Logical(*this).abs(); }
  inline Integer operator-() const { return -Logical(*this); }
  inline Logical operator!() const { return !Logical(*this); }
  inline bool isNA() const noexcept { return Logical(*this).isNA(); }
  // Explicit copy-assign: write through the referenced slot, do not rebind.
  // Without this the compiler-generated copy-assign copies pointers and
  // statements like `at(a, i) = at(a, j)` silently become no-ops.
  LogicalRef& operator=(const LogicalRef& other) {
    if (this == &other) return *this;
    *p_val = *other.p_val;
    return *this;
  }
  LogicalRef& operator=(const Logical& x) {
    *p_val = x.val;
    return *this;
  }
  // IsArithRefV (LogicalRef/IntegerRef/DoubleRef/DualRef) covers cross-type
  // Ref sources (e.g. lv[i] = iv[j]); get_val/get_scalar_val already have
  // overloads for it (extracting through *p_val / the Ref's own conversion
  // operator), so this one template handles every source type uniformly.
  template<typename T> requires (IsArithV<T> || IsArithRefV<T>) LogicalRef& operator=(const T& x) {
    *p_val = Logical(get_scalar_val(x)).val;
    return *this;
  }
  // delegate to Logical so the NA guard applies, like every other method here
  explicit inline operator bool() const { return static_cast<bool>(Logical(*this)); }
  explicit inline LogicalRef(int* v);
  inline LogicalRef(Logical) = delete;
  inline LogicalRef(bool) = delete;

  template<typename T> requires IsArray<Decayed<T>> inline LogicalRef& operator=(const T& arr) {
    ass<"You cannot assign an array with length > 1 to a scalar variable">(arr.size() == 1);
    *this = arr.get(0);
    return *this;
  }
};

struct IntegerRef {
  int* p_val;
  operator Integer() const {
    return Integer(*p_val);
  }
  // Scalar operations, delegated to the referenced value via operator Integer().
  inline Integer operator+(const Integer& o) const { return Integer(*this) + o; }
  inline Integer operator-(const Integer& o) const { return Integer(*this) - o; }
  inline Integer operator%(const Integer& o) const { return Integer(*this) % o; }
  inline Integer idiv(const Integer& o) const { return Integer(*this).idiv(o); }
  inline Integer operator*(const Integer& o) const { return Integer(*this) * o; }
  inline Double  operator/(const Integer& o) const { return Integer(*this) / o; }
  inline Double  pow(const Integer& o) const { return Integer(*this).pow(o); }
  inline IntegerRef& operator+=(const Integer& o) { *this = (Integer(*this) + o); return *this; }
  inline IntegerRef& operator-=(const Integer& o) { *this = (Integer(*this) - o); return *this; }
  inline IntegerRef& operator*=(const Integer& o) { *this = (Integer(*this) * o); return *this; }
  inline Logical operator==(const Integer& o) const { return Integer(*this) == o; }
  inline Logical operator< (const Integer& o) const { return Integer(*this) <  o; }
  inline Logical operator<=(const Integer& o) const { return Integer(*this) <= o; }
  inline Logical operator> (const Integer& o) const { return Integer(*this) >  o; }
  inline Logical operator>=(const Integer& o) const { return Integer(*this) >= o; }
  inline Logical operator!=(const Integer& o) const { return Integer(*this) != o; }
  inline Logical operator&&(const Integer& o) const { return Integer(*this) && o; }
  inline Logical operator||(const Integer& o) const { return Integer(*this) || o; }
  inline Logical operator& (const Integer& o) const { return Integer(*this) &  o; }
  inline Logical operator| (const Integer& o) const { return Integer(*this) |  o; }
  inline Double sin()   const { return Integer(*this).sin(); }
  inline Double asin()  const { return Integer(*this).asin(); }
  inline Double sinh()  const { return Integer(*this).sinh(); }
  inline Double cos()   const { return Integer(*this).cos(); }
  inline Double acos()  const { return Integer(*this).acos(); }
  inline Double cosh()  const { return Integer(*this).cosh(); }
  inline Double tan()   const { return Integer(*this).tan(); }
  inline Double atan()  const { return Integer(*this).atan(); }
  inline Double tanh()  const { return Integer(*this).tanh(); }
  inline Double exp()   const { return Integer(*this).exp(); }
  inline Double log()   const { return Integer(*this).log(); }
  inline Double log10() const { return Integer(*this).log10(); }
  inline Double sqrt()  const { return Integer(*this).sqrt(); }
  inline Integer abs()  const { return Integer(*this).abs(); }
  inline Integer operator-() const { return -Integer(*this); }
  inline Logical operator!() const { return !Integer(*this); }
  inline bool isNA() const noexcept { return Integer(*this).isNA(); }
  explicit inline operator bool() const { return static_cast<bool>(Integer(*this)); }
  IntegerRef& operator=(const IntegerRef& other) {
    if (this == &other) return *this;
    *p_val = *other.p_val;
    return *this;
  }
  IntegerRef& operator=(const Integer& x) {
    *p_val = x.val;
    return *this;
  }
  template<typename T> requires (IsArithV<T> || IsArithRefV<T>) IntegerRef& operator=(const T& x) {
    *p_val = Integer(get_scalar_val(x)).val;
    return *this;
  }
  explicit inline IntegerRef(int* v);
  inline IntegerRef(Integer) = delete;
  inline IntegerRef(int) = delete;

  template<typename T> requires IsArray<Decayed<T>> inline IntegerRef& operator=(const T& arr) {
    ass<"You cannot assign an array with length > 1 to a scalar variable">(arr.size() == 1);
    *this = arr.get(0);
    return *this;
  }
};
struct DoubleRef {
  double* p_val;
  operator Double() const {
    return Double(*p_val);
  }
  // Scalar operations, delegated to the referenced value via operator Double().
  inline Double operator+(const Double& o) const { return Double(*this) + o; }
  inline Double operator-(const Double& o) const { return Double(*this) - o; }
  inline Double operator%(const Double& o) const { return Double(*this) % o; }
  inline Double idiv(const Double& o) const { return Double(*this).idiv(o); }
  inline Double operator*(const Double& o) const { return Double(*this) * o; }
  inline Double operator/(const Double& o) const { return Double(*this) / o; }
  inline Double pow(const Double& o) const { return Double(*this).pow(o); }
  inline DoubleRef& operator+=(const Double& o) { *this = (Double(*this) + o); return *this; }
  inline DoubleRef& operator-=(const Double& o) { *this = (Double(*this) - o); return *this; }
  inline DoubleRef& operator*=(const Double& o) { *this = (Double(*this) * o); return *this; }
  inline DoubleRef& operator/=(const Double& o) { *this = (Double(*this) / o); return *this; }
  inline Logical operator==(const Double& o) const { return Double(*this) == o; }
  inline Logical operator< (const Double& o) const { return Double(*this) <  o; }
  inline Logical operator<=(const Double& o) const { return Double(*this) <= o; }
  inline Logical operator> (const Double& o) const { return Double(*this) >  o; }
  inline Logical operator>=(const Double& o) const { return Double(*this) >= o; }
  inline Logical operator!=(const Double& o) const { return Double(*this) != o; }
  inline Logical operator&&(const Double& o) const { return Double(*this) && o; }
  inline Logical operator||(const Double& o) const { return Double(*this) || o; }
  inline Logical operator& (const Double& o) const { return Double(*this) &  o; }
  inline Logical operator| (const Double& o) const { return Double(*this) |  o; }
  inline Double sin()   const { return Double(*this).sin(); }
  inline Double asin()  const { return Double(*this).asin(); }
  inline Double sinh()  const { return Double(*this).sinh(); }
  inline Double cos()   const { return Double(*this).cos(); }
  inline Double acos()  const { return Double(*this).acos(); }
  inline Double cosh()  const { return Double(*this).cosh(); }
  inline Double tan()   const { return Double(*this).tan(); }
  inline Double atan()  const { return Double(*this).atan(); }
  inline Double tanh()  const { return Double(*this).tanh(); }
  inline Double exp()   const { return Double(*this).exp(); }
  inline Double log()   const { return Double(*this).log(); }
  inline Double log10() const { return Double(*this).log10(); }
  inline Double sqrt()  const { return Double(*this).sqrt(); }
  inline Double abs()   const { return Double(*this).abs(); }
  inline Double operator-() const { return -Double(*this); }
  inline Logical operator!() const { return !Double(*this); }
  inline bool isNA()       const noexcept { return Double(*this).isNA(); }
  inline bool isNaN()      const noexcept { return Double(*this).isNaN(); }
  inline bool isFinite()   const noexcept { return Double(*this).isFinite(); }
  inline bool isInfinite() const noexcept { return Double(*this).isInfinite(); }
  explicit inline operator bool() const { return static_cast<bool>(Double(*this)); }
  DoubleRef& operator=(const DoubleRef& other) {
    if (this == &other) return *this;
    *p_val = *other.p_val;
    return *this;
  }
  DoubleRef& operator=(const Double& x) {
    *p_val = x.val;
    return *this;
  }
  template<typename T> requires (IsArithV<T> || IsArithRefV<T>) DoubleRef& operator=(const T& x) {
    *p_val = Double(get_scalar_val(x)).val;
    return *this;
  }
  explicit inline DoubleRef(double* v);
  inline DoubleRef(Double) = delete;
  inline DoubleRef(double) = delete;
  template<typename T> requires IsArray<Decayed<T>> inline DoubleRef& operator=(const T& arr) {
    ass<"You cannot assign an array with length > 1 to a scalar variable">(arr.size() == 1);
    *this = arr.get(0);
    return *this;
  }
};

struct DualRef {
  double* p_val;
  double* p_dot;
  operator Dual() const {
    return Dual(*p_val, *p_dot);
  }
  // Scalar operations, delegated to the referenced value via operator Dual().
  inline Dual operator+(const Dual& o) const { return Dual(*this) + o; }
  inline Dual operator-(const Dual& o) const { return Dual(*this) - o; }
  inline Dual operator%(const Dual& o) const { return Dual(*this) % o; }
  inline Dual idiv(const Dual& o) const { return Dual(*this).idiv(o); }
  inline Dual operator*(const Dual& o) const { return Dual(*this) * o; }
  inline Dual operator/(const Dual& o) const { return Dual(*this) / o; }
  inline Dual pow(const Dual& o) const { return Dual(*this).pow(o); }
  inline DualRef& operator+=(const Dual& o) { *this = (Dual(*this) + o); return *this; }
  inline DualRef& operator-=(const Dual& o) { *this = (Dual(*this) - o); return *this; }
  inline DualRef& operator*=(const Dual& o) { *this = (Dual(*this) * o); return *this; }
  inline DualRef& operator/=(const Dual& o) { *this = (Dual(*this) / o); return *this; }
  inline Logical operator==(const Dual& o) const { return Dual(*this) == o; }
  inline Logical operator< (const Dual& o) const { return Dual(*this) <  o; }
  inline Logical operator<=(const Dual& o) const { return Dual(*this) <= o; }
  inline Logical operator> (const Dual& o) const { return Dual(*this) >  o; }
  inline Logical operator>=(const Dual& o) const { return Dual(*this) >= o; }
  inline Logical operator!=(const Dual& o) const { return Dual(*this) != o; }
  inline Logical operator&&(const Dual& o) const { return Dual(*this) && o; }
  inline Logical operator||(const Dual& o) const { return Dual(*this) || o; }
  inline Logical operator& (const Dual& o) const { return Dual(*this) &  o; }
  inline Logical operator| (const Dual& o) const { return Dual(*this) |  o; }
  inline Dual sin()   const { return Dual(*this).sin(); }
  inline Dual asin()  const { return Dual(*this).asin(); }
  inline Dual sinh()  const { return Dual(*this).sinh(); }
  inline Dual cos()   const { return Dual(*this).cos(); }
  inline Dual acos()  const { return Dual(*this).acos(); }
  inline Dual cosh()  const { return Dual(*this).cosh(); }
  inline Dual tan()   const { return Dual(*this).tan(); }
  inline Dual atan()  const { return Dual(*this).atan(); }
  inline Dual tanh()  const { return Dual(*this).tanh(); }
  inline Dual exp()   const { return Dual(*this).exp(); }
  inline Dual log()   const { return Dual(*this).log(); }
  inline Dual log10() const { return Dual(*this).log10(); }
  inline Dual sqrt()  const { return Dual(*this).sqrt(); }
  inline Dual abs()   const { return Dual(*this).abs(); }
  inline Dual operator-() const { return -Dual(*this); }
  inline Logical operator!() const { return !Dual(*this); }
  inline bool isNA()          const noexcept { return Dual(*this).isNA(); }
  inline bool isNADot()       const noexcept { return Dual(*this).isNADot(); }
  inline bool isNaN()         const noexcept { return Dual(*this).isNaN(); }
  inline bool isNaNDot()      const noexcept { return Dual(*this).isNaNDot(); }
  inline bool isFinite()      const noexcept { return Dual(*this).isFinite(); }
  inline bool isInfinite()    const noexcept { return Dual(*this).isInfinite(); }
  inline bool isFiniteDot()   const noexcept { return Dual(*this).isFiniteDot(); }
  inline bool isInfiniteDot() const noexcept { return Dual(*this).isInfiniteDot(); }
  explicit inline operator bool() const { return static_cast<bool>(Dual(*this)); }
  DualRef& operator=(const DualRef& other) {
    if (this == &other) return *this;
    *p_val = *other.p_val;
    *p_dot = *other.p_dot;
    return *this;
  }
  DualRef& operator=(const Dual& x) {
    *p_val = x.val;
    *p_dot = x.dot;
    return *this;
  }
  template<typename T> requires (IsArithV<T> || IsArithRefV<T>) DualRef& operator=(const T& x) {
    *p_val    = Dual(get_scalar_val(x)).val;
    *p_dot    = 0.0;
    return *this;
  }
  explicit inline DualRef(double* v, double* d);
  inline DualRef(Dual) = delete;
  inline DualRef(double, double) = delete;
  template<typename T> requires IsArray<Decayed<T>> inline DualRef& operator=(const T& arr) {
    ass<"You cannot assign an array with length > 1 to a scalar variable">(arr.size() == 1);
    *this = arr.get(0);
    return *this;
  }
};

inline LogicalRef::LogicalRef(int*    v) : p_val(v) {}
inline IntegerRef::IntegerRef(int*    v) : p_val(v) {}
inline DoubleRef ::DoubleRef (double* v) : p_val(v) {}
inline DualRef   ::DualRef   (double* v, double* d) : p_val(v), p_dot(d) {}

/*
-----------------------------------------------------------------------------------------------------------
Special functions (R's nmath)
- lgamma, digamma, trigamma, log1p, expm1: tape ops
- gamma, beta, lbeta, choose, lchoose: value from nmath, derivatives from an AD expression
-----------------------------------------------------------------------------------------------------------
*/
namespace special_internally {

inline double unary_value(ROp op, double x) {
  switch (op) {
    case ROp::Lgamma:   return nmath::log_gamma(x);
    case ROp::Digamma:  return nmath::digamma_function(x);
    case ROp::Trigamma: return nmath::trigamma_function(x);
    case ROp::Log1p:    return std::log1p(x);
    case ROp::Expm1:    return std::expm1(x);
    default:
      ass<"special function: unsupported op">(false);
      return 0.0;
  }
}

inline double unary_derivative(ROp op, double x, double y) {
  switch (op) {
    case ROp::Lgamma:   return nmath::digamma_function(x);
    case ROp::Digamma:  return nmath::trigamma_function(x);
    case ROp::Trigamma: return nmath::polygamma_function(x, 2);
    case ROp::Log1p:    return 1.0 / (1.0 + x);
    case ROp::Expm1:    return y + 1.0;
    default:
      ass<"special function: unsupported op">(false);
      return 0.0;
  }
}

template <ROp op, typename O> inline auto unary(const O& o) {
  const auto s = get_scalar_val(o);
  using S = Decayed<decltype(s)>;
  if constexpr (IS<S, ReverseDouble>) {
    return s.unary_(op);
  } else if constexpr (IS<S, Dual>) {
    const double v = unary_value(op, s.val);
    if (!std::isfinite(v)) return dual_nonfinite(v);
    return Dual(v, unary_derivative(op, s.val, v) * s.dot);
  } else {
    if (s.isNA()) return Double::NA();
    return Double(unary_value(op, static_cast<double>(s.val)));
  }
}

template <typename O> using ValueType = Decayed<decltype(get_scalar_val(std::declval<O>()))>;

template <typename A, typename B>
using ResultType = common_type_t<common_type_t<ValueType<A>, ValueType<B>>, Double>;

// value + (expression - value of expression) is exactly value, with the derivatives of expression
template <typename T> inline T add_derivatives(double value, const T& expression) {
  const double expression_value = get_val(expression);
  if (!std::isfinite(value) || !std::isfinite(expression_value)) return T(value);
  return T(value) + (expression - T(expression_value));
}

// value * exp(L - value of L) is exactly value; first and second derivatives as value * exp(L)
template <typename T> inline T scale_derivatives(double value, const T& log_expression) {
  const double log_value = get_val(log_expression);
  if (!std::isfinite(value) || !std::isfinite(log_value) || value == 0.0) return T(value);
  return T(value) * (log_expression - T(log_value)).exp();
}

} // namespace special_internally

template <typename O> requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto lgamma(const O& o) { return special_internally::unary<ROp::Lgamma>(o); }

template <typename O> requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto digamma_function(const O& o) { return special_internally::unary<ROp::Digamma>(o); }

template <typename O> requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto trigamma_function(const O& o) { return special_internally::unary<ROp::Trigamma>(o); }

template <typename O> requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto log1p(const O& o) { return special_internally::unary<ROp::Log1p>(o); }

template <typename O> requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto expm1(const O& o) { return special_internally::unary<ROp::Expm1>(o); }

template <typename O> requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto gamma(const O& o) {
  const auto s = get_scalar_val(o);
  using T = common_type_t<Decayed<decltype(s)>, Double>;
  if (s.isNA()) return T::NA();
  const double value = nmath::gamma_function(static_cast<double>(get_val(s)));
  if constexpr (IS<T, Double>) {
    return Double(value);
  } else {
    return special_internally::scale_derivatives(value, lgamma(T(s)));
  }
}

// R: lfactorial(x) = lgamma(x + 1), factorial(x) = gamma(x + 1)
template <typename O> requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto lfactorial(const O& o) {
  using T = common_type_t<special_internally::ValueType<O>, Double>;
  return lgamma(T(get_scalar_val(o)) + T(1.0));
}

template <typename O> requires (!IsArray<O> && IsScalarOrScalarRef<O>)
inline auto factorial(const O& o) {
  using T = common_type_t<special_internally::ValueType<O>, Double>;
  return gamma(T(get_scalar_val(o)) + T(1.0));
}

template <typename A, typename B>
requires (!IsArray<A> && !IsArray<B> && IsScalarOrScalarRef<A> && IsScalarOrScalarRef<B>)
inline auto lbeta_function(const A& a, const B& b) {
  using T = special_internally::ResultType<A, B>;
  const auto av = get_scalar_val(a);
  const auto bv = get_scalar_val(b);
  if (av.isNA() || bv.isNA()) return T::NA();
  const double value = nmath::log_beta(static_cast<double>(get_val(av)), static_cast<double>(get_val(bv)));
  if constexpr (IS<T, Double>) {
    return Double(value);
  } else {
    const T ta(av), tb(bv);
    return special_internally::add_derivatives(value, lgamma(ta) + lgamma(tb) - lgamma(ta + tb));
  }
}

template <typename A, typename B>
requires (!IsArray<A> && !IsArray<B> && IsScalarOrScalarRef<A> && IsScalarOrScalarRef<B>)
inline auto beta_function(const A& a, const B& b) {
  using T = special_internally::ResultType<A, B>;
  const auto av = get_scalar_val(a);
  const auto bv = get_scalar_val(b);
  if (av.isNA() || bv.isNA()) return T::NA();
  const double value = nmath::beta_function(static_cast<double>(get_val(av)), static_cast<double>(get_val(bv)));
  if constexpr (IS<T, Double>) {
    return Double(value);
  } else {
    const T ta(av), tb(bv);
    return special_internally::scale_derivatives(value, lgamma(ta) + lgamma(tb) - lgamma(ta + tb));
  }
}

// k is rounded like in R, so there is no derivative with respect to k
template <typename N, typename K>
requires (!IsArray<N> && !IsArray<K> && IsScalarOrScalarRef<N> && IsScalarOrScalarRef<K>)
inline auto lchoose_function(const N& n, const K& k) {
  using T = special_internally::ResultType<N, K>;
  const auto nv = get_scalar_val(n);
  const auto kv = get_scalar_val(k);
  if (nv.isNA() || kv.isNA()) return T::NA();
  const double k_value = static_cast<double>(get_val(kv));
  const double value = nmath::log_binomial_coefficient(static_cast<double>(get_val(nv)), k_value);
  if constexpr (IS<T, Double>) {
    return Double(value);
  } else {
    const double k_rounded = nmath::force_integer(k_value);
    const T tn(nv);
    if (!(k_rounded >= 1)) return T(value);
    if (k_rounded == 1) return special_internally::add_derivatives(value, abs(tn).log());
    return special_internally::add_derivatives(value, lgamma(tn + T(1.0)) - lgamma(tn + T(1.0 - k_rounded)));
  }
}

template <typename N, typename K>
requires (!IsArray<N> && !IsArray<K> && IsScalarOrScalarRef<N> && IsScalarOrScalarRef<K>)
inline auto choose_function(const N& n, const K& k) {
  using T = special_internally::ResultType<N, K>;
  const auto nv = get_scalar_val(n);
  const auto kv = get_scalar_val(k);
  if (nv.isNA() || kv.isNA()) return T::NA();
  const double k_value = static_cast<double>(get_val(kv));
  const double value = nmath::binomial_coefficient(static_cast<double>(get_val(nv)), k_value);
  if constexpr (IS<T, Double>) {
    return Double(value);
  } else {
    const double k_rounded = nmath::force_integer(k_value);
    const T tn(nv);
    if (!(k_rounded >= 1)) return T(value);
    // NOTE: the product is a polynomial in n, so its derivative is also right where choose is 0
    if (k_rounded < 30) {
      T product = tn;
      for (int j = 2; j <= static_cast<int>(k_rounded); j++) {
        product = product * ((tn + T(1.0 - j)) / T(static_cast<double>(j)));
      }
      return special_internally::add_derivatives(value, product);
    }
    return special_internally::scale_derivatives(value, lgamma(tn + T(1.0)) - lgamma(tn + T(1.0 - k_rounded)));
  }
}

} // namespace etr

#endif
