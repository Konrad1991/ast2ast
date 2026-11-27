#ifndef BINARYOPERATION_ETR_HPP
#define BINARYOPERATION_ETR_HPP

namespace etr {

template <typename L, typename R, typename Trait>
struct BinaryOpClassIterator {
  const L& l;
  const R& r;
  size_t index;

  BinaryOpClassIterator(const L& l_, const R& r_, size_t index_ = 0)
  : l(l_), r(r_), index(index_) {}

  auto operator*() const {
    constexpr bool is_scalar_l = IsScalarLike<L>;
    constexpr bool is_scalar_r = IsScalarLike<R>;
    if constexpr (IS<Trait, RangeTrait>) {
      return L(Trait::f(l, r, index));
    } else if constexpr (!is_scalar_l && is_scalar_r) {
      return Trait::f(l.get(index), r);
    } else if constexpr (is_scalar_l && !is_scalar_r) {
      return Trait::f(l, r.get(index));
    } else if constexpr (!is_scalar_l && !is_scalar_r) {
      return Trait::f(l.get(index), r.get(index));
    } else if constexpr (is_scalar_l && is_scalar_r) {
      return Trait::f(l, r);
    }
  }

  BinaryOpClassIterator& operator++() {
    ++index;
    return *this;
  }
};

struct BinaryOpSentinel {
  std::size_t n;
};

template<typename L, typename R, typename Trait>
inline bool operator!=(const BinaryOpClassIterator<L, R, Trait>& it, const BinaryOpSentinel& s) {
  return it.index < s.n;
}

template <typename L, typename R, typename BTrait>
inline auto determine_type_binary_op() {
  if constexpr (IsComparisonTrait<BTrait>) {
    return Logical{};
  } else if constexpr (IS<BTrait, RangeTrait>) {
    return L{};
  } else if constexpr (IsDoubleResultTrait<BTrait>) {
    using value_type = common_type_t<decltype(determine_type_binary_op<L, R, PlusTrait>()), Double>;
    return value_type{};
  } else if constexpr (IsArray<L> && IsArray<R>) {
    using value_type = common_type_t<typename L::value_type, typename R::value_type>;
    return value_type{};
  } else if constexpr (!IsArray<L> && IsArray<R>) {
    using value_type = common_type_t<L, typename R::value_type>;
    return value_type{};
  } else if constexpr (IsArray<L> && !IsArray<R>) {
    using value_type = common_type_t<typename L::value_type, R>;
    return value_type{};
  }
}

template <typename L, typename R, typename BTrait> struct BinaryOperation {
  using Trait = BTrait;
  using Type = decltype(determine_type_binary_op<L, R, BTrait>());
  using value_type = decltype(determine_type_binary_op<L, R, BTrait>());
  ConstHolder<L> l;
  ConstHolder<R> r;
  using typeTraitL = L;
  using typeTraitR = R;
  using TypeTrait = BinaryTrait;

  // l value & l value
  BinaryOperation(const L &l_, const R &r_) : l(l_), r(r_) {}
  // l value & r value
  BinaryOperation(const L &l_, R &&r_) : l(l_), r(std::move(r_)) {}
  // r value & l value
  BinaryOperation(L &&l_, const R &r_) : l(std::move(l_)), r(r_) {}
  // r value & r value
  BinaryOperation(L &&l_, R &&r_) : l(std::move(l_)), r(std::move(r_)) {}

  auto get(std::size_t i) const {
    constexpr bool is_scalar_l = IsScalarLike<L>;
    constexpr bool is_scalar_r = IsScalarLike<R>;
    if constexpr (IS<BTrait, RangeTrait>) {
      return value_type(Trait::f(l.get(), r.get(), i));
    } else if constexpr (!is_scalar_l && is_scalar_r) {
      return Trait::f(l.get().get(i), r.get());
    } else if constexpr (is_scalar_l && !is_scalar_r) {
      return Trait::f(l.get(), r.get().get(i));
    } else if constexpr (!is_scalar_l && !is_scalar_r) {
      return Trait::f(l.get().get(i), r.get().get(i));
    } else if constexpr (is_scalar_l && is_scalar_r) {
      return Trait::f(l.get(), r.get());
    }
  }
  // For when this BinaryOperation is itself nested inside another view/
  // expression (e.g. subset-of-subset) whose caller already proved i is
  // in bounds.
  auto get_unchecked(std::size_t i) const {
    constexpr bool is_scalar_l = IsScalarLike<L>;
    constexpr bool is_scalar_r = IsScalarLike<R>;
    if constexpr (IS<BTrait, RangeTrait>) {
      return value_type(Trait::f(l.get(), r.get(), i));
    } else if constexpr (!is_scalar_l && is_scalar_r) {
      return Trait::f(l.get().get_unchecked(i), r.get());
    } else if constexpr (is_scalar_l && !is_scalar_r) {
      return Trait::f(l.get(), r.get().get_unchecked(i));
    } else if constexpr (!is_scalar_l && !is_scalar_r) {
      return Trait::f(l.get().get_unchecked(i), r.get().get_unchecked(i));
    } else if constexpr (is_scalar_l && is_scalar_r) {
      return Trait::f(l.get(), r.get());
    }
  }
  template<typename V> void set(std::size_t i, const V& val) = delete;

  std::size_t size() const {
    constexpr bool is_scalar_l = IsScalarLike<L>;
    constexpr bool is_scalar_r = IsScalarLike<R>;
    if constexpr (IS<BTrait, RangeTrait>) {
      return Trait::size(l.get(), r.get());
    } else if constexpr (!is_scalar_l && is_scalar_r) {
      return l.get().size();
    } else if constexpr (is_scalar_l && !is_scalar_r) {
      return r.get().size();
    } else if constexpr (!is_scalar_l && !is_scalar_r) {
      return l.get().size() > r.get().size() ? l.get().size() : r.get().size();
    } else if constexpr (is_scalar_l && is_scalar_r) {
      return 1;
    }
  }

  // Copy constructor
  BinaryOperation(const BinaryOperation& other) : l(other.l), r(other.r) {}
  // Copy assignment
  BinaryOperation& operator=(const BinaryOperation& other) = delete;
  // Move constructor
  BinaryOperation(BinaryOperation&& other) : l(std::move(other.l)), r(std::move(other.r)) {}
  // Move assignment
  BinaryOperation& operator=(BinaryOperation&& other) = delete;

  auto begin() const { return BinaryOpClassIterator<L, R, BTrait>{l.get(), r.get(), 0}; }
  auto end() const { return BinaryOpSentinel{this->size()}; }
};

template <typename T, typename L, typename R, typename Trait>
using BinaryArray =
Array<T, BinaryOperation<L, R, Trait>>;


inline Dim match_dims(const Dim& l_dim, const Dim& r_dim) {
  ass<"encountered non-conformable arrays">(l_dim.size() == r_dim.size());
  for (std::size_t i = 0; i < l_dim.size(); i++) {
    if (l_dim[i] != r_dim[i]) ass<"encountered non-conformable arrays">(false);
  }
  return l_dim;
}

template <typename T>
inline auto make_range(T start, long step, std::size_t len) {
  using Op = BinaryOperation<T, RangeSpec, RangeTrait>;
  return Array<T, Op>(Op(std::move(start), RangeSpec{step, len}), Dim{len});
}

template <typename T>
concept IsIntRangeArray = IsRangeArray<T> && IsInteger<typename T::value_type>;

template <typename S>
concept IsIntScalar = IsScalarLike<S> && IsInteger<Decayed<decltype(get_scalar_val(std::declval<S>()))>>;

template <typename LD, typename RD>
concept IsIntRangeAndScalar =
  (IsIntRangeArray<LD> && IsIntScalar<RD>) || (IsIntScalar<LD> && IsIntRangeArray<RD>);

// range +-* integer scalar stays an affine range
template <typename Trait, typename LD, typename RD>
concept IsAffineRangeOp =
  (IS<Trait, PlusTrait> || IS<Trait, MinusTrait> || IS<Trait, TimesTrait>) &&
  IsIntRangeAndScalar<LD, RD>;

template <typename Trait, bool range_left, typename Rng, typename S>
inline auto affine_range_op(const Rng& rng, const S& s_) {
  using V = typename Rng::value_type;
  const V s = get_scalar_val(s_);
  const V start = rng.d.l.get();
  const RangeSpec spec = rng.d.r.get();
  if constexpr (IS<Trait, PlusTrait>) {
    return make_range(start + s, spec.step, spec.len);
  } else if constexpr (IS<Trait, MinusTrait>) {
    if constexpr (range_left) {
      return make_range(start - s, spec.step, spec.len);
    } else {
      return make_range(s - start, -spec.step, spec.len);
    }
  } else {
    // NA s: start becomes NA, so every element is NA regardless of step
    return make_range(start * s, spec.step * static_cast<long>(get_val(s)), spec.len);
  }
}

template <typename L, typename R, typename Trait>
inline auto create_bin_vec(L &&l,R &&r) {
  using LD = std::decay_t<L>;
  using RD = std::decay_t<R>;
  constexpr bool is_scalar_l = IsScalarLike<LD>;
  constexpr bool is_scalar_r = IsScalarLike<RD>;
  using T = decltype(determine_type_binary_op<LD, RD, Trait>());
  if constexpr (IsAffineRangeOp<Trait, LD, RD>) {
    if constexpr (IsIntRangeArray<LD>) {
      return affine_range_op<Trait, true>(l, r);
    } else {
      return affine_range_op<Trait, false>(r, l);
    }
  } else if constexpr (!is_scalar_l && is_scalar_r) {
    using Ld = std::decay_t<decltype(l.d)>;
    if constexpr(IsRvalueV<L&&>) {
      return BinaryArray<T, Ld, RD, Trait>(
        BinaryOperation<Ld, RD, Trait>(std::move(l.d), std::forward<R>(r)), l.get_dim());
    } else {
      return BinaryArray<T, Ld, RD, Trait>(
        BinaryOperation<Ld, RD, Trait>(l.d, std::forward<R>(r)), l.get_dim());
    }
  } else if constexpr (is_scalar_l && !is_scalar_r) {
    using Rd = std::decay_t<decltype(r.d)>;
    if constexpr(IsRvalueV<R&&>) {
      return BinaryArray<T, LD, Rd, Trait>(
        BinaryOperation<LD, Rd, Trait>(std::forward<L>(l), std::move(r.d)), r.get_dim());
    } else {
      return BinaryArray<T, LD, Rd, Trait>(
        BinaryOperation<LD, Rd, Trait>(std::forward<L>(l), r.d), r.get_dim());
    }
  } else if constexpr (!is_scalar_l && !is_scalar_r) {
    auto dim = match_dims(l.get_dim(), r.get_dim());
    using Ld = std::decay_t<decltype(l.d)>;
    using Rd = std::decay_t<decltype(r.d)>;
    if constexpr(IsRvalueV<L&&> && IsRvalueV<R&&>) {
      return BinaryArray<T, Ld, Rd, Trait>(
        BinaryOperation<Ld, Rd, Trait>(std::move(l.d), std::move(r.d)), std::move(dim));
    } else if constexpr(!IsRvalueV<L&&> && IsRvalueV<R&&>) {
      return BinaryArray<T, Ld, Rd, Trait>(
        BinaryOperation<Ld, Rd, Trait>(l.d, std::move(r.d)), std::move(dim));
    } else if constexpr(IsRvalueV<L&&> && !IsRvalueV<R&&>) {
      return BinaryArray<T, Ld, Rd, Trait>(
        BinaryOperation<Ld, Rd, Trait>(std::move(l.d), r.d), std::move(dim));
    } else {
      return BinaryArray<T, Ld, Rd, Trait>(
        BinaryOperation<Ld, Rd, Trait>(l.d, r.d), std::move(dim));
    }

  } else {
    ass<"This case should not be reached. Contact author">(false);
  }
}

template <typename L, typename R>
requires (IsArray<std::decay_t<L>> || IsArray<std::decay_t<R>>)
inline auto operator+(L &&l, R &&r) {
  return create_bin_vec<L, R, PlusTrait>(
    std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires (IsArray<std::decay_t<L>> || IsArray<std::decay_t<R>>)
inline auto operator-(L &&l, R &&r) {
  return create_bin_vec<L, R, MinusTrait>(
    std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires (IsArray<std::decay_t<L>> || IsArray<std::decay_t<R>>)
inline auto operator*(L &&l, R &&r) {
  return create_bin_vec<L, R, TimesTrait>(
    std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires (IsArray<std::decay_t<L>> || IsArray<std::decay_t<R>>)
inline auto operator/(L &&l, R &&r) {
  return create_bin_vec<L, R, DivideTrait>(
    std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires (IsArray<std::decay_t<L>> || IsArray<std::decay_t<R>>)
inline auto power(L &&l, R &&r) {
  return create_bin_vec<L, R, PowTrait>(
    std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires (IsArray<std::decay_t<L>> || IsArray<std::decay_t<R>>)
inline auto beta_function(L &&l, R &&r) {
  return create_bin_vec<L, R, BetaTrait>(std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires (IsArray<std::decay_t<L>> || IsArray<std::decay_t<R>>)
inline auto lbeta_function(L &&l, R &&r) {
  return create_bin_vec<L, R, LogBetaTrait>(std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires (IsArray<std::decay_t<L>> || IsArray<std::decay_t<R>>)
inline auto choose_function(L &&l, R &&r) {
  return create_bin_vec<L, R, ChooseTrait>(std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires (IsArray<std::decay_t<L>> || IsArray<std::decay_t<R>>)
inline auto lchoose_function(L &&l, R &&r) {
  return create_bin_vec<L, R, LogChooseTrait>(std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires (IsArray<std::decay_t<L>> || IsArray<std::decay_t<R>>)
inline auto operator%(L &&l, R &&r) {
  return create_bin_vec<L, R, ModTrait>(
    std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires (IsArray<std::decay_t<L>> || IsArray<std::decay_t<R>>)
inline auto idiv(L &&l, R &&r) {
  return create_bin_vec<L, R, IDivTrait>(
    std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires(IsArray<Decayed<L>> || IsArray<Decayed<R>>)
inline auto operator==(L &&l, R &&r) {
  return create_bin_vec<L, R, EqualTrait>(
    std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires(IsArray<Decayed<L>> || IsArray<Decayed<R>>)
inline auto operator!=(L &&l, R &&r) {
  return create_bin_vec<L, R, UnEqualTrait>(
    std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires(IsArray<Decayed<L>> || IsArray<Decayed<R>>)
inline auto operator>(L &&l, R &&r) {
  return create_bin_vec<L, R, LargerTrait>(
    std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires(IsArray<Decayed<L>> || IsArray<Decayed<R>>)
inline auto operator>=(L &&l, R &&r) {
  return create_bin_vec<L, R, LargerEqualTrait>(
    std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires(IsArray<Decayed<L>> || IsArray<Decayed<R>>)
inline auto operator<(L &&l, R &&r) {
  return create_bin_vec<L, R, SmallerTrait>(
    std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires(IsArray<Decayed<L>> || IsArray<Decayed<R>>)
inline auto operator<=(L &&l, R &&r) {
  return create_bin_vec<L, R, SmallerEqualTrait>(
    std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires(IsArray<Decayed<L>> || IsArray<Decayed<R>>)
inline auto operator&(L &&l, R &&r) {
  return create_bin_vec<L, R, AndTrait>(
    std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires(IsArray<Decayed<L>> || IsArray<Decayed<R>>)
auto operator|(L &&l, R &&r) {
  return create_bin_vec<L, R, OrTrait>(
    std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires(IsArray<Decayed<L>> || IsArray<Decayed<R>>)
inline auto operator&&(L &&l, R &&r) {
  return create_bin_vec<L, R, AndTrait>(
    std::forward<L>(l), std::forward<R>(r));
}

template <typename L, typename R>
requires(IsArray<Decayed<L>> || IsArray<Decayed<R>>)
inline auto operator||(L &&l, R &&r) {
  return create_bin_vec<L, R, OrTrait>(
    std::forward<L>(l), std::forward<R>(r));
}

} // namespace etr

#endif
