#ifndef LEAF_WALKER_ETR_HPP
#define LEAF_WALKER_ETR_HPP

// visit_ad_leaves(x, f): calls f(leaf) on every ReverseDouble/Dual inside x
// (scalar, array, collection, translated struct), always in the same order.
// f may change the leaf; arrays get it written back.
// Needed for derivatives through a solver whose data can be any type
// (lbfgsb: implicit function theorem).

namespace etr {

template<typename T, typename F>
inline void visit_ad_leaves(T& x, F& f) {
  using D = Decayed<T>;
  if constexpr (IsReverseDouble<D> || IsDual<D>) {
    f(x);
  } else if constexpr (IsArray<D>) {
    using VT = typename ExtractDataType<D>::value_type;
    if constexpr (IsReverseDouble<VT> || IsDual<VT>) {
      for (std::size_t i = 0; i < x.size(); i++) {
        VT leaf = x.get(i);
        f(leaf);
        x.set(i, leaf);
      }
    }
  } else if constexpr (IsCollection<D>) {
    for (std::size_t i = 0; i < x.size(); i++) visit_ad_leaves(x[i], f);
  } else if constexpr (requires { x.visit_ad_leaves(f); }) {
    x.visit_ad_leaves(f);
  } else if constexpr (std::is_arithmetic_v<D> || IsDouble<D> || IsInteger<D> ||
                       IsLogical<D> || IS<D, std::string>) {
  } else {
    static_assert(sizeof(D) == 0, "visit_ad_leaves: type not supported");
  }
}

} // namespace etr

#endif
