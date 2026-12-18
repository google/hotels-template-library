// Copyright 2021 Google LLC
//
// Licensed under the Apache License, Version 2.0 (the "License");
// you may not use this file except in compliance with the License.
// You may obtain a copy of the License at
//
// https://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
// See the License for the specific language governing permissions and
// limitations under the License.

#ifndef HOTELS_TEMPLATE_LIBRARY_HAVERSACK_INTERNAL_TYPE_SET_H_
#define HOTELS_TEMPLATE_LIBRARY_HAVERSACK_INTERNAL_TYPE_SET_H_

#include <array>
#include <cstddef>
#include <type_traits>
#include <utility>

#include <absl/base/config.h>
#include "meta/basic_tuple.h"
#include "meta/type.h"

namespace htls::meta {
namespace internal_type_set {

template <typename... Ts>
using TypeTuple = BasicTuple<Type<Ts>...>;

struct TypeSetCtorSentinel {
  // Disable ALL aggregate init.
  constexpr explicit TypeSetCtorSentinel() {}
};

}  // namespace internal_type_set

// Instances of TypeSet are contain a unique set of types. This is enforced by
// the constructor/MakeTypeSet so a TypeSet "type" is not necessarily valid.
//
// This type should only be instantiated by MakeTypeSet because Ts are expected
// to be unique and canonically ordered (by ABI mangled name when
// __builtin_sort_pack is available, or first-occurrence order otherwise).
template <typename... Ts>
struct TypeSet {
  constexpr TypeSet()
    requires(sizeof...(Ts) == 0)
  = default;
  constexpr explicit TypeSet(internal_type_set::TypeSetCtorSentinel,
                             htls::meta::BasicTuple<Type<Ts>...>) {}

  static constexpr htls::meta::BasicTuple<Type<Ts>...> Tuple() { return {}; }
};
template <typename... Ts>
TypeSet(internal_type_set::TypeSetCtorSentinel,
        htls::meta::BasicTuple<Type<Ts>...>) -> TypeSet<Ts...>;

namespace internal_type_set {

// Empty base-class helper for O(1)-depth membership checks on a deduplicated
// pack of types. Type<T> is always a complete, non-final empty struct.
template <typename... Ts>
struct TypeLookup : Type<Ts>... {};

// Filters `t` to keep only types whose membership in `Lookup` matches
// `KeepIfInLookup`, preserving the input order (so sorted TypeSets stay
// sorted).
template <bool KeepIfInLookup, typename Lookup, typename... Ts>
constexpr auto FilterTypeSet(TypeSet<Ts...> t) {
  constexpr std::array<bool, sizeof...(Ts)> keep = {
      (std::is_base_of_v<Type<Ts>, Lookup> == KeepIfInLookup)...};
  constexpr std::size_t count = [&keep] {
    std::size_t sum = 0;
    for (bool b : keep) {
      sum += b ? 1 : 0;
    }
    return sum;
  }();
  if constexpr (count == 0) {
    return TypeSet();
  } else if constexpr (count == sizeof...(Ts)) {
    return t;
  } else {
    constexpr std::array<std::size_t, count> kept_indexes = [&keep] {
      std::array<std::size_t, count> indexes{};
      std::size_t c = 0;
      for (std::size_t i = 0; i < sizeof...(Ts); ++i) {
        if (keep[i]) {
          indexes[c++] = i;
        }
      }
      return indexes;
    }();
    return [&kept_indexes]<std::size_t... output_indexes>(
               std::index_sequence<output_indexes...>) {
      constexpr TypeTuple<Ts...> tuple;
      return TypeSet(
          TypeSetCtorSentinel(),
          MakeBasicTuple(get<kept_indexes[output_indexes]>(tuple)...));
    }(std::make_index_sequence<count>());
  }
}

#if !ABSL_HAVE_BUILTIN(__builtin_dedup_pack)
template <typename... Ts, typename... Us>
constexpr auto ConcatDisjoint(TypeSet<Ts...>, TypeSet<Us...>) {
  return TypeSet(TypeSetCtorSentinel(),
                 htls::meta::BasicTuple<Type<Ts>..., Type<Us>...>{});
}

template <typename... Ts, typename... Us>
constexpr auto FilterOut(TypeSet<Ts...> t, TypeSet<Us...>) {
  return FilterTypeSet<false, TypeLookup<Us...>>(t);
}

// Divide-and-conquer deduplication keeps template recursion depth logarithmic
// on compilers without __builtin_dedup_pack.
template <typename... Ts>
constexpr auto DedupTypes(TypeTuple<Ts...> tuple) {
  constexpr std::size_t n = sizeof...(Ts);
  if constexpr (n == 0) {
    return TypeSet();
  } else if constexpr (n == 1) {
    return TypeSet(TypeSetCtorSentinel(), tuple);
  } else {
    constexpr std::size_t mid = n / 2;
    auto slice = [&tuple]<std::size_t Offset, std::size_t... Is>(
                     std::index_sequence<Is...>) {
      return MakeBasicTuple(get<Offset + Is>(tuple)...);
    };
    auto left = DedupTypes(
        slice.template operator()<0>(std::make_index_sequence<mid>()));
    auto right = DedupTypes(
        slice.template operator()<mid>(std::make_index_sequence<n - mid>()));
    return ConcatDisjoint(left, FilterOut(right, left));
  }
}
#endif

// Deduplicates and canonically orders `Ts...`, using TypeSet's deduction guide
// so builtin packs are evaluated only once.
template <typename... Ts>
constexpr auto MakeCanonicalTypeSet() {
#if ABSL_HAVE_BUILTIN(__builtin_sort_pack) && \
    ABSL_HAVE_BUILTIN(__builtin_dedup_pack)
  return TypeSet(
      TypeSetCtorSentinel(),
      htls::meta::BasicTuple<
          Type<__builtin_sort_pack<__builtin_dedup_pack<Ts...>...>>...>{});
#elif ABSL_HAVE_BUILTIN(__builtin_dedup_pack)
  return TypeSet(
      TypeSetCtorSentinel(),
      htls::meta::BasicTuple<Type<__builtin_dedup_pack<Ts...>>...>{});
#else
  return DedupTypes(TypeTuple<Ts...>{});
#endif
}

}  // namespace internal_type_set

// True if t is in p.
template <typename T, typename... Us>
constexpr auto Contains(Type<T> t, TypeSet<Us...> tuple) {
  return std::is_base_of_v<Type<T>, internal_type_set::TypeLookup<Us...>>;
}

// Append t to sum if t is not in sum.
//
// sum must be a TypeSet and t must be a Type.
template <typename... Ts, typename T>
constexpr auto AppendIfUnique(TypeSet<Ts...> sum, Type<T> t) {
  return sum | MakeTypeSet(t);
}

// Create a TypeSet instance by removing all duplicates from ts.
template <typename... Ts>
constexpr auto MakeTypeSet(Type<Ts>... ts) {
  return internal_type_set::MakeCanonicalTypeSet<Ts...>();
}

// True if the type of each ts is unique.
template <typename... Ts>
constexpr auto AllUnique(Type<Ts>... ts) {
  return sizeof...(ts) == size(MakeTypeSet(ts...).Tuple());
}

// Returns the TypeSet of types that are in t AND NOT in u.
template <typename... Ts, typename... Us>
constexpr auto operator-(TypeSet<Ts...> t, TypeSet<Us...> u) {
  if constexpr (sizeof...(Us) == 0) {
    return t;
  } else if constexpr (sizeof...(Ts) == 0) {
    return TypeSet();
  } else {
    return internal_type_set::FilterTypeSet<
        false, internal_type_set::TypeLookup<Us...>>(t);
  }
}

// Returns the TypeSet of types that are in t OR u.
template <typename... Ts, typename... Us>
constexpr auto operator|(TypeSet<Ts...> t, TypeSet<Us...> u) {
  if constexpr (sizeof...(Ts) == 0) {
    return u;
  } else if constexpr (sizeof...(Us) == 0) {
    return t;
  } else {
#if ABSL_HAVE_BUILTIN(__builtin_dedup_pack)
    return internal_type_set::MakeCanonicalTypeSet<Ts..., Us...>();
#else
    return internal_type_set::ConcatDisjoint(t, u - t);
#endif
  }
}

// Returns the TypeSet of types that are in t AND u.
template <typename... Ts, typename... Us>
constexpr auto operator&(TypeSet<Ts...> t, TypeSet<Us...> u) {
  if constexpr (sizeof...(Ts) == 0 || sizeof...(Us) == 0) {
    return TypeSet();
  } else {
    return internal_type_set::FilterTypeSet<
        true, internal_type_set::TypeLookup<Us...>>(t);
  }
}

// Returns a TypeSet containing the types that are in t XOR u.
template <typename... Ts, typename... Us>
constexpr auto operator^(TypeSet<Ts...> t, TypeSet<Us...> u) {
  if constexpr (sizeof...(Us) == 0) {
    return t;
  } else if constexpr (sizeof...(Ts) == 0) {
    return u;
  } else {
    return (t - u) | (u - t);
  }
}

// t >= u iff the types in t are a superset of the types in u. `<=` is the
// subset relation.
template <typename... Ts, typename... Us>
constexpr auto operator>=(TypeSet<Ts...> t, TypeSet<Us...> u) {
  return size((u - t).Tuple()) == 0;
}

template <typename... Ts, typename... Us>
constexpr auto operator<=(TypeSet<Ts...> t, TypeSet<Us...> u) {
  return u >= t;
}

// True if t and u contains the same types ignoring ordering.
template <typename... Ts, typename... Us>
constexpr auto operator==(TypeSet<Ts...> t, TypeSet<Us...> u) {
  if constexpr (sizeof...(Ts) == sizeof...(Us)) {
    return t >= u;
  } else {
    return false;
  }
}

template <typename... Ts, typename... Us>
constexpr auto operator!=(TypeSet<Ts...> t, TypeSet<Us...> u) {
  return !(t == u);
}

}  // namespace htls::meta

#endif  // HOTELS_TEMPLATE_LIBRARY_HAVERSACK_INTERNAL_TYPE_SET_H_
