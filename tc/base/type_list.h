// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include <concepts>
#include <utility>
#include <boost/mp11/algorithm.hpp>
#include <boost/mp11/bind.hpp>
#include <boost/mp11/list.hpp>
#include <boost/mp11/set.hpp>

namespace tc {
	template <typename T>
	using mp_identity = T;

	template<auto t>
	using constant = std::integral_constant<decltype(t), t>;

	template<typename T>
	concept is_constant = requires {
		T::value;
		requires std::convertible_to<T, decltype(T::value)>;
	};

	template<auto Value, typename T>
	concept is_constant_value = is_constant<T> && std::same_as<decltype(Value) const, decltype(T::value)> && T::value == Value;
	template <typename T>
	concept is_constant_true = is_constant_value<true, T>;
	template <typename T>
	concept is_constant_false = is_constant_value<false, T>;

	namespace no_adl {
		template<typename List>
		struct mp_only_impl {};
		template<template <typename...> typename List, typename T>
		struct mp_only_impl<List<T>> {
			using type = T;
		};
	}
	template<typename List>
	using mp_only = typename no_adl::mp_only_impl<List>::type;

	template<bool bCond, typename List>
	using mp_only_if = boost::mp11::mp_eval_if_c<!bCond, List, tc::mp_only, List>;
	template<typename List>
	using mp_only_if_singleton = tc::mp_only_if<1 == boost::mp11::mp_size<List>::value, List>;

	// F1<F2<F3<...Fn<Args>...>>>
	template <template <typename...> typename ... F>
	using mp_chained = boost::mp11::mp_reverse<boost::mp11::mp_compose_q<boost::mp11::mp_quote<F>...>>;

	template<typename T, typename U>
	using mp_sizeof_less = tc::constant<sizeof(T) < sizeof(U)>;

	// Boost.MP11's mp_transform is not SFINAE-friendly
	namespace no_adl {
		template<template<typename...> typename F, typename... List>
		struct mp_transform_impl {};

		template<template<typename...> typename F> requires requires { typename F<>; }
		struct mp_transform_impl<F> {
			using type = F<>;
		};

		inline auto constexpr c_nMpTransformOpt = 3;

		// optimization for 1 to c_nMpTransformOpt lists
		template<
			template<typename...> typename F,
			template<typename...> typename TList0, typename... T0
		> requires requires { typename TList0<F<T0>...>; }
		struct mp_transform_impl<F, TList0<T0...>> {
			using type = TList0<F<T0>...>;
		};

		template<
			template<typename...> typename F,
			template<typename...> typename TList0, typename... T0,
			template<typename...> typename TList1, typename... T1
		> requires requires { typename TList0<F<T0, T1>...>; }
		struct mp_transform_impl<F, TList0<T0...>, TList1<T1...>> {
			using type = TList0<F<T0, T1>...>;
		};

		template<
			template<typename...> typename F,
			template<typename...> typename TList0, typename... T0,
			template<typename...> typename TList1, typename... T1,
			template<typename...> typename TList2, typename... T2
		> requires requires { typename TList0<F<T0, T1, T2>...>; }
		struct mp_transform_impl<F, TList0<T0...>, TList1<T1...>, TList2<T2...>> {
			using type = TList0<F<T0, T1, T2>...>;
		};

		// recursive solution
		template<template<typename...> typename F, template<typename...> typename TList0, typename... List> requires ((c_nMpTransformOpt-1)<sizeof...(List))
		struct mp_transform_impl<F, TList0<>, List...> {
			using type = TList0<>;
		};

		template<template<typename...> typename F, template<typename...> typename TList0, typename T0, typename... T, typename... List> requires
			((c_nMpTransformOpt-1)<sizeof...(List)) &&
			requires { typename F<T0, boost::mp11::mp_front<List>...>; } &&
			requires { typename mp_transform_impl<F, TList0<T...>, boost::mp11::mp_pop_front<List>...>::type; }
		struct mp_transform_impl<F, TList0<T0, T...>, List...> {
			using type = boost::mp11::mp_append<
				TList0<F<T0, boost::mp11::mp_front<List>...>>,
				typename mp_transform_impl<F, TList0<T...>, boost::mp11::mp_pop_front<List>...>::type
			>;
		};

		template<template<typename...> typename F, typename... List>
			requires boost::mp11::mp_same<boost::mp11::mp_size<List>...>::value
		struct mp_transform: mp_transform_impl<F, List...> {};
	}

	template<template<typename...> typename F, typename... List>
	using mp_transform = typename no_adl::mp_transform<F, List...>::type;

	template<typename ... List>
	using mp_zip = tc::mp_transform<boost::mp11::mp_list, List...>;

	namespace no_adl {
		template<typename IntSeq>
		struct mp_integer_list_impl;

		template<typename TIndex, TIndex... Is>
		struct mp_integer_list_impl<std::integer_sequence<TIndex, Is...>> {
			using type = boost::mp11::mp_list<tc::constant<Is>...>;
		};
	}
	template<typename IntSeq>
	using mp_integer_list = typename no_adl::mp_integer_list_impl<IntSeq>::type;

	template <typename Head, typename ... Tail>
	using mp_enumerate = mp_zip<
		// We pick the size of the first list, mp_zip is only defined if all lists have the same size.
		mp_integer_list<std::make_integer_sequence<int, boost::mp11::mp_size<Head>::value>>,
		Head, Tail...
	>;

	// Boost.MP11's mp_fold is not SFINAE-friendly
	namespace no_adl {
		template <typename List, typename V, template <typename...> typename F>
		struct mp_fold_impl {};

		template <template <typename...> typename List, typename V, template <typename...> typename F>
		struct mp_fold_impl<List<>, V, F> {
			using type = V;
		};

		template <template <typename...> typename List, typename T0, typename ... T, typename V, template <typename...> typename F>
			requires requires { typename F<V, T0>; }
		struct mp_fold_impl<List<T0, T...>, V, F> : mp_fold_impl<List<T...>, F<V, T0>, F> {};
	}
	template <typename List, typename V, template <typename...> typename F>
	using mp_fold = typename no_adl::mp_fold_impl<List, V, F>::type;

	template <typename List, template <typename...> typename F>
	using mp_fold_with_front = mp_fold<boost::mp11::mp_pop_front<List>, boost::mp11::mp_front<List>, F>;

	namespace no_adl {
		template <typename List, typename V>
		struct mp_find_unique : boost::mp11::mp_size<List> {
			static auto constexpr found = false;
		};
		// Note: mp_set_contains will cause a hard-error if List contains the same value multiple times, so no need to check unique match.
		template <typename List, typename V> requires boost::mp11::mp_set_contains<List, V>::value
		struct mp_find_unique<List, V> : boost::mp11::mp_find<List, V> {
			static auto constexpr found = true;
			static auto constexpr index = boost::mp11::mp_find<List, V>::value;
		};

		template <typename List, template<typename...> typename P>
		struct mp_find_unique_if : boost::mp11::mp_size<List> {
			static auto constexpr found = false;
		};
		template <typename List, template <typename...> typename P> requires (0 < boost::mp11::mp_count_if<List, P>::value)
		struct mp_find_unique_if<List, P> : boost::mp11::mp_find_if<List, P> {
			static_assert(1 == boost::mp11::mp_count_if<List, P>::value);
			static auto constexpr found = true;
			static auto constexpr index = boost::mp11::mp_find_if<List, P>::value;
		};
	}
	using no_adl::mp_find_unique;
	using no_adl::mp_find_unique_if;

	namespace no_adl {
		template <typename Lhs, typename Rhs>
		struct mp_common_prefix_impl { // no prefix, different kinds of list
			using type = boost::mp11::mp_list<>;
		};

		template <template <typename...> typename List, typename ... Lhs, typename ... Rhs>
		struct mp_common_prefix_impl<List<Lhs...>, List<Rhs...>> { // no prefix, same kind of list
			using type = List<>;
		};

		template <typename Head, template <typename...> typename LhsList, typename ... Lhs, template <typename...> typename RhsList, typename ... Rhs>
		struct mp_common_prefix_impl<LhsList<Head, Lhs...>, RhsList<Head, Rhs...>> { // prefix, different kinds of list
			using type = boost::mp11::mp_push_front<typename mp_common_prefix_impl<LhsList<Lhs...>, RhsList<Rhs...>>::type, Head>;
		};

		template <typename Head, template <typename...> typename List, typename ... Lhs, typename ... Rhs>
		struct mp_common_prefix_impl<List<Head, Lhs...>, List<Head, Rhs...>> { // prefix, same kind of list (to resolve ambiguity)
			using type = boost::mp11::mp_push_front<typename mp_common_prefix_impl<List<Lhs...>, List<Rhs...>>::type, Head>;
		};
	}

	template <typename ... List>
	using mp_common_prefix = mp_fold_with_front<boost::mp11::mp_list<List...>, boost::mp11::mp_quote_trait<no_adl::mp_common_prefix_impl>::template fn>;

	template <typename ... List>
	using mp_common_suffix = boost::mp11::mp_reverse<mp_common_prefix<boost::mp11::mp_reverse<List>...>>;

	template<std::size_t N, typename... T>
	using mp_pack_at =
#ifdef __cpp_pack_indexing
		T...[N]
#else
		boost::mp11::mp_at_c<boost::mp11::mp_list<T...>, N>
#endif
	;
}
