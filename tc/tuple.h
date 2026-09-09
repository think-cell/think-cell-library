// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "base/invoke.h"
#include "base/move.h"
#include "base/make_fwd.h"
#include "base/rvalue_property.h"
#include "base/this_type.h"
#include "range/meta.h"

namespace tc {
	template<typename Tuple>
	concept tuple_or_derived = std::same_as<Tuple, std::remove_cvref_t<Tuple>> && requires { Tuple::tc_tuple_size(); };

	// std::tuple from Microsofts STL is using a recursive implementation which is very slow.
	// We use the same technique to implement tuple as libc++, but omit all constructors
	// (std::tuple has 18 constructors and 14 are conditionally explicit) and use an almost
	// trivial get implementation.
	namespace tuple_detail {
		namespace no_adl {
			template<std::size_t n, typename T, bool bEmpty = tc::empty_type<T>>
			struct tuple_member;

			template<std::size_t n, typename T>
			struct tuple_member<n, T, /*bEmpty*/false> { T m_t; };

			template<std::size_t n, typename T>
			struct TC_EMPTY_BASES tuple_member<n, T, /*bEmpty*/true> {
				tuple_member() = default;
				TC_DEBUGINLINE constexpr tuple_member(T) noexcept {}
			};

			template<std::size_t n, typename T>
			struct tuple_member<n, T&, /*bEmpty*/false> {
				T& m_t;

				TC_DEBUGINLINE constexpr tuple_member(T& t) noexcept : m_t(t) {}
				constexpr tuple_member(tuple_member const&) noexcept = default;
				TC_DEBUGINLINE constexpr void operator=(tuple_member const& src) /*no &*/ noexcept requires std::is_assignable<T&, T&>::value {
					m_t = src.m_t;
				}
			};

			// Do not provide tuple_member<n, T&&>::operator=(tuple_member &&/const&) for now, i.e., they are implicitly deleted.

			template<typename IndexSeq, typename... T>
			struct TC_EMPTY_BASES tuple_elements;

			template<std::size_t... n, typename... T>
			struct tuple_elements<std::index_sequence<n...>, T...> : tuple_member<n, T>... {};
		}

		using no_adl::tuple_member;
		using no_adl::tuple_elements;

#pragma push_macro("GET_IMPL")
#define GET_IMPL(cvref) \
		template<std::size_t n, typename T> \
		[[nodiscard]] TC_DEBUGINLINE constexpr auto get(tuple_member<n, T, /*bEmpty*/false> cvref elem) noexcept -> T cvref { \
			return static_cast<T cvref>(elem.m_t); \
		}

		GET_IMPL(&)
		GET_IMPL(&&)
		GET_IMPL(const&)
		GET_IMPL(const&&)
		// no volatile overloads, like std::get(std::tuple)
#pragma pop_macro("GET_IMPL")

		template<std::size_t n, typename T>
		constexpr T get(tuple_member<n, T, /*bEmpty*/true>) noexcept { return T{}; }

		template<std::size_t n, typename T>
		T std_tuple_element_impl(tuple_member<n, T> const&) TC_UNEVALUATED;

		template<std::size_t... n, typename Lhs, typename Rhs>
		constexpr void assign(std::index_sequence<n...>, Lhs&& lhs, Rhs&& rhs) // return_decltype_MAYTHROW confuses MSVC 19.39
			noexcept((noexcept(tuple_detail::get<n>(tc_move_if_owned(lhs)) = /*ADL*/get<n>(tc_move_if_owned(rhs))) && ...))
			requires((requires{tuple_detail::get<n>(tc_move_if_owned(lhs)) = /*ADL*/get<n>(tc_move_if_owned(rhs));}) && ...)
		{
			(void(tuple_detail::get<n>(tc_move_if_owned(lhs)) = /*ADL*/get<n>(tc_move_if_owned(rhs))), ...);
		}

		template<std::size_t... n, typename... T>
		constexpr auto convert(std::type_identity<tuple_elements<std::index_sequence<n...>, T...>>, auto&& tplelemsrc) return_MAYTHROW(
			tuple_elements<std::index_sequence<n...>, T...>{ {T{tuple_detail::get<n>(tc_move_if_owned(tplelemsrc))}}... }
		)

		template<std::size_t... n, typename... T, typename... U>
		constexpr bool equals(tuple_elements<std::index_sequence<n...>, T...> const& lhs, tuple_elements<std::index_sequence<n...>, U...> const& rhs) noexcept {
			return ((tuple_detail::get<n>(lhs) == tuple_detail::get<n>(rhs)) && ...);
		}

		template<std::size_t... n, typename... T>
		constexpr void swap(tuple_elements<std::index_sequence<n...>, T...>& lhs, tuple_elements<std::index_sequence<n...>, T...>& rhs) noexcept {
			(tc::swap(tuple_detail::get<n>(lhs), tuple_detail::get<n>(rhs)), ...);
		}
	}

	namespace tuple_adl {
		// Leave this as a class to have a shorter type in function signatures.
		template<typename... T>
		struct tuple {
			// To initialize every element from a single expression, use this syntax:
			//   tc::tuple<int, int> tuplenn = {1,2};
			// Otherwise, use the "double-brace" syntax:
			//   tc::tuple<X, X> tuplexx = {{ {a,b}, {c, d} }};
			TC_NO_UNIQUE_ADDRESS tuple_detail::tuple_elements<std::make_index_sequence<sizeof...(T)>, T...> m_elements; // private except for get, aggregate initialization and usage as NTTP.

			// We use std::remove_reference_t<Tuple>::tc_tuple_size() to restrict the argument Tuple&& to be tc::tuple in overloads found via adl.
			static consteval std::size_t tc_tuple_size() noexcept { return sizeof...(T); }

		private:
			TC_DEFINE_THIS_TYPE;
			template<typename Self, typename Src> requires 
				(std::tuple_size<std::remove_cvref_t<Src>>::value == sizeof...(T)) &&
				(std::is_const<std::remove_reference_t<Self>>::value || !tc::derived_from<std::remove_reference_t<Src>, tuple>) // make sure default assignment operator wins in overload resolution
			TC_DEBUGINLINE static constexpr auto assign(Self&& self, Src&& src) return_decltype_allow_xvalue_MAYTHROW(
				tuple_detail::assign(std::make_index_sequence<sizeof...(T)>{}, tc_move_if_owned(self).m_elements, tc_move_if_owned(src)), tc_move_if_owned(self)
			)

		public:
			TC_RVALUE_THIS_NAMED_OVERLOAD_MOVABLE_MUTABLE_REF(operator=, assign)

#pragma push_macro("DEFINE_CONVERSION_OPERATOR")
#define DEFINE_CONVERSION_OPERATOR(cvref) \
			template<typename... U> requires (tc::safely_convertible_to<T cvref, U> && ...) \
			TC_DEBUGINLINE constexpr operator tuple<U...>() cvref noexcept((... && tc::nothrow_constructible_from<U, T cvref>)) { \
				return {tuple_detail::convert( \
					std::type_identity<tuple_detail::tuple_elements<std::make_index_sequence<sizeof...(U)>, U...>>(), \
					static_cast<tuple cvref>(*this).m_elements \
				)}; \
			}

			DEFINE_CONVERSION_OPERATOR(&)
			DEFINE_CONVERSION_OPERATOR(const&)
			DEFINE_CONVERSION_OPERATOR(&&)
			DEFINE_CONVERSION_OPERATOR(const&&)
#pragma pop_macro("DEFINE_CONVERSION_OPERATOR")
		};

		template<typename... T, typename... TSource> requires (sizeof...(T)==sizeof...(TSource))
		TC_DEBUGINLINE constexpr auto make_impl(std::type_identity<tuple<T...>>, TSource&&... src) return_requires_MAYTHROW(
			tuple<T...>{
				tc::make<T>(tc_move_if_owned(src))...
			}
		)

		template<typename... T, std::same_as<tc::fill_tag_t> TTag>
		TC_DEBUGINLINE constexpr auto make_impl(std::type_identity<tuple<T...>>, TTag, auto&& src) return_requires_MAYTHROW(
			tuple<T...>{
				tc::make<T>(tc_const_forward(src))...
			}
		)

		// Structured bindings support.
		template<std::size_t n, typename Tuple> requires tuple_or_derived<std::remove_cvref_t<Tuple>>
		[[nodiscard]] TC_DEBUGINLINE constexpr decltype(auto) get(Tuple&& tuple) noexcept {
			return tuple_detail::get<n>(tc_move_if_owned(tuple).m_elements);
		}

		template<std::size_t... n, typename... T, typename... U>
		[[nodiscard]] TC_DEBUGINLINE constexpr bool operator==(tuple<T...> const& lhs, tuple<U...> const& rhs) noexcept {
			return tuple_detail::equals(lhs.m_elements, rhs.m_elements);
		}

		template<typename... T>
		TC_DEBUGINLINE constexpr void swap(tuple<T&...>&& lhs, tuple<T&...>&& rhs) noexcept {
			tc::swap(lhs, rhs);
		}

		template<typename... T>
		TC_DEBUGINLINE constexpr void swap(tuple<T...>& lhs, tuple<T...>& rhs) noexcept {
			static_assert((std::is_nothrow_swappable<T>::value && ...));
			return tuple_detail::swap(lhs.m_elements, rhs.m_elements);
		}

		// </<= operators defined in compare.h
		// for_each defined in element.h
	}
	using tuple_adl::tuple;

	namespace make_adl {
		template<typename... T, typename... TSource> requires (sizeof...(T)!=sizeof...(TSource)) || (!(... && tc::makeable_from<T, TSource&&>))
		void make_impl(del_tag_t, std::type_identity<tuple<T...>>, TSource&&... src) TC_UNEVALUATED;
	}

	template<typename... T>
	constexpr auto enable_empty_msvc_workaround<tc::tuple<T...>> = (... && tc::empty_type<T>);

	// tc::safely_constructible_from<tc::tuple, ...>
	namespace no_adl {
		// Consider every construction unsafe, except construction from ... 
		template <typename... T, typename... Args>
		struct is_class_safely_constructible<tc::tuple<T...>, Args...> : tc::constant<false> {};

		//  - exact number of safely_constructible_from arguments
		template <typename... T, typename... Args> requires (sizeof...(T) == sizeof...(Args))
		struct is_class_safely_constructible<tc::tuple<T...>, Args...> : tc::constant<(tc::safely_constructible_from<T, Args> && ...)> {};

		//  - tuple-like with matching number of safely_constructible_from elements
		template <typename TupleArg, typename IndexSeq, typename... T>
		struct is_tuple_safely_constructible;

		template <typename TupleArg, std::size_t... n, typename... T>
		struct is_tuple_safely_constructible<TupleArg, std::index_sequence<n...>, T...>
			: tc::constant<(tc::safely_constructible_from<T, decltype(/*ADL*/get<n>(std::declval<TupleArg>()))> && ...)>
		{};

		template <typename... T, typename TupleArg>
			requires (sizeof...(T) == std::tuple_size<tc::remove_ref_temporary_t<TupleArg>>::value)
		struct is_class_safely_constructible<tc::tuple<T...>, TupleArg> : is_tuple_safely_constructible<TupleArg, std::index_sequence_for<T...>, T...> {};
	}

	// tc::decay_t for tc::tuple
	namespace no_adl {
		template<typename... T>
		struct decay_impl<tc::tuple<T...>> {
			using type = tc::tuple<tc::decay_t<T>...>;
		};
	}

	// tc::common_reference_t/tc::common_type_t<tc::tuple, tc::tuple>
	namespace tuple_detail {
		template<typename T, typename Tuple>
		using internal_apply_cvref_tuple_element = std::conditional_t<tc::empty_type<T>, T, tc::apply_cvref_t<T, Tuple>>;

		template<std::size_t n, typename Tuple>
		using apply_cvref_tuple_element = tuple_detail::internal_apply_cvref_tuple_element<std::tuple_element_t<n, std::remove_reference_t<Tuple>>, Tuple>;

		template<typename Tuple0, typename Tuple1, std::size_t... n>
		tc::tuple<tc::common_reference_t<tuple_detail::apply_cvref_tuple_element<n, Tuple0>, apply_cvref_tuple_element<n, Tuple1>>...>
		common_reference_tuple_impl(std::index_sequence<n...>) TC_UNEVALUATED;
	}

	namespace no_adl {
		template<typename Tuple0, typename Tuple1, template<typename> typename T0Qual, template<typename> typename T1Qual>
		requires tc::instance<Tuple0, tc::tuple> && tc::instance<Tuple1, tc::tuple>
			&& (std::tuple_size<Tuple0>::value == std::tuple_size<Tuple1>::value)
			&& requires {
				tc::tuple_detail::common_reference_tuple_impl<T0Qual<Tuple0>, T1Qual<Tuple1>>(std::make_index_sequence<std::tuple_size<Tuple0>::value>());
			}
		struct common_reference_impl<Tuple0, Tuple1, T0Qual, T1Qual> : std::type_identity<decltype(
			tc::tuple_detail::common_reference_tuple_impl<T0Qual<Tuple0>, T1Qual<Tuple1>>(std::make_index_sequence<std::tuple_size<Tuple0>::value>())
		)> {
			static_assert(
				!std::is_reference<T0Qual<Tuple0>>::value || !std::is_reference<T1Qual<Tuple1>>::value || !std::same_as<Tuple0, Tuple1>,
				"should have triggered the `tc::actual_common_reference` specialization"
			);
		};
	}

	namespace nothrow_adl {
		template<typename... T, typename... Args> requires (... && tc::nothrow_constructible_from<T, Args&&>)
		void nothrow_constructible_impl(adl_tag_t, std::type_identity<tc::tuple<T...>>, Args&&...) TC_UNEVALUATED;
	}

	template<typename T>
	using unwrap_ref_decay_t = typename std::unwrap_reference<tc::decay_t<T>>::type;

	// Provide supporting functions that come with std::tuple.
	template<typename... T>
	[[nodiscard]] TC_DEBUGINLINE constexpr tc::tuple<tc::unwrap_ref_decay_t<T>...> make_tuple(T&&... t) noexcept(tc::nothrow_constructible_from<tc::tuple<tc::unwrap_ref_decay_t<T>...>, T&&...>) {
		return {{ {tc::unwrap_ref_decay_t<T>(tc_move_if_owned(t))}... }};
	}

	template<typename... T>
	[[nodiscard]] TC_DEBUGINLINE constexpr tc::tuple<T&&...> tie(T&&... t) noexcept {
		return {{ {tc_move_if_owned(t)}... }};
	}

	template<typename... T>
	[[nodiscard]] TC_DEBUGINLINE constexpr tc::tuple<T...> make_tuple_remove_rvalue(T&&... t) noexcept {
		return {{ {tc_move_if_owned(t)}... }};
	}

	namespace tuple_detail::no_adl {
		template<typename Result>
		struct fn_tuple_cat final { // MSVC workaround: not a lambda for shorter symbol names
			TC_DEBUGINLINE constexpr auto operator()(auto&&... args) noexcept(tc::nothrow_constructible_from<Result, decltype(args)...>) {
				return Result{{ {tc_move_if_owned(args)}... }}; // MAYTHROW
			}
		};
	}

	template<typename... Tuple>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto tuple_cat(Tuple&&... tuple) return_MAYTHROW(
		tc_apply_pack(
			TC_FWD(tuple_detail::no_adl::fn_tuple_cat<boost::mp11::mp_apply<tc::tuple, boost::mp11::mp_append<typename tc::is_instance<tc::remove_ref_temporary_t<Tuple>, tc::tuple>::arguments...>>>()),
			tc_move_if_owned(tuple)
		)
	)

	namespace tuple_detail::no_adl {
		template<typename Fn>
		struct fn_tuple_transform final { // MSVC workaround: not a lambda for shorter symbol names
			Fn m_fn;
			template<typename... Args> // auto&& doesn't compile with VS17.10
			TC_DEBUGINLINE constexpr auto operator()(Args&&... args) noexcept((... && noexcept(tc_invoke(m_fn, tc_move_if_owned(args))))) {
				return tc::tuple<decltype(tc_invoke(m_fn, tc_move_if_owned(args)))...>{{ {tc_invoke(m_fn, tc_move_if_owned(args))}... }};
			}
		};
	}

	template<typename Tuple, typename Fn>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto tuple_transform(Tuple&& tuple, Fn&& fn) return_MAYTHROW(
		tc_apply(tuple_detail::no_adl::fn_tuple_transform<tc::decay_t<Fn>>{tc_move_if_owned(fn)}, tc_move_if_owned(tuple))
	)

	template<typename TIndex, TIndex... Is>
	[[nodiscard]] TC_DEBUGINLINE consteval tc::tuple<tc::constant<Is>...> index_sequence_as_tuple(std::integer_sequence<TIndex, Is...>) noexcept {
		return {};
	}
}

namespace std {
	// Structured bindings use std::tuple_size and std::tuple_element
	template<tc::tuple_or_derived Tuple>
	struct tuple_size<Tuple> : tc::constant<Tuple::tc_tuple_size()> {};

	template<std::size_t n, tc::tuple_or_derived Tuple>
	struct tuple_element<n, Tuple> {
		using type = decltype(tc::tuple_detail::std_tuple_element_impl<n>(std::declval<Tuple>().m_elements));
	};

	// Support for std::ranges
	template<typename... T, typename... U, template<typename> typename TQual, template<typename> typename UQual>
	struct basic_common_reference<tc::tuple<T...>, tc::tuple<U...>, TQual, UQual>
		: boost::mp11::mp_defer<tc::common_reference_t, TQual<tc::tuple<T...>>, UQual<tc::tuple<U...>>>
	{};
}

namespace tc {
	//-------------------------------------------------------------------------------------------------------------------------
	// element stash
	namespace no_adl {
		struct no_element_stash_impl final {
			using range_return_t = tc::return_reference;
			using stash_t = void; // Enforce usage of built-in operator,(void, Ref) -> Ref ;
		};

		// Lifetime of reference is bound to the iterator -> must keep iterator alive
		template<typename Element>
		struct element_stash_impl;
	}

	template<typename Rng>
	using element_stash = std::conditional_t<tc::is_stashing_element<tc::iterator_t<Rng>>::value, no_adl::element_stash_impl<tc::iterator_t<Rng>>&&, no_adl::no_element_stash_impl>;

	template<typename RangeReturn, typename Rng>
	concept need_element_stash = std::same_as<RangeReturn, tc::return_reference> && tc::is_stashing_element<tc::iterator_t<Rng>>::value;

	// Every element function needs two overloads:
	// 1. without any stash arguments, requiring `!need_element_stash`.
	// 2. with a defaulted stash argument of type `element_stash_default_t`, which is called both when a stash is passed in and when one is needed.
	//    We need the enable_if to ensure this overload isn't selected when no stash is provided nor needed.
	//    (The alternative of requiring `need_element_stash` wouldn't work as generic code might pass a stash to a function that doesn't need it.)
	template<typename RangeReturn, typename Rng>
	using element_stash_default_t = std::enable_if_t<tc::need_element_stash<RangeReturn, Rng>, tc::remove_rvalue_reference_t<tc::element_stash<Rng>>>;

#ifdef TC_MSVC_WORKAROUND // https://developercommunity.visualstudio.com/t/Silent-bad-codegen:-Operand-to-overloade/10855548
	template<typename Dst>
	TC_DEBUGINLINE constexpr Dst msvc_workaround_static_cast(auto& src) noexcept {
		return static_cast<Dst>(src);
	}
	#define tc_stash_result(stash, fn, ...) (::tc::msvc_workaround_static_cast<typename std::remove_reference_t<decltype(stash)>::stash_t>(stash), fn<typename std::remove_reference_t<decltype(stash)>::range_return_t>(__VA_ARGS__))
#else
	#define tc_stash_result(stash, fn, ...) (static_cast<typename std::remove_reference_t<decltype(stash)>::stash_t>(stash), fn<typename std::remove_reference_t<decltype(stash)>::range_return_t>(__VA_ARGS__))
#endif

	namespace at_default {
		// range with iterators
		template<typename RangeReturn, typename Rng, typename N>
			requires tc::range_with_iterators<Rng> && tc::has_size<Rng>
				&& requires(tc::iterator_t<Rng>& it, std::iter_difference_t<tc::iterator_t<Rng>> n) { it += n; }
		constexpr decltype(auto) at_impl_no_temporary(std::type_identity<RangeReturn>, Rng&& rng, N const n) noexcept(
			noexcept(RangeReturn::pack_no_element(tc_move_if_owned(rng))) &&
			noexcept(tc::as_lvalue(tc::begin(rng)) += static_cast<std::iter_difference_t<decltype(tc::begin(rng))>>(n)) &&
			noexcept(RangeReturn::pack_element(tc::begin(rng), tc_move_if_owned(rng)))
		) {
			if constexpr (tc::has_constexpr_size<Rng> && tc::is_constant<N>) {
				if constexpr (N::value < tc::constexpr_size<Rng>()) {
					static_assert(0 <= N::value);
					// continue
				} else {
					static_assert(RangeReturn::supports_no_element);
					return RangeReturn::pack_no_element(tc_move_if_owned(rng));
				}
			} else if constexpr (tc::is_constant<N>) {
				// this branch is redundant with the one below, but otherwise GCC has an ICE
				if (N::value < tc::size(rng)) {
					static_assert(0 <= N::value);
					// continue
				} else {
					return RangeReturn::pack_no_element(tc_move_if_owned(rng));
				}
			} else if constexpr(RangeReturn::supports_no_element) {
				if (n < tc::size(rng)) {
					_ASSERT(0 <= n);
					// continue
				} else {
					return RangeReturn::pack_no_element(tc_move_if_owned(rng));
				}
			} else {
				_ASSERT(0 <= n && n < tc::size(rng)); // Optimization: make it easier to inline
				// continue
			}

			// At this point, we've done the bounds check.
			auto it = tc::begin(rng);
			it += static_cast<std::iter_difference_t<decltype(it)>>(n); // no bounds-check necessary
			return RangeReturn::pack_element(tc_move(it), tc_move_if_owned(rng));
		}

		template<typename RangeReturn, typename Rng, typename N>
		TC_DEBUGINLINE constexpr decltype(auto) at_impl(std::type_identity<RangeReturn>, Rng&& rng, N const n) return_requires_MAYTHROW(
			tc_rewrap_temporary(Rng, at_impl_no_temporary(std::type_identity<RangeReturn>{}, tc_unwrap_temporary(tc_move_if_owned(rng)), n))
		)

		// tuple with ADL-get
		template<typename Tuple, auto n>
			requires (!tc::reference_derived_from<Tuple, tc::enable_structured_bindings>) && tc::actual_integer<decltype(std::tuple_size<tc::remove_ref_temporary_t<Tuple>>::value)>
		constexpr decltype(auto) at_impl(std::type_identity<tc::return_reference>, Tuple&& tpl, tc::constant<n>) noexcept {
			static_assert(0 <= n);
			static_assert(n < std::tuple_size<tc::remove_ref_temporary_t<Tuple>>::value);
			if constexpr (std::is_reference<std::tuple_element_t<n, tc::remove_ref_temporary_t<Tuple>>>::value) {
				return /*ADL*/get<n>(tc_unwrap_temporary(tc_move_if_owned(tpl)));
			} else {
				return tc_rewrap_temporary(Tuple, /*ADL*/get<n>(tc_unwrap_temporary(tc_move_if_owned(tpl))));
			}
		}
	}

	TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(at_range_return, at)

	// tc::has_at defined in invoke.h due to header dependency

	template<typename RangeReturn = tc::return_reference, typename Rng, typename N> requires (!tc::need_element_stash<RangeReturn, Rng>)
	TC_DEBUGINLINE [[nodiscard]] constexpr decltype(auto) at(Rng&& rng, N const n) code_return_MAYTHROW(
		static_assert(!std::same_as<RangeReturn, tc::return_bool>, "Use tc::size instead of tc::at<tc::return_bool>");,

		tc::at_range_return(std::type_identity<RangeReturn>{}, tc_move_if_owned(rng), n)
	)

	template<auto n, typename RangeReturn = tc::return_reference, typename Rng> requires (!tc::need_element_stash<RangeReturn, Rng>)
	TC_DEBUGINLINE [[nodiscard]] constexpr decltype(auto) at(Rng&& rng) return_MAYTHROW(
		tc::at<RangeReturn>(tc_move_if_owned(rng), tc::constant<n>())
	)
	template<auto n, typename RangeReturn = tc::return_reference, typename Rng> requires tc::need_element_stash<RangeReturn, Rng>
	TC_DEBUGINLINE [[nodiscard]] constexpr decltype(auto) at(Rng&& rng) return_MAYTHROW(
		// For `tc::at<n>` on ranges with stashing iterators, return by value.
		// We could bring in in the stash and do a stash return, however, `tc::at<n>` is a unary function often used with compositions,
		// and would require propagating the stashing machinery through `tc::chained`, `tc::projected`, etc.
		// It is easier and safer to return by value instead. This is consistent with how `tc::counting_iterator::operator[]` returns by value too.
		tc::at<tc::return_value>(tc_move_if_owned(rng), tc::constant<n>())
	)
}
