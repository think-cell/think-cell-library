// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once
#include "base/assert_defs.h"
#include "base/reference_or_value.h"
#include "base/type_traits.h"
#include "base/make_fwd.h"
#include "base/tag_type.h"
#include "base/construction_restrictiveness.h"
#include "algorithm/compare.h"
#include "algorithm/equal.h"
#include "algorithm/empty.h"
#include "algorithm/quantifier.h"
#include "storage_for.h"
#include "range/transform.h"
#include "range/concat_adaptor.h"

#include <cstdint>
#include <array>
#include <boost/preprocessor/repeat_from_to.hpp>

namespace tc {
	namespace no_adl {
		template< typename T >
		struct empty_array_storage {
			constexpr operator T*() { return nullptr; }
			constexpr operator T const*() const { return nullptr; }
		};

		template< typename T, std::size_t N >
		struct array_storage {
			using type = T[N];
		};

		template< typename T >
		struct array_storage<T, 0> {
			using type = empty_array_storage<T>;
		};
	}

	namespace array_adl {
		template< typename T, std::size_t N >
		struct array;

		template< typename T, std::size_t N >
		struct array<T&, N> {
			static_assert( !std::is_reference<T>::value );
		private:
			typename no_adl::array_storage<T*, N>::type m_a;

		public:
			friend consteval auto use_iter_move_on_xvalue_dereference_index_impl(array const&&) noexcept { return tc::constant<false>(); }

			struct iterator : tc::iterator_facade<iterator> {
				friend array;
			private:
				T* const* m_ptr;

				TC_DEBUGINLINE constexpr explicit iterator(T* const* ptr) noexcept : m_ptr(ptr) {}

			public:
				constexpr iterator() noexcept = default;
				TC_DEBUGINLINE constexpr T& operator*() const& noexcept { return **m_ptr; }
				TC_DEBUGINLINE constexpr void advance(std::ptrdiff_t const n) & noexcept { m_ptr += n; }
				TC_DEBUGINLINE constexpr std::ptrdiff_t distance_to(iterator other) const& noexcept { return other.m_ptr - m_ptr; }
			};

			static constexpr auto size() noexcept {
				return tc::least_uint_constant<N>{};
			}

		private:
			template<typename Func, std::size_t ...IndexPack>
			constexpr array(func_tag_t, Func const func, std::index_sequence<IndexPack...>) noexcept(noexcept(func(std::declval<int>())))
				: m_a{std::addressof(func(tc::make<int>(IndexPack)))...}
			{
				static_assert(tc::safely_constructible_from<T&, decltype(func(0))>);
			}
		public:
			template<typename Func>
			array(func_tag_t, Func func) noexcept(noexcept(array(tc::func_tag, func, std::make_index_sequence<N>())))
				: array(tc::func_tag, func, std::make_index_sequence<N>())
			{}

			// make sure forwarding ctor has at least two parameters, so no ambiguity with copy/move ctors
			template <typename... Args> requires (tc::econstructionIMPLICIT==tc::elementwise_construction_restrictiveness<T&, Args&...>::value)
			constexpr array(tc::aggregate_tag_t, Args& ... args) noexcept
				: m_a{std::addressof(args)...}
			{
				STATICASSERTEQUAL(sizeof...(Args), N, "array initializer list does not match number of elements");
			}

		private:
			TC_DEFINE_NESTED_TAG_TYPE(range_tag)

			template<typename Iterator, std::size_t ...IndexPack>
			constexpr array(range_tag_t, Iterator it, Iterator itEnd, std::index_sequence<IndexPack...>) noexcept(tc::nothrow_incrementable<Iterator&> && tc::nothrow_dereferenceable<Iterator&>)
				: m_a{(_ASSERTE(itEnd!=it), std::addressof(*it)), (static_cast<void>(IndexPack), ++it, _ASSERTE(itEnd!=it), std::addressof(*it))...}
			{
				static_assert(tc::safely_constructible_from<T&, decltype(*it)>);
				STATICASSERTEQUAL(N, sizeof...(IndexPack)+1);
				_ASSERTE(itEnd==++it);
			}
		public:
			template<typename Rng> requires (0 != N) && (tc::econstructionIMPLICIT==tc::construction_restrictiveness<T&, decltype(*tc::as_lvalue(tc::begin(std::declval<Rng&>())))>())
			constexpr explicit array(Rng&& rng) noexcept(noexcept(array(range_tag, tc::begin(rng), tc::end(rng), std::make_index_sequence<N-1>())))
				: array(range_tag, tc::begin(rng), tc::end(rng), std::make_index_sequence<N-1>())
			{}

#if 0
			template<typename T2> requires tc::safely_assignable_from<T&, T2 const&>
			array const& operator=(array<T2, N> const& rhs) const& noexcept(std::is_nothrow_assignable<T&, T2 const&>::value) {
				VERIFY(std::ranges::copy(VERIFYINITIALIZED(rhs), begin())==end());
				return *this;
			}

			template<typename T2> requires tc::safely_assignable_from<T&, T2&&>
			array const& operator=(array<T2, N>&& rhs) const& noexcept(std::is_nothrow_assignable<T&, T2&&>::value) {
				auto it=tc::begin(rhs);
				auto const itEnd=tc::end(rhs);
				for(auto itOut=begin(); itEnd!=it; ++it, ++itOut) {
					*itOut=tc_move_if_owned(VERIFYINITIALIZED(*it)); // T2 may be lvalue-reference
				}
				return *this;
			}
#endif

			// iterators
			// reference semantics == no deep constness
			constexpr iterator begin() const& noexcept {
				return iterator(std::addressof(m_a[0]));
			}
			constexpr iterator end() const& noexcept {
				return iterator(std::addressof(m_a[0]) + N);
			}

			// access (no rvalue-qualified overloads, must not move data out of a reference)
			// reference semantics == no deep constness
			[[nodiscard]] constexpr T& operator[](std::size_t const i) const& noexcept {
				_ASSERTDEBUG(i<N);
				return *m_a[i];
			}

#if defined(TC_PRIVATE) && defined(TC_DEBUG) && !defined(__clang__)
			friend constexpr bool check_initialized_impl(array const& a) noexcept {
				return tc::all_of(a, tc::check_initialized);
			}
#endif
		};

		template<typename Lhs, typename Rhs, std::size_t N>
		[[nodiscard]] constexpr bool operator==(array<Lhs, N> const& lhs, array<Rhs, N> const& rhs) noexcept {
			return tc::equal(VERIFYINITIALIZED(lhs), VERIFYINITIALIZED(rhs));
		}

		template<typename Lhs, std::size_t N, typename Rhs>
		[[nodiscard]] constexpr auto operator<=>(array<Lhs, N> const& lhs, array<Rhs, N> const& rhs) noexcept {
			return tc::lexicographical_compare_three_way(VERIFYINITIALIZED(lhs), VERIFYINITIALIZED(rhs));
		}
	} // namespace array_adl
	using array_adl::array;

	/////////////////////////////////////////////////////
	// std::array

	namespace no_adl {
		template<typename T, std::size_t N>
		struct constexpr_size_impl<std::array<T, N>> : tc::least_uint_constant<N> {};
	}

	namespace make_std_array_detail {
		template<typename T, std::size_t N, typename Func, std::size_t... IndexPack>
		constexpr std::array<T, N> with_func_tag_impl(std::type_identity<std::array<T, N>>, Func const func, std::index_sequence<IndexPack...>) noexcept(noexcept(T(func(std::declval<int>()))))
			requires tc::safely_convertible_to<decltype(func(std::declval<int>())), T>
		{
			return {func(tc::make<int>(IndexPack))...};
		}

		template<typename T, std::size_t N, typename Func, std::size_t... IndexPack>
		constexpr std::array<T, N> with_const_func_tag_impl(std::type_identity<std::array<T, N>>, Func func, std::index_sequence<IndexPack...>) noexcept(noexcept(T(func(std::declval<std::integral_constant<std::size_t, 0>>()))))
			requires tc::safely_convertible_to<decltype(func(std::declval<std::integral_constant<std::size_t, 0>>())), T>
		{
			return {func(std::integral_constant<std::size_t, IndexPack>())...};
		}

		template<typename T, std::size_t N, std::size_t ...IndexPack>
		constexpr std::array<T, N> with_fill_tag_impl(std::type_identity<std::array<T, N>>, std::index_sequence<IndexPack...>, auto&&... args) noexcept(
			noexcept(tc::make<T>(tc_const_forward(args)...)) &&
			noexcept(tc::make<T>(tc_move_if_owned(args)...))
		) requires
			requires { tc::make<T>(tc_const_forward(args)...); } &&
			requires { tc::make<T>(tc_move_if_owned(args)...); }
		{
			STATICASSERTEQUAL(N, sizeof...(IndexPack)+1);
			return {
				(tc::discard(IndexPack), tc::make<T>(tc_const_forward(args)...))...,
				tc::make<T>(tc_move_if_owned(args)...)
			};
		}
	}

	namespace no_adl {
		template<typename Lhs, typename... Rhs>
		concept has_assign_THROW = requires { tc::assign_THROW(std::declval<Lhs>(), std::declval<Rhs>()...); };

		template<typename Lhs>
		struct curried_has_assign_THROW {
			template<typename Rhs>
			using fn = tc::constant<has_assign_THROW<Lhs, Rhs>>;
		};

		template<typename It TC_IF_CHECKS(, typename ItEnd)>
		struct fn_construct_element_and_increment { // MSVC workaround: not a lambda for shorter symbol names
			It m_itOut;
#ifdef TC_CHECKS
			TC_NO_UNIQUE_ADDRESS ItEnd const m_itEnd;
			constexpr void assert_at_end() const& noexcept {
				if constexpr(!std::same_as<ItEnd, tc::unused>) _ASSERTE(m_itOut == m_itEnd);
			}
#endif

			struct sink /*final*/ {
				using guaranteed_break_or_continue = tc::constant<tc::continue_>;
				fn_construct_element_and_increment& m_self;

				constexpr void operator()(auto&& t) const& noexcept(
					tc::nothrow_dereferenceable<It&> &&
					noexcept(tc::assign_THROW(std::declval<std::iter_reference_t<It>>(), tc_move_if_owned(t))) &&
					tc::nothrow_incrementable<It&>
				) {
#ifdef TC_CHECKS
					if constexpr(!std::same_as<ItEnd, tc::unused>) _ASSERTE(m_self.m_itOut != m_self.m_itEnd);
#endif
					tc::assign_THROW(*m_self.m_itOut, tc_move_if_owned(t)); // MAYTHROW
					++m_self.m_itOut;
				}

				template<typename RngRhs> requires (!tc::prefers_for_each<RngRhs>)
					&& tc::safely_assignable_from<
						std::iter_reference_t<It>,
						std::iter_reference_t<tc::iterator_t<RngRhs>>
					>
#ifdef TC_CHECKS
					&& std::same_as<ItEnd, tc::unused>
#endif
				constexpr void chunk(RngRhs&& rngrhs) const& noexcept(
					tc::nothrow_traversable<RngRhs> &&
					tc::nothrow_dereferenceable<It&> &&
					(noexcept(std::declval<std::iter_reference_t<It>>() = *std::declval<tc::iterator_t<RngRhs>&>())) && 
					tc::nothrow_incrementable<It&>
				) {
					m_self.m_itOut = std::ranges::copy(tc::begin(rngrhs), tc::end(rngrhs), m_self.m_itOut).out;
				}
			};
			constexpr sink as_ref() & noexcept { return {*this}; }
		};
	}

	template<typename... RngRhs, typename RngLhs>
	constexpr auto make_fn_construct_element_and_increment(RngLhs& lhs) noexcept(noexcept(tc::begin(lhs))) {
#if !defined(TC_DEBUG) && defined(TC_CHECKS)
		if constexpr(requires { requires (tc::has_size<RngLhs> && ... && tc::has_size<RngRhs>); }) {
			return no_adl::fn_construct_element_and_increment<tc::iterator_t<RngLhs> , tc::unused>{tc::begin(lhs), {}};
		} else
#endif
		{
			return no_adl::fn_construct_element_and_increment<tc::iterator_t<RngLhs> TC_IF_CHECKS(, tc::sentinel_t<RngLhs>)>{tc::begin(lhs), tc::end(lhs)};
		}
	}

	template<typename RngLhs, typename... RngRhs> requires
		(!tc::has_mem_fn_clear<RngLhs>) && // implies that RngLhs has a fixed size
		boost::mp11::mp_all_of<
			tc::range_output_t<decltype(tc::concat(std::declval<RngRhs>()...))>,
			no_adl::curried_has_assign_THROW<std::iter_reference_t<tc::iterator_t<RngLhs>>>::template fn
		>::value
	constexpr RngLhs&& range_assign(RngLhs&& lhs, RngRhs&&... rhs) noexcept(
		noexcept(tc::for_each(tc::concat(tc_move_if_owned(rhs)...), tc::as_lvalue(tc::make_fn_construct_element_and_increment<RngRhs...>(lhs)).as_ref()))
	) {
		if constexpr(requires { requires (tc::has_constexpr_size<RngLhs> && ... && tc::has_constexpr_size<RngRhs>); }) {
			STATICASSERTEQUAL(tc::constexpr_size<RngLhs>(), (... + tc::constexpr_size<decltype(std::declval<RngRhs>())>()));
		} else if constexpr(requires { requires (tc::has_size<RngLhs> && ... && tc::has_size<RngRhs>); }) {
			_ASSERTE(tc::size_raw(lhs) == (... + tc::size_raw(rhs)));
		}
		auto sink = tc::make_fn_construct_element_and_increment<RngRhs...>(lhs);
		tc::for_each(tc::concat(tc_move_if_owned(rhs)...), sink.as_ref());
		TC_IF_CHECKS(sink.assert_at_end());
		return tc_move_if_owned(lhs);
	}

	namespace array_from_range_detail {
		TC_DEFINE_ENUM(EOverload, eoverload, (EMPTY)(TRIVIAL)(IMPLICIT)(EXPLICIT)(NONE))

		TC_SELECT_OVERLOAD(((typename)(T))((std::size_t)(N))((typename)(Rng)),
			((0, eoverloadEMPTY, (0==N)))
			((1, eoverloadTRIVIAL,
				std::is_trivially_default_constructible<T>::value &&
				std::is_trivially_destructible<T>::value &&
				(econstructionEXPLICIT <= boost::mp11::mp_apply<tc::elementwise_construction_restrictiveness, boost::mp11::mp_append<boost::mp11::mp_list<T>, tc::range_output_t<Rng>>>::value)
			))
			((2, eoverloadIMPLICIT, tc::safely_convertible_to<std::iter_reference_t<tc::iterator_t<Rng>>, T>))
			((3, eoverloadEXPLICIT, tc::makeable_from<T, std::iter_reference_t<tc::iterator_t<Rng>>>))
			((4, eoverloadNONE))
		)

		template<typename T, std::size_t N, typename Iterator, typename Dummy>
		constexpr std::array<T, N> with_range_tag_implicit_impl(Iterator it, Iterator itEnd, Dummy&&) noexcept(noexcept(T(*it)))
			requires (1==N) && tc::safely_convertible_to<decltype(*it), T>
		{
			return {(_ASSERTE(itEnd != it), _ASSERTE(itEnd == tc::next(it)), *it)};
		}

		template<typename T, std::size_t N, typename Iterator, std::size_t... IndexPack>
		constexpr std::array<T, N> with_range_tag_implicit_impl(Iterator it, Iterator itEnd, std::index_sequence<IndexPack...>) noexcept(
			tc::nothrow_incrementable<Iterator&> &&
			tc::nothrow_dereferenceable<Iterator&> &&
			tc::nothrow_constructible_from<T, std::iter_reference_t<Iterator>>
		)
			requires (1<N) && tc::safely_convertible_to<decltype(*it), T>
		{
			STATICASSERTEQUAL(N, sizeof...(IndexPack)+2);
			return {
				(_ASSERTE(itEnd != it), *it),
				(static_cast<void>(IndexPack), ++it, _ASSERTE(itEnd != it), *it)...,
				(++it, _ASSERTE(itEnd != it), _ASSERTE(itEnd == tc::next(it)), *it)
			};
		}

		template<typename T, std::size_t N, typename Rng> requires (eoverloadEMPTY == select_overload<T, N, Rng>::value)
		constexpr std::array<T, 0> with_range_tag_impl(Rng&& rng) noexcept {
			_ASSERTE(tc::empty(rng));
			return {};
		}

		template<typename T, std::size_t N, typename Rng> requires (eoverloadTRIVIAL == select_overload<T, N, Rng>::value)
		constexpr std::array<T, N> with_range_tag_impl(Rng&& rng) noexcept(noexcept(
			tc::range_assign(std::declval<std::array<T, N>&>(), tc_move_if_owned(rng))
		)) {
			std::array<T, N> at;
			tc::range_assign(at, tc_move_if_owned(rng));
			return at;
		}

		// The initialization of the C array inside std::array when writing std::array<T,1>{...} is
		// copy list initialization, not direct list initialization, so explicit constructors are not allowed.
		// int to double is considered narrowing, forbidden in list initialization (but double is already handled above)
		// https://en.cppreference.com/w/cpp/language/list_initialization#Narrowing_conversions
		template<typename T, std::size_t N, typename Rng> requires (eoverloadIMPLICIT == select_overload<T, N, Rng>::value)
		constexpr std::array<T, N> with_range_tag_impl(Rng&& rng) return_MAYTHROW(
			with_range_tag_implicit_impl<T, N>(tc::begin(rng), tc::end(rng), std::make_index_sequence<1==N ? 0 : N-2>())
		)

		template<typename T, std::size_t N, typename Rng> requires (eoverloadEXPLICIT == select_overload<T, N, Rng>::value)
		constexpr std::array<T, N> with_range_tag_impl(Rng&& rng) return_MAYTHROW(
			tc::make<std::array<T, N>>(tc::transform(tc_move_if_owned(rng), tc::fn_make<T>()))
		)
	}

	namespace make_adl {
		template<typename T, std::size_t N, typename Func>
		constexpr std::array<T, N> make_impl(adl_tag_t, std::type_identity<std::array<T, N>> id, tc::func_tag_t, Func func) noexcept(noexcept(tc::make_std_array_detail::with_func_tag_impl(id, tc_move(func), std::make_index_sequence<N>()))) {
			static_assert(tc::safely_constructible_from<T, decltype(func(N-1))>);
			return tc::make_std_array_detail::with_func_tag_impl(id, tc_move(func), std::make_index_sequence<N>());
		}

		template<typename T, std::size_t N, typename Func>
		constexpr std::array<T, N> make_impl(adl_tag_t, std::type_identity<std::array<T, N>> id, tc::const_func_tag_t, Func func) noexcept(noexcept(tc::make_std_array_detail::with_const_func_tag_impl(id, tc_move(func), std::make_index_sequence<N>()))) {
			static_assert(tc::safely_constructible_from<T, decltype(func(std::integral_constant<std::size_t, N-1>()))>);
			return tc::make_std_array_detail::with_const_func_tag_impl(id, tc_move(func), std::make_index_sequence<N>());
		}

		template<typename T, std::size_t N, typename... Args> requires (0!=N) && tc::makeable_from<T, Args&&...>
		constexpr std::array<T, N> make_impl(adl_tag_t, std::type_identity<std::array<T, N>> id, tc::fill_tag_t, Args&& ... args) return_MAYTHROW(
			tc::make_std_array_detail::with_fill_tag_impl(id, std::make_index_sequence<N-1>(), tc_move_if_owned(args)...)
		)

		template<typename T, std::size_t N, typename... Args> requires (tc::makeable_from<T, Args&&> && ...)
		constexpr std::array<T, N> make_impl(adl_tag_t, std::type_identity<std::array<T, N>>, tc::aggregate_tag_t, Args&& ... args) noexcept((... && noexcept(tc::make<T>(tc_move_if_owned(args))))) {
			STATICASSERTEQUAL(sizeof...(Args), N, "array initializer list does not match number of elements");
			return {tc::make<T>(tc_move_if_owned(args))...};
		}

		template<typename Rng, std::size_t N>
		concept has_compatible_size = !tc::has_constexpr_size<Rng> || N == tc::constexpr_size<Rng>;

		template<typename T, typename Rng, std::size_t N TC_REQUIRES_CWG2369_WORKAROUND(has_compatible_size<Rng, N>)
		constexpr auto make_impl(adl_tag_t, std::type_identity<std::array<T, N>> id, Rng&& rng) return_decltype_MAYTHROW(
			tc::array_from_range_detail::with_range_tag_impl<T, N>(tc_move_if_owned(rng))
		)
	}

	//////////////////////////////////////////////////////////////

	namespace no_adl {
		template <typename T, typename...>
		struct delayed_deduce final {
			using type = T;
		};

		template <typename... Ts>
		struct delayed_deduce<tc::deduce_tag, Ts...> final {
			using type = tc::common_type_t<Ts...>;
		};
	}

	template<typename TTarget, std::size_t N, typename Rng>
	[[nodiscard]] constexpr auto make_array(Rng&& rng) return_decltype_MAYTHROW(
		tc::make<std::array<TTarget, N>>(tc_move_if_owned(rng))
	)

	template<std::size_t N, typename Rng>
	[[nodiscard]] constexpr auto make_array(Rng&& rng) return_decltype_MAYTHROW(
		tc::make_array<tc::range_value_t<Rng>, N>(tc_move_if_owned(rng))
	)

	template<typename TTarget, typename Rng>
	[[nodiscard]] constexpr auto make_array(Rng&& rng) return_decltype_MAYTHROW(
		tc::make_array<TTarget, tc::constexpr_size<Rng>()>(tc_move_if_owned(rng))
	)

	template<typename Rng>
	[[nodiscard]] constexpr auto make_array(Rng&& rng) return_decltype_MAYTHROW(
		tc::make_array<tc::constexpr_size<Rng>()>(tc_move_if_owned(rng))
	)

	template <typename T = tc::deduce_tag, typename... Ts> requires (!std::is_reference<T>::value)
	[[nodiscard]] constexpr auto make_array(tc::aggregate_tag_t, Ts&&... ts) noexcept {
		static_assert(!std::is_reference<typename no_adl::delayed_deduce<T, Ts...>::type>::value);
		return tc::make<std::array<typename no_adl::delayed_deduce<T, Ts...>::type, sizeof...(Ts)>>(tc::aggregate_tag, tc_move_if_owned(ts)...);
	}

	// If T is a reference, force argument type T for all given arguments. That way, conversions
	// take place in the calling expression, and cases such as
	//
	//		tc::find_unique<tc::return_bool>(tc::make_array<Foo const&>(convertible_to_Foo), foo);
	//
	// will work as expected. With the usual variadic template + std::forward pattern, conversions
	// would take place inside the array constructor, resulting in a dangling reference.

	// Unfortunately, there seems to be no way to make this work in C++ without using macros
#define TC_MAKE_ARRAY_LVALUE_REF(z, n, d) \
	template <typename T> requires std::is_lvalue_reference<T>::value \
	[[nodiscard]] constexpr auto make_array(tc::aggregate_tag_t, BOOST_PP_ENUM_PARAMS(n, T t)) noexcept { \
		return tc::make<tc::array<T, n>>(tc::aggregate_tag, BOOST_PP_ENUM_PARAMS(n, t)); \
	}

	BOOST_PP_REPEAT_FROM_TO(1, 20, TC_MAKE_ARRAY_LVALUE_REF, _)
#undef TC_MAKE_ARRAY_LVALUE_REF

	template<typename T>
	[[nodiscard]] constexpr auto single(T&& t) noexcept {
		if constexpr( std::is_reference<T>::value ) {
			return tc::counted(std::addressof(t),1);
		} else {
			// not tc::decay_t, we want to keep reference-like proxy objects as proxy objects
			// just like we preserve lvalue references.
			return tc::make_array<std::remove_cv_t<T> >(tc::aggregate_tag,tc_move_if_owned(t));
		}
	}

	namespace assign_adl {
		template<typename T, std::size_t N, typename... Rng>
		constexpr auto assign_impl(adl_tag_t, std::array<T, N>& lhs, Rng&&... rng) return_decltype_MAYTHROW(
			tc::range_assign(lhs, tc_move_if_owned(rng)...)
		)
	}
}
