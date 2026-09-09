// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "subrange.h"

namespace tc {
	namespace counting_iterator_detail {
		template<typename T> requires (!std::is_integral<T>::value)
		TC_DEBUGINLINE constexpr auto distance(T const& lhs, T const& rhs) return_requires_MAYTHROW(
			rhs - lhs
		)
		template<typename T> requires std::is_integral<T>::value
		TC_DEBUGINLINE constexpr auto distance(T const lhs, T const rhs) noexcept {
			if constexpr(tc::is_signed<T>::value) {
				return rhs - lhs;
			} else {
				return rhs < lhs ? -tc::as_signed(lhs - rhs) : tc::as_signed(rhs - lhs);
			}
		}

		template<typename T>
		using distance_t = decltype(counting_iterator_detail::distance(std::declval<T>(), std::declval<T>()));
	}

	namespace counting_iterator_adl {
		template<typename T>
		struct counting_iterator : iterator_facade<counting_iterator<T>>
		{
			static_assert(tc::decayed<T>);
		private:
			T m_value;

		public:
			using difference_type = boost::mp11::mp_eval_or<std::ptrdiff_t, counting_iterator_detail::distance_t, T>;
			static consteval bool c_bHasStashingElement() { return true; }

			constexpr counting_iterator() = default;

			TC_DEBUGINLINE constexpr counting_iterator(T value) noexcept(std::is_nothrow_move_constructible<T>::value)
				: m_value(tc_move(value)) {}

			TC_DEBUGINLINE constexpr T const& operator*() const& noexcept { return m_value; }
			TC_DEBUGINLINE constexpr T && operator*() && noexcept { return tc_move(m_value); }
			TC_DEBUGINLINE constexpr T const&& operator*() const&& noexcept { return tc_move_always_even_const(m_value); }

			// iterator_facade's operator[] is not implemented for stashing elements.
			constexpr T operator[](difference_type const index) const
				noexcept(noexcept(std::declval<counting_iterator&>() += index)
					&& std::is_nothrow_copy_constructible<counting_iterator>::value
					&& std::is_nothrow_copy_constructible<T>::value
				)
				requires requires(T& t) { t += index; }
			{
				auto it = *this;
				it += index;
				return tc_move(it).m_value; // note that we return by value, and not a dangling reference to it.m_value
			}

			TC_DEBUGINLINE constexpr void advance(tc::constant<1>) & return_void_MAYTHROW(
				++m_value
			)
			TC_DEBUGINLINE constexpr void advance(tc::constant<-1>) & return_void_specifier_MAYTHROW(
				requires requires(T& t) { --t; },
				--m_value
			)

			TC_DEBUGINLINE constexpr void advance(difference_type const n) return_void_specifier_MAYTHROW(
				requires (!std::integral<T>) && requires(T &t) { t += n; },
				m_value += n
			)

			TC_DEBUGINLINE constexpr void advance(difference_type const n) noexcept requires std::integral<T> {
				m_value = tc::add(m_value, n);
			}

			template<typename U> requires std::same_as<T, U> && requires(T t) { counting_iterator_detail::distance(t, t); } || std::sized_sentinel_for<U, T>
			TC_DEBUGINLINE constexpr auto distance_to(counting_iterator<U> const& sentinel) const& return_MAYTHROW(
				counting_iterator_detail::distance(m_value, *sentinel)
			)
		};

		template<typename T, typename U> requires std::same_as<T, U> && requires(T t) { t == t; } || std::sentinel_for<T, U> || std::sentinel_for<U, T>
		TC_DEBUGINLINE constexpr bool operator==(counting_iterator<T> const& lhs, counting_iterator<U> const& rhs) return_MAYTHROW(
			*lhs == *rhs
		)
	}
	using counting_iterator_adl::counting_iterator;

	template <typename Rng> requires tc::instance<tc::iterator_t<Rng>, tc::counting_iterator>
	constexpr auto enable_borrowed_range<Rng> = true;

	template<typename TBegin, typename TEnd>
	[[nodiscard]] constexpr auto iota(TBegin const& tBegin, TEnd const& tEnd) noexcept {
		using T = tc::counting_iterator<tc::common_type_t<TBegin, TEnd> >;
		if constexpr (requires(T const& t) { t < t; }) {
			_ASSERTE(!(static_cast<T>(tEnd) < static_cast<T>(tBegin)));
		}
		return tc::slice(static_cast<T>(tBegin), static_cast<T>(tEnd));
	}

	namespace no_adl {
		template<typename Rng>
		struct is_iota_range_impl final: tc::constant<false> {};

		template<typename T>
		struct is_iota_range_impl<iterator_range<tc::counting_iterator<T>>> final: tc::constant<true> {
			static_assert(std::same_as<decltype(tc::iota(std::declval<T>(), std::declval<T>())), iterator_range<tc::counting_iterator<T>>>);
		};
	}
	template<typename Rng>
	using is_iota_range = tc::no_adl::is_iota_range_impl<std::remove_cvref_t<Rng>>;

	namespace no_adl {
		template<typename Rng>
		struct [[nodiscard]] range_of_elements {
			template<typename Rhs>
			TC_DEBUGINLINE constexpr range_of_elements(aggregate_tag_t, Rhs&& rhs) noexcept
				: m_rng(aggregate_tag, tc_move_if_owned(rhs))
			{}

			TC_DEBUGINLINE constexpr auto begin() const&
				return_MAYTHROW(tc::counting_iterator<tc::decay_t<decltype(tc::begin(*m_rng))>>(tc::begin(*m_rng)))

			TC_DEBUGINLINE constexpr auto end() const&
				return_MAYTHROW(tc::counting_iterator<tc::decay_t<decltype(tc::end(*m_rng))>>(tc::end(*m_rng)))

			TC_DEBUGINLINE constexpr auto begin()&
				return_MAYTHROW(tc::counting_iterator<tc::decay_t<decltype(tc::begin(*m_rng))>>(tc::begin(*m_rng)))

			TC_DEBUGINLINE constexpr auto end()&
				return_MAYTHROW(tc::counting_iterator<tc::decay_t<decltype(tc::end(*m_rng))>>(tc::end(*m_rng)))

			TC_DEBUGINLINE constexpr auto size() const& return_specifier_MAYTHROW(
				requires tc::has_size<Rng>,
				tc::compute_range_adaptor_size<std::identity{}>(*this->m_rng)
			)

		private:
			tc::reference_or_value<Rng> m_rng;
		};
	}
	template <typename Rng>
	constexpr auto enable_borrowed_range<no_adl::range_of_elements<Rng>> = tc::borrowed_range<Rng>;

	template<typename Rng>
	TC_DEBUGINLINE constexpr auto make_range_of_iterators(Rng&& rng)
		return_ctor_noexcept( no_adl::range_of_elements< Rng >, (aggregate_tag, tc_move_if_owned(rng)) )

	namespace all_values_base_adl {
		template<typename Enum>
		struct TC_EMPTY_BASES all_values_base : tc::dense_map_view<tc::all_values<Enum>, Enum> {
			static auto constexpr tc_provides_std_tuple_size = true;

			template<std::size_t n>
			[[nodiscard]] TC_DEBUGINLINE friend constexpr Enum get(tc::all_values<Enum> const&) noexcept {
				Enum constexpr e = tc::at<tc::return_value>(tc::all_values<Enum>(), n); // return_reference is not constexpr for stashing iterators
				return e;
			}
		};
	}
	using all_values_base_adl::all_values_base;

	namespace no_adl {
		template<auto Begin, decltype(Begin) End
#ifdef _MSC_VER // MSVC 19.31 sometimes incorrectly folds iota_range_constant<EnumUnrelated(0), EnumUnrelated(7)> and iota_range_constant<Enum(0), Enum(7)>. I don't have a concise repro for this behavior.
			, typename MsvcWorkaround = decltype(Begin)
#endif
		>
		struct [[nodiscard]] iota_range_constant {
			TC_DEBUGINLINE static constexpr auto begin() noexcept {
				return tc::counting_iterator(Begin);
			}
			TC_DEBUGINLINE static constexpr auto end() noexcept {
				return tc::counting_iterator(End);
			}

			TC_DEBUGINLINE static constexpr auto size() noexcept {
				return tc::least_uint_constant<tc::as_unsigned(End - Begin)>{};
			}
		};

		template<tc::contiguous_enum_type Enum>
		struct [[nodiscard]] all_values<Enum> final : iota_range_constant<tc::contiguous_enum<Enum>::begin(), tc::contiguous_enum<Enum>::end()>, tc::all_values_base<Enum> {
			TC_DEBUGINLINE static constexpr auto index_of(Enum e) noexcept {
				return TC_IF_DEBUG(tc::verify_valid_enum)(e) - tc::contiguous_enum<Enum>::begin();
			}
#ifdef _MSC_VER
		private:
			static auto constexpr _natvis_begin = tc::contiguous_enum<Enum>::begin(); // natvis visualizations cannot call functions even if they are constexpr.
			static_assert( _natvis_begin == _natvis_begin ); // Make sure it is ODR-used.
#endif
		};

		template <typename RangeReturn, TC_IF_CHECKS(typename CheckUnique,) typename Enum>
		[[nodiscard]] constexpr decltype(auto) find_first_or_unique_impl(std::type_identity<RangeReturn>, TC_IF_CHECKS(CheckUnique bCheckUnique,) all_values<Enum> rng, Enum e) MAYTHROW {
			if constexpr( RangeReturn::requires_iterator ) {
				return RangeReturn::pack_element(tc::begin(rng) + tc::make<decltype(tc::end(rng) - tc::begin(rng))>(rng.index_of(e)), rng);
			} else {
				return RangeReturn::template pack_element<all_values>(e);
			}
		}
	}
	using no_adl::iota_range_constant;

	template<typename T>
	concept all_values_type = requires { tc::all_values<std::remove_cv_t<T>>::begin(); };

	template <typename Enum>
	constexpr auto enable_borrowed_range<tc::all_values<Enum>> = true;

	template<typename Enum>
	inline auto constexpr all_constants = tc::tuple_transform(
		tc::index_sequence_as_tuple(std::make_index_sequence<tc::size(tc::all_values<Enum>())>()),
		[](auto const constn) TC_CONSTEVAL noexcept {
			return tc::constant<static_cast<Enum>(tc_at_nodebug(tc::all_values<Enum>(), constn()))>();
		}
	);

	namespace iota_range_detail::no_adl {
		// Just a type with begin/end, so the adaptor can infer an iterator type.
		template<typename Counter>
		struct counting_range {
			template<typename It_ = tc::counting_iterator<Counter>>
			constexpr tc::counting_iterator<Counter> begin() const& noexcept {
				static_assert(tc::dependent_false<It_>::value, "counting_range::begin() does not exist");
				return {};
			}
			template<typename It_ = tc::counting_iterator<Counter>>
			constexpr tc::counting_iterator<Counter> end() const& noexcept {
				static_assert(tc::dependent_false<It_>::value, "counting_range::end() does not exist");
				return {};
			}
		};

		// It used to be an alias template, but then we can't use it with tc::instance_or_derived because of compiler error
		// C2210: pack expansions cannot be used as arguments to non-packed parameters in alias templates
		template<typename Derived, typename Counter>
		struct TC_EMPTY_BASES iota_range_adaptor : tc::index_range_adaptor<Derived, no_adl::counting_range<Counter>, tc::index_range_adaptor_flags::inherit_traversal> {
			static consteval bool c_bHasStashingIndex() noexcept { return false; }
		};
	}
	using iota_range_detail::no_adl::iota_range_adaptor;

	template<tc::instance_or_derived<iota_range_adaptor> T>
	constexpr auto enable_stable_index_on_move<T> = true;
}
