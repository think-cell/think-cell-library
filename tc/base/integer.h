// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "type_traits_fwd.h"
#include "bitfield.h"
#include "make.h"

namespace tc {
	namespace no_adl {
		template<int nBits>
		struct int_least;

		template<int nBits> requires (nBits<=std::numeric_limits<std::intmax_t>::digits)
		struct int_least<nBits> {
			using type=typename boost::int_t<nBits+1>::least; // boost::int_t<Bits>::least uses bit-width including sign bit
		};

		template<int nBits>
		struct uint_least;

		template<int nBits> requires (nBits<=std::numeric_limits<std::uintmax_t>::digits)
		struct uint_least<nBits> {
			using type=typename boost::uint_t<nBits>::least;
		};
	}

	// nBits is the number of radix-2 digits the type can represent without change. It does not include sign bit. nBits<=std::numeric_limits<tc::int_least_t<nBits>>::digits.
	template<int nBits>
	using int_least_t = typename no_adl::int_least<nBits>::type;

	template<int nBits>
	using uint_least_t = typename no_adl::uint_least<nBits>::type;

	namespace no_adl {
		template<tc::actual_integer_like T> requires (!tc::actual_integer<T>)
		struct make_signed<T> {
			using type = std::conditional_t<tc::is_signed<T>::value, T, tc::int_least_t<std::numeric_limits<T>::digits>>;
		};

		template<tc::actual_integer_like T> requires (!tc::actual_integer<T>)
		struct make_unsigned<T> {
			using type = std::conditional_t<tc::is_signed<T>::value, tc::uint_least_t<std::numeric_limits<T>::digits>, T>;
		};
	}

	template <typename T>
	constexpr int max_digits10 = (tc::static_verify<std::floating_point<T>>, std::numeric_limits<T>::max_digits10);

	template <std::integral T>
	constexpr int max_digits10<T> = std::numeric_limits<T>::digits10 + 1;

	// checks whether arithmetic operations Lhs op Rhs preserve values of Lhs and Rhs (vs. silently converting one to unsigned)
	template< typename Lhs, typename Rhs >
	struct arithmetic_operation_preserves_sign : tc::constant<
		(!tc::is_signed<Lhs>::value && !tc::is_signed<Rhs>::value) || tc::is_signed<decltype(std::declval<Lhs>()+std::declval<Rhs>())>::value
	> {
		static_assert(tc::actual_integer<Lhs>);
		static_assert(tc::actual_integer<Rhs>);
	};

	static_assert( !tc::arithmetic_operation_preserves_sign<unsigned int, int>::value );
	static_assert( tc::arithmetic_operation_preserves_sign<unsigned char, int>::value );

	template<typename Lhs, typename Rhs, typename T>
	TC_DEBUGINLINE constexpr auto prepare_argument(T t) noexcept {
		if constexpr( tc::arithmetic_operation_preserves_sign<Lhs,Rhs>::value ) {
			return t;
		} else {
			return tc::as_unsigned(t);
		}
	}

	template< typename Lhs, tc::actual_integer Rhs> requires tc::actual_integer<Lhs> || tc::actual_char<Lhs>
	[[nodiscard]] constexpr Lhs add( Lhs lhs, Rhs rhs ) noexcept {
		if constexpr( tc::is_signed<Lhs>::value ) {
			// does not rely on implementation-defined truncation of integers
			tc_return_cast( lhs+tc::make< std::make_signed_t<decltype(lhs+rhs)>>(rhs) );
		} else {
			// modulo semantics, both arguments are zero- or sign-extended to unsigned and the result truncated
			return static_cast<Lhs>(lhs+rhs);
		}
	}

	template< typename Lhs, tc::actual_integer Rhs> requires tc::actual_integer<Lhs> || tc::actual_char<Lhs>
	[[nodiscard]] constexpr Lhs sub( Lhs lhs, Rhs rhs ) noexcept {
		if constexpr( tc::is_signed<Lhs>::value ) {
			// does not rely on implementation-defined truncation of integers
			tc_return_cast( lhs-tc::make< std::make_signed_t<decltype(lhs-rhs)>>(rhs) );
		} else {
			// modulo semantics, both arguments are zero- or sign-extended to unsigned and the result truncated
			return static_cast<Lhs>(lhs-rhs);
		}
	}

	template <typename T>
	[[nodiscard]] constexpr T checked_add(T const lhs, T const rhs) noexcept {
		static_assert(tc::actual_integer<T>);
		_ASSERTE(
			lhs < 0
				? std::numeric_limits<T>::lowest() - lhs <= rhs
				: rhs <= std::numeric_limits<T>::max() - lhs
		);
		return lhs+rhs;
	}

	template <typename T>
	constexpr T& assign_checked_add(T& lhs, T const rhs) noexcept {
		return (lhs = checked_add(lhs, rhs));
	}

	template <typename T>
	[[nodiscard]] constexpr T checked_mul(T const lhs, T const rhs) noexcept {
		static_assert(tc::actual_integer<T>);
		_ASSERTE(
			lhs <= 0
				? rhs <= 0
					? 0 == lhs || std::numeric_limits<T>::max() / lhs <= rhs
					: std::numeric_limits<T>::lowest() / rhs <= lhs
				: rhs <= 0
					? std::numeric_limits<T>::lowest() / lhs <= rhs
					: rhs <= std::numeric_limits<T>::max() / lhs
		);
		return lhs * rhs;
	}

	template <typename T>
	constexpr T& assign_checked_mul(T& lhs, T const rhs) noexcept {
		return (lhs = checked_mul(lhs, rhs));
	}

	template<typename B, typename E>
	[[nodiscard]] constexpr auto pow(B const base, E exp) noexcept -> decltype(base * base) {
		static_assert( tc::actual_integer<B> );
		static_assert( tc::actual_integer<E> );
		using R = decltype(base * base);
		R result = 1;
		if( 0 != exp ) {
			_ASSERTE( 0 < exp );
			R rbase = base;
			for (;;) {
				if( 1 == exp % 2 ) {
					tc::assign_checked_mul(result, rbase);
				}
				exp /= 2;
				if( 0 == exp ) {
					break;
				}
				tc::assign_checked_mul(rbase, rbase);
			}
		} else {
			_ASSERTE( 0 != base );
		}
		return result;
	}

	template <typename T>
	[[nodiscard]] constexpr int log10floor(T const t) noexcept {
		static_assert(tc::actual_integer<T>);
		if constexpr (tc::is_signed<T>::value) {
			return log10floor(tc::as_unsigned(t));
		} else {
			_ASSERTE(0 < t);
			// From Hacker's Delight, Second Edition.
			auto const y = std::numeric_limits<T>::digits10 * tc::index_of_most_significant_bit(t) / std::numeric_limits<T>::digits;
			return y + (tc::pow(tc::make<T>(10), y + 1) <= t ? 1 : 0);
		}
	}
}
