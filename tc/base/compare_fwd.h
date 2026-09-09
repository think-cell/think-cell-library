#pragma once

#include "template_func.h"
#include "return_decltype.h"
#include "make_fwd.h"
#include "bit_cast_fwd.h"

#include <compare>

/////////////////////////////////////////////////////////////////////
// comparison functors, required for assign_min/assign_max


namespace tc {

namespace unbounded_adl {
	struct greatest {};

	[[nodiscard]] constexpr auto operator<(tc::unused, greatest) return_ctor_noexcept(tc::constant<true>, ())
	[[nodiscard]] constexpr auto operator<=(tc::unused, greatest) return_ctor_noexcept(tc::constant<true>, ())
	[[nodiscard]] constexpr auto operator<(greatest, tc::unused) return_ctor_noexcept(tc::constant<false>, ())
	[[nodiscard]] constexpr auto operator<=(greatest, tc::unused) return_ctor_noexcept(tc::constant<false>, ())

	struct least {};

	[[nodiscard]] constexpr auto operator<(tc::unused, least) return_ctor_noexcept(tc::constant<false>, ())
	[[nodiscard]] constexpr auto operator<=(tc::unused, least) return_ctor_noexcept(tc::constant<false>, ())
	[[nodiscard]] constexpr auto operator<(least, tc::unused) return_ctor_noexcept(tc::constant<true>, ())
	[[nodiscard]] constexpr auto operator<=(least, tc::unused) return_ctor_noexcept(tc::constant<true>, ())

	[[nodiscard]] constexpr auto operator<(least, greatest) return_ctor_noexcept(tc::constant<true>, ())
	[[nodiscard]] constexpr auto operator<=(least, greatest) return_ctor_noexcept(tc::constant<true>, ())
	[[nodiscard]] constexpr auto operator<(greatest, least) return_ctor_noexcept(tc::constant<false>, ())
	[[nodiscard]] constexpr auto operator<=(greatest, least) return_ctor_noexcept(tc::constant<false>, ())
}
using unbounded_adl::least;
using unbounded_adl::greatest;

////////////////////////////
// comparison functors
// Unlike std::less<> et. al., they are special-made for comparisons, so they only use operator== and operator< with constant arguments and expect noexcept and a bool return
// This avoids types having to support operator> and operator>=, which we do not want to use in our code.

template<typename T>
constexpr bool isnan(T const& t) noexcept {
	static_assert(std::floating_point<T>);
#ifdef _MSC_VER
	// TODO use std::isnan: VS18.2 std::isnan is not constexpr for floating point.
	if consteval {
		return t != t; // MSVC: never true under /fp:fast at runtime.
	} else
#endif
	{
		return std::isnan(t);
	}
}

template<typename T>
constexpr bool isfinite(T const& t) noexcept {
	static_assert(std::floating_point<T>);
#ifdef _MSC_VER
	// TODO use std::isfinite: VS18.2 std::isfinite is not constexpr for floating point.
	if consteval {
		return !tc::isnan(t) && std::numeric_limits<T>::lowest() <= t && t <= std::numeric_limits<T>::max();
	} else
#endif
	{
		return std::isfinite(t);
	}
}

namespace nothrow_equality_comparable_adl {
	TC_DEFINE_ADL_TAG_TYPE(adl_tag)
}

namespace nothrow_equality_comparable_detail {
	template<typename Lhs, typename Rhs>
	bool constexpr c_bNothrowEqualityComparable = noexcept(std::declval<Lhs>() == std::declval<Rhs>());

	template<typename Lhs, typename Rhs> requires requires { nothrow_equality_comparable_impl(tc::nothrow_equality_comparable_adl::adl_tag, std::declval<Lhs>(), std::declval<Rhs>()); }
	bool constexpr c_bNothrowEqualityComparable<Lhs, Rhs> = decltype(nothrow_equality_comparable_impl(tc::nothrow_equality_comparable_adl::adl_tag, std::declval<Lhs>(), std::declval<Rhs>()))::value;
}

template<typename Lhs, typename Rhs>
concept nothrow_equality_comparable = tc::nothrow_equality_comparable_detail::c_bNothrowEqualityComparable<Lhs, Rhs>;

template<tc::actual_integer_like Lhs, tc::actual_integer_like Rhs>
[[nodiscard]] constexpr bool cmp_equal(Lhs const& lhs, Rhs const& rhs) noexcept {
	if constexpr (tc::actual_integer<Lhs> && tc::actual_integer<Rhs>) {
		return std::cmp_equal(lhs, rhs);
	} else if constexpr (tc::is_signed<Lhs>::value == tc::is_signed<Rhs>::value) {
		return lhs == rhs;
	} else if constexpr (tc::is_signed<Lhs>::value) {
		return 0 <= lhs && static_cast<tc::make_unsigned_t<Lhs>>(lhs) == rhs;
	} else {
		return 0 <= rhs && lhs == static_cast<tc::make_unsigned_t<Rhs>>(rhs);
	}
}

template<tc::actual_integer_like Lhs, tc::actual_integer_like Rhs>
[[nodiscard]] constexpr bool cmp_less(Lhs const& lhs, Rhs const& rhs) noexcept {
	if constexpr (tc::actual_integer<Lhs> && tc::actual_integer<Rhs>) {
		return std::cmp_less(lhs, rhs);
	} else if constexpr (tc::is_signed<Lhs>::value == tc::is_signed<Rhs>::value) {
		return lhs < rhs;
	} else if constexpr (tc::is_signed<Lhs>::value) {
		return lhs < 0 || static_cast<tc::make_unsigned_t<Lhs>>(lhs) < rhs;
	} else {
		return 0 < rhs && lhs < static_cast<tc::make_unsigned_t<Rhs>>(rhs);
	}
}

template<tc::actual_integer_like Lhs, tc::actual_integer_like Rhs>
[[nodiscard]] constexpr bool cmp_less_equal(Lhs const& lhs, Rhs const& rhs) noexcept {
	return !tc::cmp_less(rhs, lhs);
}

#ifndef TC_PRIVATE
template<tc::actual_integer_like Lhs, tc::actual_integer_like Rhs>
[[nodiscard]] constexpr bool cmp_greater(Lhs const& lhs, Rhs const& rhs) noexcept {
	return tc::cmp_less(rhs, lhs);
}

template<tc::actual_integer_like Lhs, tc::actual_integer_like Rhs>
[[nodiscard]] constexpr bool cmp_greater_equal(Lhs const& lhs, Rhs const& rhs) noexcept {
	return !tc::cmp_less(lhs, rhs);
}
#endif

template<tc::actual_integer_like R, tc::actual_integer_like T>
[[nodiscard]] constexpr bool in_range(T const& t) noexcept {
	return tc::cmp_less_equal(t, std::numeric_limits<R>::max()) && tc::cmp_less_equal(std::numeric_limits<R>::lowest(), t);
}

template<typename T>
constexpr void assert_not_isnan(T const& t) noexcept {
	if constexpr(std::floating_point<T>) {
		_ASSERTDEBUG(!tc::isnan(t));
	}
}

namespace compare_detail {
	template<typename T>
	constexpr auto to_magnitude(T const& t) noexcept {
		static_assert(tc::actual_integer_like<T>);
		if constexpr(tc::is_signed<T>::value) {
			using U = tc::make_unsigned_t<T>;
tc_disable_warnings_begin(((MSVC)(4146)))
			return t < 0
				? -static_cast<U>(t)
				: static_cast<U>(t);
tc_disable_warnings_end
		} else {
			return t;
		}
	}

	template<std::floating_point F>
	constexpr bool is_exactly_representable(tc::actual_integer auto const n) noexcept {
		auto const nMagnitude = tc::compare_detail::to_magnitude(n);
		return std::bit_width(nMagnitude) - std::countr_zero(nMagnitude) <= std::numeric_limits<F>::digits;
	}
}

namespace equal_to_between_arithmetics_detail {
	template<typename Lhs, typename Rhs>
	[[nodiscard]] constexpr bool equal_to_impl(Lhs const& lhs, Rhs const& rhs) noexcept {
		if constexpr (tc::actual_integer_like<Lhs>) {
			if constexpr (tc::actual_integer_like<Rhs>) {
				return tc::cmp_equal(lhs, rhs);
			} else {
				static_assert(tc::actual_integer<Lhs>);
				tc::assert_not_isnan(rhs);
				if constexpr (std::numeric_limits<Lhs>::digits <= std::numeric_limits<Rhs>::digits) {
					return lhs == rhs;
				} else {
					return lhs == rhs && compare_detail::is_exactly_representable<Rhs>(lhs);
				}
			}
		} else if constexpr (tc::actual_integer_like<Rhs>) {
			return equal_to_between_arithmetics_detail::equal_to_impl(rhs, lhs);
		} else {
			static_assert(std::floating_point<Lhs>);
			static_assert(std::floating_point<Rhs>);
			tc::assert_not_isnan(lhs);
			tc::assert_not_isnan(rhs);
			return lhs == rhs;
		}
	}
}

namespace equal_to_default {
	template<typename Lhs, typename Rhs> requires
		(
			tc::actual_class<Lhs> ||
			tc::actual_class<Rhs> ||
			std::is_pointer<Lhs>::value ||
			std::is_pointer<Rhs>::value ||
			(
				std::same_as<std::remove_volatile_t<Lhs>, std::remove_volatile_t<Rhs>> &&
				(!tc::actual_integer_like<Lhs>) &&
				(!std::floating_point<Lhs>)
			)
		) &&
		requires { tc::implicit_cast<bool>(std::declval<Lhs const&>() == std::declval<Rhs const&>()); }
	[[nodiscard]] constexpr bool equal_to_impl(Lhs const& lhs, Rhs const& rhs) noexcept(tc::nothrow_equality_comparable<Lhs const&, Rhs const&>) {
		return tc::implicit_cast<bool>(VERIFYINITIALIZED(lhs)==VERIFYINITIALIZED(rhs));
	}

	template<typename Lhs, typename Rhs> requires
		(tc::actual_integer_like<Lhs> || std::floating_point<Lhs>) &&
		(tc::actual_integer_like<Rhs> || std::floating_point<Rhs>) &&
		requires { tc::implicit_cast<bool>(std::declval<Lhs const&>() == std::declval<Rhs const&>()); } // boost::multiprecision integers do not have comparison operators with floating point types
	[[nodiscard]] constexpr bool equal_to_impl(Lhs const& lhs, Rhs const& rhs) noexcept {
		return equal_to_between_arithmetics_detail::equal_to_impl(VERIFYINITIALIZED(lhs), VERIFYINITIALIZED(rhs));
	}
}

TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(equal_to)

// 1. at least one of the operands is a pointer,
// 2. array-to-pointer conversions, derived-to-base pointer conversions, function pointer conversions, and qualification conversions are applied as necessary to convert both operands to the same pointer type, and the resulting pointer type is an object pointer type
// 3. std::nullptr_t is not ordered comparable to pointers
template<typename Lhs, typename Rhs>
concept comparable_pointers =
	(
		(std::is_pointer<Lhs>::value && (std::is_pointer<Rhs>::value || std::is_array<Rhs>::value))
		||
		((std::is_pointer<Lhs>::value || std::is_array<Lhs>::value) && std::is_pointer<Rhs>::value)
	) &&
	std::is_pointer<tc::common_type_t<Lhs, Rhs>>::value;

namespace compare_detail {
	// lower: greatest F-representable integer not more than u
	template<typename F, typename U>
	constexpr U lower(U const& u) noexcept {
		static_assert(std::floating_point<F>);
		static_assert(tc::actual_integer<U>);
		static_assert(!tc::is_signed<U>::value);
		static_assert(2 == std::numeric_limits<F>::radix);
		static_assert(std::numeric_limits<F>::digits < std::numeric_limits<U>::digits);
		static auto constexpr c_nMask = static_cast<U>(-1) << (std::numeric_limits<U>::digits - std::numeric_limits<F>::digits);
		return u & (c_nMask >> std::countl_zero(u | static_cast<U>(1))); // avoid undefined behavior when u == 0.
	}

	template<typename U, typename F>
	constexpr bool less_uint_float(U const& lhs, F const& rhs) noexcept {
		static_assert(tc::actual_integer<U>);
		static_assert(!tc::is_signed<U>::value);
		static_assert(std::floating_point<F>);
		// If lhs is exactly representable by F, lower == lhs. lhs < rhs <=> lower < rhs.
		// If lhs is not exactly representable by F, lower < lhs. lhs < rhs <=> lower < rhs, since no F value exists in (lower, lhs].
		return compare_detail::lower<F>(lhs) < rhs;
	}

	template<typename F, typename U>
	constexpr bool less_float_uint(F const& lhs, U const& rhs) noexcept {
		static_assert(std::floating_point<F>);
		static_assert(tc::actual_integer<U>);
		static_assert(!tc::is_signed<U>::value);
		auto const nLower = compare_detail::lower<F>(rhs);
		// If rhs is exactly representable by F, use native comparison.
		// Otherwise nLower < rhs, with no F value in (nLower, rhs]. Therefore,
		//   1. lhs <= nLower => lhs < rhs.
		//   2. nLower < lhs  => rhs < lhs.
		return nLower == rhs ? lhs < rhs : lhs <= nLower;
	}
} // compare_detail

template<typename Lhs, typename Rhs>
[[nodiscard]] constexpr auto less(Lhs const& lhs, Rhs const& rhs) noexcept requires requires { lhs<rhs; } {
	_ASSERTINITIALIZED(lhs);
	_ASSERTINITIALIZED(rhs);
	if constexpr((tc::actual_integer_like<Lhs> || std::floating_point<Lhs>) && (tc::actual_integer_like<Rhs> || std::floating_point<Rhs>)) {
		if constexpr (tc::actual_integer_like<Lhs>) {
			if constexpr (tc::actual_integer_like<Rhs>) {
				return tc::cmp_less(lhs, rhs);
			} else {
				static_assert(tc::actual_integer<Lhs>);
				tc::assert_not_isnan(rhs);
				if constexpr (std::numeric_limits<Lhs>::digits <= std::numeric_limits<Rhs>::digits) {
					return lhs < rhs;
				} else if (lhs < 0) {
tc_disable_warnings_begin(((MSVC)(4146)))
					return 0 <= rhs || compare_detail::less_float_uint(-rhs, -static_cast<tc::make_unsigned_t<Lhs>>(lhs));
tc_disable_warnings_end
				} else {
					return 0 < rhs && compare_detail::less_uint_float(static_cast<tc::make_unsigned_t<Lhs>>(lhs), rhs);
				}
			}
		} else if constexpr (tc::actual_integer_like<Rhs>) {
			static_assert(tc::actual_integer<Rhs>);
			tc::assert_not_isnan(lhs);
			if constexpr (std::numeric_limits<Rhs>::digits <= std::numeric_limits<Lhs>::digits) {
				return lhs < rhs;
			} else if (0 < rhs) {
				return lhs <= 0 || compare_detail::less_float_uint(lhs, static_cast<tc::make_unsigned_t<Rhs>>(rhs));
			} else {
tc_disable_warnings_begin(((MSVC)(4146)))
				return lhs < 0 && compare_detail::less_uint_float(-static_cast<tc::make_unsigned_t<Rhs>>(rhs), -lhs);
tc_disable_warnings_end
			}
		} else {
			tc::assert_not_isnan(lhs);
			tc::assert_not_isnan(rhs);
			return lhs < rhs;
		}
	} else if constexpr (tc::comparable_pointers<Lhs, Rhs>) {
		// A specialization of std::less for any pointer type yields the implementation-defined strict total order, even if the built-in < operator does not.
		return std::less<tc::common_type_t<Lhs, Rhs>>()(lhs, rhs);
	} else {
		static_assert(
			!(std::is_pointer<Lhs>::value && tc::actual_class<Rhs> && std::convertible_to<Rhs const&, Lhs>) &&
			!(tc::actual_class<Lhs> && std::is_pointer<Rhs>::value && std::convertible_to<Lhs const&, Rhs>), // use std::convertible_to instead of tc::safely_convertible_to avoid any pointer comparison with operator<
			"if a class type is implicitly convertible to a pointer type and you want to compare this class type with the pointer type,"
			" tc::implicit_cast class object to pointer when you want to make a pointer comparison between the two,"
			" otherwise use specific comparison function, e.g. tc::lexicographical_compare_three_way, instead of tc::less."
		);
		auto result = lhs<rhs;
		static_assert(tc::either_of<decltype(result), bool, tc::constant<true>, tc::constant<false>>);
		return result;
	}
}

namespace to_underlying_adl {
	// No implicit conversions to bool
	constexpr std::int8_t to_underlying_impl(adl_tag_t, std::weak_ordering const order) noexcept {
		// -1 == less, 0 == equivalent, 1 == greater (checked via static unit test).
		return tc::bit_cast<std::int8_t>(order);
	}
}

[[nodiscard]] constexpr bool less(std::weak_ordering const lhs, std::weak_ordering const rhs) noexcept {
	return tc::to_underlying(lhs) < tc::to_underlying(rhs);
}

namespace no_adl
{
	TC_DEFINE_FN(!tc::equal_to, fn_not_equal_to)

	struct[[nodiscard]] fn_less{
		template<typename Lhs, typename Rhs>
		[[nodiscard]] TC_DEBUGINLINE constexpr auto operator()(Lhs const& lhs, Rhs const& rhs) const& return_decltype_noexcept(
			tc::less(lhs,rhs)
		)
		using is_transparent = void;

		using supremum = tc::greatest;
		using infimum = tc::least;
	};

	TC_DEFINE_FN(!tc::less, fn_greater_equal)

	struct[[nodiscard]] fn_greater{
		template<typename Lhs, typename Rhs>
		[[nodiscard]] TC_DEBUGINLINE constexpr auto operator()(Lhs const& lhs, Rhs const& rhs) const& return_decltype_noexcept(
			tc::less(rhs,lhs)
		)
		using is_transparent = void;

		using supremum = tc::least;
		using infimum = tc::greatest;
	};

	struct[[nodiscard]] fn_less_equal{
		template<typename Lhs, typename Rhs>
		[[nodiscard]] TC_DEBUGINLINE constexpr auto operator()(Lhs const& lhs, Rhs const& rhs) const& return_decltype_noexcept(
			!tc::less(rhs,lhs)
		)
		using is_transparent = void;
	};
}

using no_adl::fn_not_equal_to;
using no_adl::fn_less;
using no_adl::fn_greater_equal;
using no_adl::fn_greater;
using no_adl::fn_less_equal;

} // namespace tc
