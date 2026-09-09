// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/conditional.h"
#include "../base/change.h"

namespace tc {
	namespace no_adl {
		template<typename Better>
		struct better_type {
			template<typename ... T>
			using fn = tc::common_reference_t<T...>;
		};

		template<>
		struct better_type<tc::fn_less> {
			template<typename ... T>
			using fn = std::conditional_t<tc::actual_unsigned_integer<tc::common_reference_t<T...>>,
				// The common reference is an unsigned integer (which also means that the T... are different, otherwise, it would have been a reference).
				// Return the *smallest* integer type instead of the *biggest* one (which is what tc::common_reference_t does).
				boost::mp11::mp_min_element<boost::mp11::mp_list<tc::decay_t<T>...>, mp_sizeof_less>,
				// Otherwise, keep it as the common reference.
				tc::common_reference_t<T...>
			>;
		};
	}
	template<typename Better, typename ... T>
	using better_type_t = typename no_adl::better_type<std::remove_cvref_t<Better>>::template fn<T...>;

	namespace no_adl {	
		template<typename Better>
		struct TC_EMPTY_BASES fn_best : private std::remove_cvref_t<Better> {
			constexpr fn_best() noexcept = default;
			template<typename BetterRef>
			TC_DEBUGINLINE constexpr fn_best(BetterRef&& better) noexcept : std::remove_cvref_t<Better>(tc_move_if_owned(better))
			{}

			template<typename T>
			[[nodiscard]] TC_DEBUGINLINE constexpr decltype(auto) operator()(T&& t) const& noexcept {
				return tc_move_if_owned(t);
			}
			
			template<typename T0, typename T1, typename... Args>
			[[nodiscard]] constexpr decltype(auto) operator()(T0&& t0, T1&& t1, Args&&... args) const& noexcept {
				// analogous to std::min/std::max: if equivalent, return the first parameter
				auto b = tc_invoke(static_cast<std::remove_cvref_t<Better> const&>(*this), tc::as_const(t1), tc::as_const(t0));
				if constexpr (std::same_as<tc::constant<true>, decltype(b)>) {
					// t1 is better
					return operator()(tc_move_if_owned(t1), tc_move_if_owned(args)...);
				} else if constexpr (std::same_as<tc::constant<false>, decltype(b)>) {
					// t0 is better or equal
					return operator()(tc_move_if_owned(t0), tc_move_if_owned(args)...);
				} else {
					static_assert(std::same_as<decltype(b), bool>);
					using type = better_type_t<Better,
						decltype(operator()(tc_move_if_owned(t0), tc_move_if_owned(args)...)), decltype(operator()(tc_move_if_owned(t1), tc_move_if_owned(args)...))
					>;
					// MSVC gives argument conversion warnings here due to potential loss of data when `type` is a smaller integer type.
					// This is fine, however, as we are returning the smaller value.
					// The static_cast ought to prevent those warnings, but it doesn't for some reason (and the location of the warning is the argument to the recursive operator()?!).
					TC_IF_MSVC_WORKAROUND(tc_disable_warnings_begin(
						((MSVC)(4244)) // 'argument' conversion from 'type1' to 'type2', possible loss of data
						((MSVC)(4267)) // 'argument' : conversion from 'size_t' to 'type', possible loss of data
					))
					return b
						? static_cast<type>(/*t1 is better*/operator()(tc_move_if_owned(t1), tc_move_if_owned(args)...))
						: static_cast<type>(/*t0 is better or equal*/operator()(tc_move_if_owned(t0), tc_move_if_owned(args)...));
					TC_IF_MSVC_WORKAROUND(tc_disable_warnings_end)
				}
			}
		};
	}
	using no_adl::fn_best;
	using fn_min = fn_best<tc::fn_less>;
	using fn_max = fn_best<tc::fn_greater>;

	template <typename Better, typename ... Args>
	[[nodiscard]] constexpr auto best(Better&& better, Args&&... args) return_decltype_allow_xvalue_noexcept(
		fn_best<std::remove_cvref_t<Better>>(tc_move_if_owned(better))(tc_move_if_owned(args)...)
	)

	template <typename ... Args>
	[[nodiscard]] constexpr auto min(Args&&... args) return_decltype_allow_xvalue_noexcept(
		best(tc::fn_less(), tc_move_if_owned(args)...)
	)

	template <typename ... Args>
	[[nodiscard]] constexpr auto max(Args&&... args) return_decltype_allow_xvalue_noexcept(
		best(tc::fn_greater(), tc_move_if_owned(args)...)
	)
}

