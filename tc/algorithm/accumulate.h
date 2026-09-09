// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "for_each.h"
#include "../optional.h"

namespace tc {
	namespace no_adl {
		template<typename T, typename AccuOp>
		struct accumulator /*not final*/ { // MSVC workaround: not a lambda for shorter symbol names
			T& m_t;
			TC_NO_UNIQUE_ADDRESS AccuOp m_accuop;
			template<typename S>
			TC_DEBUGINLINE constexpr auto operator()(S&& s) const& return_MAYTHROW(
				tc::continue_if_not_break(m_accuop, m_t, tc_move_if_owned(s))
			)
		};
	}

	template<typename Rng, typename T, typename AccuOp>
	[[nodiscard]] constexpr T accumulate(Rng&& rng, T t, AccuOp&& accuop) return_MAYTHROW(
		tc::for_each(tc_move_if_owned(rng), no_adl::accumulator{t, tc_move_if_owned(accuop)}),
		tc_move(t) // no automatic move when returning comma operator
	)

	namespace no_adl {
		template<typename TOptional, typename AccuOp, typename FnBreakOrContinue = tc::constexpr_function<tc::constant<tc::continue_>{}>>
		struct accumulator_with_front /*not final*/ { // MSVC workaround: not a lambda for shorter symbol names
			TOptional& m_ot;
			TC_NO_UNIQUE_ADDRESS AccuOp m_accuop;
			TC_NO_UNIQUE_ADDRESS FnBreakOrContinue m_fnbreakorcontinue;

			template<typename S>
			TC_DEBUGINLINE constexpr auto operator()(S&& s) const& noexcept(
				noexcept(tc_invoke(m_accuop, *m_ot, tc_move_if_owned(s))) &&
				noexcept(m_fnbreakorcontinue(*m_ot))
			) {
				tc_return_break_or_continue(
					(tc_conditional_prvalue_as_val(
						m_ot,
						tc::continue_if_not_break(m_accuop, *m_ot, tc_move_if_owned(s)),
						(tc::discard(tc::optional_emplace(m_ot, tc_move_if_owned(s))), tc::constant<tc::continue_>()) // tc::discard to avoid calling overloaded operator,
					))
					(m_fnbreakorcontinue(*m_ot))
				);
			}
		};
	}
	using no_adl::accumulator_with_front;

	template<typename RangeReturn = tc::return_value, typename Rng, typename AccuOp, typename FnBreakOrContinue = tc::constexpr_function<tc::constant<tc::continue_>{}>>
	[[nodiscard]] constexpr auto accumulate_with_front(Rng&& rng, AccuOp&& accuop, FnBreakOrContinue&& predContinue = {}) noexcept(
		noexcept(tc::for_each(tc_move_if_owned(rng), tc::accumulator_with_front{std::declval<std::optional<tc::range_value_t<Rng>>&>(), tc_move_if_owned(accuop), tc_move_if_owned(predContinue)}))
	) {
		std::optional<tc::range_value_t<Rng>> ot;
		tc::for_each(tc_move_if_owned(rng), tc::accumulator_with_front{ot, tc_move_if_owned(accuop), tc_move_if_owned(predContinue)});
		if constexpr(std::same_as<RangeReturn, tc::return_value_or_none>) {
			return ot;
		} else if(ot) {
			return RangeReturn::template pack_element<Rng>(*tc_move(ot));
		} else {
			return RangeReturn::template pack_no_element<Rng>();
		}
	}
}
