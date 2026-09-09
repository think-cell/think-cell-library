// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "for_each.h"
#include "size.h"
#include "find.h"
#include "element.h"
#include "../base/assert_defs.h"
#include "../base/noncopyable.h"
#include "../base/as_lvalue.h"
#include "../base/modified.h"
#include "../base/change.h"

#include <functional>
#include <unordered_set>
#include <unordered_map>

namespace tc{
	//-------------------------------------------------------------------------------------------------------------------------
	// equal - check whether two ranges are equal - overloaded for combinations of generator and iterator based ranges

	namespace equal_impl {
		namespace no_adl {
			template<typename It, typename ItEnd, typename Pred>
			struct is_equal_elem /*final*/ {
				template<typename Elem> requires requires(Pred& pred, It& it, Elem const& elem) { tc_invoke(pred, tc::as_const(*it), elem); }
				constexpr break_or_continue operator()(Elem const& elem) const& noexcept {
					if (m_it == m_itEnd || !tc::make<bool>(tc_invoke(m_pred, tc::as_const(*m_it), elem))) { return tc::break_; }
					++m_it;
					return tc::continue_;
				}

				It& m_it;
				TC_NO_UNIQUE_ADDRESS ItEnd m_itEnd;
				TC_NO_UNIQUE_ADDRESS Pred m_pred;
			};

			// TODO: this does not protect us against inputs such as transform(unordered_set)
			template<typename X> struct is_unordered_range : tc::constant<false> {};
			template<typename... X> struct is_unordered_range<std::unordered_set<X...>> : tc::constant<true> {};
			template<typename... X> struct is_unordered_range<std::unordered_map<X...>> : tc::constant<true> {};
		}

		template<typename It, typename ItEnd, typename RRng, typename Pred>
		[[nodiscard]] constexpr bool starts_with(It& it, ItEnd&& itEnd, RRng&& rrng, Pred&& pred) code_return_MAYTHROW(
			static_assert(!no_adl::is_unordered_range<std::remove_cvref_t<RRng>>::value),
			tc::continue_ == tc::for_each(tc_move_if_owned(rrng), no_adl::is_equal_elem<It, tc::decay_t<ItEnd>, tc::decay_t<Pred>>{
				it, tc_move_if_owned(itEnd), tc_move_if_owned(pred)
			})
		)
	}

	template<typename RangeReturn, typename LRng, typename RRng, typename Pred>
	[[nodiscard]] constexpr decltype(auto) starts_with(LRng&& lrng, RRng const& rrng, Pred&& pred) noexcept {
		static_assert(!equal_impl::no_adl::is_unordered_range<tc::decay_t<LRng>>::value);
		auto itlrng = tc::begin(lrng);
		return equal_impl::starts_with(itlrng, tc::end(lrng), rrng, tc_move_if_owned(pred))
			? RangeReturn::pack_border(itlrng, tc_move_if_owned(lrng))
			: RangeReturn::pack_no_border(tc_move_if_owned(lrng));
	}

	template<typename RangeReturn, typename LRng, typename RRng>
	[[nodiscard]] TC_DEBUGINLINE constexpr decltype(auto) starts_with(LRng&& lrng, RRng const& rrng) noexcept {
		return starts_with<RangeReturn>(tc_move_if_owned(lrng), rrng, tc::fn_equal_to_or_parse_match());
	}

	template<typename LTuple, typename RTuple>
	consteval bool use_tuple_equals() noexcept {
		return tc::tuple_range<LTuple> && tc::tuple_range<RTuple> && tc::prefers_for_each<LTuple> && tc::prefers_for_each<RTuple>;
	}

	template<typename LRng, typename RRng, typename Pred>
	[[nodiscard]] constexpr bool equal(LRng&& lrng, RRng&& rrng, Pred&& pred) MAYTHROW
		requires (!tc::use_tuple_equals<LRng, RRng>() && 0 == tc::select_generator_index<RRng, LRng>())
			&& requires { equal_impl::starts_with(tc::as_lvalue(tc::begin(tc::as_const(lrng))), tc::as_const(tc::as_lvalue(tc::end(tc::as_const(lrng)))), tc_move_if_owned(rrng), tc_move_if_owned(pred)); }
	{
		if constexpr (!requires { requires tc::constexpr_size<RRng>() < 2; }) {
			static_assert(!equal_impl::no_adl::is_unordered_range<tc::decay_t<LRng>>::value);
		}
		static auto constexpr bHasSize = tc::has_size<decltype(tc::as_const(lrng))> && tc::has_size<RRng>;
		if constexpr(bHasSize) {
			if(tc::size(tc::as_const(lrng))!=tc::size(rrng)) return false;
		}
		auto it = tc::begin(tc::as_const(lrng));
		tc_auto_cref(itEnd, tc::end(tc::as_const(lrng)));
		return equal_impl::starts_with(it,itEnd,tc_move_if_owned(rrng),tc_move_if_owned(pred)) && (bHasSize || itEnd==it); // MAYTHROW
	}

	// forward to the symmetric case above
	template<typename LRng, typename RRng, typename Pred>
		requires (!tc::use_tuple_equals<LRng, RRng>() && 1 == tc::select_generator_index<RRng, LRng>())
	[[nodiscard]] TC_DEBUGINLINE constexpr bool equal(LRng&& lrng, RRng&& rrng, Pred&& pred) noexcept {
		return tc::equal(tc_move_if_owned(rrng), tc_move_if_owned(lrng), tc::converse_relation(tc_move_if_owned(pred)));
	}

	template<typename LTuple, typename RTuple, typename Pred> requires (tc::use_tuple_equals<LTuple, RTuple>())
	[[nodiscard]] constexpr auto equal(LTuple&& lhs, RTuple&& rhs, Pred pred) noexcept {
		if constexpr (tc::constexpr_size<LTuple>() != tc::constexpr_size<RTuple>()) {
			return std::false_type{};
		} else {
			return [&]<std::size_t ... Idx>(std::index_sequence<Idx...>) noexcept {
				return (pred(tc::at<Idx>(tc_move_if_owned(lhs)), tc::at<Idx>(tc_move_if_owned(rhs))) && ...);
			}(std::make_index_sequence<tc::constexpr_size<LTuple>()>{});
		}
	}

	// forward the non predicate version
	template<typename LRng, typename RRng>
	[[nodiscard]] TC_DEBUGINLINE constexpr bool equal(LRng&& lrng, RRng&& rrng) return_MAYTHROW(
		tc::equal(tc_move_if_owned(lrng), tc_move_if_owned(rrng), tc::fn_equal_to_or_parse_match())
	)

	TC_DEFINE_FN(tc::equal, fn_equal) // no equal to avoid ADL

	template<typename RangeReturn, typename LRng, typename RRng, typename Pred=tc::fn_equal_to_or_parse_match>
	[[nodiscard]] constexpr decltype(auto) ends_with(LRng&& lrng, RRng const& rrng, Pred pred=Pred()) noexcept {
		auto itL=tc::end(lrng);
		auto itR=tc::end(rrng);
		auto const itBeginL=tc::begin(lrng);
		auto const itBeginR=tc::begin(rrng);
		for(;;) {
			if( itR==itBeginR ) return RangeReturn::pack_border(itL, tc_move_if_owned(lrng));
			if( itL==itBeginL ) return RangeReturn::pack_no_border(tc_move_if_owned(lrng));
			--itR;
			--itL;
			if( !tc::make<bool>(pred(tc::as_const(*itL),tc::as_const(*itR))) ) return RangeReturn::pack_no_border(tc_move_if_owned(lrng));
		}
	}

	namespace value_equal_to_detail {
		template<typename T>
		concept safe_value =
			!tc::for_each_range<T> ||
			!tc::for_each_range<tc::mp_only<typename tc::is_instance<T, std::optional>::arguments>>;
	}

	template <typename Lhs, typename Rhs>
	[[nodiscard]] constexpr bool value_equal_to(Lhs const& lhs, Rhs const& rhs) noexcept {
		if constexpr( tc::for_each_range<Lhs> && tc::for_each_range<Rhs> ) {
			STATICASSERTEQUAL( TC_FWD(tc::instance<Lhs, std::optional> || std::same_as<tc::decay_t<Lhs>, std::nullopt_t>), TC_FWD(tc::instance<Rhs, std::optional> || std::same_as<tc::decay_t<Lhs>, std::nullopt_t>) );
			return tc::equal(lhs, rhs, tc::equal_to);
		} else {
			static_assert( value_equal_to_detail::safe_value<Lhs> );
			static_assert( value_equal_to_detail::safe_value<Rhs> );
			return tc::equal_to(lhs, rhs);
		}
	}
}

