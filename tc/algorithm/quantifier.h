// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "any_accu.h"
#include "compare.h"
#include "../range/range_return.h"
#include "../range/transform_adaptor.h"
#include "../variant.h"
#include <utility>

/////////////////////////////////////////////
// std::all/any/none_of on ranges

namespace tc {

template< typename Rng, typename Pred = std::identity >
[[nodiscard]] constexpr bool any_of(Rng&& rng, Pred&& pred = Pred()) return_MAYTHROW(
	tc::find_first_if<tc::return_bool>(tc_move_if_owned(rng), tc_move_if_owned(pred))
)

template< typename Rng, typename Pred = std::identity >
[[nodiscard]] constexpr bool all_of(Rng&& rng, Pred&& pred = Pred()) return_MAYTHROW(
	!tc::any_of(tc_move_if_owned(rng), tc::not_fn(tc_move_if_owned(pred)))
)

namespace no_adl {
	struct [[nodiscard]] all_any_result final {
		bool all = true;
		bool any = false;

		constexpr void include(bool const b) & noexcept {
			tc_inplace(all) && b;
			tc_inplace(any) || b;
		}
	};

	struct all_any_of_sink final {
		all_any_result& m_allany;

		constexpr tc::break_or_continue operator()(tc::bool_context const b) const& noexcept {
			m_allany.include(b);
			return tc::continue_if(m_allany.all || !m_allany.any);
		}
	};
}
using no_adl::all_any_result;

[[nodiscard]] constexpr tc::all_any_result all_any_of(auto const& rng) MAYTHROW {
	tc::all_any_result allany;
	tc::for_each(rng, no_adl::all_any_of_sink(allany));
	return allany;
}

[[nodiscard]] constexpr auto all_any_of(auto const& rng, auto&& pred) return_MAYTHROW(
	all_any_of( tc::transform(rng,tc_move_if_owned(pred)) )
)

[[nodiscard]] inline bool eager_or(std::initializer_list<tc::bool_context> ab) return_MAYTHROW(
	// use initializer list instead of variadic template: initializer list guarantees evaluation in order of appearance
	tc::any_of(ab)
)

[[nodiscard]] inline bool eager_and(std::initializer_list<tc::bool_context> ab) return_MAYTHROW(
	// use initializer list instead of variadic template: initializer list guarantees evaluation in order of appearance
	tc::all_of(ab)
)

template< typename Rng, typename Pred >
[[nodiscard]] bool eager_any_of(Rng&& rng, Pred&& pred) MAYTHROW {
	tc::any_accu any;
	tc::for_each(tc::transform(rng, tc_move_if_owned(pred)), std::ref(any));
	return any;
}

template< typename Rng, typename Pred >
[[nodiscard]] bool eager_all_of(Rng&& rng, Pred&& pred) return_MAYTHROW(
	!tc::eager_any_of(tc_move_if_owned(rng), tc::not_fn(tc_move_if_owned(pred)))
)

// all_same_element
namespace all_same_result {
	struct empty_t final {};
	struct not_same_t final {};

	template<typename T=void>
	struct never_empty /*final*/ {
		constexpr T operator()(empty_t) const& noexcept { _ASSERTFALSE; return tc::construct_default_or_terminate<T>(); }
	};
}

namespace no_adl {
	template<typename T, typename Equal=tc::decay_t<decltype(tc::equal_to)>>
	struct [[nodiscard]] accumulator_all_same final {
		static_assert(tc::decayed<Equal>);

		using result_type = std::variant<all_same_result::empty_t, T, all_same_result::not_same_t>;

		constexpr accumulator_all_same() noexcept = default;
		TC_DEBUGINLINE constexpr accumulator_all_same(tc::aggregate_tag_t, auto&& equal) noexcept
			: m_equal(tc_move_if_owned(equal))
		{
			// https://developercommunity.visualstudio.com/t/post/11167621
			TC_IF_MSVC_WORKAROUND(if consteval { tc::emplace<all_same_result::empty_t>(m_result); });
		}

		template<typename U>
		constexpr auto operator()(U&& u) & noexcept(
			noexcept(tc::emplace<T>(m_result, std::declval<std::conditional_t<
				std::same_as<accumulator_all_same, tc::decay_t<U>>,
				tc::apply_cvref_t<T, U>,
				U
			>>()))
		) {
			if constexpr( std::same_as<accumulator_all_same, tc::decay_t<U>> ) {
				return tc::fn_visit(
					[&](all_same_result::empty_t) noexcept {
						return tc::continue_if(!std::holds_alternative<all_same_result::not_same_t>(m_result));
					},
					[&](auto&& t) return_MAYTHROW(
						operator()(tc_move_if_owned(t)) // MAYTHROW
					),
					[&](all_same_result::not_same_t) noexcept {
						tc::emplace<all_same_result::not_same_t>(m_result);
						return tc::break_;
					}
				)(tc_move_if_owned(u).m_result_());
			} else {
				return tc::fn_visit(
					[&](all_same_result::empty_t) return_MAYTHROW(
						tc::discard(tc::emplace<T>(m_result, tc_move_if_owned(u))) /*MAYTHROW*/, tc::continue_
					),
					[&](T const& t) noexcept {
						if(m_equal(t, tc::as_const(u))) {
							return tc::continue_;
						} else {
							tc::emplace<all_same_result::not_same_t>(m_result);
							return tc::break_;
						}
					},
					[](all_same_result::not_same_t) noexcept {
						return tc::break_;
					}
				)(m_result);
			}
		}

	private:
		TC_PRIVATE_MEMBER_PUBLIC_ACCESSOR(result_type, m_result)
		Equal m_equal;
	};

	struct return_all_same_result;
}
using no_adl::accumulator_all_same;
using no_adl::return_all_same_result;

namespace all_same_detail::no_adl {
	// TODO: make tc::overload produce shorter symbol name
	template<typename RangeReturn, typename Rng>
	struct FnVisitor /*not final*/ { // MSVC workaround: not a lambda for shorter symbol names
		template<typename T>
		TC_DEBUGINLINE constexpr decltype(auto) operator()(T&& t) const& noexcept {
			return RangeReturn::template pack_element<Rng>(tc_move_if_owned(t));
		}
		TC_DEBUGINLINE constexpr decltype(auto) operator()(tc::all_same_result::empty_t) const& noexcept {
			return RangeReturn::template pack_no_element<Rng>();
		}
		TC_DEBUGINLINE constexpr decltype(auto) operator()(tc::all_same_result::not_same_t) const& noexcept {
			return RangeReturn::template pack_no_element<Rng>();
		}
	};
}

template<typename RangeReturn, typename Rng, typename Equal = decltype(tc::equal_to)>
[[nodiscard]] constexpr auto all_same_element(Rng&& rng, Equal&& equal = {}) noexcept(noexcept(tc::for_each(tc_move_if_owned(rng), std::ref(std::declval<accumulator_all_same<tc::range_value_t<Rng>, tc::decay_t<Equal>>&>())))) {
	if constexpr (std::same_as<RangeReturn, tc::return_all_same_result>) {
		accumulator_all_same<tc::range_value_t<Rng>, tc::decay_t<Equal>> accu(tc::aggregate_tag, tc_move_if_owned(equal));
		tc::for_each(tc_move_if_owned(rng), std::ref(accu));
		return accu.m_result_();
	} else {
		// TODO: For RangeReturn return_value, without TC_CHECKS, the algorithm should not loop but compute the result in O(1) time.
		return tc::fn_visit(all_same_detail::no_adl::FnVisitor<RangeReturn, Rng>{})(tc::all_same_element<tc::return_all_same_result>(tc_move_if_owned(rng), tc_move_if_owned(equal)) /*MAYTHROW*/);
	}
}

template< typename Rng, typename Equal = tc::decay_t<decltype(tc::equal_to)>>
[[nodiscard]] constexpr bool all_same(Rng&& rng, Equal equal = {}) noexcept {
	if constexpr(requires { requires tc::constexpr_size<Rng>() <= 1; }) {
		return true;
	} else if constexpr(tc::range_with_iterators<Rng>) {
		auto const itBegin = tc::begin(rng);
		auto const itEnd = tc::end(rng);
		if(itBegin != itEnd) {
			auto it = tc::next(itBegin);
			if(it != itEnd) {
				tc_auto_cref(front, *itBegin);
				do {
					if(!equal(front, *it)) return false;
				} while(++it != itEnd);
			}
		}
		return true;
	} else {
		return !std::holds_alternative<tc::all_same_result::not_same_t>(
			tc::all_same_element<tc::return_all_same_result>(tc_move_if_owned(rng), tc_move(equal))
		);
	}
}
}
