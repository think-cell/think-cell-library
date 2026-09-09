// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "append.h"
#include "element.h"
#include "../range/reverse_adaptor.h"

namespace tc {
	template<typename Cont, typename T, typename Less = tc::fn_less>
	constexpr void replace_heap(Cont& cont, T&& t, Less less = Less()) noexcept {
		// Replace largest item in max-heap with t.
		// Equivalent to
		// std::ranges::pop_heap(cont, less);
		// tc::back(cont) = tc_move_if_owned(t);
		// std::ranges::push_heap(cont, less);
		auto const n = tc::size_raw(cont);
		std::remove_const_t<decltype(n)> nHole = 0;
		auto const nWithRightChildEnd = (n - 1) / 2;
		for( ;; ) {
			decltype(nHole) nGreaterChild;
			if( nHole < nWithRightChildEnd ) { // hole has right child
				nGreaterChild = tc::best(
					tc::projected(tc::converse_relation(less), [&](auto const n) noexcept -> decltype(auto) {
						return tc_at_nodebug(cont, n);
					}),
					nHole * 2 + 1,
					nHole * 2 + 2
				);
			} else if( nHole == nWithRightChildEnd && 0 == n % 2 ) { // hole has very last left child
				nGreaterChild = nHole * 2 + 1;
			} else { // hole has no children
				break;
			}
			if( less(t, tc_at_nodebug(cont, nGreaterChild)) ) {
				tc_at_nodebug(cont, nHole) = tc_move_always(tc_at_nodebug(cont, nGreaterChild));
				nHole = nGreaterChild;
			} else {
				break;
			}
		}
		tc_at_nodebug(cont, nHole) = tc_move_if_owned(t);
	}

	template<typename Rng, typename Less = tc::fn_less, typename PredKeep = tc::constexpr_function<false>>
	constexpr auto sort_streaming(Rng&& rng, Less&& less = Less(), PredKeep&& predKeep = PredKeep()) noexcept {
		// Notes:
		//  * not a stable sort algorithm 
		//  * not an inplace sort algorithm
		//  * first element is generated in O(n)
		return tc::generator_range_output<tc::range_value_t<Rng const&>&>([
			rng = tc::make_reference_or_value(tc_move_if_owned(rng)),
			// std heap algorithm using less create max heap, we need min heap. Hence, we use greater.
			greater = tc::converse_relation(tc_move_if_owned(less)),
			predKeep = tc::decay_copy(tc_move_if_owned(predKeep))
		](auto&& sink) noexcept(
			noexcept(tc::make<tc::vector>(*tc::as_const(tc::as_lvalue(tc::make_reference_or_value(std::declval<Rng>()))))) &&
			noexcept(tc::yield(sink, std::declval<tc::range_value_t<Rng const&>&>())) &&
			tc::nothrow_constructible_from<tc::range_value_t<Rng const&>, tc::range_value_t<Rng const&>&&> &&
			tc::nothrow_assignable_from<tc::range_value_t<Rng const&>&, tc::range_value_t<Rng const&>&&>
		) -> tc::common_type_t<decltype(tc::yield(sink, std::declval<tc::range_value_t<Rng const&>&>())), tc::constant<tc::continue_>> {
			auto vec = tc::make<tc::vector>(*rng);
			std::ranges::make_heap(vec, greater);
			while( auto const it = tc::front<tc::return_element_or_null>(vec) ) {
				tc_return_if_break(tc::yield(sink, *it)) // MAYTHROW
				if( tc_invoke(predKeep, *it) ) {
					tc::replace_heap(vec, tc::range_value_t<decltype(vec)>(tc_move_always(*it)), greater);
				} else {
					std::ranges::pop_heap(vec, greater);
					tc::drop_last_inplace(vec);
				}
			}
			return tc::constant<tc::continue_>();
		});
	}
}
