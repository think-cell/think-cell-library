// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "algorithm.h"
#include "../container/container.h"
#include "../range/zip_range.h"

namespace tc {

	/////////////////////////////////
	// stable_unique_erase

	template< typename Cont, typename Less=tc::fn_less >
	constexpr void stable_unique_erase(Cont& cont, Less less_=Less()) noexcept {
		// {1} create array of values (represented by iterators) and indices
		auto vectplnit = tc::make<tc::vector>(tc::enumerate(tc::make_range_of_iterators(cont)));

		// {2} sort by underlying value and remove duplicate values
		tc::sort_accumulate_each_unique_range(
			vectplnit,
			tc::projected(less_, tc::chained(tc::fn_indirection(), tc_fn(tc::at<1>))),
			[](auto& nMin, auto& itMin, auto const n, auto const& it) noexcept {
				if(tc::assign_min(nMin, n)) { // keep first duplicate
					itMin = it;
				}
			}
		);

		// {3} re-sort by index to match original order
		tc::strictly_sort_inplace(vectplnit, tc::projected(tc::fn_less(), tc_fn(tc::at<0>)));

		// {4} keep only those values in the original range that were not removed by std::unique
		tc::range_filter<Cont> rngfilter(cont);
		tc::for_each(vectplnit, [&](tc::unused, auto const& it) noexcept {
			rngfilter.keep(it);
		});
	}
}
