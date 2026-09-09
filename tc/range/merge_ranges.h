// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../algorithm/algorithm.h"
#include "../algorithm/sort_streaming.h"

namespace tc {
	namespace merge_many_detail {
		inline auto constexpr FnDropFirst = [](auto& rng) noexcept {
			tc::drop_first_inplace(rng);
			return !tc::empty(rng);
		};
	}

	template<typename RngRng, typename Less = tc::fn_less>
	constexpr auto merge_many(RngRng&& rngrng, Less&& less = Less()) noexcept {
		return tc::transform(
			tc::sort_streaming(
				tc::filter(
					tc::transform(
						tc_move_if_owned(rngrng),
						tc_fn(tc::droppable)
					),
					tc_fn(!tc::empty)
				),
				tc::projected(tc_move_if_owned(less), tc_fn(tc::front)),
				merge_many_detail::FnDropFirst
			),
			tc_fn(tc::front)
		);
	}

	template<typename RngRng, typename Less = tc::fn_less>
	constexpr auto merge_many_unique(RngRng&& rngrng, Less&& less = Less()) noexcept {
		return tc::ordered_unique(tc::merge_many(tc_move_if_owned(rngrng), less), less);
	}
}
