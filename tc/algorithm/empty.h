// think-cell public library
//
// Copyright (C) think-cell Software GmbH

// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../base/trivial_functors.h"
#include "../container/container_traits.h"
#include "for_each.h"
#include "size.h"

namespace tc {
	namespace empty_internal {
		// MSVC workaround: move lambdas out of fn_empty to shorten symbol names
		inline auto constexpr fn_empty_via_constexpr_size = [](auto&& rng) noexcept { return tc::constant<0==constexpr_size<decltype(rng)>()>(); };
		inline auto constexpr fn_empty_via_mem_fn_empty = [](auto&& rng) return_MAYTHROW(tc_move_if_owned(rng).empty());
		inline auto constexpr fn_empty_via_iterator = [](auto&& rng) return_MAYTHROW(tc::at_end_index(rng, tc::begin_index(rng)));
		inline auto constexpr fn_empty_via_size = [](auto&& rng) return_MAYTHROW(0==tc::size_raw(tc_move_if_owned(rng))); // tc::size on files may throw;
		inline auto constexpr fn_empty_via_for_each = [](auto&& rng) return_MAYTHROW(tc::continue_==tc::for_each(tc_move_if_owned(rng), tc::constexpr_function<tc::constant<tc::break_>{}>()));

		template<typename Rng>
		consteval auto fn_empty() noexcept {
			if constexpr(has_constexpr_size<Rng>) {
				return fn_empty_via_constexpr_size;
			} else if constexpr(tc::has_mem_fn_empty<Rng>) {
				return fn_empty_via_mem_fn_empty;
			} else if constexpr(tc::range_with_iterators<Rng>) {
				return fn_empty_via_iterator;
			} else if constexpr(tc::has_size<Rng>) {
				return fn_empty_via_size;
			} else {
				return fn_empty_via_for_each;
			}
		}
	}

	template<typename Rng>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto empty(Rng&& rng) return_MAYTHROW(
		empty_internal::fn_empty<Rng>()(tc_move_if_owned(rng))
	)
}
