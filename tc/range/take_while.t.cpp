// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "../base/assert_defs.h"
#include "../unittest.h"
#include "take_while.h"
#include "make_range.h"
#include "../algorithm/filter_inplace.h"
#include "../algorithm/append.h"

TC_STATIC_UNIT_TEST_DEFINE(GeneratorRangeTakeWhile) {
	auto GeneratorRange = tc::generator_range_output<int>([](auto const& sink) noexcept -> tc::break_or_continue {
		tc_return_if_break(tc::yield(sink, 1))
		tc_return_if_break(tc::yield(sink, 2))
		_ASSERTFALSE;
		tc_return_if_break(tc::yield(sink, 3))
		return tc::continue_;
	});

	static_assert(std::same_as<int, tc::range_value_t<decltype(tc::take_while(GeneratorRange))>>);

	tc::for_each(
		tc::take_while(
			GeneratorRange,
			[](auto const n) noexcept {
				return n<2;
			}
		),
		[](auto const n) noexcept {
			_ASSERTEQUAL(n, 1);
			return tc::constant<tc::continue_>();
		}
	);

	auto vecn = tc::make<tc::vector<int>>(tc::make_range(1,2,3,4));
	static_assert(std::same_as<
		decltype(tc::for_each(vecn,tc::noop())),
		tc::constant<tc::continue_>
	>);

	auto rng = tc::take_while(vecn,[](auto const n) noexcept { return n<3; });
	static_assert(std::same_as<tc::vector<int>&, decltype(rng.base_range())>);

	tc::for_each(rng, [](auto const n) noexcept {
		_ASSERT(1==n || 2==n);
	});

	auto itBegin = tc::begin(rng);
	auto const itEnd = tc::end(rng);
	_ASSERT(itBegin != itEnd);
	_ASSERTEQUAL(*itBegin, 1);
	++itBegin;
	_ASSERT(itBegin != itEnd);
	_ASSERTEQUAL(*itBegin, 2);
	++itBegin;
	_ASSERT(itBegin == itEnd);
}
