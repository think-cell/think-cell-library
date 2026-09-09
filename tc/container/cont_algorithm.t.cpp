// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "../base/assert_defs.h"
#include "cont_algorithm.h"
#include "container.h"
#include "../unittest.h"
#include "../range/empty_range.h"
#include "../range/literal_range.h"

TC_STATIC_UNIT_TEST_DEFINE(assign_vec) {
	tc::vector<int> vec;

	tc::assign(vec, tc::literal_range_of<1, 2, 3, 4, 5, 6>);
	TC_TEST_RANGE_EQUAL(vec, (tc::literal_range_of<1, 2, 3, 4, 5, 6>));

	tc::assign(vec, tc::literal_range_of<1, 2, 3, 4, 5, 6>);
	TC_TEST_RANGE_EQUAL(vec, (tc::literal_range_of<1, 2, 3, 4, 5, 6>));

	tc::assign(vec, tc::literal_range_of<10, 20, 30>, tc::literal_range_of<40>);
	TC_TEST_RANGE_EQUAL(vec, (tc::literal_range_of<10, 20, 30, 40>));

	tc::assign(vec, tc::literal_range_of<10, 20, 30>, tc::literal_range_of<40>);
	TC_TEST_RANGE_EQUAL(vec, (tc::literal_range_of<10, 20, 30, 40>));

	tc::assign(vec);
	TC_TEST_RANGE_EQUAL(vec, tc::empty_range{});
}

TC_STATIC_UNIT_TEST_DEFINE(assign_slice) {
	tc::vector<int> vec = {-1, -1, 0, 0, 0, -1, -1};

	tc::range_assign(tc::slice(vec, tc::begin(vec) + 2, tc::end(vec) - 2), tc::literal_range_of<1, 2, 3>);
	TC_TEST_RANGE_EQUAL(vec, (tc::literal_range_of<-1, -1, 1, 2, 3, -1, -1>));
}

TC_STATIC_UNIT_TEST_DEFINE(assign_take_drop) {
	tc::vector<int> vec = {0, 0, 0, -1, 0, 0, 0};

	tc::range_assign(tc::begin_next<tc::return_take>(vec, 3), tc::literal_range_of<1, 2, 3>);
	tc::range_assign(tc::begin_next<tc::return_drop>(vec, 4), tc::literal_range_of<4, 5, 6>);
	TC_TEST_RANGE_EQUAL(vec, (tc::literal_range_of<1, 2, 3, -1, 4, 5, 6>));

	tc::range_assign(tc::begin_next<tc::return_take>(vec, 3), tc::begin_next<tc::return_drop>(vec, 4));
	TC_TEST_RANGE_EQUAL(vec, (tc::literal_range_of<4, 5, 6, -1, 4, 5, 6>));
}

TC_UNIT_TEST_DEFINE(partial_range_assign) {
	std::array<int, 2> an{};
	try {
		tc::range_assign(an, tc::generator_range_output<int>([](auto sink) MAYTHROW {
			VERIFYEQUAL(tc::yield(sink, 42), tc::continue_);
			throw 0;
		}));
		_ASSERTFALSE;
	} catch(int) {
		TC_TEST_RANGE_EQUAL(an, (tc::literal_range_of<42, 0>));
	}
}

static_assert(tc::has_mem_fn_lower_bound<tc::set<int>> && !tc::has_mem_fn_hash_function<tc::set<int>>);
static_assert(tc::has_mem_fn_hash_function<tc::unordered_set<int>> && !tc::has_mem_fn_lower_bound<tc::unordered_set<int>>);

namespace {
	template<typename Cont, typename... T>
	concept has_cont_emplace_back = requires (Cont& cont, T&&... t) { tc::cont_emplace_back(cont, tc_move_if_owned(t)...); };

	static_assert(!has_cont_emplace_back<tc::unordered_set<int>, int>);
	static_assert(!has_cont_emplace_back<tc::set<int>, int>);
}
