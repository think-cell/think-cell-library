// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "simple_deque.h"
#include "../unittest.h"

TC_UNIT_TEST_DEFINE(simple_deque) {
	auto deqn = tc::make<tc::simple_deque>(tc::iota(0, 7));
	_ASSERT(tc::equal(deqn, tc::iota(0, 7)));

	tc::drop_first_inplace(deqn, 3);
	_ASSERT(tc::equal(deqn, tc::iota(3, 7)));

	tc::append(deqn, tc::iota(7, 9));
	_ASSERT(tc::equal(deqn, tc::iota(3, 9)));

	tc::take_first_inplace(deqn, 2);
	_ASSERT(tc::equal(deqn, tc::iota(3, 5)));

	tc::append(deqn, tc::iota(5, 23));
	_ASSERT(tc::equal(deqn, tc::iota(3, 23)));

	tc::drop_first_inplace(deqn, 3);
	_ASSERT(tc::equal(deqn, tc::iota(6, 23)));

	deqn.emplace_front(5);
	_ASSERT(tc::equal(deqn, tc::iota(5, 23)));

	tc::append(deqn, tc::iota(23, 25));
	_ASSERT(tc::equal(deqn, tc::iota(5, 25)));

	tc::for_each(tc::reverse(tc::iota(-42, 5)), [&](auto const n) noexcept {
		deqn.emplace_front(n);
	});
	_ASSERT(tc::equal(deqn, tc::iota(-42, 25)));
}
