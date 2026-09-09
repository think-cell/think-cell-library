// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "../base/assert_defs.h"

#include "stride.h"

#include "../unittest.h"

TC_STATIC_UNIT_TEST_DEFINE(stride) {
	auto const rngn = tc::iota(0, 10);
	TC_TEST_RANGE_EQUAL(tc::stride(rngn, 1), tc::iota(0, 10));
	TC_TEST_RANGE_EQUAL(tc::stride(rngn, 2), tc::transform(tc::iota(0, 5), [](auto const n) noexcept { return 2 * n; }));
	TC_TEST_RANGE_EQUAL(tc::stride(rngn, 9), tc::transform(tc::iota(0, 2), [](auto const n) noexcept { return 9 * n; }));
	TC_TEST_RANGE_EQUAL(tc::stride(rngn, 10), tc::single(0));
	TC_TEST_RANGE_EQUAL(tc::stride(rngn, 11), tc::single(0));
	TC_TEST_RANGE_EQUAL(tc::stride(rngn, 20), tc::single(0));
	TC_TEST_RANGE_EQUAL(tc::stride(rngn, 100), tc::single(0));
}
