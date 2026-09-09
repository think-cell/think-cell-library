// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "../base/assert_defs.h"
#include "../container/container.h" // tc::vector
#include "../unittest.h"
#include "../interval.h"
#include "partition_range.h"

TC_STATIC_UNIT_TEST_DEFINE( range_in_interval ) {
	tc::vector const v{1,2,3,4,5,6,7};

	_ASSERT(tc::equal(tc::range_in_interval(v, tc::interval(3,6)), tc::slice_by_interval(v, tc::interval(2,5))));
	_ASSERT(tc::equal(tc::range_in_interval_inclusive(v, tc::interval(3,6)), tc::slice_by_interval(v, tc::interval(2,6))));
	_ASSERT(tc::equal(tc::range_in_interval_exclusive(v, tc::interval(3,6)), tc::slice_by_interval(v, tc::interval(3,5))));

	_ASSERT(tc::equal(tc::range_in_interval(v, tc::interval(0,3)), tc::slice_by_interval(v, tc::interval(0,2))));
	_ASSERT(tc::equal(tc::range_in_interval_inclusive(v, tc::interval(0,3)), tc::slice_by_interval(v, tc::interval(0,3))));
	_ASSERT(tc::equal(tc::range_in_interval_exclusive(v, tc::interval(0,3)), tc::slice_by_interval(v, tc::interval(0,2))));

	_ASSERT(tc::equal(tc::range_in_interval(v, tc::interval(5,9)), tc::slice_by_interval(v, tc::interval(4,7))));
	_ASSERT(tc::equal(tc::range_in_interval_inclusive(v, tc::interval(5,9)), tc::slice_by_interval(v, tc::interval(4,7))));
	_ASSERT(tc::equal(tc::range_in_interval_exclusive(v, tc::interval(5,9)), tc::slice_by_interval(v, tc::interval(5,7))));
}
