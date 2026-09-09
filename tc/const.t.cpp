// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "base/assert_defs.h"
#include "unittest.h"
#include "container/container.h" // tc::vector
#include "range/filter_adaptor.h"
#include "range/transform_adaptor.h"
#include "algorithm/append.h"

namespace {
	static_assert(!tc::range_with_iterators<int>, "has..._iterator reports that int has an iterator");
	static_assert(tc::range_with_iterators<tc::vector<int>>, "has..._iterator reports that vector has no iterator");

TC_UNIT_TEST_DEFINE( const_range ) {

	tc::vector<int> original {1,2,3,4,5,6,7,8};
	tc::vector<int> modified {2,3,4,5,6,7,8,9};

	tc::vector<int> v = original;

	auto& mutable_range = v; TC_TEST_RANGE_LENGTH(mutable_range, 8);

	TC_TEST_RANGE_EQUAL(original, mutable_range);
	TC_TEST_RANGE_NOT_EQUAL(modified, mutable_range);
	tc::for_each(mutable_range, [](int& i) noexcept { i += 1; });
	TC_TEST_RANGE_EQUAL(modified, mutable_range);
	TC_TEST_RANGE_NOT_EQUAL(original, mutable_range);

	v = original;
	auto const& const_range = v; TC_TEST_RANGE_LENGTH(const_range, 8);

	TC_TEST_RANGE_EQUAL(original, const_range);
	TC_TEST_RANGE_NOT_EQUAL(modified, const_range);
	//tc::for_each(const_range, [](int& i) noexcept { i += 1; });        // breaks with a horrible error msg. Todo: see if we can make a better msg.
	//tc::for_each(const_range, [](int const i) noexcept { i += 1; });  // breaks with clear msg as it should.
	tc::for_each(const_range, [](int const&) noexcept { });
	TC_TEST_RANGE_EQUAL(original, const_range);
	TC_TEST_RANGE_NOT_EQUAL(modified, const_range);
}

TC_UNIT_TEST_DEFINE( filter_const_filter_test ) {

	tc_auto_cref(v, tc::make<tc::vector>(tc::iota(1, 10)));

	auto fr = tc::filter(v, [](int const i) noexcept { return i % 2 == 0; });

	tc::discard( tc::filter(tc::as_const(fr), [](int const i) noexcept { return i % 2 == 0; }) );
	tc::discard( tc::filter(fr, [](int const i) noexcept { return i % 2 == 0; }) );
}

TC_UNIT_TEST_DEFINE( filter_filter_const_test ) {

	tc_auto_cref(v, tc::make<tc::vector>(tc::iota(1, 10)));

	auto frc = tc::filter(tc::as_const(v), [](int const i) noexcept { return i % 2 == 0; });

	tc::discard( tc::filter(frc, [](int const i) noexcept { return i % 2 == 0; }) );
	tc::discard( tc::filter(tc::as_const(frc), [](int const i) noexcept { return i % 2 == 0; }) );
	tc::discard( tc::filter(tc::filter(tc::as_const(v), [](int const i) noexcept { return i % 2 == 0; }), [](int const i) noexcept { return i % 2 == 0; }) );
}

TC_UNIT_TEST_DEFINE( transform_const_transform_test ) {

	tc_auto_cref(v, tc::make<tc::vector>(tc::iota(1, 10)));

	auto tr = tc::transform(v, [](int const i) noexcept { return i * 2; });

	tc::discard( tc::transform(tc::as_const(tr), [](int const i) noexcept { return i * 2; }) );
	tc::discard( tc::transform(tr, [](int const i) noexcept { return i * 2; }) );
}

TC_UNIT_TEST_DEFINE( transform_transform_const_test ) {

	tc_auto_cref(v, tc::make<tc::vector>(tc::iota(1, 10)));

	auto trc = tc::transform(tc::as_const(v), [](int const i) noexcept { return i * 2; });

	tc::discard( tc::transform(trc, [](int const i) noexcept { return i * 2; }) );
	tc::discard( tc::transform(tc::transform(tc::as_const(v), [](int const i) noexcept { return i * 2; }), [](int const i) noexcept { return i * 2; }) );

}

//-----------------------------------------------------------------------------------------------------------------------------
// mixed ranges constness tests

TC_UNIT_TEST_DEFINE( transform_const_filter_test ) {

	tc_auto_cref(v, tc::make<tc::vector>(tc::iota(1, 10)));

	auto tr = tc::filter(v, [](int const i) noexcept { return i % 2 == 0; });

	tc::discard( tc::transform(tc::as_const(tr), [](int const i) noexcept { return i * 2; }) );
	tc::discard( tc::transform(tr, [](int const i) noexcept { return i * 2; }) );
}

//-----------------------------------------------------------------------------------------------------------------------------

// Todo: more tests with more complex setups, i.e. chains of (sub)ranges with variying constness

}

