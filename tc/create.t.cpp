// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "base/assert_defs.h"
#include "unittest.h"
#include "container/container.h" // tc::vector
#include "container/string.h" // tc::string
#include "interval.h"

#include <forward_list>

namespace {

TC_UNIT_TEST_DEFINE( create_range ) {

	int arr[] = {1,2,3,4,5,6,7};
	tc::vector<int> v {1,2,3,4,5,6,7,8};
	std::forward_list<int> l {1,2,3,4,5,6,7,8,9};
	tc::vector<int> exp_sub_r {3,4,5};

	[[maybe_unused]] char const* cch = "char const*";
	char ach[] = "char*";
	[[maybe_unused]] char* mch = ach;
	[[maybe_unused]] wchar_t const* cwch = L"wchar_t const*";
	wchar_t awch[] = L"wchar_t*";
	wchar_t* mwch = awch;

	tc::string<char> str = "string";

	auto arr_r = tc::sliceable(arr); TC_TEST_RANGE_LENGTH(arr_r, 7);
	auto v_r = tc::sliceable(v); TC_TEST_RANGE_LENGTH(v_r, 8);

	auto sub_r = tc::slice_by_interval(v_r, tc::interval(2, 5)); TC_TEST_RANGE_LENGTH(sub_r, 3);
	TC_TEST_RANGE_EQUAL(exp_sub_r, sub_r);

	auto str_r = tc::sliceable(str); TC_TEST_RANGE_LENGTH(str_r, 6);

	auto wchar_ir = tc::slice_by_interval(mwch, tc::interval(0, 8)); TC_TEST_RANGE_LENGTH(wchar_ir, 8);
}

}

