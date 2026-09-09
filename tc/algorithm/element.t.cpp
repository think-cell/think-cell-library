// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "element.h"
#include "../unittest.h"
#include "../inplace_vector.h"

static_assert(std::same_as<decltype(tc::front(std::declval<std::vector<int> const>())), int const&&>);
static_assert(std::same_as<decltype(tc::back(std::declval<tc::string<char>>())), char&&>);
static_assert(std::same_as<decltype(tc::only(std::declval<tc::inplace_vector<int, 3> const&>())), int const&>);
static_assert(std::same_as<decltype(tc::only(std::declval<tc::inplace_vector<int, 3> const&&>())), int const&&>);
static_assert(std::same_as<decltype(tc::at(std::declval<std::array<int, 3>>(), 2)), int&&>);
static_assert(std::same_as<decltype(tc::at(tc::join(std::declval<std::array<std::array<int, 3>, 3>>()), 2)), int&&>);
static_assert(std::same_as<decltype(tc::reverse_at(tc::concat(std::declval<std::vector<int>>(), std::declval<tc::inplace_vector<int, 3>&>()), 1)), int const&&>);
static_assert(std::same_as<decltype(tc::at(std::declval<decltype(tc::join(std::declval<std::array<std::array<int, 3>, 3>>())) const&&>(), 2)), int const&&>);

namespace {
	TC_STATIC_UNIT_TEST_DEFINE(front) {
		_ASSERTEQUAL(tc::front<tc::return_value>(tc::single(1)), 1);
		_ASSERTEQUAL(*tc::front<tc::return_element>(tc::single(1)), 1);
		_ASSERTEQUAL(tc::front<tc::return_value_or_none>(tc::make_empty_range<int>()), std::nullopt);
	}
}
