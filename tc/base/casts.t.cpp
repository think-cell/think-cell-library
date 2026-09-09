// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "assert_defs.h"
#include "casts.h"
#include "compare_fwd.h"
#include "../unittest.h"

#include <utility>

namespace {
	[[maybe_unused]] void static_tests_as_const() {
		int value;
		tc::temporary<int, 0> tmp(value);

		static_assert(std::same_as<decltype(tc::as_const(value)), int const&>);
		static_assert(std::same_as<decltype(tc::as_const(tmp)), int const&>);
		static_assert(std::same_as<decltype(tc::as_const(0)), int&&>);
		static_assert(std::same_as<decltype(tc::as_const(tc::temporary<int, 0>(0))), tc::temporary<int, 0>&&>);
	}
}

namespace {
	struct base{};
	struct derived final : base{};
}

TC_UNIT_TEST_DEFINE(DerivedCastTests) {
	base b;
	derived& d = tc::derived_cast<derived>(b);
	_ASSERTEQUAL(std::addressof(b), std::addressof(d));

	derived&& drref = tc::derived_cast<derived>(tc_move_if_owned(b));
	_ASSERTEQUAL(std::addressof(b), std::addressof(drref));
}

TC_STATIC_UNIT_TEST_DEFINE(underlying_weak_ordering) {
	_ASSERTEQUAL(tc::to_underlying(std::weak_ordering::less), -1);
	_ASSERTEQUAL(tc::to_underlying(std::weak_ordering::equivalent), 0);
	_ASSERTEQUAL(tc::to_underlying(std::weak_ordering::greater), 1);
}
