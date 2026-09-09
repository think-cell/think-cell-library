// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt


#include "base/assert_defs.h"
#include "unittest.h"
#include "tuple.h"

static_assert(tc::makeable_from<tc::tuple<std::uint16_t>, std::uint64_t>);
static_assert(tc::makeable_from<tc::tuple<std::uint16_t, std::uint32_t>, std::uint64_t, std::uint64_t>);
static_assert(!tc::makeable_from<tc::tuple<std::uint16_t, std::uint32_t>, std::uint64_t>);
static_assert(!tc::makeable_from<tc::tuple<std::uint16_t, std::uint32_t>, std::uint16_t>);
static_assert(!tc::makeable_from<tc::tuple<std::uint16_t, std::uint32_t>>);
static_assert(tc::makeable_from<tc::tuple<int, std::bitset<10>>, int, std::bitset<10>>);


static_assert(tc::make<tc::tuple<std::uint8_t, std::uint16_t, std::uint32_t>>(tc::fill_tag, 42) == tc::tie(42u,42u,42u));
static_assert(
	tc::make<tc::tuple<
		tc::tuple<int>,
		tc::tuple<std::uint8_t, std::uint16_t>,
		tc::tuple<double, std::uint32_t, std::uint64_t>
	>>(tc::fill_tag, tc::tie(tc::fill_tag, 42))
		==
	tc::tie(
		tc::tie(42),
		tc::tie(42u,42u),
		tc::tie(42.0,42u,42u)
	)
);
