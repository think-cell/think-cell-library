// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "assert_defs.h"
#include "integer.h"
#include "large_integer.h"
#include "compare_fwd.h"
#include "../interval.h"
#include "../unittest.h"

TC_STATIC_UNIT_TEST_DEFINE(log10floor) {
	tc::for_each(boost::mp11::mp_list<
		std::int8_t,
		std::int16_t,
		std::int32_t,
		std::int64_t,
		std::uint8_t,
		std::uint16_t,
		std::uint32_t,
		std::uint64_t
	>(), []<typename Integer>(std::type_identity<Integer>) noexcept {
		_ASSERTEQUAL(tc::log10floor(tc::make<Integer>(1)), 0);
		for (int n = 1; n < std::numeric_limits<Integer>::digits10; ++n) {
			auto const c_n10ToN = tc::make<Integer>(tc::pow(tc::make<Integer>(10), n));
			_ASSERTEQUAL(tc::log10floor(c_n10ToN), n);
			tc::for_each(tc::iota(1, 10), [&](auto const nOffset) noexcept {
				_ASSERTEQUAL(tc::log10floor(tc::make<Integer>(c_n10ToN - nOffset)), n - 1);
				_ASSERTEQUAL(tc::log10floor(tc::make<Integer>(c_n10ToN + nOffset)), n);
			});
		}
		_ASSERTEQUAL(tc::log10floor(tc::all_values_interval<Integer>[tc::hi]), std::numeric_limits<Integer>::digits10);
	});
}

static_assert(std::same_as<tc::uint_least_t<32>, std::uint32_t>);

static_assert(tc::actual_integer_like<tc::int_least_t<128>>);
static_assert(tc::actual_integer_like<tc::uint_least_t<128>>);

static_assert(!tc::is_signed<bool>::value);
static_assert(tc::is_signed<tc::int_least_t<128>>::value);
static_assert(!tc::is_signed<tc::uint_least_t<128>>::value);
//static_assert(!tc::is_signed<void>::value); // static_assert in tc::is_signed should fire

static_assert(std::same_as<tc::make_signed_t<unsigned char>, std::make_signed_t<unsigned char>>);
static_assert(std::same_as<tc::make_unsigned_t<signed char>, std::make_unsigned_t<signed char>>);
static_assert(std::same_as<tc::make_signed_t<unsigned short>, std::make_signed_t<unsigned short>>);
static_assert(std::same_as<tc::make_unsigned_t<int>, std::make_unsigned_t<int>>);
static_assert(std::same_as<tc::make_signed_t<tc::int_least_t<128>>, tc::int_least_t<128>>);
static_assert(std::same_as<tc::make_unsigned_t<tc::int_least_t<128>>, tc::uint_least_t<128>>);
static_assert(std::same_as<tc::make_signed_t<tc::uint_least_t<128>>, tc::int_least_t<128>>);
static_assert(std::same_as<tc::make_unsigned_t<tc::uint_least_t<128>>, tc::uint_least_t<128>>);

static_assert(tc::less(-1, tc::make<tc::uint_least_t<128>>(1)));
static_assert(tc::less(tc::make<tc::int_least_t<128>>(-1), 1u));
static_assert(!tc::equal_to(-1, std::numeric_limits<tc::uint_least_t<128>>::max()));
static_assert(!tc::safely_constructible_from<tc::uint_least_t<128>, int>);
static_assert(!tc::safely_constructible_from<float, tc::int_least_t<128>>);
static_assert(tc::safely_constructible_from<tc::int_least_t<128>, unsigned int>);
static_assert(tc::equal_to(tc::make<tc::uint_least_t<128>>(1), 1));
static_assert(!tc::in_range<tc::uint_least_t<128>>(-1));

TC_STATIC_UNIT_TEST_DEFINE(tc_isnan) {
	_ASSERT(!tc::isnan(1.5));
	_ASSERT(!tc::isnan(std::numeric_limits<double>::infinity()));
	_ASSERT(tc::isnan(std::numeric_limits<float>::quiet_NaN()));
}

TC_STATIC_UNIT_TEST_DEFINE(tc_isfinite) {
	_ASSERT(tc::isfinite(1.5));
	_ASSERT(tc::isfinite(std::numeric_limits<float>::lowest()));
	_ASSERT(tc::isfinite(std::numeric_limits<float>::max()));
	_ASSERT(!tc::isfinite(std::numeric_limits<float>::infinity()));
	_ASSERT(!tc::isfinite(-std::numeric_limits<float>::infinity()));
	_ASSERT(!tc::isfinite(std::numeric_limits<float>::quiet_NaN()));
}

TC_STATIC_UNIT_TEST_DEFINE(tc_equal_to_int_float) {
	_ASSERT(tc::equal_to(42, 42.0));
	_ASSERT(!tc::equal_to(42.5, 42));
	_ASSERT(!tc::equal_to(42, std::numeric_limits<float>::infinity()));

	_ASSERT(tc::equal_to(1 << 24, 16777216.0f));
	_ASSERT(!tc::equal_to((1 << 24) + 1, 16777216.0f));
	_ASSERT(!tc::equal_to((1 << 24) + 1, 16777218.0f));
	_ASSERT(tc::equal_to((1 << 24) + 2, 16777218.0f));
	_ASSERT(tc::equal_to(-(1 << 24), -16777216.0f));
	_ASSERT(!tc::equal_to(-(1 << 24) - 1, -16777216.0f));
	_ASSERT(tc::equal_to(-(1 << 24) - 2, -16777218.0f));
	_ASSERT(tc::equal_to(((1 << 24) + 2) << 4, 268435488.0f));
	_ASSERT(!tc::equal_to((((1 << 24) + 2) << 4) + 1, 268435488.0f));
	_ASSERT(tc::equal_to(1u << 31, 2147483648.0f));

	_ASSERT(tc::equal_to(1ULL << 53, 9007199254740992.0));
	_ASSERT(!tc::equal_to((1ULL << 53) + 1, 9007199254740992.0));
}

TC_STATIC_UNIT_TEST_DEFINE(tc_less_int_float) {
	_ASSERT(tc::less(42, 42.5));
	_ASSERT(!tc::less(42.5, 42));
	_ASSERT(tc::less(42, std::numeric_limits<float>::infinity()));
	_ASSERT(!tc::less(42, -std::numeric_limits<float>::infinity()));
	_ASSERT(tc::less(-42, .0f));
	_ASSERT(tc::less(.0f, 42));
	_ASSERT(!tc::less(42, .0f));
	_ASSERT(!tc::less(.0f, -42));
	_ASSERT(!tc::less(0, .0f));
	_ASSERT(!tc::less(.0f, 0));

	_ASSERT(!tc::less(1 << 24, 16777216.0f));
	_ASSERT(!tc::less(16777216.0f, 1 << 24));
	_ASSERT(tc::less((1 << 24) - 1, 16777216.0f));
	_ASSERT(!tc::less(16777216.0f, (1 << 24) - 1));
	_ASSERT(!tc::less((1 << 24) + 1, 16777216.0f));
	_ASSERT(tc::less(16777216.0f, (1 << 24) + 1));
	_ASSERT(tc::less((1 << 24) + 1, 16777218.0f));
	_ASSERT(!tc::less(16777218.0f, (1 << 24) + 1));
	_ASSERT(!tc::less(((1 << 24) + 2) << 4, 268435488.0f));
	_ASSERT(tc::less((((1 << 24) + 2) << 4) - 1, 268435488.0f));
	_ASSERT(tc::less(268435488.0f, (((1 << 24) + 2) << 4) + 1));

	_ASSERT(tc::less(-268435488.0f, (((1 << 24) + 2) << 4) + 1));
	_ASSERT(!tc::less(-(((1 << 24) + 2) << 4), -268435488.0f));
	_ASSERT(tc::less(-(((1 << 24) + 2) << 4) - 1, -268435488.0f));
	_ASSERT(tc::less(-268435488.0f, -(((1 << 24) + 2) << 4) + 1));

	_ASSERT(tc::less(4294967040.0f, 4294967295u));
	_ASSERT(!tc::less(4294967295u, 4294967040.0f));
	_ASSERT(!tc::less(4294967040u, 4294967040.0f));
	_ASSERT(!tc::less(4294967040.0f, 4294967040u));
	_ASSERT(tc::less(4294966784.0f, 4294967295u));
	_ASSERT(!tc::less(4294967295u, 4294966784.0f));

	_ASSERT(!tc::less(-2147483648, -2147483648.0f));
	_ASSERT(tc::less(-2147483648, -2147483392.0f));
	_ASSERT(tc::less(-2147483648.0f, -2147483647));
}
