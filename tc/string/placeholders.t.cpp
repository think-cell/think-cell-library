// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "../base/assert_defs.h"
#include "placeholders.h"
#include "format.h"
#include "../unittest.h"

TC_UNIT_TEST_DEFINE( Format_Test )
{
	// too many arguments
	TC_TEST_RANGE_EQUAL( 
		tc::placeholders(tc_utf16("{0}"), tc::as_dec(1), tc::as_dec(2)), 
		tc_utf16("1")
	);

	TC_TEST_RANGE_EQUAL(
		tc::convert_enc<char>(tc::placeholders(tc_ascii("{0}"), tc::as_dec(1), tc::as_dec(2))), 
		"1"
	);

	// too few arguments
	TC_TEST_RANGE_EQUAL( 
		tc::placeholders(tc_utf16("{0} {1}"), tc::as_dec(1)), 
		tc_utf16("1 {1}")
	);

	// named arguments
	TC_TEST_RANGE_EQUAL( 
		tc::placeholders(
			tc_utf16("{testname} {0} {test}"), 
			tc::as_dec(1), 
			tc::named<"testname">("2"),
			tc::named<"test">(tc::as_dec(3))
		), 
		tc_utf16("2 1 3") 
	);

	// generator range
	TC_TEST_RANGE_EQUAL(
		tc::convert_enc<tc::char16>(tc::placeholders(
			[](auto&& sink) MAYTHROW -> tc::break_or_continue {
				tc_return_if_break(tc::for_each("{testname} ", sink));
				tc_return_if_break(tc::for_each("{0}", sink));
				return tc::for_each(" {test}", tc_move_if_owned(sink));
			},
			tc::as_dec(1), 
			tc::named<"testname">("2"),
			tc::named<"test">(tc::as_dec(3))
		)),
		tc_utf16("2 1 3")
	);

	// named arguments with long key
	TC_TEST_RANGE_EQUAL(
		tc::placeholders(
			tc_utf16("long namedarg test {asupersuperlongname.asupersuperlongname.asupersuperlongname.123}{0}"),
			tc::named<"asupersuperlongname.asupersuperlongname.asupersuperlongname.123">("done"),
			"!"
		),
		tc_utf16("long namedarg test done!")
	);

	TC_TEST_RANGE_EQUAL(
		tc::placeholders(
			tc_utf16("long namedarg test {asupersuperlongname.asupersuperlongname.asupersuperlongname.1234}{0}"),
			tc::named<"asupersuperlongname.asupersuperlongname.asupersuperlongname.123">("done"),
			"!"
		),
		tc_utf16("long namedarg test {asupersuperlongname.asupersuperlongname.asupersuperlongname.1234}!")
	);
/*
	// static_assert: namedarg key too long
	TC_TEST_RANGE_EQUAL(
		tc::placeholders(
			tc_utf16("long namedarg test {asupersuperlongname.asupersuperlongname.asupersuperlongname.1234}{0}"),
			tc::named<"asupersuperlongname.asupersuperlongname.asupersuperlongname.1234">("done"),
			"!"
		)),
		tc_utf16("long namedarg test {asupersuperlongname.asupersuperlongname.asupersuperlongname.1234}!")
	);
*/

	_ASSERT(
		tc::equal(
			tc::chunk_range<tc::span<tc::char_ascii const>>(tc::placeholders(tc_ascii("Test {0} x"), tc_ascii("123"))),
			tc_as_constexpr(tc::make_array<char const*>(tc::aggregate_tag, "Test ", "123", " x")),
			tc::fn_equal()
		)
	);
}

static_assert(
	std::same_as<
		decltype(tc::filtered_forward_as_tuple<tc::is_positional>(0, tc::named<"testname">(1), 2)), 
		tc::tuple<int&&, int&&>
	>
);
static_assert(
	std::same_as<
		decltype(tc::filtered_forward_as_tuple<tc::is_named>(0, tc::named<"testname">(1), 2)), 
		tc::tuple<tc::no_adl::named<"testname",int>&&>
	>
);
static_assert(
	tc::placeholders_range<decltype(tc::placeholders("", ""))> && tc::placeholders_range<decltype(tc::placeholders(tc::string<char>(""), ""))>,
	"placeholders_range should hold for the result of applying placeholders to a non-SAttributedString"
);
