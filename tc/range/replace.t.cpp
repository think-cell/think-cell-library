// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "replace.h"
#include "../unittest.h"

TC_STATIC_UNIT_TEST_DEFINE(replace_with_range) {
	TC_TEST_RANGE_EQUAL(tc::replace_with_range("Test", tc::constexpr_function<std::nullopt>()), "Test");
	TC_TEST_RANGE_EQUAL(
		tc::replace_with_range("Test", [](char const ch) noexcept {
			return tc::and_then('e' == ch, tc_lazy(std::optional("oa")));
		}),
		"Toast"
	);
}

TC_STATIC_UNIT_TEST_DEFINE(replace_if_generator_range) {
	static auto constexpr rng = [](auto sink) noexcept {
		tc_return_if_break(tc::yield(sink, 'a'))
		tc_return_if_break(tc::yield(sink, 'b'))
		tc_return_if_break( tc::for_each("aba", sink) );
		return tc::continue_;
	};
	TC_TEST_RANGE_EQUAL(tc::replace(rng, 'b', 'a'), "aaaaa");
}

TC_STATIC_UNIT_TEST_DEFINE(replace_if_prvalue_range_reference) {
	static auto constexpr pred = []( auto const ch ) noexcept {
		return tc::find_first< tc::return_bool >( "aeiou", ch );
	};
	auto const rng1 = tc::replace_if("hello world!", pred, 'x');
	auto const rng2 = tc::replace_if(tc::transform("hello world!", [](auto const ch) noexcept { return ch; }), pred, 'x');

	static_assert(std::same_as<std::iter_reference_t<tc::iterator_t<decltype(rng1)>>, char const&>);
	static_assert(std::same_as<std::iter_reference_t<tc::iterator_t<decltype(rng2)>>, char>);
	static_assert(std::same_as<tc::range_value_t<decltype((rng1))>, char>);
	static_assert(std::same_as<tc::range_value_t<decltype((rng2))>, char>);

	TC_TEST_RANGE_EQUAL(rng1, "hxllx wxrld!");
	TC_TEST_RANGE_EQUAL(rng2, "hxllx wxrld!");
}

TC_UNIT_TEST_DEFINE(replace_subrange_with_range_inplace) {
	// Pattern same size as replacement
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("")), "abc", "123"), ""
	);
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("abc")), "abc", "123"), "123"
	);
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("--abc--")), "abc", "123"), "--123--"
	);
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("--abc--abc")), "abc", "123"), "--123--123"
	);
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("--abc--abc--")), "abc", "123"), "--123--123--"
	);

	// Pattern longer than replacement
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("")), "abc", "12"), ""
	);
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("abc")), "abc", "12"), "12"
	);
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("--abc--")), "abc", "12"), "--12--"
	);
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("--abc--abc")), "abc", "12"), "--12--12"
	);
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("--abc--abc--")), "abc", "12"), "--12--12--"
	);

	// Replacement is empty
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("")), "abc", ""), ""
	);
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("abc")), "abc", ""), ""
	);
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("--abc--")), "abc", ""), "----"
	);
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("--abc--abc")), "abc", ""), "----"
	);
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("--abc--abc--")), "abc", ""), "------"
	);

	// Pattern shorter than replacement
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("")), "abc", "12345"), ""
	);
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("abc")), "abc", "12345"), "12345"
	);
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("--abc--")), "abc", "12345"), "--12345--"
	);
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("--abc--abc")), "abc", "12345"), "--12345--12345"
	);
	TC_TEST_RANGE_EQUAL(
		tc::replace_subrange_with_range_inplace(tc::as_lvalue(std::string("--abc--abc--")), "abc", "12345"), "--12345--12345--"
	);
}
