// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "subranges_where.h"
#include "../unittest.h"
#include <vector>

namespace {
	constexpr auto make_vector_with_for_each(auto&& rng) noexcept {
		tc::vector<tc::decay_t<tc::range_value_t<decltype(rng)>>> vect;
		tc::for_each(tc_move_if_owned(rng), [&](auto&& elem) noexcept {
			vect.emplace_back(tc_move_if_owned(elem));
		});
		return vect;
	}

	constexpr auto make_vector_with_index(auto&& rng) noexcept {
		tc::vector<tc::decay_t<tc::range_value_t<decltype(rng)>>> vect;
		for (auto idx = tc::begin_index(rng); !tc::at_end_index(rng, idx); tc::increment_index(rng, idx))
			vect.emplace_back(tc::dereference_index(tc_move_if_owned(rng), idx));
		return vect;
	}
}

#define _ASSERTEQUALRANGEIMPL(rngA, rngB) _ASSERTPRINT(tc::equal(rngA, rngB, tc_fn(tc::equal)), tc::make<tc::vector>(tc::transform(rngA, tc_fn(tc::make<tc::string>))), " != ", tc::make<tc::vector>(tc::transform(rngB, tc_fn(tc::make<tc::string>))))
#define _ASSERTEQUALRANGE(rngActual, rngExpected) do { \
	_ASSERTEQUALRANGEIMPL(make_vector_with_for_each(rngActual), rngExpected); \
	_ASSERTEQUALRANGEIMPL(make_vector_with_index(rngActual), rngExpected); \
} while(false)

TC_STATIC_UNIT_TEST_DEFINE(split_terminated) {
	_ASSERTEQUALRANGE(tc::split_terminated("abc/", '/'), tc::single("abc"));
	//_ASSERTEQUALRANGE(tc::split_terminated("/abc", '/'), tc::make_array<char const*>(tc::aggregate_tag, "", "abc")); // range must end with separator
	_ASSERTEQUALRANGE(tc::split_terminated("/ab/c/", '/'), tc::make_array<char const*>(tc::aggregate_tag, "", "ab", "c"));
	_ASSERTEQUALRANGE(tc::split_terminated("", '/'), tc::make_empty_range<char const*>());
	_ASSERTEQUALRANGE(tc::split_terminated("//", '/'), tc::make_array<char const*>(tc::aggregate_tag, "", ""));
}

TC_STATIC_UNIT_TEST_DEFINE(subranges_without) {
	_ASSERTEQUALRANGE(tc::subranges_without("abc/","/"), tc::single("abc"));
	_ASSERTEQUALRANGE(tc::subranges_without("/abc", "/"), tc::single("abc"));
	_ASSERTEQUALRANGE(tc::subranges_without("/ab/c/", "/"), tc::make_array<char const*>(tc::aggregate_tag, "ab", "c"));
	_ASSERTEQUALRANGE(tc::subranges_without("ab;c;d", ";"), tc::make_array<char const*>(tc::aggregate_tag, "ab", "c", "d"));
	_ASSERTEQUALRANGE(tc::subranges_without("", "/"), tc::make_empty_range<char const*>());
	_ASSERTEQUALRANGE(tc::subranges_without("//", "/"), tc::make_empty_range<char const*>());
}

TC_STATIC_UNIT_TEST_DEFINE(split) {
	_ASSERTEQUALRANGE(tc::split("abc/", '/'), tc::make_array<char const*>(tc::aggregate_tag, "abc", ""));
	_ASSERTEQUALRANGE(tc::split("/abc", '/'), tc::make_array<char const*>(tc::aggregate_tag, "", "abc"));
	_ASSERTEQUALRANGE(tc::split("/ab/c/", '/'), tc::make_array<char const*>(tc::aggregate_tag, "", "ab", "c", ""));
	_ASSERTEQUALRANGE(tc::split("", '/'), tc::single(""));
	_ASSERTEQUALRANGE(tc::split("//", '/'), tc::make_array<char const*>(tc::aggregate_tag, "", "", ""));
}

TC_STATIC_UNIT_TEST_DEFINE(chunk) {
	_ASSERTEQUALRANGE(tc::chunk_no_truncate("", 2), tc::make_empty_range<char const*>());
	_ASSERTEQUALRANGE(tc::chunk_no_truncate("abcdef", 2), tc::make_array<char const*>(tc::aggregate_tag, "ab", "cd", "ef"));
	_ASSERTEQUALRANGE(tc::chunk_truncate("", 2), tc::make_empty_range<char const*>());
	_ASSERTEQUALRANGE(tc::chunk_truncate("a", 2), tc::single("a"));
	_ASSERTEQUALRANGE(tc::chunk_truncate("abcde", 2), tc::make_array<char const*>(tc::aggregate_tag, "ab", "cd", "e"));
	_ASSERTEQUALRANGE(tc::chunk_truncate("abcdef", 2), tc::make_array<char const*>(tc::aggregate_tag, "ab", "cd", "ef"));
}
