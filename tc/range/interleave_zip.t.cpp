// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "../base/assert_defs.h"
#include "interleave_zip.h"
#include "../algorithm/append.h"
#include "../unittest.h"

TC_STATIC_UNIT_TEST_DEFINE(interleave_zip) {
	_ASSERTEQUAL( tc::make<tc::string>(tc::interleave_zip("abc", "12")), "a1b2c" );
	_ASSERTEQUAL( tc::make<tc::string>(tc::reverse(tc::interleave_zip("abc", "12"))), "c2b1a" );
	_ASSERTEQUAL( tc::make<tc::string>(tc::interleave_zip("abc", tc::make_generator_range("12"))), "a1b2c" );
	_ASSERTEQUAL( tc::make<tc::string>(tc::interleave_zip(tc::make_generator_range("abc"), "12")), "a1b2c" );
	_ASSERTEQUAL( tc::make<tc::string>(tc::interleave_zip("a", "")), "a" );
	_ASSERT( tc::find_first<tc::return_bool>(tc::interleave_zip("abc", tc::make_generator_range("12")), 'b') );
	_ASSERT( !tc::find_first<tc::return_bool>(tc::interleave_zip("abc", tc::make_generator_range("12")), 'x') );
	_ASSERT( tc::find_first<tc::return_bool>(tc::interleave_zip(tc::make_generator_range("abc"), "12"), 'b') );
	_ASSERT( !tc::find_first<tc::return_bool>(tc::interleave_zip(tc::make_generator_range("abc"), "12"), 'x') );
	_ASSERT( !tc::empty(tc::interleave_zip("a", "")) );
	_ASSERT( !tc::empty(tc::interleave_zip("ab", "c")) );
	_ASSERTEQUAL( tc::size(tc::interleave_zip("a", "")), 1 );
	_ASSERTEQUAL( tc::size(tc::interleave_zip("ab", "c")), 3 );

	auto const rngEmptyWithIterators = tc::interleave_zip("", "");
	auto const rngEmptyWithoutIterators = tc::interleave_zip(rngEmptyWithIterators, tc::make_generator_range(rngEmptyWithIterators));
	_ASSERTEQUAL( tc::begin(rngEmptyWithIterators), tc::end(rngEmptyWithIterators) );
	_ASSERTEQUAL( tc::size(rngEmptyWithIterators), 0 );
	_ASSERTEQUAL( tc::size(rngEmptyWithoutIterators), 0 );
	tc::for_each(
		tc::make_tuple(
			rngEmptyWithIterators,
			rngEmptyWithoutIterators,
			tc::interleave_zip(tc::make_generator_range(rngEmptyWithIterators), rngEmptyWithIterators)
		),
		[](auto const& rngEmpty) noexcept {
			_ASSERT( tc::empty(rngEmpty) );
			tc::for_each(rngEmpty, tc::never_called());
		}
	);
	tc::for_each(tc::reverse(rngEmptyWithIterators), tc::never_called());
}
