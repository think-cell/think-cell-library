// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "../base/assert_defs.h"
#include "../unittest.h"
#include "../algorithm/empty.h"
#include "../container/insert.h"

namespace {

struct empty_generator { 
	template<typename Func> constexpr tc::break_or_continue operator()(Func) const { return tc::continue_; }
};

struct non_empty_generator { 
	template<typename Func> constexpr tc::break_or_continue operator()(Func func) const { return tc::yield(func, 1); }
};

TC_STATIC_UNIT_TEST_DEFINE( empty_range ) {
	{ // test container with empty() method
		tc::vector<int> vec;
		static_assert( tc::has_mem_fn_empty<decltype(vec)> );
		_ASSERT( tc::empty(vec) );
		_ASSERT( tc::empty(vec) );

		tc::cont_emplace_back(vec, 1);
		_ASSERT( !tc::empty(vec) );
		_ASSERT( !tc::empty(vec) );
	}
	{ // test iterator range
		static_assert( !tc::has_mem_fn_empty<tc::decay_t<decltype("")> > );
		static_assert( tc::range_with_iterators<decltype("")> );
		_ASSERT( tc::empty("") );

		static_assert( !tc::has_mem_fn_empty<tc::decay_t<decltype("x")> > );
		static_assert( tc::range_with_iterators<decltype("x")> );
		_ASSERT( !tc::empty("x") );
	}
	{ // test generator range
		_ASSERT( tc::empty( empty_generator() ) );
		_ASSERT( !tc::empty( non_empty_generator() ) );
	}
}

}

