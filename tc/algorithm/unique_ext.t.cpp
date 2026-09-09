// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "../base/assert_defs.h"
#include "unique_ext.h"
#include "../unittest.h"

TC_STATIC_UNIT_TEST_DEFINE( stable_unique_erase ) {
	tc::vector<int> vecnBase = { 17, -100, 0, 1, -17, 1000, 53 };
	{
		tc::vector<int> vecnTest=vecnBase;
		tc::stable_unique_erase( vecnTest );
		_ASSERTEQUAL( vecnTest, vecnBase );
	}
	{
		tc::vector<int> vecnTest = { 17, 17, 17, -100, 0, 1, -100, -17, 1000, 53, 1000, 1000, 1000, 17, -17, 17 };
		tc::stable_unique_erase( vecnTest );
		_ASSERTEQUAL( vecnTest, vecnBase );
	}
	{
		tc::vector<int> vecnTest(vecnBase);
		tc::append(vecnTest,vecnBase,vecnBase);
		tc::stable_unique_erase( vecnTest );
		_ASSERTEQUAL( vecnTest, vecnBase );
	}
	{
		tc::vector<int> vecnTest(1000, 17);
		tc::stable_unique_erase( vecnTest );
		_ASSERTEQUAL( vecnTest, tc::make<tc::vector>(tc::single(17)) );
	}
	{
		tc::vector<int> vecn = { 1, 2, 3, 4, 5, 6 };
		tc::vector<int> vecnTest=vecn;
		tc::stable_unique_erase( vecnTest );
		_ASSERTEQUAL( vecnTest, vecn );
	}
}

namespace {
	struct X
	{};

	struct Y
	{ int sort() noexcept { return 0; } };

	struct Z
	{ int sort() const& noexcept { return 0; } };
}

#define CHECK_MEM_FN_PROPERTY( decoration ) \
	static_assert(!(tc::has_mem_fn_sort< X decoration >)); \
	static_assert( (tc::has_mem_fn_sort< Y decoration >) ); \
	static_assert( (tc::has_mem_fn_sort< Z decoration >) );

CHECK_MEM_FN_PROPERTY();
CHECK_MEM_FN_PROPERTY(&);
CHECK_MEM_FN_PROPERTY(const&);
CHECK_MEM_FN_PROPERTY(&&);

TC_STATIC_UNIT_TEST_DEFINE( sort_accumulate_each_unique_range ) {
	struct SValAccu final {
		int m_val;
		int m_accu;
	};
	{
		tc::vector< SValAccu > vec;
		for( int i=0; i < 5; ++i ) {
			tc::cont_emplace_back( vec, 1, 1 );
		}
		tc::sort_accumulate_each_unique_range(
			vec,
			[](SValAccu const& lhs, SValAccu const& rhs) noexcept { return lhs.m_val < rhs.m_val; },
			[](SValAccu& lhs, SValAccu const& rhs) noexcept { lhs.m_accu+=rhs.m_accu; }
		);
		_ASSERTEQUAL( tc::only(vec).m_val, 1 );
		_ASSERTEQUAL( tc::only(vec).m_accu, 5 );
	}
	{
		tc::vector< SValAccu > vec;
		for( int i=0; i < 17; ++i ) {
			tc::cont_emplace_back( vec, i%3, 1 << i );
		}
		tc::sort_accumulate_each_unique_range(
			vec,
			[](SValAccu const& lhs, SValAccu const& rhs) noexcept { return lhs.m_val < rhs.m_val; },
			[](SValAccu& lhs, SValAccu const& rhs) noexcept { lhs.m_accu+=rhs.m_accu; }
		);
		_ASSERTEQUAL( tc::size(vec), 3 );
		_ASSERTEQUAL( vec[0].m_val, 0 );
		_ASSERTEQUAL( vec[0].m_accu, 37449 );
		_ASSERTEQUAL( vec[1].m_val, 1 );
		_ASSERTEQUAL( vec[1].m_accu, 74898 );
		_ASSERTEQUAL( vec[2].m_val, 2 );
		_ASSERTEQUAL( vec[2].m_accu, 18724 );
	}
}

