// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "append.h"
#include "../unittest.h"

namespace {

//---- Equal with vector<int> -------------------------------------------------------------------------------------------------
TC_STATIC_UNIT_TEST_DEFINE( equal_vec_int ) {
	tc::vector<int> ve;
	tc::vector<int> ve_1;
	tc_auto_cref(v123, tc::make<tc::vector>(tc::iota(1, 4)));
	tc_auto_cref(v123_1, tc::make<tc::vector>(tc::iota(1, 4)));
	tc_auto_cref(v143, tc::make<tc::vector>(tc::make_array(tc::aggregate_tag, 1, 4, 3)));
	tc_auto_cref(v1234, tc::make<tc::vector>(tc::iota(1, 5)));

	TC_TEST_RANGE_EQUAL(ve, ve);
	TC_TEST_RANGE_EQUAL(ve, ve_1);

	TC_TEST_RANGE_NOT_EQUAL(ve, v123);
	TC_TEST_RANGE_NOT_EQUAL(v123, ve);

	TC_TEST_RANGE_EQUAL(v123, v123);
	TC_TEST_RANGE_EQUAL(v123, v123_1);

	TC_TEST_RANGE_NOT_EQUAL(v123, v143);
	TC_TEST_RANGE_NOT_EQUAL(v123, v1234);
	TC_TEST_RANGE_NOT_EQUAL(v1234, v123);
}

namespace {
	constexpr auto OffByOne(int const lhs, int const rhs) noexcept {
		return (lhs + 1) == rhs; // unsymmetrical to uncover wrong order of argument application to the predicate
	}
}

TC_STATIC_UNIT_TEST_DEFINE( equal_vec_int_pred ) {
	tc_auto_cref(v123, tc::make<tc::vector>(tc::iota(1, 4)));
	tc_auto_cref(v234, tc::make<tc::vector>(tc::iota(2, 5)));

	_ASSERT(tc::equal(v123, v234, OffByOne));
	_ASSERT(!tc::equal(v234, v123, OffByOne));
	_ASSERT(!tc::equal(v123, v123, OffByOne));

}

//---- Equal with generators --------------------------------------------------------------------------------------------------

TC_STATIC_UNIT_TEST_DEFINE( equal_generator ) {
	tc::vector<int> ve;
	tc::vector<int> ve_1;
	tc_auto_cref(v123, tc::make<tc::vector>(tc::iota(1, 4)));
	tc_auto_cref(v123_1, tc::make<tc::vector>(tc::iota(1, 4)));
	tc_auto_cref(v143, tc::make<tc::vector>(tc::make_array(tc::aggregate_tag, 1, 4, 3)));
	tc_auto_cref(v1234, tc::make<tc::vector>(tc::iota(1, 5)));

	auto ge = tc::make_generator_range(ve);
	auto g123 = tc::make_generator_range(v123);
	auto g143 = tc::make_generator_range(v143);
	auto g1234 = tc::make_generator_range(v1234);

	static_assert(tc::range_with_iterators<decltype(ve)>);
	static_assert(!tc::range_with_iterators<decltype(ge)>);

	TC_TEST_RANGE_EQUAL(ve, ge);
	TC_TEST_RANGE_EQUAL(ge, ve);
	//TC_TEST_RANGE_EQUAL(ge, ge); // Fails to compile with proper msg, as it should be.

	TC_TEST_RANGE_EQUAL(v123, g123);
	TC_TEST_RANGE_EQUAL(g123, v123);
	TC_TEST_RANGE_EQUAL(v1234, g1234);
	TC_TEST_RANGE_EQUAL(g1234, v1234);

	TC_TEST_RANGE_NOT_EQUAL(v123, g143);
	TC_TEST_RANGE_NOT_EQUAL(g123, v143);
	TC_TEST_RANGE_NOT_EQUAL(v123, g1234);
	TC_TEST_RANGE_NOT_EQUAL(g123, v1234);
	TC_TEST_RANGE_NOT_EQUAL(v1234, g123);
	TC_TEST_RANGE_NOT_EQUAL(g1234, v123);

}

TC_STATIC_UNIT_TEST_DEFINE( equal_generator_pred ) {
	tc_auto_cref(v123, tc::make<tc::vector>(tc::iota(1, 4)));
	tc_auto_cref(v234, tc::make<tc::vector>(tc::iota(2, 5)));

	auto g123 = tc::make_generator_range(v123);
	auto g234 = tc::make_generator_range(v234);

	//_ASSERT(tc::equal(g123, g234, OffByOne)); // Fails to compile with proper msg, as it should be.

	_ASSERT(tc::equal(v123, g234, OffByOne));
	_ASSERT(!tc::equal(v234, g123, OffByOne));
	_ASSERT(!tc::equal(v123, g123, OffByOne));

	_ASSERT(tc::equal(g123, v234, OffByOne));
	_ASSERT(!tc::equal(g234, v123, OffByOne));
	_ASSERT(!tc::equal(g123, v123, OffByOne));
}

TC_STATIC_UNIT_TEST_DEFINE( variadic_assign_better ) {
	int nVar = 5;
	bool b=tc::assign_better(tc::fn_less(), nVar, 6, 5, 9);
	_ASSERT(!b);
	_ASSERTEQUAL(nVar, 5);
	b=tc::assign_better(tc::fn_less(), nVar, 3);
	_ASSERT(b);
	_ASSERTEQUAL(nVar, 3);
	b=tc::assign_better(tc::fn_less(), nVar, 5, 2, 8, 0);
	_ASSERT(b);
	_ASSERTEQUAL(nVar, 0);
}

namespace no_adl {
	template<typename Better, typename List>
	struct has_assign_better_impl final: tc::constant<false> {};

	template<typename Better, typename Var, typename... Val>
		requires requires(Better&& better, Var&& var, Val&&... val) { tc::assign_better(tc_move_if_owned(better), tc_move_if_owned(var), tc_move_if_owned(val)...);}
	struct has_assign_better_impl<Better, boost::mp11::mp_list<Var, Val...>> final: tc::constant<true> {};

	template<typename Better, typename... T>
	using has_assign_better = has_assign_better_impl<Better, boost::mp11::mp_list<T...>>;
}

#ifndef TC_PRIVATE
static_assert(!no_adl::has_assign_better<tc::fn_less, std::atomic<int>, int>::value);
static_assert(!no_adl::has_assign_better<tc::fn_less, std::atomic<int>, int, int>::value);
static_assert(no_adl::has_assign_better<tc::fn_less, std::atomic<int>&, int>::value);
static_assert(no_adl::has_assign_better<tc::fn_less, std::atomic<int>&, int, int>::value);
#endif
static_assert(!no_adl::has_assign_better<tc::fn_less, tc::atomic<int, std::memory_order_relaxed>, int>::value);
static_assert(!no_adl::has_assign_better<tc::fn_less, tc::atomic<int, std::memory_order_relaxed>, int, int>::value);
static_assert(no_adl::has_assign_better<tc::fn_less, tc::atomic<int, std::memory_order_relaxed>&, int>::value);
static_assert(no_adl::has_assign_better<tc::fn_less, tc::atomic<int, std::memory_order_relaxed>&, int, int>::value);
static_assert(no_adl::has_assign_better<tc::fn_less, int&, int>::value);
static_assert(no_adl::has_assign_better<tc::fn_less, int&, int, int>::value);
}

TC_STATIC_UNIT_TEST_DEFINE(starts_with_return_drop_c_string) {
	_ASSERT(tc::starts_with<tc::return_drop>(tc::as_c_str("01"), "0"));
}
