// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "../base/assert_defs.h"
#include "../container/container.h" // tc::vector
#include "../unittest.h"
#include "../range/concat_adaptor.h"
#include "../range/join_adaptor.h"
#include "../range/repeat_n.h"
#include "../string/spirit_algorithm.h"
#include "../dense_map.h"
#include "interleave_ranges.h"

namespace {
	[[maybe_unused]] void static_tests() noexcept {
		// make with explicit move constructor
		struct SMove { explicit SMove(tc::vector<int>&&) noexcept {} };
		void(tc::make<SMove>(tc::vector<int>{}));

		// make with explicit constructor
		struct SCopy { explicit SCopy(tc::vector<int>) noexcept {} };
		void(tc::make<SCopy>(tc::vector<int>{}));
	}

TC_STATIC_UNIT_TEST_DEFINE( sort_accumulate_each_unique_range_2 ) {
	struct SValAccu final {
		constexpr SValAccu(int val, int accu) noexcept : m_val(val), m_accu(accu) {}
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
		_ASSERTEQUAL( vec.size(), 1 );
		_ASSERTEQUAL( tc::front(vec).m_val, 1 );
		_ASSERTEQUAL( tc::front(vec).m_accu, 5 );
	}
}

TC_STATIC_UNIT_TEST_DEFINE(filter_no_self_assignment_of_rvalues) {
	struct S {
		constexpr S() noexcept {}

		constexpr S(S const&) noexcept {}

		constexpr S& operator=(S&& other) noexcept {
			_ASSERT(&other != this);
			return *this;
		}
	};

	tc::vector<S> vs{5,S{}};
	tc::sort_accumulate_each_unique_range(
		vs,
		[&](tc::unused, tc::unused) noexcept {
			return false;
		},
		[&](auto&, tc::unused) noexcept {
		}
	);
}

TC_STATIC_UNIT_TEST_DEFINE( trim_leftright_if ) {
	tc::vector<int> v{1,2,3,4,5,6,7,7,7};

	decltype(auto) left = tc::trim_left_if<tc::return_drop>(v, [] (int const n) noexcept {return n<4;});
	static_assert(std::same_as<decltype(left), tc::slice_t<tc::vector<int>&>>);
	TC_TEST_RANGE_EQUAL(left, (tc::literal_range_of<4, 5, 6, 7, 7, 7>));

	decltype(auto) left_then_right = tc::trim_right_if<tc::return_take>(tc_move(left), [] (int const n) noexcept {return n==7;});
	static_assert(std::same_as<decltype(left_then_right), tc::slice_t<tc::vector<int>&>&&>);
	TC_TEST_RANGE_EQUAL(left_then_right, (tc::literal_range_of<4, 5, 6>));

	decltype(auto) both = tc::trim_if(v, [](int const n) { return n < 4 || n == 7; });
	static_assert(std::same_as<decltype(both), tc::slice_t<tc::vector<int>&>>);
	TC_TEST_RANGE_EQUAL(both, (tc::literal_range_of<4, 5, 6>));

	auto both_prvalue = tc::trim_if(tc::decay_copy(v), [](int const n) { return n < 4 || n == 7; });
	static_assert(std::same_as<decltype(both_prvalue), tc::drop_t<tc::vector<int>>>);
	TC_TEST_RANGE_EQUAL(both_prvalue, (tc::literal_range_of<4, 5, 6>));
}

TC_STATIC_UNIT_TEST_DEFINE( is_sorted ) {
	{
		int a[]={0};
		_ASSERT( tc::is_sorted(a) );
	}
	{
		int a[]={0,0};
		_ASSERT( tc::is_sorted(a) );
	}
	{
		int a[]={0,1};
		_ASSERT( tc::is_sorted(a) );
	}
	{
		int a[]={1,0};
		_ASSERT( !tc::is_sorted(a) );
	}
	{
		int a[]={0};
		_ASSERT( tc::is_strictly_sorted(a) );
	}
	{
		int a[]={0,0};
		_ASSERT( !tc::is_strictly_sorted(a) );
	}
	{
		int a[]={0,1};
		_ASSERT( tc::is_strictly_sorted(a) );
	}
	{
		int a[]={1,0};
		_ASSERT( !tc::is_strictly_sorted(a) );
	}
}

TC_STATIC_UNIT_TEST_DEFINE( make_vector_on_r_vector_is_identity ) {
	tc::vector<int> v{1,2,3};
	auto pvecdata = tc::ptr_begin(v);

	auto vNew = tc::make<tc::vector>(tc_move(v));
	_ASSERTEQUAL(tc::ptr_begin(vNew), pvecdata);
}

TC_STATIC_UNIT_TEST_DEFINE(is_strictly_sorted){
	int an[]={0,1,2,3,4,5};
	_ASSERT(tc::is_strictly_sorted(an));
	_ASSERT(!tc::is_strictly_sorted(tc::reverse(an)));
}

TC_UNIT_TEST_DEFINE(remove_inplace_parser) {
	tc::string<char> input = "0123<font>4567<font10><font11><font12>89<font14><font";
	tc::remove_inplace(input, tc::lit(tc_ascii("<font")) > *(tc::any_one - tc::lit(tc_ascii(">"))) > tc::lit(tc_ascii(">")));
	_ASSERTEQUAL(input, "0123456789<font");
}

TC_STATIC_UNIT_TEST_DEFINE(Naryinterleave) {
	tc::vector<int> const vecnA({3,4,7,9});
	tc::vector<int> vecnB({2,4,8,9,11,17});
	auto const vecnBCopy = vecnB;
	tc::vector<int> const vecnC({-100,1000});

	tc::vector<int> vecnResult = tc::make<tc::vector>(vecnA, vecnB, vecnC);
	tc::sort_inplace(vecnResult);
	auto itResult = tc::begin(vecnResult);

	_ASSERTEQUAL(
		tc::constant<tc::continue_>(),
		tc::interleave_n(
			tc::fn_compare(),
			[&](auto const&... pairitb) noexcept {
				auto tplpairitb = tc::tie(pairitb...);
				if (tc::at<0>(tplpairitb).second) {
					_ASSERTEQUAL(*itResult,*tc::at<0>(tplpairitb).first);
					++itResult;
				}
				if (tc::at<1>(tplpairitb).second) {
					_ASSERTEQUAL(*itResult,*tc::at<1>(tplpairitb).first);
					*tc::at<1>(tplpairitb).first += 100;
					++itResult;
				}
				if (tc::at<2>(tplpairitb).second) {
					_ASSERTEQUAL(*itResult,*tc::at<2>(tplpairitb).first);
					++itResult;
				}
			},
			vecnA, vecnB, vecnC
		)
	);

	_ASSERT(tc::equal(
		tc::transform(vecnBCopy, [](int const n) noexcept {return n+100;}),
		vecnB
	));
}

TC_STATIC_UNIT_TEST_DEFINE(NaryinterleaveBreak) {
	tc::vector<int> const vecnA({ 3,4,7,9 });
	tc::vector<int> vecnB({ 2,4,8,9,11,17 });
	auto const vecnBCopy = vecnB;
	tc::vector<int> const vecnC({ -100,1000 });

	tc::vector<int> vecnResult = tc::make<tc::vector>(vecnA, vecnB, vecnC);
	tc::sort_inplace(vecnResult);
	auto itResult = tc::begin(vecnResult);

	_ASSERTEQUAL(
		tc::break_,
		tc::interleave_n(
			tc::fn_compare(),
			[&](auto const&... pairitb) noexcept {
				auto tplpairitb = tc::tie(pairitb...);
				if (tc::at<0>(tplpairitb).second) {
					_ASSERTEQUAL(*itResult, *tc::at<0>(tplpairitb).first);
					++itResult;
					if (7 == *tc::at<0>(tplpairitb).first) return tc::break_;
				}
				if (tc::at<1>(tplpairitb).second) {
					_ASSERTEQUAL(*itResult, *tc::at<1>(tplpairitb).first);
					*tc::at<1>(tplpairitb).first += 100;
					++itResult;
				}
				if (tc::at<2>(tplpairitb).second) {
					_ASSERTEQUAL(*itResult, *tc::at<2>(tplpairitb).first);
					++itResult;
				}
				return tc::continue_;
			},
			vecnA, vecnB, vecnC
		)
	);

	_ASSERT(tc::equal(
		tc::transform(vecnBCopy, [](int const n) noexcept {return n < 7 ? n + 100 : n; }),
		vecnB
	));
}

TC_IF_MSVC_WORKAROUND_ELSE(TC_UNIT_TEST_DEFINE, TC_STATIC_UNIT_TEST_DEFINE)(InterleaveRanges) { // MSVC workaround due to - error C2131: expression did not evaluate to a constant - failure was caused by allocated storage not being deallocated
	tc::vector<tc::vector<int>> const vecvecn({
		{1,3,5,7,16,20},
		{2,3,5,7,9,17},
		{3,7,11,13,17},
		{4,5,11,12,16},
		{3,7,11,13,17},
		{3,4,10,11,16}
	});
	tc::vector<tc::vector<int>> const vecvecnResult({
		{1},
		{2},
		{3,3,3,3,3},
		{4,4},
		{5,5,5},
		{7,7,7,7},
		{9},
		{10},
		{11,11,11,11},
		{12},
		{13,13},
		{16,16,16},
		{17,17,17},
		{20}
	});

	_ASSERT(tc::equal(
		tc::make<tc::vector>(tc::join(
			tc::interleave_ranges(
				tc::transform(
					tc::iota(1,10),
					[](auto const n) noexcept {
						return tc::iota(n,10);
					}
				)
			)
		)),
		tc::make<tc::vector>(tc::join(
			tc::transform(
				tc::iota(1,10),
				[](auto const n) noexcept {return tc::repeat_n(n,tc::decay_copy(n));}
			)
		))
	));

	_ASSERT(tc::equal(
		tc::make<tc::vector>(tc::join(tc::interleave_ranges(vecvecn))),
		tc::make<tc::vector>(tc::join(vecvecnResult))
	));
}

TC_STATIC_UNIT_TEST_DEFINE(plurality_element_test) {
	auto const str = "abcdc";
	_ASSERTEQUAL('c', tc::plurality_element<tc::return_value>(str));
	auto const str2 = "";
	_ASSERTEQUAL(std::nullopt, tc::plurality_element<tc::return_value_or_none>(str2));
	auto const str3 = "a";
	_ASSERTEQUAL(tc::begin(str3),tc::plurality_element<tc::return_element>(str3));
	int an[] = {1,2,3,4,3,4,3,5,6};
	_ASSERTEQUAL(std::optional(4), tc::plurality_element<tc::return_value_or_none>(tc::filter(an, [](auto const n) noexcept { return n % 2 == 0; })));
	bool const ab[] = {false};
	_ASSERTEQUAL(false, tc::plurality_element<tc::return_value>(ab));
	_ASSERTEQUAL(std::nullopt, tc::plurality_element<tc::return_value_or_none>(tc::filter(ab)));

	tc::lohi const alohi[] = {tc::hi, tc::lo, tc::hi, tc::lo, tc::lo};
	_ASSERTEQUAL(tc::lo, tc::plurality_element<tc::return_value>(alohi));
}

TC_IF_MSVC_WORKAROUND_ELSE(TC_UNIT_TEST_DEFINE, TC_STATIC_UNIT_TEST_DEFINE)(plurality_element_test_2) { // TC_STATIC_UNIT_TEST_DEFINE triggers the _ASSERTEQUAL on MSVC
	bool const ab2[] = {true, true, true};
	_ASSERTEQUAL(std::optional(true), tc::plurality_element<tc::return_value_or_none>(ab2));
}

static_assert(std::is_move_constructible<decltype(tc::sort(std::declval<tc::string<char> const&>()))>::value);
static_assert(!std::is_move_constructible<decltype(tc::sort(std::declval<tc::string<char>>()))>::value);
static_assert(std::is_move_constructible<decltype(tc::sort(std::declval<tc::vector<int> const&>()))>::value);
static_assert(std::is_move_constructible<decltype(tc::sort(std::declval<tc::vector<int>>()))>::value);

TC_STATIC_UNIT_TEST_DEFINE(sort_test) {
	tc::vector<int> vec1{6,1,2,9,5,0,3,4,7,8};
	_ASSERT(tc::equal(tc::sort(vec1), tc::iota(0, 10)));
	auto rngnSorted=tc::sort(tc::vector<int>{3,7,1,9,2,5,8,4,6,0});
	_ASSERT(tc::equal(rngnSorted, tc::iota(0, 10)));
}

TC_UNIT_TEST_DEFINE(stable_sort_test) { // TODO C++26 constexpr std::stable_sort - Use TC_STATIC_UNIT_TEST_DEFINE
	tc::vector<std::pair<int, int>> vecpairnn1{{5,0}, {3,0}, {0,0}, {6,0}, {1,0}, {5,1}, {1,1}, {5,2}, {3,1}, {0,1}, {0,2}, {6,1}};
	tc::vector<std::pair<int, int>> vecpairnn2{{0,0}, {0,1}, {0,2}, {1,0}, {1,1}, {3,0}, {3,1}, {5,0}, {5,1}, {5,2}, {6,0}, {6,1}};
	auto const rngpairnnSorted=tc::stable_sort(tc_move(vecpairnn1),tc::projected(tc::fn_compare(),[](auto const& pairnn) noexcept { return pairnn.first; }));
	_ASSERT(tc::equal(rngpairnnSorted, vecpairnn2));
}
}

namespace
{
	template<auto Rng, auto RngExpected>
	struct rng_nttp_test {
		static_assert(tc::empty_type<decltype(Rng)>);
		STATICASSERTEQUAL(tc::constexpr_size<decltype(Rng)>(), tc::size(RngExpected));
		static_assert(tc::equal(Rng, RngExpected));
	};
	template<auto Rng>
	struct rng_nttp_test<Rng, tc::empty_range{}> {
		STATICASSERTEQUAL(tc::constexpr_size<decltype(Rng)>(), 0);
	};

	TC_STATIC_UNIT_TEST_DEFINE(concat_nonempty_with_separator_test) {
		tc::discard(rng_nttp_test<tc::concat_nonempty_with_separator(tc::literal_range_of<0>), tc::empty_range{}>{});
		tc::discard(rng_nttp_test<tc::concat_nonempty_with_separator(tc::literal_range_of<0>, tc::empty_range{}, tc::empty_range{}), tc::empty_range{}>{});
		tc::discard(rng_nttp_test<tc::concat_nonempty_with_separator(tc::literal_range_of<0>, tc::literal_range_of<1, 2, 3>), tc::literal_range_of<1, 2, 3>>{});
		tc::discard(rng_nttp_test<tc::concat_nonempty_with_separator(tc::literal_range_of<0>, tc::literal_range_of<1, 2, 3>, tc::empty_range{}), tc::literal_range_of<1, 2, 3>>{});
		tc::discard(rng_nttp_test<tc::concat_nonempty_with_separator(tc::literal_range_of<0>, tc::literal_range_of<1, 2, 3>, tc::literal_range_of<4>), tc::literal_range_of<1, 2, 3, 0, 4>>{});
		tc::discard(rng_nttp_test<tc::concat_nonempty_with_separator(tc::literal_range_of<0>, tc::literal_range_of<1, 2, 3>, tc::empty_range{}, tc::literal_range_of<4>), tc::literal_range_of<1, 2, 3, 0, 4>>{});
	}
}

