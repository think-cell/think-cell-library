// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "base/assert_defs.h"
#include "unittest.h"
#include "interval.h"
#include "chrono.h"
#include "algorithm/round.h"

STATICASSERTEQUAL( sizeof(tc::interval<int>), sizeof(int) * 2 );

TC_STATIC_UNIT_TEST_DEFINE(interval_center) {

	{
		auto constexpr TestCenterContained = [](auto low, auto high, auto center) noexcept {
			auto const intvl = tc::interval(tc_move_if_owned(low), tc_move_if_owned(high));
			_ASSERTEQUAL( intvl.midpoint(), center );
			_ASSERT( intvl.empty() || intvl.contains(intvl.midpoint()) ); // The empty interval contains nothing, not even its center
		};
		
		TestCenterContained(0, 1, 0);
		TestCenterContained(-1, 0, -1);
		TestCenterContained(0, 0, 0);

		TestCenterContained(0.0, 1.0, 0.5);
	}
	{
		auto constexpr TestCenterContained = [](auto pos, auto extent) noexcept {
			auto intvl = tc::make_centered_interval(pos, tc_move(extent));
			_ASSERTEQUAL( intvl.midpoint(), pos );
			_ASSERT( intvl.contains(pos) );
			return intvl;
		};
		
		_ASSERTEQUAL( TestCenterContained(2,5), tc::interval(0,5) );
		_ASSERTEQUAL( TestCenterContained(-3, 5), tc::interval(-5, 0));

		// TestCenterContained(2.5, 5); // Doesn't compile: ambiguous interpretation
		// TestCenterContained(0, 5.0); // Doesn't compile: ambiguous interpretation
	}

	std::chrono::sys_days const tp;

	auto constexpr AddDays = [](std::chrono::sys_days const& tpBase, int const nDays) noexcept {
		return tpBase + std::chrono::days(nDays);
	};
	//expand_length roundtrips
	{
		auto constexpr TestRoundtrip = [](auto intvl, auto extent, auto intvlExpanded) noexcept {
			_ASSERTEQUAL(
				tc_modified(intvl, {
					_.expand_length(extent);
					VERIFYEQUAL(_, intvlExpanded).expand_length(-extent);
				}),
				intvl
			);
		};

		//int
		TestRoundtrip(tc::interval(-1, 1), 8, tc::interval(-5, 5));
		TestRoundtrip(tc::interval(-1, 1), 0, tc::interval(-1, 1));
		TestRoundtrip(tc::interval(0, 1), 1, tc::interval(-1, 1));
		TestRoundtrip(tc::interval(-1, 0), 1, tc::interval(-2, 0));
		TestRoundtrip(tc::interval(-1, 1), -4, tc::interval(1, -1));

		//double
		TestRoundtrip(tc::interval(-1.0, 1.0), 8.0, tc::interval(-5.0, 5.0));
		TestRoundtrip(tc::interval(-1.0, 1.0), 0.0, tc::interval(-1.0, 1.0));
		TestRoundtrip(tc::interval(0.0, 1.0), 1.0, tc::interval(-0.5, 1.5));
		TestRoundtrip(tc::interval(-1.0, 0.0), 1.0, tc::interval(-1.5, 0.5));
		TestRoundtrip(tc::interval(-1.0, 1.0), -4.0, tc::interval(1.0, -1.0));

		//time_point
		TestRoundtrip(tc::interval(AddDays(tp, -1), AddDays(tp, 1)), std::chrono::days(8), tc::interval(AddDays(tp, -5), AddDays(tp, 5)));
		TestRoundtrip(tc::interval(AddDays(tp, -1), AddDays(tp, 1)), std::chrono::days(0), tc::interval(AddDays(tp, -1), AddDays(tp, 1)));
		TestRoundtrip(tc::interval(tp, AddDays(tp, 1)), std::chrono::days(1), tc::interval(AddDays(tp, -1), AddDays(tp, 1)));
		TestRoundtrip(tc::interval(AddDays(tp, -1), tp), std::chrono::days(1), tc::interval(AddDays(tp, -2), tp));
		TestRoundtrip(tc::interval(AddDays(tp, -1), AddDays(tp, 1)), std::chrono::days(-4), tc::interval(AddDays(tp, 1), AddDays(tp, -1)));
	}
	//OffsetToFit
	{
		auto constexpr TestOffsetToFit = [](auto intvlToFit, auto intvlFitTarget) noexcept {
			auto const offset = intvlToFit.OffsetToFit(intvlFitTarget);
			if (intvlToFit.length() <= intvlFitTarget.length()) {
				_ASSERT( intvlFitTarget.contains(intvlToFit + offset) );
			} else {
				intvlFitTarget.expand_to(intvlToFit.length());
				_ASSERTEQUAL(intvlFitTarget, intvlToFit + offset);
			}
			_ASSERT(
				(intvlToFit + offset)[tc::lo]==intvlFitTarget[tc::lo]
				|| (intvlToFit + offset)[tc::hi]==intvlFitTarget[tc::hi]
			);
		};

		//int
		TestOffsetToFit(tc::interval(-1, 1), tc::interval(0, 10));
		TestOffsetToFit(tc::interval(-1, 1), tc::interval(-10, 0));
		TestOffsetToFit(tc::interval(-1, 1), tc::interval(-1, 1));
		TestOffsetToFit(tc::interval(-1, 1), tc::interval(0, 0));

		//double
		TestOffsetToFit(tc::interval(-1.0, 1.0), tc::interval(0.0, 10.0));
		TestOffsetToFit(tc::interval(-1.0, 1.0), tc::interval(-10.0, 0.0));
		TestOffsetToFit(tc::interval(-1.0, 1.0), tc::interval(-1.0, 1.0));
		TestOffsetToFit(tc::interval(-1.0, 1.0), tc::interval(0.0, 0.0));

		//time_point
		TestOffsetToFit(tc::interval(AddDays(tp, -1), AddDays(tp, 1)), tc::interval(tp, AddDays(tp, 10)));
		TestOffsetToFit(tc::interval(AddDays(tp, -1), AddDays(tp, 1)), tc::interval(AddDays(tp, -10), tp));
		TestOffsetToFit(tc::interval(AddDays(tp, -1), AddDays(tp, 1)), tc::interval(AddDays(tp, -1), AddDays(tp, 1)));
		TestOffsetToFit(tc::interval(AddDays(tp, -1), AddDays(tp, 1)), tc::interval(tp, tp));
	}
}


namespace {
	template <typename T>
	void AssertNextUp() noexcept {
		T constexpr fInfinity = std::numeric_limits<T>::infinity();
		T constexpr fZero = 0;
		T constexpr fOne = 1;
		_ASSERT(0 < tc::next(fZero));
		_ASSERTEQUAL(tc::next(fZero) / 2, 0);
		_ASSERTEQUAL(tc::next(fOne) - fOne, std::numeric_limits<T>::epsilon());
		_ASSERTEQUAL(tc::next(tc::all_values_interval<T>[tc::hi]), fInfinity);
		_ASSERTEQUAL(tc::next(fInfinity), fInfinity);
	}
}

TC_UNIT_TEST_DEFINE(next_up_is_suitable_for_generating_right_exclusive_intervals) { // TODO C++23 constexpr std::nextafter - Use TC_STATIC_UNIT_TEST_DEFINE
	AssertNextUp<float>();
	AssertNextUp<double>();
}

TC_STATIC_UNIT_TEST_DEFINE(minmax_interval) {
	_ASSERTEQUAL(tc::minmax_interval(tc::vector<int>{1,2,3}), tc::interval(1,3));
}

namespace {
	bool g_bEnableAssertOnCompare=false;

	struct SCompareWithAssert: tc::fn_less {
		using base_=tc::fn_less;
		bool operator()(auto const& lhs, auto const& rhs) const& noexcept {
			_ASSERT(!g_bEnableAssertOnCompare);
			return tc::base_cast<base_>(*this)(lhs, rhs);
		}
	};
}

TC_UNIT_TEST_DEFINE(AssertNoCompareDuringIteration) { // TODO C++26 constexpr std::set - Use TC_STATIC_UNIT_TEST_DEFINE
	tc::set<int, SCompareWithAssert> setn;
	tc::cont_must_insert_range(setn, tc::iota(0, 1000));
	{
		tc_scoped_assign(g_bEnableAssertOnCompare, true);
		tc::for_each(setn, [](auto const& n) noexcept {
			tc::as_mutable(n)+=50;
		}); // no comparison is made during iteration
	}
}

static_assert(std::same_as<tc::interval<int&>, decltype(tc::interval(tc::transform_ref_or_val_tag, std::declval<tc::interval<int*>>(), tc::fn_indirection()))>);
static_assert(std::same_as<tc::interval<int const&>, decltype(tc::interval(tc::ref_or_val_tag, std::declval<int&>(), std::declval<int const&>()))>);
static_assert(std::same_as<tc::interval<int>, decltype(tc::interval(tc::ref_or_val_tag, std::declval<int>(), std::declval<int const&>()))>);
static_assert(tc::safely_convertible_to<tc::interval<int>&, tc::interval<int&>>);

namespace {
	struct SBase {};

	struct SDerived: SBase {};

	TC_DEFINE_ENUM(ETestDenseMap, etestdm, (ONE)(TWO))
}

static_assert(std::same_as<tc::common_reference_t<tc::dense_map<tc::lohi, int>&, tc::dense_map<tc::lohi, double&>>, tc::dense_map<tc::lohi, double>>);
static_assert(std::same_as<tc::common_reference_t<tc::dense_map<tc::lohi, SBase> const&, tc::dense_map<tc::lohi, SDerived&>>, tc::dense_map<tc::lohi, SBase const&>>);
static_assert(std::same_as<tc::common_reference_t<tc::dense_map<tc::lohi, SBase&>, tc::dense_map<tc::lohi, SBase>>, tc::dense_map<tc::lohi, SBase>>);
static_assert(std::same_as<tc::common_reference_t<tc::dense_map<tc::lohi, SBase&>, tc::dense_map<tc::lohi, SBase>&&>, tc::dense_map<tc::lohi, SBase>>);
static_assert(std::same_as<tc::common_reference_t<tc::dense_map<ETestDenseMap, tc::dense_map<tc::lohi, int>>&, tc::dense_map<ETestDenseMap, tc::dense_map<tc::lohi, int const&>>>, tc::dense_map<ETestDenseMap, tc::dense_map<tc::lohi, int const&>>>);
static_assert(std::same_as<tc::common_reference_t<tc::dense_map<tc::lohi, int>&, tc::dense_map<tc::lohi, int const&>>, tc::dense_map<tc::lohi, int const&>>);
static_assert(std::same_as<tc::common_reference_t<tc::dense_map<tc::lohi, int>, decltype(tc::transform(std::declval<tc::dense_map<tc::lohi, double>&>(), std::identity()))>, tc::dense_map<tc::lohi, double>>);
static_assert(std::same_as<tc::common_reference_t<tc::dense_map<tc::lohi, int&>, decltype(tc::transform(std::declval<tc::dense_map<tc::lohi, int>&>(), std::identity()))>, tc::dense_map<tc::lohi, int&>>);
static_assert(std::same_as<tc::common_reference_t<tc::interval<int>&, tc::interval<double&>>, tc::interval<double>>);
static_assert(std::same_as<tc::common_reference_t<tc::interval<SBase> const&, tc::interval<SDerived&>>, tc::interval<SBase const&>>);
static_assert(std::same_as<tc::common_reference_t<tc::interval<SBase&>, tc::interval<SDerived>&>, tc::interval<SBase&>>);
static_assert(std::same_as<tc::common_reference_t<tc::interval<SBase&>, tc::interval<SBase>>, tc::interval<SBase>>);
static_assert(std::same_as<tc::common_reference_t<tc::interval<SBase&>, tc::interval<SBase>&&>, tc::interval<SBase>>);
