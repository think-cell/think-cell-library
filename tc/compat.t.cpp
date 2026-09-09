// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "base/assert_defs.h"
#include "unittest.h"
#include "container/container.h" // tc::vector
#include "container/insert.h"
#include "range/filter_adaptor.h"
#include "algorithm/append.h"

#include <array>

namespace lookup {
	struct NoBegin final {};
}

namespace {
	using HasStdBegin = tc::vector<int>;
	using HasNoBegin = lookup::NoBegin;

	static_assert(tc::range_with_iterators<HasStdBegin>);
	static_assert(!tc::range_with_iterators<HasNoBegin>);

	struct TransFilterTest final {
		template <typename T>
		struct wrapped final {
			explicit wrapped(T const& t) noexcept : m_t(t) {}
			T getT() const& noexcept { return m_t; }

			T m_t;
		};

		using wrapped_long = wrapped<long>;
		static bool filter35( wrapped_long const& wl ) noexcept { return wl.getT() == 3 || wl.getT() == 5; }
		static std::size_t transf_times_100( wrapped_long const& wl ) noexcept { std::size_t color = wl.getT() * 100; return color; }

		using WlList = tc::vector< wrapped_long > const&;
		//using WlList = tc::vector< wrapped_long >;        // works!
		WlList getWlList() const& noexcept { return m_list; }

		using WlFilterdList = tc::filter_adaptor<decltype(&filter35), WlList>;
		auto getWlFilterdList() const& return_decltype_noexcept( tc::filter(getWlList(), &filter35) )

		// This is where it gets weird, as soon as you somehow use has_range_iterator<WlFilterdList> (here at class scope)
		// things go crashing down, even though has_range_iterator<WlFilterdList> is perfectly fine one line later at function scope

		using WlFilterdTransformedList = tc::transform_adaptor<decltype(&transf_times_100), WlFilterdList>; static_assert(tc::range_with_iterators<WlFilterdList>);
		//using WlFilterdTransformedList = transform_adaptor<decltype(&transf_times_100), WlFilterdList, tc::range_with_iterators<WlFilterdList>>;
		//using WlFilterdTransformedList = transform_adaptor<decltype(&transf_times_100), WlFilterdList>;
		WlFilterdTransformedList getWlFilterdTransformedList() const& noexcept {
			static_assert(tc::range_with_iterators<WlFilterdList>);
			static_assert(tc::range_with_iterators<WlFilterdTransformedList>);

			return  tc::transform(getWlFilterdList(), &transf_times_100 );
		}

		TransFilterTest() noexcept {
			tc_auto_cref(list, tc::make<tc::vector<wrapped_long>>(tc::iota(1, 7)));
			m_list = list;
		}

		private:
			tc::vector<wrapped_long> m_list;
	};


TC_UNIT_TEST_DEFINE( TransFilterTest ) {

	TransFilterTest t;
	[[maybe_unused]] tc_auto_cref( res, t.getWlFilterdTransformedList() );

	tc_auto_cref(original, tc::make<tc::vector>(tc::make_array(tc::aggregate_tag, std::size_t(300), std::size_t(500))));
}

TC_UNIT_TEST_DEFINE(std_range_traits_compat) {
	tc_auto_cref(original, tc::make<tc::vector<unsigned long>>(tc::iota(1, 9)));
	tc_auto_cref(exp, tc::make<tc::vector<unsigned long>>(tc::make_array(tc::aggregate_tag, 2,4,6,8)));

	auto fr = tc::filter(original, [](unsigned long const i) noexcept { return i%2==0; });

	static_assert(std::same_as<decltype(std::begin(fr)), decltype(tc::begin(fr))>);
}

struct inner final {
	inner(int id) noexcept : i(id) {}
	int id() const& noexcept { return i*100; }
private:
	friend struct free_id;
	int i;
};

struct free_id final { int operator()(inner const& in) const& noexcept { return in.id(); } };
struct filter_stub final { bool operator()(tc::unused) const& noexcept { return true; } };

struct outer final {
	tc::vector<inner> m_in;

	outer() noexcept {
		tc_auto_cref(tmp, tc::make<tc::vector<inner>>(tc::iota(1, 9)));
		m_in = tmp;
	}

	auto trans_range() & noexcept {
		return tc::filter( tc::transform(tc::as_const(m_in), free_id()), filter_stub() );
	}
};

TC_UNIT_TEST_DEFINE( deduce_traits ) {
	tc_auto_cref(exp, tc::make<tc::vector>(tc::make_array(tc::aggregate_tag, 100,200,300,400,500,600,700,800)));
	outer o;

	auto trange = tc::filter(tc::transform(tc::as_const(o.m_in), free_id()), filter_stub());
	TC_TEST_RANGE_EQUAL( exp, trange );

	tc::vector<int> res;
	tc::for_each( o.trans_range(), [&](int const id) noexcept { tc::cont_emplace_back(res, id); } );
	TC_TEST_RANGE_EQUAL(exp, res);
}

}
