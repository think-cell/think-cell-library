// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "../base/assert_defs.h"
#include "append.h"

#include "../unittest.h"
#include "../string/format.h"
#include "../inplace_vector.h"
#include "../range/filter_adaptor.h"
#include "../range/repeat_n.h"

static_assert(tc::appendable<char const*, tc::string<char>>);
static_assert(!tc::appendable<int, tc::string<char>>);
static_assert(tc::appendable<tc::char16 const*, tc::string<char>>);
static_assert(tc::appendable<decltype(tc::as_dec(5)), tc::string<char>>);
static_assert(!tc::appendable<tc::size_proxy<int>, tc::string<char>>);
static_assert(!tc::appendable<tc::vector<int>, tc::string<char>>);
static_assert(!tc::appendable<tc::inplace_vector<int, 3>, tc::string<char>>);
static_assert(!tc::appendable<tc::vector<int>, tc::set<int>>);
static_assert(!tc::appendable<tc::vector<int>, tc::unordered_set<int>>);

TC_UNIT_TEST_DEFINE(nonappendable) {
	tc::vector<int> vecnTest{1, 2, 3};
	auto rngTest1=tc::transform(vecnTest, [](auto const n) noexcept { return n + 1; });
	static_assert(!tc::appendable<decltype(rngTest1), tc::string<char>>);
	auto rngTest2=tc::filter(vecnTest, [](auto const n) noexcept { return n%2==1; });
	static_assert(!tc::appendable<decltype(rngTest2), tc::string<char>>);
}

TC_UNIT_TEST_DEFINE(append_on_dtor) {
	{
		tc::string<char> str;
		tc::append(str, "Hello ");
		{
			tc::make_append_on_dtor(str, "World!");
		}
		_ASSERT(tc::equal(str, "Hello World!"));
	}
	{
		tc::string<char> str;
		{
			tc_auto_cref(a1, tc::make_append_on_dtor(str, "World!"));
			tc_auto_cref(a2, tc::make_append_on_dtor(str, "Hello "));
		}
		_ASSERT(tc::equal(str, "Hello World!"));
	}
}

TC_STATIC_UNIT_TEST_DEFINE(inplace_vector_append) {
	tc::inplace_vector<int, 7> vecn;
	tc::append(vecn, tc::iota(0, 0));
	_ASSERT(tc::empty(vecn));
	tc::append(vecn, tc::iota(0, 3));
	_ASSERT(tc::equal(vecn, tc::iota(0, 3)));
	tc::append(vecn, tc::iota(3, 3));
	_ASSERT(tc::equal(vecn, tc::iota(0, 3)));
	tc::append(vecn, tc::iota(3, 7));
	_ASSERT(tc::equal(vecn, tc::iota(0, 7)));
	_ASSERT(vecn.full());
}

TC_STATIC_UNIT_TEST_DEFINE(make_to_vector_of_nonmovable) {
	struct S: tc::nonmovable {
		int m_n=42;
		constexpr S() = default;
		explicit constexpr S(int n) noexcept: m_n(n) {}
		constexpr S(int n1, int) noexcept: m_n(n1) {}
		constexpr bool operator==(int const n) const& noexcept {
			return m_n==n;
		}
	};

	auto const rng=tc::iota(0, 10);
	_ASSERT(tc::equal(rng, tc::make<tc::vector<S>>(rng)));
	_ASSERT(tc::equal(rng, tc::make<tc::vector<S>>(tc::transform(rng, [](auto n) noexcept { return n; }))));
	_ASSERT(tc::equal(tc::repeat_n(tc::size(rng), 42), tc::make<tc::vector<S>>(tc::transform(rng, [](auto) noexcept { return tc::tie(); }))));
	_ASSERT(tc::equal(rng, tc::make<tc::vector<S>>(tc::transform(rng, [](auto&& n) noexcept { return tc::tie(tc_move_if_owned(n)); }))));
	_ASSERT(tc::equal(rng, tc::make<tc::vector<S>>(tc::transform(rng, [](auto n) noexcept { return tc::make_tuple(n, n+1); }))));

	_ASSERT(tc::equal(tc::make<tc::vector<S>>(tc::repeat_n(1, tc::tie())), tc::single(42)));
	_ASSERT(tc::equal(tc::make<tc::vector<tc::tuple<S>>>(tc::repeat_n(1, tc::tie())), tc::single(42)));
}

TC_STATIC_UNIT_TEST_DEFINE(test_assign_nonmovable) {
	using T = tc::vector<tc::vector<tc::tuple<int, tc::nonmovable>>>;
	T x;
	tc::assign(x, T());
}

namespace {
	consteval auto test_range() noexcept { return tc::concat("a", "bc"); }

	template<bool c_bSupportReserve>
	struct SMockContainer final {
		bool m_bReserved = false;
		bool m_bAppended = false;

		friend constexpr void append_reserve_impl(SMockContainer& cont, auto const& rng) noexcept requires c_bSupportReserve {
			static_assert(std::same_as<decltype(rng), decltype(test_range()) const&>);
			_ASSERT(tc::equal(rng, test_range()));
			_ASSERT(tc::change(cont.m_bReserved, true));
		}

		friend constexpr void append_impl(SMockContainer& cont, auto const& rng, auto const bReserved) noexcept {
			static_assert(std::same_as<decltype(rng), decltype(test_range()) const&>);
			static_assert(decltype(bReserved)::value == c_bSupportReserve);
			_ASSERT(tc::equal(rng, test_range()));
			_ASSERTEQUAL(cont.m_bReserved, c_bSupportReserve);
			_ASSERT(tc::change(cont.m_bAppended, true));
		}
	};
}

TC_STATIC_UNIT_TEST_DEFINE(append_reserve) {
	tc::for_each(tc::all_constants<bool>, []<bool c_bSupportReserve>(tc::constant<c_bSupportReserve>) noexcept {
		SMockContainer<c_bSupportReserve> cont;
		tc::append(cont, test_range());
		_ASSERT(cont.m_bAppended);
	});
}
