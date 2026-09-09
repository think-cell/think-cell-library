// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "../base/assert_defs.h"
#include "../unittest.h"
#include "../algorithm/compare.h"
#include "../algorithm/append.h"
#include "../array.h"
#include "../string/format.h"
#include "../container/insert.h"

#include "concat_adaptor.h"
#include "filter_adaptor.h"
#include "make_range.h"
#include "reverse_adaptor.h"

struct non_empty_generator {
	template<typename Func> constexpr void operator()(Func func) const noexcept { func(1); }
};

TC_STATIC_UNIT_TEST_DEFINE(concat_void_generator_test) {
	auto rng = tc::concat(
		non_empty_generator(),
		tc::single(5)
	);

	tc::vector<int> vecn;
	auto const PushBack = [&](int const n) noexcept { tc::cont_emplace_back(vecn, n); };

	tc::for_each(rng, PushBack);
	tc::for_each(tc::as_const(rng), PushBack);
	tc::for_each(tc_move(rng), PushBack);

	TC_TEST_RANGE_EQUAL(vecn, tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1, 5, 1, 5, 1, 5)));
}

TC_STATIC_UNIT_TEST_DEFINE(concat_break_or_continue_generator_test) {
	auto rng = tc::concat(
		tc::single(2),
		tc::make_generator_range(tc::make<tc::vector>(tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1, 3)))),
		tc::single(5)
	);

	tc::vector<int> vecn;
	auto const PushBack = [&](int const n) noexcept { tc::cont_emplace_back(vecn, n); return tc::continue_if(1 != n); };

	tc::for_each(rng, PushBack);
	tc::for_each(tc::as_const(rng), PushBack);
	tc::for_each(tc_move(rng), PushBack);

	TC_TEST_RANGE_EQUAL(vecn, tc_as_constexpr(tc::make_array(tc::aggregate_tag, 2, 1, 2, 1, 2, 1)));
}

TC_STATIC_UNIT_TEST_DEFINE(concat_tuple_test) {
	auto const rng = tc::concat(tc::make_range(1, 2, 3), tc::empty_range(), tc::make_range('a'), tc::empty_range(), tc::make_range(4, 5));
	static_assert(tc::tuple_range<decltype(rng)>);
	STATICASSERTEQUAL(tc::constexpr_size<decltype(rng)>(), 6);
	auto [a, b, c, d, e, f] = rng;
	_ASSERTEQUAL(a, 1);
	_ASSERTEQUAL(b, 2);
	_ASSERTEQUAL(c, 3);
	_ASSERTEQUAL(d, 'a');
	_ASSERTEQUAL(e, 4);
	_ASSERTEQUAL(f, 5);
}

namespace {
	void concat_tuple_element_tests() noexcept {
		using rng = decltype(tc::concat(
			std::declval<std::array<int, 1>>(), std::declval<std::array<int, 1>&>(), std::declval<std::array<int, 1> const&>(), tc::transform(std::declval<std::array<int, 1>&>(), tc_fn(tc_move_always)),
			std::declval<tc::tuple<int>>(), std::declval<tc::tuple<int&>>(), std::declval<tc::tuple<int const&>>(), std::declval<tc::tuple<int&&>>()
		));
		static_assert(tc::tuple_range<rng>);

		// aggregated
		static_assert(std::same_as<decltype(tc::at<0>(std::declval<rng&>())), int&>);
		static_assert(std::same_as<decltype(tc::at<0>(std::declval<rng const&>())), int const&>);
		static_assert(std::same_as<decltype(tc::at<0>(std::declval<rng&&>())), int&&>);
		static_assert(std::same_as<decltype(tc::at<0>(std::declval<rng const&&>())), int const&&>);
		static_assert(std::same_as<std::tuple_element_t<0, rng>, int>);
		static_assert(std::same_as<std::tuple_element_t<0, rng const>, int const>);

		// mutable lvalue
		static_assert(std::same_as<decltype(tc::at<1>(std::declval<rng&>())), int&>);
		static_assert(std::same_as<decltype(tc::at<1>(std::declval<rng const&>())), int&>);
		static_assert(std::same_as<decltype(tc::at<1>(std::declval<rng&&>())), int&>);
		static_assert(std::same_as<decltype(tc::at<1>(std::declval<rng const&&>())), int&>);
		static_assert(std::same_as<std::tuple_element_t<1, rng>, int&>);
		static_assert(std::same_as<std::tuple_element_t<1, rng const>, int&>);

		// const lvalue
		static_assert(std::same_as<decltype(tc::at<2>(std::declval<rng&>())), int const&>);
		static_assert(std::same_as<decltype(tc::at<2>(std::declval<rng const&>())), int const&>);
		static_assert(std::same_as<decltype(tc::at<2>(std::declval<rng&&>())), int const&>);
		static_assert(std::same_as<decltype(tc::at<2>(std::declval<rng const&&>())), int const&>);
		static_assert(std::same_as<std::tuple_element_t<2, rng>, int const&>);
		static_assert(std::same_as<std::tuple_element_t<2, rng const>, int const&>);

		// rvalue
		static_assert(std::same_as<decltype(tc::at<3>(std::declval<rng&>())), int&&>);
		static_assert(std::same_as<decltype(tc::at<3>(std::declval<rng const&>())), int&&>);
		static_assert(std::same_as<decltype(tc::at<3>(std::declval<rng&&>())), int&&>);
		static_assert(std::same_as<decltype(tc::at<3>(std::declval<rng const&&>())), int&&>);
		static_assert(std::same_as<std::tuple_element_t<3, rng>, int&&>);
		static_assert(std::same_as<std::tuple_element_t<3, rng const>, int&&>);

		// aggregated tuple
		static_assert(std::same_as<decltype(tc::at<4>(std::declval<rng&>())), int&>);
		static_assert(std::same_as<decltype(tc::at<4>(std::declval<rng const&>())), int const&>);
		static_assert(std::same_as<decltype(tc::at<4>(std::declval<rng&&>())), int&&>);
		static_assert(std::same_as<decltype(tc::at<4>(std::declval<rng const&&>())), int const&&>);
		static_assert(std::same_as<std::tuple_element_t<4, rng>, int>);
		static_assert(std::same_as<std::tuple_element_t<4, rng const>, int const>);

		// mutable lvalue in tuple
		static_assert(std::same_as<decltype(tc::at<5>(std::declval<rng&>())), int&>);
		static_assert(std::same_as<decltype(tc::at<5>(std::declval<rng const&>())), int&>);
		static_assert(std::same_as<decltype(tc::at<5>(std::declval<rng&&>())), int&>);
		static_assert(std::same_as<decltype(tc::at<5>(std::declval<rng const&&>())), int&>);
		static_assert(std::same_as<std::tuple_element_t<5, rng>, int&>);
		static_assert(std::same_as<std::tuple_element_t<5, rng const>, int&>);

		// const lvalue in tuple
		static_assert(std::same_as<decltype(tc::at<6>(std::declval<rng&>())), int const&>);
		static_assert(std::same_as<decltype(tc::at<6>(std::declval<rng const&>())), int const&>);
		static_assert(std::same_as<decltype(tc::at<6>(std::declval<rng&&>())), int const&>);
		static_assert(std::same_as<decltype(tc::at<6>(std::declval<rng const&&>())), int const&>);
		static_assert(std::same_as<std::tuple_element_t<6, rng>, int const&>);
		static_assert(std::same_as<std::tuple_element_t<6, rng const>, int const&>);

		// rvalue in tuple
		static_assert(std::same_as<decltype(tc::at<7>(std::declval<rng&>())), int&>);
		static_assert(std::same_as<decltype(tc::at<7>(std::declval<rng const&>())), int&>);
		static_assert(std::same_as<decltype(tc::at<7>(std::declval<rng&&>())), int&&>);
		static_assert(std::same_as<decltype(tc::at<7>(std::declval<rng const&&>())), int&&>);
		static_assert(std::same_as<std::tuple_element_t<7, rng>, int&&>);
		static_assert(std::same_as<std::tuple_element_t<7, rng const>, int&&>);
	}
}

TC_STATIC_UNIT_TEST_DEFINE(concat_index_test) {
	auto rng = tc::concat(
		tc_as_constexpr(tc::make_array(tc::aggregate_tag, 2, 3, 4)),
		tc::single(1),
		tc::single(5)
	);

	_ASSERTEQUAL(tc::at(rng, 4), 5);
	_ASSERTEQUAL(tc::reverse_at(rng, 4), 2);

	auto it = tc::begin_next<tc::return_border>(rng, 2);
	_ASSERTEQUAL(*(it + 2), 5);
	_ASSERTEQUAL(*(it - 2), 2);
	_ASSERTEQUAL(*(tc::begin_next<tc::return_border>(rng, 4) - 2), 4);

	_ASSERTEQUAL(tc::end(rng)-tc::begin(rng), 5);
	_ASSERTEQUAL(tc::begin(rng)-tc::end(rng), -5);


	tc::vector<int> vecn;
	VERIFYEQUAL(tc::break_, tc::for_each(
		tc::filter(
			tc::reverse(
				tc::concat(
					tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1, 3, 4)),
					tc::single(1),
					tc::single(5)
				)),
			[](int const i) noexcept { return i % 2 == 1; }
		),
		[&](int const i) noexcept { tc::cont_emplace_back(vecn, i); return tc::continue_if(3 != i); }
	));

	TC_TEST_RANGE_EQUAL(vecn, tc_as_constexpr(tc::make_array(tc::aggregate_tag, 5, 1, 3)));
	TC_TEST_RANGE_LENGTH(rng, 5);
}

TC_STATIC_UNIT_TEST_DEFINE(concat_with_empty_test) {
	auto rng = tc::concat(
		tc::make_empty_range<int>(),
		tc::concat(
			tc::single(1),
			tc::single(2)
		),
		tc::concat(
			tc::single(3),
			tc::single(4)
		)
	);

	_ASSERTEQUAL(*tc::begin(rng), 1);
	TC_TEST_RANGE_LENGTH(rng, 4);
}

TC_STATIC_UNIT_TEST_DEFINE(concat_different_value_types_test) {
	struct S {
		int m_i;
	};

	auto rng =
		tc::concat(
			tc::single(1),
			tc_as_constexpr(tc::make_array(tc::aggregate_tag, S{2}, S{3}, S{4})),
			tc::single(5)
		);

	struct SFunctor {
		tc::vector<int> m_vec;

		constexpr void operator()(int const i) & noexcept { tc::cont_emplace_back(m_vec, i); }
		constexpr void operator()(S s) & noexcept { tc::cont_emplace_back(m_vec, s.m_i); }
	} functor;

	tc::for_each(rng, std::ref(functor));

	TC_TEST_RANGE_EQUAL(functor.m_vec, tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1, 2, 3, 4, 5)));
}

TC_STATIC_UNIT_TEST_DEFINE(concat_empty_test) {
	auto rng = tc::concat(tc::make_empty_range<int>(), tc::make_empty_range<int>());
	_ASSERTEQUAL(tc::begin(rng), tc::end(rng));
}

TC_STATIC_UNIT_TEST_DEFINE(concat_shallow_const_test) {
	tc::vector<int> vecn{1};
	auto const rng = tc::concat(vecn, vecn);
	static_assert(std::same_as<decltype(*tc::begin(rng)), int&>);

	*tc::begin(rng) = 2;
	TC_TEST_RANGE_EQUAL(rng, tc_as_constexpr(tc::make_array(tc::aggregate_tag, 2, 2)));
}

TC_STATIC_UNIT_TEST_DEFINE(concat_deep_const_test) {
	auto const rng = tc::concat(tc::single(1), tc::single(2));

	static_assert(std::same_as<decltype(*tc::begin(rng)), int const&>);

	_ASSERTEQUAL(*tc::begin(rng), 1);
}

TC_STATIC_UNIT_TEST_DEFINE(ConcatAdvanceToEndIterator) {
	{
		tc::vector<int> vecn(1, 0);
		tc::discard(tc::begin_next<tc::return_border>(tc::concat(vecn, vecn), tc::size(vecn) * 2));

		auto rng = tc::concat(vecn,vecn);
		auto it = tc::begin(rng);
		it +=2;
		_ASSERTEQUAL(tc::end(rng), it);
		it += 0;
		it -= 2;
		_ASSERTEQUAL(tc::begin(rng), it);
	}

	tc::vector<int> vecn(2,0);
	tc::vector<int> vecnEmpty;
	auto rng = tc::concat(vecn, vecnEmpty);
	auto it = tc::begin(rng);
	++it; ++it;
	auto it2 = tc::begin(rng);
	it2 += 2;
	_ASSERTEQUAL(it, it2);
	_ASSERTEQUAL(tc::end(rng), it);
	it += 0;
}

TC_STATIC_UNIT_TEST_DEFINE(concat_flattening) {
	tc::vector<int> vecn1{1,2,3};
	tc::vector<int> vecn2{4,5};
	tc::vector<int> vecn3{6,7,8};
	tc::vector<int> vecn4{9};
	tc::vector<int> vecnRhs{1,2,3,4,5,6,7,8,9};
	auto const rng = tc::concat(vecn1, tc::empty_range(), vecn2, tc::concat(tc::empty_range(), vecn3, tc::empty_range(), vecn4, tc::empty_range()));
	_ASSERT(tc::equal(rng, vecnRhs));
	auto const rng2 = tc::concat(vecn1, vecn2, vecn3, vecn4);
	static_assert(std::same_as<decltype(rng), decltype(rng2)>);
	static_assert(std::same_as<decltype(tc::concat(tc::empty_range(), tc::empty_range())), tc::empty_range>);
	static_assert(std::same_as<decltype(tc::concat(vecn1, tc::empty_range())), decltype((vecn1))>);
}

namespace
{
	TC_HAS_EXPR(decrement_operator, (T), --std::declval<T&>());

	template<typename Derived>
	struct forward_range_base : tc::range_iterator_from_index<Derived, int> {
		TC_DEFINE_THIS_TYPE;
		int values[3] = { 0, 1, 2 };
		static consteval bool c_bHasStashingIndex() noexcept { return false; }
		TC_STATIC_OVERRIDE(begin_index)() const -> int { return 0; }
		TC_STATIC_OVERRIDE(end_index)() const -> int { return 3; }
		TC_STATIC_OVERRIDE(increment_index)(int& i) const -> void { ++i; }
		TC_STATIC_OVERRIDE(dereference_index)(int i) -> int& { return values[i]; }
		TC_STATIC_OVERRIDE(dereference_index)(int i) const -> int const& { return values[i]; }
	};

	struct forward_range : forward_range_base<forward_range> {};

	struct bidir_range : forward_range_base<bidir_range> {
		using Derived = bidir_range;
		TC_DEFINE_THIS_TYPE;
		TC_STATIC_FINAL(decrement_index)(int& i) const -> void { --i; }
	};

	[[maybe_unused]] void concat_iterator_auto_traversal_static_tests() noexcept {
		// Any concatenation which includes a forward-traversal range should be forward-traversal
		{
			auto rng = tc::concat(forward_range(), forward_range());
			static_assert(tc::forward_range<decltype(rng)>);
			static_assert(!tc::bidirectional_range<decltype(rng)>);
		}
		{
			auto rng = tc::concat(forward_range(), bidir_range());
			static_assert(tc::forward_range<decltype(rng)>);
			static_assert(!tc::bidirectional_range<decltype(rng)>);
		}
		{
			auto rng = tc::concat(bidir_range(), forward_range());
			static_assert(tc::forward_range<decltype(rng)>);
			static_assert(!tc::bidirectional_range<decltype(rng)>);
		}

		// A concatenation of bidirectional ranges should be bidirectional
		{
			auto rng = tc::concat(bidir_range(), bidir_range());
			static_assert(tc::bidirectional_range<decltype(rng)>);
			static_assert(!tc::random_access_range<decltype(rng)>);
		}
	}
}

static_assert(std::same_as<char, tc::range_value_t<decltype(tc::concat("abc", "def"))>>);
static_assert(std::same_as<char, tc::range_value_t<decltype(tc::concat("abc", tc::as_dec(10)))>>);
static_assert(std::same_as<char, tc::range_value_t<decltype(tc::concat(tc::as_dec(10), "abc", tc::string<char>("de")))>>);
static_assert(std::same_as<char, tc::range_value_t<decltype(tc::concat(tc::as_dec(10), "abc", tc::concat("xy", tc::as_dec(5)), tc::string<char>("de")))>>);
static_assert(std::same_as<int, tc::range_value_t<decltype(tc::transform(tc::concat("ab", tc_utf16("cd")), tc::fn_static_cast<int>()))>>);
static_assert(!tc::has_range_value<decltype(tc::concat("xy", tc::as_dec(5), L"a"))>);
static_assert(!tc::has_range_value<decltype(tc::concat("abc", tc::as_dec(10), tc::concat("xy", tc::as_dec(5), L"a"), tc::string<char>("de")))>);
static_assert(tc::has_range_value<decltype(tc::concat(tc::as_dec(5), tc::as_dec(10)))>);
static_assert(!tc::has_range_value<decltype(tc::transform(tc::concat("ab", tc_utf16("cd")), tc::fn_increment()))>);

static_assert(tc::empty_type<decltype(tc::concat(tc::literal_range_of<1, 2, 3>, tc::empty_range(), tc::literal_range_of<'a', 'b', 'c'>))>);

