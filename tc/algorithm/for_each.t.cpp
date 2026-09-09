// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "append.h"
#include "filter_inplace.h"
#include "../unittest.h"
#include "../base/ref.h"
#include "../range/adjacent_adaptor.h"
#include "../range/ordered_pairs.h"
#include "../container/insert.h"

#include <tuple>

STATICASSERTEQUAL(tc_internal_continue_if_not_break(tc::break_), tc::break_);
STATICASSERTEQUAL(tc_internal_continue_if_not_break(tc::continue_), tc::continue_);
static_assert(std::same_as<decltype(tc_internal_continue_if_not_break(tc::break_)), tc::break_or_continue>);
static_assert(std::same_as<decltype(tc_internal_continue_if_not_break(tc::continue_)), tc::break_or_continue>);
static_assert(std::same_as<decltype(tc_internal_continue_if_not_break(tc::constant<tc::break_>())), tc::constant<tc::break_>>);
static_assert(std::same_as<decltype(tc_internal_continue_if_not_break(tc::constant<tc::continue_>())), tc::constant<tc::continue_>>);
static_assert(std::same_as<decltype(tc_internal_continue_if_not_break(23)), tc::constant<tc::continue_>>);
static_assert(std::same_as<decltype(tc_internal_continue_if_not_break(void())), tc::constant<tc::continue_>>);


//---- for_each ---------------------------------------------------------------------------------------------------------------
namespace {
	struct all_called_mock final {
		all_called_mock() noexcept : m_expect(0), m_index(0), m_break_at(0), m_copyed_or_moved_from(false) {}
		all_called_mock(tc::vector<int> const& v, std::size_t break_at = 0, bool expect_break = true) noexcept
			: m_expect(v),
			  m_index(0),
			  m_break_at((break_at == 0) ? v.size() : break_at),
			  m_expect_break((break_at != 0) && expect_break),
			  m_copyed_or_moved_from(false)
		{}
		all_called_mock(all_called_mock const& copy) noexcept :
			  m_expect(copy.m_expect),
			  m_index(copy.m_index),
			  m_break_at(copy.m_break_at),
			  m_expect_break(copy.m_expect_break),
			  m_copyed_or_moved_from(false)
		{
			copy.m_copyed_or_moved_from = true;
		}
		all_called_mock(all_called_mock&& move) noexcept :
			  m_expect(move.m_expect),
			  m_index(move.m_index),
			  m_break_at(move.m_break_at),
			  m_expect_break(move.m_expect_break),
			  m_copyed_or_moved_from(false)
		{
			move.m_copyed_or_moved_from = true;
		}
		~all_called_mock() {
			mock_reset();
		}

		void mock_reset(tc::vector<int> const& v = tc::empty_range(), std::size_t const break_at = 0, bool expect_break = true) & noexcept {
			if(!m_copyed_or_moved_from && !(m_index == tc::min(m_expect.size(), (m_expect_break) ? m_break_at + 1 : m_expect.size()))) {
				TC_TEST_OUTPUT( << "unexpectedly terminated before index " << m_index
							 << " went to the expected index " << tc::min(m_expect.size(), m_break_at + 1) << '\n');
				_ASSERTEQUAL(m_index, tc::min(m_expect.size(), m_break_at + 1));
			}
			m_index = 0;
			m_expect = v;
			m_break_at = (break_at == 0) ? v.size() : break_at;
			m_expect_break = (break_at != 0) && expect_break;
			m_copyed_or_moved_from = false;
		}

		tc::break_or_continue operator()(int const val) const& noexcept {
			if (m_copyed_or_moved_from) {
				TC_TEST_OUTPUT(<< "used copyed or moved consumer for real work!\n");
			}
			if(!(m_index < m_expect.size())) {
				TC_TEST_OUTPUT( << "unexpectedly called for index " << m_index
							 << " when expect has size " << m_expect.size() << '\n');
				_ASSERT(m_index < m_expect.size());
			}
			if (val != m_expect[m_index]) {
				TC_TEST_OUTPUT( << "unexpected value " << val << " at index " << m_index
							 << ", should be " << m_expect[m_index] << '\n');
				_ASSERTEQUAL(val, m_expect[m_index]);
			}
			++m_index;
			return tc::continue_if(m_index <= m_break_at);
		}

		private:
			tc::vector<int> m_expect;
			mutable std::size_t m_index;
			std::size_t m_break_at;
			bool m_expect_break;
			mutable bool m_copyed_or_moved_from; // so that the copy ctor can mark the copyied from instance
	};

	all_called_mock g_mock;

	void foo(int const i) noexcept { g_mock(i); }

//-----------------------------------------------------------------------------------------------------------------------------
TC_UNIT_TEST_DEFINE( for_each ) {
	using std::placeholders::_1;

	tc_auto_cref(v, tc::make<tc::vector>(tc::iota(1, 11)));
	tc_auto_cref(exp, tc::make<tc::vector>(tc::iota(1, 11)));

	auto gv = tc::make_generator_range(v);

	// call with functor object.
	tc::for_each(v, all_called_mock(exp));
	tc::for_each(gv, all_called_mock(exp));

	// test if break_ works
	tc::for_each(gv, all_called_mock(exp, 5));

	// call with function
	g_mock.mock_reset(exp); tc::for_each(v, foo);
	//g_mock.mock_reset(exp); tc::for_each(gv, foo);
	g_mock.mock_reset(exp); tc::for_each(gv, tc_fn(foo));

	//call with pointer to function
	g_mock.mock_reset(exp); tc::for_each(v, &foo);
	//g_mock.mock_reset(exp); tc::for_each(gv, &foo);

	// call with lambda
	g_mock.mock_reset(exp); tc::for_each(v, [](int const i) noexcept { g_mock(i); });
	g_mock.mock_reset(exp); tc::for_each(gv, [](int const i) noexcept { g_mock(i); });

	// Todo: call with mem func, std::function and bind
}


//---- test break behavior  ---------------------------------------------------------------------------------------------------
	struct iterate final {
		tc::break_or_continue generator_break_consumer_break(tc::function_ref< tc::break_or_continue(int) noexcept > func) const& noexcept {
			for(int i = 1; i<11; ++i) {
				if(func(i) == tc::break_) { return tc::break_; }
			}
			return tc::continue_;
		}

		tc::break_or_continue generator_break_consumer_nobreak(tc::function_ref<void (int) noexcept> func) const& noexcept {
			for(int i = 1; i<11; ++i) {
				func(i);
			}
			return tc::continue_;
		}

		void generator_nobreak_consumer_nobreak(tc::function_ref<void (int) noexcept> func) const& noexcept {
			for(int i = 1; i<11; ++i) {
				func(i);
			}
			return;
		}

		void generator_nobreak_consumer_break_correct(tc::function_ref< tc::break_or_continue(int) noexcept > func) const& noexcept {
			for(int i = 1; i<11; ++i) {
				if(func(i) == tc::break_) { return; }
			}
			return;
		}

		void generator_nobreak_consumer_break_incorrect(tc::function_ref< tc::break_or_continue(int) noexcept > func) const& noexcept {
			for(int i = 1; i<11; ++i) {
				func(i);
			}
			return;
		}
	};

	struct consumer_break /*final*/ {
		consumer_break(tc::vector<int> const& v, std::size_t break_at = 0, bool expect_break = true) noexcept : m_mock(v, break_at, expect_break) {}

		tc::break_or_continue operator()(int const i) const& noexcept { return m_mock(i); }
		private:
			all_called_mock m_mock;
	};

	struct consumer_nobreak /*final*/ {
		consumer_nobreak(tc::vector<int> const& v, std::size_t break_at = 0, bool expect_break = true) noexcept : m_mock(v, break_at, expect_break) {}

		void operator()(int const i) const& noexcept { m_mock(i); }

		private:
			all_called_mock m_mock;
	};

//-----------------------------------------------------------------------------------------------------------------------------
TC_UNIT_TEST_DEFINE( break_behavior ) {
	tc_auto_cref(exp, tc::make<tc::vector>(tc::iota(1, 11)));

	// call on various implicit ranges
	tc::for_each([](auto&& func) noexcept { return iterate().generator_break_consumer_break(tc_move_if_owned(func)); }, consumer_break(exp, 4));
	tc::for_each([](auto&& func) noexcept { return iterate().generator_break_consumer_nobreak(tc_move_if_owned(func)); }, consumer_nobreak(exp, 5, false));
	tc::for_each([](auto&& func) noexcept { iterate().generator_nobreak_consumer_nobreak(tc_move_if_owned(func)); }, consumer_nobreak(exp, 6, false));

	// these two are undefined and must not compile
//	tc::for_each([](auto&& func) noexcept { iterate().generator_nobreak_consumer_break_correct(tc_move_if_owned(func)); }, all_called_mock(exp, 7));
//	tc::for_each([](auto&& func) noexcept { iterate().generator_nobreak_consumer_break_incorrect(tc_move_if_owned(func)); }, all_called_mock(exp, 8, false));
}

TC_STATIC_UNIT_TEST_DEFINE(for_each_adjacent_tuple_deref) {
	struct lr_overloads final{
		std::array<int,3> m_n;

		constexpr lr_overloads() noexcept {
			tc::at(m_n, 0) = 0;
			tc::at(m_n, 1) = 0;
			tc::at(m_n, 2) = 0;
		}

		constexpr void operator()(int const&, int const&, int const&) & noexcept { ++tc::at(m_n, 0);}
		constexpr void operator()(int&&, int const&, int const&) & noexcept { ++tc::at(m_n, 1); }
		constexpr void operator()(int&&, int&&, int&&) & noexcept { ++tc::at(m_n, 2); }
	};

	tc::vector<int> vecn{0,0,0,0,0};
	tc::for_each(
		tc::adjacent<3>(vecn),
		[](int& n0, int& n1, int& n2) noexcept {
			++n0;
			++n1;
			++n2;
		}
	);

	TC_TEST_RANGE_EQUAL(
		vecn,
		tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,3,2,1))
	);

	int nTransforms = 0;
	tc::for_each(
		tc::adjacent<3>(
			tc::transform(
				vecn,
				[&](int const n) noexcept {++nTransforms; return n;}
			)
		),
		[](int,int,int) noexcept {}
	);
	_ASSERTEQUAL(nTransforms,5);

	{
		lr_overloads overloads;
		tc::for_each(
			tc::adjacent<3>(vecn),
			std::ref(overloads)
		);

		TC_TEST_RANGE_EQUAL(overloads.m_n, tc_as_constexpr(tc::make_array(tc::aggregate_tag, 3,0,0)));
	}

	{
		lr_overloads overloads;
		tc::for_each(
			tc::adjacent<3>(
				tc::transform(vecn, [](int const n) noexcept {return n;})
			),
			std::ref(overloads)
		);

		TC_TEST_RANGE_EQUAL(overloads.m_n, tc_as_constexpr(tc::make_array(tc::aggregate_tag, 0,2,1)));
	}
}

TC_STATIC_UNIT_TEST_DEFINE(ordered_pairs) {
	_ASSERT(tc::equal(
		tc::ordered_pairs(tc::make_array(tc::aggregate_tag, 1,2,3,4)),
		tc::make_array(tc::aggregate_tag,
			tc::make_tuple(1, 2), tc::make_tuple(1, 3), tc::make_tuple(1, 4),
			tc::make_tuple(2, 3), tc::make_tuple(2, 4),
			tc::make_tuple(3, 4)
		)
	));
	_ASSERT(tc::empty(tc::ordered_pairs(tc::make_empty_range<int>())));
	_ASSERT(tc::empty(tc::ordered_pairs(tc::single(1))));
}

//-----------------------------------------------------------------------------------------------------------------------------

static_assert(std::same_as<tc::range_output_t<tc::tuple<int, double&, int, char&&>>, boost::mp11::mp_list<int, double&, char>>);
static_assert(std::same_as<tc::range_output_t<tc::tuple<int, double&, int, char&&>&>, boost::mp11::mp_list<int&, double&, char&>>);
static_assert(std::same_as<tc::range_output_t<std::pair<int, double&>>, boost::mp11::mp_list<int, double&>>);
static_assert(std::same_as<tc::range_output_t<std::pair<int, int>&>, boost::mp11::mp_list<int&>>);
static_assert(std::same_as<tc::range_output_t<std::pair<int, int&>&>, boost::mp11::mp_list<int&>>);
static_assert(std::same_as<tc::range_output_t<std::pair<int*, int*>>, boost::mp11::mp_list<int*>>);

TC_STATIC_UNIT_TEST_DEFINE(for_each_tuple) {
	static auto constexpr CheckTuple = [](auto&& tpl) noexcept {
		int i = 0;
		tc::for_each(tc_move_if_owned(tpl), [&](auto&& x) {
			switch_no_default(i++) {
#pragma push_macro("CASE")
#define CASE(k, type, val) \
		case k: \
			if constexpr(std::same_as<tc::remove_rvalue_reference_t<decltype(x)>, tc::remove_rvalue_reference_t<decltype(val)>>) { \
				_ASSERTEQUAL(x, TC_FWD(val)); \
			} else { \
				_ASSERTFALSE; \
			} \
			break;

				CASE(0, int, 3)
				CASE(1, double, tc::as_lvalue(1.4))
				CASE(2, int, 59)
				CASE(3, char, std::move('f'))
#pragma pop_macro("CASE")
			}
		});
		_ASSERTEQUAL(i, tc::size(tpl));
	};

	CheckTuple(tc::tuple<int, double&, int, char&&>{3, tc::as_lvalue(1.4), 59, std::move('f')});
	CheckTuple(std::tuple<int, double&, int, char&&>{3, tc::as_lvalue(1.4), 59, std::move('f')});
	CheckTuple(std::pair<int, double&>{3, tc::as_lvalue(1.4)});
}

//-----------------------------------------------------------------------------------------------------------------------------
TC_STATIC_UNIT_TEST_DEFINE(for_each_mp_list) {
	auto i = 0;
	tc::for_each(boost::mp11::mp_list<int, float, char>{}, [&]<typename T>(std::type_identity<T>) {
		switch_no_default(i) {
		case 0:
			_ASSERT(std::same_as<T, int>);
			break;
		case 1:
			_ASSERT(std::same_as<T, float>);
			break;
		case 2:
			_ASSERT(std::same_as<T, char>);
			break;
		}
		++i;
	});

	i = 0;
	tc::for_each(tc::zip(boost::mp11::mp_list<int, float, char>{}, boost::mp11::mp_list<int*, float*, char*>{}), [&]<typename T>(std::type_identity<T>, std::type_identity<T*>) {
		switch_no_default(i) {
		case 0:
			_ASSERT(std::same_as<T, int>);
			break;
		case 1:
			_ASSERT(std::same_as<T, float>);
			break;
		case 2:
			_ASSERT(std::same_as<T, char>);
			break;
		}
		++i;
	});

	i = 0;
	tc::for_each(tc::enumerate(boost::mp11::mp_list<int, float, char>{}), [&]<int I, typename T>(tc::constant<I>, std::type_identity<T>) {
		_ASSERTEQUAL(I, i);
		switch_no_default(i) {
		case 0:
			_ASSERT(std::same_as<T, int>);
			break;
		case 1:
			_ASSERT(std::same_as<T, float>);
			break;
		case 2:
			_ASSERT(std::same_as<T, char>);
			break;
		}
		++i;
	});
}
}
