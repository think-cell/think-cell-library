// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "../base/assert_defs.h"
#include "../unittest.h"
#include "../container/container.h" // tc::vector
#include "../interval.h"
#include "subrange.h"
#include "range_return.h"
#include "union_adaptor.h"
#include "unique_range_adaptor.h"
#include "intersection_adaptor.h"

#include <type_traits>
#include <string_view> // for test only

namespace {
	// non-borrowed ranges are subranges
	static_assert(std::same_as<tc::slice_t<std::string>, tc::no_adl::slice_range<std::string>>);
	// borrowed range are iterator_ranges
	static_assert(std::same_as<tc::slice_t<std::string&>, tc::no_adl::iterator_range<std::string::iterator>>);
	static_assert(std::same_as<tc::slice_t<std::string_view>, tc::no_adl::iterator_range<std::string_view::iterator>>);
	static_assert(std::same_as<tc::slice_t<std::string_view&>, tc::no_adl::iterator_range<std::string_view::iterator>>);
	// unwrapping
	static_assert(std::same_as<tc::slice_t<tc::no_adl::slice_range<std::string>>, tc::no_adl::slice_range<std::string>>);
	static_assert(std::same_as<tc::slice_t<tc::no_adl::take_range<std::string>>, tc::no_adl::slice_range<std::string>>);
	static_assert(std::same_as<tc::slice_t<tc::no_adl::drop_range<std::string>>, tc::no_adl::slice_range<std::string>>);
	static_assert(std::same_as<tc::slice_t<tc::no_adl::slice_range<std::string>&>, tc::no_adl::iterator_range<std::string::iterator>>);
	static_assert(std::same_as<tc::slice_t<tc::span<char const>>, tc::span<char const>>);
	static_assert(std::same_as<tc::slice_t<tc::span<char const>&>, tc::span<char const>>);

	// non-borrowed ranges are take subranges
	static_assert(std::same_as<tc::take_t<std::array<char, 5>>, tc::no_adl::take_range<std::array<char, 5>>>); // std::string has optimized take
	// borrowed ranges are iterator ranges
	static_assert(std::same_as<tc::take_t<std::string&>, tc::no_adl::iterator_range<std::string::iterator>>);
	static_assert(std::same_as<tc::take_t<std::string_view>, tc::no_adl::iterator_range<std::string_view::iterator>>);
	static_assert(std::same_as<tc::take_t<std::string_view&>, tc::no_adl::iterator_range<std::string_view::iterator>>);
	// unwrapping
	static_assert(std::same_as<tc::take_t<tc::no_adl::slice_range<std::string>>, tc::no_adl::slice_range<std::string>>);
	static_assert(std::same_as<tc::take_t<tc::no_adl::take_range<std::string>>, tc::no_adl::take_range<std::string>>);
	static_assert(std::same_as<tc::take_t<tc::no_adl::drop_range<std::string>>, tc::no_adl::slice_range<std::string>>);

	// non-borrowed ranges are drop subranges
	static_assert(std::same_as<tc::drop_t<std::array<char, 5>>, tc::no_adl::drop_range<std::array<char, 5>>>); // std::string has optimized drop
	// borrowed ranges are iterator ranges
	static_assert(std::same_as<tc::drop_t<std::string&>, tc::no_adl::iterator_range<std::string::iterator>>);
	static_assert(std::same_as<tc::drop_t<std::string_view>, tc::no_adl::iterator_range<std::string_view::iterator>>);
	static_assert(std::same_as<tc::drop_t<std::string_view&>, tc::no_adl::iterator_range<std::string_view::iterator>>);
	// unwrapping
	static_assert(std::same_as<tc::drop_t<tc::no_adl::slice_range<std::string>>, tc::no_adl::slice_range<std::string>>);
	static_assert(std::same_as<tc::drop_t<tc::no_adl::take_range<std::string>>, tc::no_adl::slice_range<std::string>>);
	static_assert(std::same_as<tc::drop_t<tc::no_adl::drop_range<std::string>>, tc::no_adl::drop_range<std::string>>);

	// end sentinel
	static_assert(std::same_as<decltype(tc::take(tc::as_c_str("abc"), tc::zero_termination_sentinel{})), const char*&&>);
	static_assert(std::same_as<decltype(tc::drop(tc::as_c_str("abc"), tc::zero_termination_sentinel{})), tc::empty_range>);
	static_assert(tc::empty_type<std::default_sentinel_t>, "optimization must also work for default_sentinel_t");

	TC_STATIC_UNIT_TEST_DEFINE( subrange_array ) {

		int arr[4] = {1,2,3,4};
		auto arr_rng = tc::slice_by_interval(arr, tc::interval(1, 3));

		tc::discard(tc::implicit_cast<tc::no_adl::iterator_range<int*>>(arr_rng));
		tc::discard(tc::implicit_cast<tc::no_adl::iterator_range<int const*>>(arr_rng));
	}


	TC_STATIC_UNIT_TEST_DEFINE( const_subrange_char_ptr ) {
		tc::no_adl::iterator_range<char const*> rng_common("test");
		TC_TEST_RANGE_EQUAL(rng_common, "test");

		tc::no_adl::iterator_range<char const*, tc::zero_termination_sentinel> rng_sentinel{tc::implicit_cast<char const*>("test")};
		TC_TEST_RANGE_EQUAL(rng_sentinel, "test");
	}

	//-------------------------------------------------------------------------------------------------------------------------

	using SRVI = tc::slice_t<tc::vector<int>&>;
	using CSRVI = tc::slice_t<tc::vector<int> const&>;

	using SSRVI = tc::slice_t<tc::slice_t<tc::vector<int>&>>;
	using CSSRVI = tc::slice_t<tc::slice_t<tc::vector<int> const&>>;

	static_assert(tc::safely_constructible_from<CSRVI, SRVI&>);
	static_assert(tc::safely_constructible_from<SRVI, SRVI&>);

	TC_UNIT_TEST_DEFINE( const_subrange ) {
		tc::vector<int> v;
		auto srvi = tc::sliceable(v);
		[[maybe_unused]] auto csrvi = tc::sliceable(tc::as_const(v));

		[[maybe_unused]] SRVI non_const_rng(srvi);
		[[maybe_unused]] CSRVI const_rng(srvi);
	}

	TC_UNIT_TEST_DEFINE( sub_subrange_rvalue ) {

		tc::vector<int> v;

		auto srvi = tc::sliceable(v);
		auto csrvi = tc::sliceable(tc::as_const(v));

		auto ssrvi = tc::sliceable(tc::sliceable(v));
		auto cssrvi = tc::sliceable(tc::sliceable(tc::as_const(v)));

		static_assert(std::same_as<decltype(ssrvi), decltype(srvi)>, "Sub-sub-range does not flatten to sub-range (decltype)");
		static_assert(std::same_as<decltype(cssrvi), decltype(csrvi)>, "const sub-sub-range does not flatten to const sub-range (decltype)");
	}

	TC_UNIT_TEST_DEFINE( sub_subrange_lvalue ) {

		tc::vector<int> v;

		auto srvi = tc::sliceable(v);
		auto csrvi = tc::sliceable(tc::as_const(v));

		auto ssrvi = tc::sliceable(srvi);
		auto cssrvi = tc::sliceable(csrvi);

		// sanity checks
		static_assert(std::same_as<decltype(srvi), SRVI>, "slice_t gives wrong result");
		static_assert(std::same_as<decltype(csrvi), CSRVI>, "slice_t gives wrong result");
		static_assert(std::same_as<decltype(ssrvi), SSRVI>, "slice_t gives wrong result");
		static_assert(std::same_as<decltype(cssrvi), CSSRVI>, "slice_t gives wrong result");

		// the actual test
		static_assert(std::same_as<decltype(ssrvi), decltype(srvi)>, "Sub-sub-range does not flatten to sub-range");
		static_assert(std::same_as<decltype(cssrvi), decltype(csrvi)>, "const sub-sub-range does not flatten to const sub-range");
	}

	TC_UNIT_TEST_DEFINE( sub_subrange_index ) {

		tc_auto_cref(v, tc::make<tc::vector>(tc::iota(1, 10)));
		tc_auto_cref(exp36, tc::make<tc::vector>(tc::iota(4, 7)));

		auto sr = tc::sliceable(v);
		auto csr = tc::sliceable(tc::as_const(v));

		// use range_difference to specify bounds
		auto ssr1 = tc::slice_by_interval(sr, tc::interval(3, 6));
		auto cssr1 = tc::slice_by_interval(csr, tc::interval(3, 6));

		static_assert(std::same_as<decltype(ssr1), decltype(sr)>, "Sub-sub-range does not flatten to sub-range");
		static_assert(std::same_as<decltype(cssr1), decltype(csr)>, "const sub-sub-range does not flatten to const sub-range");

	}

	TC_STATIC_UNIT_TEST_DEFINE(union_range_tests) {
		TC_TEST_RANGE_EQUAL(
			tc::union_range(
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,4)),
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 2,3))
			),
			tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,3,4))
		);

		TC_TEST_RANGE_EQUAL(
			tc::union_range(
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 4,2,0)),
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 3,2,1)),
				[](int const lhs, int const rhs) noexcept {return tc::compare(rhs,lhs);}
			),
			tc_as_constexpr(tc::make_array(tc::aggregate_tag, 4,3,2,1,0))
		);

		_ASSERTEQUAL(
			*tc::upper_bound<tc::return_border>(
				tc::union_range(
					tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,4)),
					tc_as_constexpr(tc::make_array(tc::aggregate_tag, 2,3))
				),
				2
			),
			3
		);

		{
			auto rng = tc::union_range(
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,3,3,4,4,5)),
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,1,1,3,4,4,4))
			);

			TC_TEST_RANGE_EQUAL(
				rng,
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,1,1,2,3,3,4,4,4,5))
			);

			{
				auto it = tc::lower_bound<tc::return_border>(rng,3);
				_ASSERTEQUAL(*it,3);
				_ASSERTEQUAL(*tc::prev(it), 2);
				_ASSERTEQUAL(*tc::next(it), 3);
			}
			{
				auto it = tc::upper_bound<tc::return_border>(rng,1);
				_ASSERTEQUAL(*it,2);
				_ASSERTEQUAL(*--it, 1);
				_ASSERTEQUAL(*--it, 1);
				_ASSERTEQUAL(*--it, 1);
			}
		}
		{
			auto rng = tc::union_range(
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,1,1,1,1,1,1,1,1)),
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,1))
			);
			auto it = tc::lower_bound<tc::return_border>(rng,1);
			_ASSERTEQUAL(*it,1);
		}
	}

	TC_STATIC_UNIT_TEST_DEFINE(union_range_generator) {
		TC_TEST_RANGE_EQUAL(
			tc::union_range(
				[](auto sink) noexcept -> tc::break_or_continue {
					tc_return_if_break(tc::yield(sink, 1))
					tc_return_if_break(tc::yield(sink, 3))
					tc_return_if_break(tc::yield(sink, 5))
					return tc::continue_;
				},
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 2,6))
			),
			tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,3,5,6))
		);

		tc::vector<double> vecf = {1,3,5};
		tc::for_each(
			tc::union_range(
				tc::make_generator_range(vecf),
				vecf
			),
			[](double& d) noexcept {d += 0.1;}
		);

		TC_TEST_RANGE_EQUAL(
			vecf,
			tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1.1,3.1,5.1))
		);
	}

	TC_STATIC_UNIT_TEST_DEFINE(subrange_with_tranform) {

		tc::vector<int> vecn{1,2,3};
		auto rgntrnsfn = tc::transform(vecn, [](int const n) noexcept {return n*n;});

		TC_TEST_RANGE_EQUAL(
			tc::slice(rgntrnsfn, tc::begin(rgntrnsfn), tc::end(rgntrnsfn)),
			tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,4,9))
		);

		TC_TEST_RANGE_EQUAL(
			tc::untransform(tc::slice(rgntrnsfn, tc::begin(rgntrnsfn), tc::end(rgntrnsfn))),
			tc_as_constexpr(tc::make_array(tc::aggregate_tag,  1, 2, 3 ))
		);

		TC_TEST_RANGE_EQUAL(
			tc::untransform(tc::equal_range(tc::transform(vecn, [](int const n) noexcept {return n*n; }), 4)),
			tc::single(2)
		);

		{
			auto rng = tc::transform(tc::filter(vecn, [](int const n) noexcept {return n<3;}), [](int const n) noexcept {return n*n; });

			TC_TEST_RANGE_EQUAL(
				tc::untransform(tc::equal_range(rng, 4)),
				tc::single(2)
			);
		}

		{
			// r-value transform with l-value range
			auto&& rng = tc::untransform(tc::transform(vecn, [](int const n) noexcept {return n*n;}));
			_ASSERTEQUAL(tc::size(vecn), 3);
			_ASSERTEQUAL(std::addressof(*tc::begin(rng)), std::addressof(*tc::begin(vecn)));
			static_assert(std::is_lvalue_reference<decltype(rng)>::value);
			static_assert(!std::is_const<std::remove_reference_t<decltype(rng)>>::value);
			TC_TEST_RANGE_EQUAL(
				rng,
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,3))
			);
		}

		{
			// r-value transform with l-value const range
			auto&& rng = tc::untransform(tc::transform(tc::as_const(vecn), [](int const n) noexcept {return n*n;}));
			_ASSERTEQUAL(tc::size(vecn), 3);
			_ASSERTEQUAL(std::addressof(*tc::begin(rng)), std::addressof(*tc::begin(vecn)));
			static_assert(std::is_lvalue_reference<decltype((rng))>::value);
			static_assert(std::is_const<std::remove_reference_t<decltype(rng)>>::value);
			TC_TEST_RANGE_EQUAL(
				rng,
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,3))
			);
		}

		{
			// r-value transform with r-value range
			auto rng = tc::untransform(tc::transform(tc::vector<int>{1, 2, 3}, [](int const n) noexcept {return n*n;}));
			static_assert(std::same_as<decltype(rng),tc::vector<int>>);
			TC_TEST_RANGE_EQUAL(
				rng,
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,3))
			);
		}

		{
			// l-value transform of l-value-range
			auto trnsfrng = tc::transform(vecn, [](int const n) noexcept {return n*n;});

			auto&& rng = tc::untransform(trnsfrng);
			_ASSERTEQUAL(tc::size(vecn), 3);
			_ASSERTEQUAL(std::addressof(*tc::begin(rng)), std::addressof(*tc::begin(vecn)));
			static_assert(std::is_lvalue_reference<decltype(rng)>::value);
			static_assert(!std::is_const<std::remove_reference_t<decltype(rng)>>::value);
			TC_TEST_RANGE_EQUAL(
				rng,
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,3))
			);
		}

		{
			// l-value transform of const l-value-range
			auto const trnsfrng = tc::transform(tc::as_const(vecn), [](int const n) noexcept {return n*n;});

			auto&& rng = tc::untransform(trnsfrng);
			_ASSERTEQUAL(tc::size(vecn), 3);
			_ASSERTEQUAL(std::addressof(*tc::begin(rng)), std::addressof(*tc::begin(vecn)));
			static_assert(std::is_lvalue_reference<decltype(rng)>::value);
			static_assert(std::is_const<std::remove_reference_t<decltype(rng)>>::value);
			TC_TEST_RANGE_EQUAL(
				rng,
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,3))
			);
		}

		{
			// l-value transform of const l-value-range
			auto trnsfrng = tc::transform(tc::as_const(vecn), [](int const n) noexcept {return n*n;});

			auto&& rng = tc::untransform(trnsfrng);
			_ASSERTEQUAL(tc::size(vecn), 3);
			_ASSERTEQUAL(std::addressof(*tc::begin(rng)), std::addressof(*tc::begin(vecn)));
			static_assert(std::is_lvalue_reference<decltype(rng)>::value);
			static_assert(std::is_const<std::remove_reference_t<decltype(rng)>>::value);
			TC_TEST_RANGE_EQUAL(
				rng,
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,3))
			);
		}

		{
			// l-value transform of r-value range
			auto trnsfrng = tc::transform(tc::vector<int>{1, 2, 3}, [](int const n) noexcept {return n*n; });
			auto&& rng = tc::untransform(trnsfrng);
			_ASSERTEQUAL(
				std::addressof(*tc::begin(trnsfrng).element_base()),
				std::addressof(*tc::begin(rng))
			);
			static_assert(std::is_lvalue_reference<decltype(rng)>::value);
			static_assert(!std::is_const<std::remove_reference_t<decltype(rng)>>::value);
			TC_TEST_RANGE_EQUAL(
				rng,
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,3))
			);
		}
		{
			// const l-value transform of r-value range
			auto const trnsfrng = tc::transform(tc::vector<int>{1, 2, 3}, [](int const n) noexcept {return n*n; });
			auto&& rng = tc::untransform(trnsfrng);
			_ASSERTEQUAL(
				std::addressof(*tc::begin(trnsfrng).element_base()),
				std::addressof(*tc::begin(rng))
			);
			static_assert(std::is_lvalue_reference<decltype(rng)>::value);
			static_assert(std::is_const<std::remove_reference_t<decltype(rng)>>::value);
			TC_TEST_RANGE_EQUAL(
				rng,
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,3))
			);
		}
	}

	TC_STATIC_UNIT_TEST_DEFINE(Unique_Ranges) {
		tc::vector<int> vecn{1,2,3,3,5,5,7};

		{
			std::initializer_list<int> const rngExpected[] = { // extends life-time of underlying arrays
				{1},
				{2},
				{3,3},
				{5,5},
				{7}
			};

			{
				auto it = tc::begin(rngExpected);
				tc::for_each(
					tc::adjacent_unique_range(vecn),
					[&](auto const& subrng) noexcept {
						TC_TEST_RANGE_EQUAL(subrng, *it);
						++it;
					}
				);
				_ASSERTEQUAL(tc::end(rngExpected), it);
			}

			{
				auto it = tc::begin(rngExpected);
				tc::for_each(
					tc::adjacent_unique_range(tc::as_const(vecn)),
					[&](auto const& subrng) noexcept {
						TC_TEST_RANGE_EQUAL(subrng, *it);
						++it;
					}
				);
				_ASSERTEQUAL(tc::end(rngExpected), it);
			}
		}

		static auto constexpr Pred = [](int const lhs, int const rhs) noexcept {
			return tc::constexpr_abs(lhs-rhs) <=1;
		};

		{
			std::initializer_list<int> const rngExpected[] = { // extends life-time of underlying arrays
				{1,2},
				{3,3},
				{5,5},
				{7}
			};
			auto it = tc::begin(rngExpected);
			tc::for_each(
				tc::front_unique_range(vecn, Pred),
				[&](auto const& subrng) noexcept {
					TC_TEST_RANGE_EQUAL(subrng, *it);
					++it;
				}
			);
			_ASSERTEQUAL(tc::end(rngExpected), it);
		}

		{
			std::initializer_list<int> const rngExpected[] = { // extends life-time of underlying arrays
				{1,2,3,3},
				{5,5},
				{7}
			};
			auto it = tc::begin(rngExpected);
			tc::for_each(
				tc::adjacent_unique_range(vecn, Pred),
				[&](auto const& subrng) noexcept {
					TC_TEST_RANGE_EQUAL(subrng, *it);
					++it;
				}
			);
			_ASSERTEQUAL(tc::end(rngExpected), it);
		}
	}

	TC_STATIC_UNIT_TEST_DEFINE(difference_range) {
		TC_TEST_RANGE_EQUAL(
			tc::difference(
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,2,4,7,8,8,11,11)),
				tc_as_constexpr(tc::make_array(tc::aggregate_tag, 2,3,4,8,8))
			),
			tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,7,11,11))
		);
	}

	TC_UNIT_TEST_DEFINE(difference_unordered_set) { // TODO C++26 constexpr std::unordered_set - Use TC_STATIC_UNIT_TEST_DEFINE
		tc::unordered_set<int> setn1;
		tc::assign(setn1, tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,3,4,5,6,7,8,9,10,11)));

		tc::unordered_set<int> setn2;
		tc::assign(setn2, tc_as_constexpr(tc::make_array(tc::aggregate_tag, 10,9,8,7,6,5,4,3,2,1)));

		TC_TEST_RANGE_EQUAL(
			tc::set_difference(setn1, setn2),
			tc::single(11)
		);

		tc::vector<int> vecn;
		tc::for_each(tc::set_intersect(setn1, setn2), [&](int const n) noexcept {
			vecn.emplace_back(n);
		});

		TC_TEST_RANGE_EQUAL(
			tc::sort(vecn),
			tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,3,4,5,6,7,8,9,10))
		);
	}

	TC_STATIC_UNIT_TEST_DEFINE(tc_unique) {
		TC_TEST_RANGE_EQUAL(
			tc::adjacent_unique(tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,2,4,7,8,8,11,11))),
			tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,4,7,8,11))
		);

		TC_TEST_RANGE_EQUAL(
			tc::reverse(tc::adjacent_unique(tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,2,4,7,8,8,11,11)))),
			tc_as_constexpr(tc::make_array(tc::aggregate_tag, 11,8,7,4,2,1))
		);

		TC_TEST_RANGE_EQUAL(
			tc::transform(
				tc::adjacent_unique(
					tc::make_range_of_iterators(tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,2,3,3,3,4,7,8,8,11,11))),
					tc::projected(tc::equal_to, tc::fn_indirection())
				),
				tc::fn_indirection()
			),
			tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,3,4,7,8,11))
		);

		TC_TEST_RANGE_EQUAL(
			tc::transform(
				tc::reverse(tc::adjacent_unique(
					tc::make_range_of_iterators(tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,2,3,3,3,4,7,8,8,11,11))),
					tc::projected(tc::equal_to, tc::fn_indirection())
				)),
				tc::fn_indirection()
			),
			tc_as_constexpr(tc::make_array(tc::aggregate_tag, 11,8,7,4,3,2,1))
		);

		tc::vector<int> vecn{1,1,2,2};
		auto rngunique = tc::adjacent_unique(vecn);
		auto it = tc::begin(rngunique);
		auto itvec = it.element_base();
		_ASSERTEQUAL(*itvec, 1);
		_ASSERTEQUAL(*(++itvec), 1);
		_ASSERTEQUAL(*(++itvec), 2);

		_ASSERTEQUAL(*it, 1);
		_ASSERTEQUAL(*(++it), 2);
		_ASSERTEQUAL(*(--it), 1);
		_ASSERTEQUAL(tc::begin(rngunique), it);

	}

#ifdef TC_CHECKS
	struct MovingInt final {
		int m_n;

		constexpr MovingInt(int n) noexcept : m_n(n)
		{}

		constexpr MovingInt(MovingInt&& other) noexcept : m_n(other.m_n)
		{
			other.m_n = 0;
		}

		constexpr MovingInt(MovingInt const&) = delete;
		constexpr MovingInt& operator=(MovingInt& other) = delete;

		constexpr MovingInt& operator=(MovingInt&& other) & noexcept {
			m_n = other.m_n;
			if (&other.m_n != &m_n) {
				other.m_n = 0;
			}
			return *this;
		}

		constexpr operator int() const& noexcept {return m_n;}
	};
#endif

	TC_STATIC_UNIT_TEST_DEFINE(tc_unique_inplace) {
		tc::vector<MovingInt> vecmn; // list initializtion not possible with move-only element type
		tc::cont_emplace_back(vecmn, 1);
		tc::cont_emplace_back(vecmn, 1);
		tc::cont_emplace_back(vecmn, 1);
		tc::cont_emplace_back(vecmn, 2);
		tc::cont_emplace_back(vecmn, 2);
		tc::cont_emplace_back(vecmn, 2);
		tc::cont_emplace_back(vecmn, 3);
		tc::cont_emplace_back(vecmn, 4);
		tc::cont_emplace_back(vecmn, 4);
		tc::adjacent_unique_inplace(vecmn);

		TC_TEST_RANGE_EQUAL(
			vecmn,
			tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2,3,4))
		);
	}

	TC_IF_MSVC_WORKAROUND_ELSE(TC_UNIT_TEST_DEFINE, TC_STATIC_UNIT_TEST_DEFINE)( take_first_sink ) { // TC_STATIC_UNIT_TEST_DEFINE triggers C2131: expression did not evaluate to a constant - failure was caused by control reaching the end of a constexpr function
		static auto constexpr rngn = [](auto sink) noexcept {
			for(int i=0;;++i) { tc_return_if_break(tc::yield(sink, i)) }
		};

		_ASSERTEQUAL(tc::for_each(tc::begin_next<tc::return_take>(rngn), [](int) noexcept {}), tc::continue_);
		_ASSERTEQUAL(tc::for_each(tc::begin_next<tc::return_take>(rngn), [](int) noexcept { return tc::break_; }), tc::break_);
		_ASSERT(tc::equal(tc_as_constexpr(tc::make_array(tc::aggregate_tag, 0,1,2,3)), tc::begin_next<tc::return_take>(rngn, 4)));

		auto rngch = tc::concat("123", [](auto&& sink) noexcept { return tc::for_each("456", tc_move_if_owned(sink)); });

		struct assert_no_single_char_sink /*final*/ {
			auto operator()(char) const& noexcept { _ASSERTFALSE; return tc::construct_default_or_terminate<tc::break_or_continue>(); }
			constexpr auto chunk(tc::span<char const> str) const& noexcept { return tc::constant<tc::continue_>(); }
		};
		_ASSERTEQUAL(tc::for_each(tc::begin_next<tc::return_take>(rngch, 4), assert_no_single_char_sink()), tc::continue_);
		_ASSERT(tc::equal("1234", tc::begin_next<tc::return_take>(rngch, 4)));
	}

	TC_STATIC_UNIT_TEST_DEFINE( drop_first_sink ) {
		static auto constexpr rngn = [](auto sink) noexcept {
			for(int i=0; i < 7;++i) { tc_return_if_break(tc::yield(sink, i)) }
			return tc::continue_;
		};

		_ASSERTEQUAL(tc::for_each(tc::begin_next<tc::return_drop>(rngn), [](int) noexcept {}), tc::continue_);
		_ASSERTEQUAL(tc::for_each(tc::begin_next<tc::return_drop>(rngn), [](int) noexcept { return tc::break_; }), tc::break_);
		_ASSERT(tc::equal(tc_as_constexpr(tc::make_array(tc::aggregate_tag, 4,5,6)), tc::begin_next<tc::return_drop>(rngn, 4)));

		auto rngch = tc::begin_next<tc::return_drop>(tc::concat("123", [](auto&& sink) noexcept { return tc::for_each("456", tc_move_if_owned(sink)); }), 2);

		struct assert_no_single_char_sink /*final*/ {
			auto operator()(char) const& noexcept { _ASSERTFALSE; return tc::construct_default_or_terminate<tc::break_or_continue>(); }
			constexpr auto chunk(tc::span<char const> str) const& noexcept { return tc::constant<tc::continue_>(); }
		};
		_ASSERTEQUAL(tc::for_each(rngch, assert_no_single_char_sink()), tc::continue_);
		_ASSERT(tc::equal("3456", rngch));
	}

	TC_STATIC_UNIT_TEST_DEFINE( span_from_subrange ) {
		tc::string<char> str("1234");
		_ASSERTEQUAL( tc::begin(tc::as_span(tc::begin_next<tc::return_drop>(str, 2))), tc::begin(tc::begin_next<tc::return_drop>(tc::as_span(str), 2)) );
		_ASSERTEQUAL( tc::end(tc::as_span(tc::begin_next<tc::return_take>(str, 2))), tc::end(tc::begin_next<tc::return_take>(tc::as_span(str), 2)) );
	}
#ifndef __clang__
	namespace {
		struct STestPtrs {
			constexpr STestPtrs(char const* itBegin,char const* itEnd): m_itBegin(itBegin),m_itEnd(itEnd) {}

			char const* m_itBegin;
			char const* m_itEnd;
		};
	}

	TC_STATIC_UNIT_TEST_DEFINE( constexpr_ptr_to_string_literal_runtime_bug ) {
		// https://developercommunity.visualstudio.com/content/problem/900648/codegen-constexpr-pointer-to-trailing-zero-on-stri.html
		// Visual Studio 2017/2019 will fire at run time if we disable string pooling by setting /GF-.
		constexpr char const* str = "abcde";
		constexpr STestPtrs ptrs(tc::ptr_begin(str), tc::ptr_end(str));
		static_assert(tc::begin(str)==ptrs.m_itBegin);
		static_assert(tc::end(str)==ptrs.m_itEnd);
		_ASSERTEQUAL(tc::begin(str), ptrs.m_itBegin); // run time compare
		_ASSERTEQUAL(tc::end(str), ptrs.m_itEnd);  // run time compare
	}
#endif

	TC_STATIC_UNIT_TEST_DEFINE(and_then) {
		static auto constexpr fn = [](auto const n) noexcept {return n+1;};
		std::optional<int> on(12);

		auto n1=tc::and_then(on, fn);
		static_assert(std::same_as<decltype(n1), int>);
		_ASSERTEQUAL(n1, 13);

		on=std::nullopt;
		auto n2=tc::and_then(on, fn);
		static_assert(std::same_as<decltype(n2), int>);
		_ASSERTEQUAL(n2,0);

		struct X{ int const n; };
		struct Y{ X const* px; };
		struct Z{ Y const* py; };

		X const x{ 23 };
		Y const y{ &x };
		Z const z{ &y };

		auto n3=tc::and_then(&z, tc_member(.py), tc_member(.px), tc_member(.n));
		static_assert(std::same_as<decltype(n3), int>);
		_ASSERTEQUAL(n3, 23);

		Z const* pz=nullptr;
		auto n4=tc::and_then(pz, tc_member(.py), tc_member(.px), tc_member(.n));
		static_assert(std::same_as<decltype(n4), int>);
		_ASSERTEQUAL(n4, 0);
	}

}

STATICASSERTEQUAL( sizeof(tc::span<int>), 2 * sizeof(int*) );
static_assert( std::is_nothrow_default_constructible<tc::span<int>>::value );
static_assert( std::is_trivially_destructible<tc::span<int>>::value );
static_assert( std::is_trivially_copy_constructible<tc::span<int>>::value );
static_assert( std::is_trivially_move_constructible<tc::span<int>>::value );
static_assert( std::is_trivially_copy_assignable<tc::span<int>>::value );
static_assert( std::is_trivially_move_assignable<tc::span<int>>::value );
static_assert( std::is_trivially_copyable<tc::span<int>>::value );

namespace {
	struct stable_index_on_move_test_range : tc::slice_t<tc::span<char const>> {
		void take_inplace(char const*) = delete;
		void drop_inplace(char const*) = delete;
	};
	struct unstable_index_on_move_test_range : tc::slice_t<tc::span<char const>> {
		void take_inplace(char const*) = delete;
		void drop_inplace(char const*) = delete;
	};
}
template <>
constexpr auto tc::enable_stable_index_on_move<stable_index_on_move_test_range> = true;

static_assert(!std::is_trivially_copy_constructible<tc::slice_t<stable_index_on_move_test_range>>::value); // slice of range with stable index on move cannot be trivially copied
static_assert(std::is_trivially_move_constructible<tc::slice_t<stable_index_on_move_test_range>>::value); // but moved

static_assert(!std::is_trivially_move_constructible<tc::slice_t<unstable_index_on_move_test_range>>::value); // slice of range without stable index on move cannot be trivially moved
static_assert(std::is_move_constructible<tc::slice_t<unstable_index_on_move_test_range>>::value); // but non-trivially

namespace {
	TC_IF_GCC_ELSE(TC_UNIT_TEST_DEFINE, TC_STATIC_UNIT_TEST_DEFINE)( subrange_index_translation ) { // GCC: error: 'this' is not a constant expression
		TC_TEST_RANGE_EQUAL("est", []() noexcept {
			tc::string<char> str = "Test";
			return tc::begin_next<tc::return_drop>(tc_move(str));
		}());
	}

	TC_STATIC_UNIT_TEST_DEFINE( subrange_xcode_copy_elision_bug ) {
		// This will not work without workarounds in subrange due to the codegen bug https://feedbackassistant.apple.com/feedback/16020768.
		auto vec = tc::make<tc::vector>(tc::begin_next<tc::return_take>(
			tc::make_array<unsigned char>(tc::aggregate_tag, 1, 2, 3, 4),
			3
		));
		TC_TEST_RANGE_EQUAL(vec, (tc::literal_range_of<1, 2, 3>));
	}
}
