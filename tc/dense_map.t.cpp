// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "base/assert_defs.h"
#include "unittest.h"
#include "dense_map.h"
#include "enumset.h"

static_assert( std::convertible_to<tc::array<int&, 1>, tc::array<int&, 1>>);
static_assert(!std::convertible_to<tc::array<int&, 2>, tc::array<int&, 1>>);
static_assert(!std::convertible_to<tc::array<int&, 1>, tc::array<int&, 2>>);

TC_DEFINE_ENUM(
	MyEnum,
	myenum,
	(ONE)(TWO)
)

struct NonCopyNonMoveable {
	NonCopyNonMoveable(NonCopyNonMoveable const&) = delete;
	NonCopyNonMoveable(NonCopyNonMoveable&&) = delete;

	constexpr NonCopyNonMoveable(int) noexcept {}
};

TC_STATIC_UNIT_TEST_DEFINE(dense_map_with_non_moveable_type) {

	[[maybe_unused]] tc::dense_map<MyEnum, NonCopyNonMoveable> anoncopy(tc::fill_tag, 17);

	static_assert(
		tc::econstructionFORBIDDEN==tc::construction_restrictiveness<NonCopyNonMoveable, NonCopyNonMoveable&&>(),
		"not forbidden...?"
	);
	static_assert(
		!std::is_move_constructible<tc::dense_map<MyEnum, NonCopyNonMoveable>>::value,
		"Is  move constructible"
	);

	[[maybe_unused]] auto const asanoncopy = tc::make<std::array<std::array<NonCopyNonMoveable, 2>, 2>>(tc::fill_tag, tc::fill_tag, 17);

	[[maybe_unused]] tc::dense_map<
		MyEnum,
		tc::dense_map<MyEnum, NonCopyNonMoveable>
	> aanoncopy(tc::fill_tag, tc::fill_tag, 17);

	static_cast<void>(myenumONE);
	static_cast<void>(myenumTWO);

	// https://developercommunity.visualstudio.com/t/chained-copy-elision-with-function-resul/1404507
	[[maybe_unused]] auto anoncopyFromTransform = tc::make_dense_map<MyEnum>(47, 11).transform([](int const n) noexcept {
		return NonCopyNonMoveable(n);
	});
}

TC_STATIC_UNIT_TEST_DEFINE(test_dense_map_recursive_transform) {
	auto const dm = tc::make_dense_map<MyEnum>(5, 10);
	auto const dm2 = dm.transform([](auto const n) noexcept { return n * 0.5; });
	_ASSERTEQUAL(dm2[myenumONE], 2.5);
	_ASSERTEQUAL(dm2[myenumTWO], 5);

	auto const dm3 = tc::make_dense_map<MyEnum>(tc::make_dense_map<bool>(5, 10), tc::make_dense_map<bool>(3, 6));
	auto const dm4 = dm3.transform<1>([](auto const n) noexcept { return n * 0.5; });
	_ASSERTEQUAL(dm4[myenumONE][false], 2.5);
	_ASSERTEQUAL(dm4[myenumONE][true], 5);
	_ASSERTEQUAL(dm4[myenumTWO][false], 1.5);
	_ASSERTEQUAL(dm4[myenumTWO][true], 3);
}

namespace {
	constexpr tc::dense_map<MyEnum, int> c_anEvaluatesInOrder(tc::func_tag, std::ref(tc::as_lvalue([n = 0](auto const e) mutable noexcept {
		return n++ | tc::to_underlying(e) << 4;
	})));
	static_assert( 0x00 == c_anEvaluatesInOrder[myenumONE] );
	static_assert( 0x11 == c_anEvaluatesInOrder[myenumTWO] );
}

TC_STATIC_UNIT_TEST_DEFINE(test_dense_map_recursive_func_tag) {
	tc::dense_map<MyEnum, tc::dense_map<MyEnum, tc::dense_map<bool, int>>> aaan(tc::func_tag, [n = 0](auto e1, auto e2, bool const b3) mutable noexcept {
		return n++ | tc::to_underlying(e1) << 6 | tc::to_underlying(e2) << 5 | tc::to_underlying(b3) << 4;
	});

	_ASSERTEQUAL( aaan[myenumONE][myenumONE][false], 0x00 );
	_ASSERTEQUAL( aaan[myenumONE][myenumONE][true], 0x11 );
	_ASSERTEQUAL( aaan[myenumONE][myenumTWO][false], 0x22 );
	_ASSERTEQUAL( aaan[myenumONE][myenumTWO][true], 0x33 );
	_ASSERTEQUAL( aaan[myenumTWO][myenumONE][false], 0x44 );
	_ASSERTEQUAL( aaan[myenumTWO][myenumONE][true], 0x55 );
	_ASSERTEQUAL( aaan[myenumTWO][myenumTWO][false], 0x66 );
	_ASSERTEQUAL( aaan[myenumTWO][myenumTWO][true], 0x77 );
}

TC_STATIC_UNIT_TEST_DEFINE(test_dense_map_enumset_as_key) {
	constexpr tc::dense_map<tc::enumset<MyEnum>, int> dm(1,2,3,4);
	static_assert(dm[tc::empty_range()] == 1);
	static_assert(dm[tc::enumset<MyEnum>(myenumONE)] == 2);
	static_assert(dm[tc::enumset<MyEnum>(myenumTWO)] == 3);
	static_assert(dm[myenumONE | myenumTWO] == 4);
	_ASSERT(tc::equal(dm, tc::iota(1, 5)));
}

#if 0
TC_UNIT_TEST_DEFINE(test_dense_map_transform_move) {
	auto const dm = tc::dense_map<MyEnum, int>(1,2).transform([](int&& n) noexcept {
		return n;
	});
	_ASSERT(tc::equal(dm, tc::iota(1, 3)));
}
#endif

TC_UNIT_TEST_DEFINE(test_make_array_from_range) {
	constexpr int an0[] = {1, 2};
	auto constexpr an1 = tc::make_array(an0);
	static_assert(tc::equal(an0, an1));
	constexpr int an2[] ={1, 2, 3, 4, 5};
	auto constexpr an3 = tc::make_array(an2);
	static_assert(tc::equal(an2, an3));
	constexpr int an4[] ={1};
	auto constexpr an5 = tc::make_array(an4);
	static_assert(tc::equal(an4, an5));

	static_assert(tc::equal(an0, tc::make_array<2>(tc::make_generator_range(an0))));
}

TC_UNIT_TEST_DEFINE(test_dense_map_with_ordering_key) {
	{
		constexpr tc::dense_map<std::weak_ordering, int> an(1, 2, 3);
		static_assert(1 == an[std::weak_ordering::less]);
		static_assert(2 == an[std::weak_ordering::equivalent]);
		static_assert(3 == an[std::weak_ordering::greater]);
		static_assert(tc::equal(an, tc::iota(1, tc::size(an) + 1)));
	}
	{
		constexpr tc::dense_map<std::partial_ordering, int> an(1, 2, 3, 4);
		static_assert(1 == an[std::partial_ordering::less]);
		static_assert(2 == an[std::partial_ordering::equivalent]);
		static_assert(3 == an[std::partial_ordering::greater]);
		static_assert(4 == an[std::partial_ordering::unordered]);
		static_assert(tc::equal(an, tc::iota(1, tc::size(an) + 1)));
	}
}

TC_STATIC_UNIT_TEST_DEFINE(dense_map_tuple) {
	using T = tc::tuple<bool, MyEnum>;
	auto constexpr dm = tc::make_dense_map<T>(1,2,3,4);
	_ASSERTEQUAL((dm[T{false, myenumONE}]), 1);
	_ASSERTEQUAL((dm[T{false, myenumTWO}]), 2);
	_ASSERTEQUAL((dm[T{true, myenumONE}]), 3);
	_ASSERTEQUAL((dm[T{true, myenumTWO}]), 4);
	_ASSERT(tc::equal(dm, tc::iota(1, 5)));
	_ASSERT(tc::equal(tc::all_values<T>(), tc::make_array(tc::aggregate_tag, T{false, myenumONE}, T{false, myenumTWO}, T{true, myenumONE}, T{true, myenumTWO})));

	static_assert(std::same_as<decltype(tc::all_constants<MyEnum>), tc::tuple<tc::constant<myenumONE>, tc::constant<myenumTWO>> const>);

	static_assert(std::same_as<decltype(tc::all_constants<tc::tuple<MyEnum, MyEnum>>), tc::tuple<
		tc::constant<tc::make_tuple(myenumONE, myenumONE)>,
		tc::constant<tc::make_tuple(myenumONE, myenumTWO)>,
		tc::constant<tc::make_tuple(myenumTWO, myenumONE)>,
		tc::constant<tc::make_tuple(myenumTWO, myenumTWO)>
	> const>);
}

TC_STATIC_UNIT_TEST_DEFINE(dense_map_dense_map) {
	tc::dense_map<
		tc::dense_map<MyEnum, MyEnum>,
		tc::dense_map<MyEnum, MyEnum>
	> dmdm(tc::func_tag, [](auto dm) noexcept {
		tc::reverse_inplace(dm);
		return dm;
	});
	_ASSERTEQUAL(TC_FWD(dmdm[{myenumONE, myenumONE}][myenumONE]), myenumONE);
	_ASSERTEQUAL(TC_FWD(dmdm[{myenumONE, myenumONE}][myenumTWO]), myenumONE);
	_ASSERTEQUAL(TC_FWD(dmdm[{myenumONE, myenumTWO}][myenumONE]), myenumTWO);
	_ASSERTEQUAL(TC_FWD(dmdm[{myenumONE, myenumTWO}][myenumTWO]), myenumONE);
	_ASSERTEQUAL(TC_FWD(dmdm[{myenumTWO, myenumONE}][myenumONE]), myenumONE);
	_ASSERTEQUAL(TC_FWD(dmdm[{myenumTWO, myenumONE}][myenumTWO]), myenumTWO);
	_ASSERTEQUAL(TC_FWD(dmdm[{myenumTWO, myenumTWO}][myenumONE]), myenumTWO);
	_ASSERTEQUAL(TC_FWD(dmdm[{myenumTWO, myenumTWO}][myenumTWO]), myenumTWO);
}

TC_STATIC_UNIT_TEST_DEFINE(dense_map_equal) {
	_ASSERTEQUAL(TC_FWD(tc::dense_map<MyEnum, int>(0, 1)), TC_FWD(tc::dense_map<MyEnum, double>(0, 1)));
	_ASSERT(tc::dense_map<MyEnum, int>(0, 1) != tc::dense_map<MyEnum, double>(0, 1.1));
}

TC_STATIC_UNIT_TEST_DEFINE(dense_map_zip_join) {
	tc::dense_map<MyEnum, tc::dense_map<MyEnum, int>> map(
		tc::dense_map<MyEnum, int>(1, 2),
		tc::dense_map<MyEnum, int>(3, 4)
	);

	auto joined = tc::join(map);
	static_assert(tc::tuple_range<decltype(joined)>);
	TC_TEST_RANGE_EQUAL(joined, TC_FWD(tc::literal_range_of<1, 2, 3, 4>));

	auto zip_joined = tc::zip(tc::join(map), tc::join(map));
	static_assert(tc::tuple_range<decltype(zip_joined)>);
	TC_TEST_RANGE_EQUAL(zip_joined, TC_FWD(tc::literal_range_of<tc::make_tuple(1, 1), tc::make_tuple(2, 2), tc::make_tuple(3, 3), tc::make_tuple(4, 4)>));
}

TC_DEFINE_ENUM(ETieForTest, etiefortest, (A)(B))

TC_STATIC_UNIT_TEST_DEFINE(dense_map_with_tie_for) {
	_ASSERTEQUAL(
		(
			tc::dense_map<ETieForTest, int>(
				tc::tie_for<etiefortestA>(1),
				tc::tie_for<etiefortestB>(0)
			)
		),
		(
			tc::dense_map<ETieForTest, int>(
				1,
				0
			)
		)
	);
}
