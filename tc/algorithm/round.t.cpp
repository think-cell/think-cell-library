// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "../base/assert_defs.h"
#include "../unittest.h"
#include "../interval.h"
#include "round.h"

TC_UNIT_TEST_DEFINE( rounding_cast ) {
	static_assert(std::same_as<decltype(tc::rounding_cast<int>(1, tc::roundFLOOR)), int&&>, "tc::rounding_cast<T> doesn't return T");
	static_assert(std::same_as<decltype(tc::rounding_cast<int>(1.0, tc::roundFLOOR)), int>, "tc::rounding_cast<T> doesn't return T");
	_ASSERTEQUAL(tc::rounding_cast<int>(1.0, tc::roundFLOOR), 1);
	_ASSERTEQUAL(tc::rounding_cast<int>(1.0, tc::roundCEIL), 1);
	_ASSERTEQUAL(tc::rounding_cast<int>(1.0, tc::roundNEAREST), 1);
	_ASSERTEQUAL(tc::rounding_cast<int>(1.5, tc::roundFLOOR), 1);
	_ASSERTEQUAL(tc::rounding_cast<int>(1.5, tc::roundCEIL), 2);
	_ASSERTEQUAL(tc::rounding_cast<int>(1.5, tc::roundNEAREST), 2);
	_ASSERTEQUAL(tc::rounding_cast<int>(1, tc::roundFLOOR), 1);
	_ASSERTEQUAL(tc::rounding_cast<int>(1, tc::roundCEIL), 1);
	_ASSERTEQUAL(tc::rounding_cast<int>(1, tc::roundNEAREST), 1);
	_ASSERTEQUAL(tc::rounding_cast<int>(1.5), 2);
}

static_assert(std::same_as<tc::int_value_least_t<0>, tc::int_least_t<7>>);
static_assert(std::same_as<tc::uint_value_least_t<0>, tc::uint_least_t<8>>);
static_assert(std::same_as<tc::int_value_least_t<0ull>, tc::int_least_t<7>>);
static_assert(std::same_as<tc::uint_value_least_t<0ll>, tc::uint_least_t<8>>);
static_assert(std::same_as<tc::int_value_least_t<127>, tc::int_least_t<7>>);
static_assert(std::same_as<tc::int_value_least_t<-128>, tc::int_least_t<7>>);
static_assert(std::same_as<tc::int_value_least_t<127ull>, tc::int_least_t<7>>);
static_assert(std::same_as<tc::int_value_least_t<-128ll>, tc::int_least_t<7>>);
static_assert(std::same_as<tc::uint_value_least_t<255>, tc::uint_least_t<8>>);
static_assert(std::same_as<tc::uint_value_least_t<255ll>, tc::uint_least_t<8>>);
static_assert(std::same_as<tc::int_value_least_t<128>, tc::int_least_t<15>>);
static_assert(std::same_as<tc::int_value_least_t<-129>, tc::int_least_t<15>>);
static_assert(std::same_as<tc::int_value_least_t<128ull>, tc::int_least_t<15>>);
static_assert(std::same_as<tc::int_value_least_t<-129ll>, tc::int_least_t<15>>);
static_assert(std::same_as<tc::uint_value_least_t<256>, tc::uint_least_t<16>>);
static_assert(std::same_as<tc::uint_value_least_t<256ll>, tc::uint_least_t<16>>);
static_assert(std::same_as<tc::int_value_least_t<tc::all_values_interval<std::int64_t>[tc::hi]>, tc::int_least_t<63>>);
static_assert(std::same_as<tc::int_value_least_t<tc::all_values_interval<std::int64_t>[tc::lo]>, tc::int_least_t<63>>);
static_assert(std::same_as<tc::uint_value_least_t<tc::all_values_interval<std::uint64_t>[tc::hi]>, tc::uint_least_t<64>>);
static_assert(std::same_as<tc::uint_value_least_t<tc::all_values_interval<std::uint64_t>[tc::lo]>, tc::uint_least_t<8>>);

namespace {
	template<typename TExpected>
	consteval auto test_mul(auto lhs, auto rhs) noexcept {
		auto nResult=tc::mul(lhs, rhs);
		static_assert(std::same_as<decltype(nResult), TExpected>);
		return nResult;
	}
}

static_assert(15==test_mul<tc::int_least_t<15>>(tc::make<std::int8_t>(-3), tc::make<std::int8_t>(-5)));
static_assert(-15==test_mul<tc::int_least_t<15>>(tc::make<std::int8_t>(-3), tc::make<std::uint8_t>(5)));
static_assert(15==test_mul<tc::uint_least_t<16>>(tc::make<std::uint8_t>(3), tc::make<std::uint8_t>(5)));

static_assert(4.5==test_mul<double>(1.5, tc::constant<3>()));
static_assert(4.5==test_mul<double>(tc::constant<3>(), 1.5));
static_assert(5==test_mul<int>(5, tc::constant<1>()));
static_assert(5==test_mul<int>(tc::constant<1>(), 5));
static_assert(0==test_mul<tc::uint_least_t<8>>(1500, tc::constant<0>()));
static_assert(0==test_mul<tc::uint_least_t<8>>(tc::constant<0>(), -1500));
static_assert(15==test_mul<tc::uint_least_t<8>>(tc::constant<3>(), tc::constant<5>()));
static_assert(15==test_mul<tc::uint_least_t<8>>(tc::constant<-3>(), tc::constant<-5>()));
static_assert(-15==test_mul<tc::int_least_t<7>>(tc::constant<3>(), tc::constant<-5>()));
static_assert(1500==test_mul<tc::uint_least_t<16>>(tc::constant<30>(), tc::constant<50>()));
static_assert(-1500==test_mul<tc::int_least_t<15>>(tc::constant<-30>(), tc::constant<50>()));
static_assert(15==test_mul<tc::int_least_t<15>>(tc::make<std::int8_t>(5), tc::constant<3>()));
static_assert(15==test_mul<tc::uint_least_t<16>>(tc::make<std::uint8_t>(5), tc::constant<3>()));
static_assert(-15==test_mul<tc::int_least_t<15>>(tc::make<std::uint8_t>(5), tc::constant<-3>()));
static_assert(15==test_mul<tc::int_least_t<15>>(tc::constant<-3>(), tc::make<std::int8_t>(-5)));

TC_UNIT_TEST_DEFINE(idiv) {
	_ASSERTEQUAL( tc::idiv(1, 1, tc::roundFLOOR), 1 );
	_ASSERTEQUAL( tc::idiv(1, 1, tc::roundNEAREST), 1 );
	_ASSERTEQUAL( tc::idiv(1, 1, tc::roundCEIL), 1 );
	_ASSERTEQUAL( tc::idiv(-1, 1, tc::roundFLOOR), -1 );
	_ASSERTEQUAL( tc::idiv(-1, 1, tc::roundNEAREST), -1 );
	_ASSERTEQUAL( tc::idiv(-1, 1, tc::roundCEIL), -1 );
	_ASSERTEQUAL( tc::idiv(1, -1, tc::roundFLOOR), -1 );
	_ASSERTEQUAL( tc::idiv(1, -1, tc::roundNEAREST), -1 );
	_ASSERTEQUAL( tc::idiv(1, -1, tc::roundCEIL), -1 );
	_ASSERTEQUAL( tc::idiv(-1, -1, tc::roundFLOOR), 1 );
	_ASSERTEQUAL( tc::idiv(-1, -1, tc::roundNEAREST), 1 );
	_ASSERTEQUAL( tc::idiv(-1, -1, tc::roundCEIL), 1 );

	_ASSERTEQUAL( tc::idiv(2, 1, tc::roundFLOOR), 2 );
	_ASSERTEQUAL( tc::idiv(2, 1, tc::roundNEAREST), 2 );
	_ASSERTEQUAL( tc::idiv(2, 1, tc::roundCEIL), 2 );
	_ASSERTEQUAL( tc::idiv(2, -1, tc::roundFLOOR), -2 );
	_ASSERTEQUAL( tc::idiv(2, -1, tc::roundNEAREST), -2 );
	_ASSERTEQUAL( tc::idiv(2, -1, tc::roundCEIL), -2 );
	_ASSERTEQUAL( tc::idiv(-2, 1, tc::roundFLOOR), -2 );
	_ASSERTEQUAL( tc::idiv(-2, 1, tc::roundNEAREST), -2 );
	_ASSERTEQUAL( tc::idiv(-2, 1, tc::roundCEIL), -2 );
	_ASSERTEQUAL( tc::idiv(-2, -1, tc::roundFLOOR), 2 );
	_ASSERTEQUAL( tc::idiv(-2, -1, tc::roundNEAREST), 2 );
	_ASSERTEQUAL( tc::idiv(-2, -1, tc::roundCEIL), 2 );

	_ASSERTEQUAL( tc::idiv(2, 2, tc::roundFLOOR), 1 );
	_ASSERTEQUAL( tc::idiv(2, 2, tc::roundNEAREST), 1 );
	_ASSERTEQUAL( tc::idiv(2, 2, tc::roundCEIL), 1 );
	_ASSERTEQUAL( tc::idiv(-2, 2, tc::roundFLOOR), -1 );
	_ASSERTEQUAL( tc::idiv(-2, 2, tc::roundNEAREST), -1 );
	_ASSERTEQUAL( tc::idiv(-2, 2, tc::roundCEIL), -1 );
	_ASSERTEQUAL( tc::idiv(2, -2, tc::roundFLOOR), -1 );
	_ASSERTEQUAL( tc::idiv(2, -2, tc::roundNEAREST), -1 );
	_ASSERTEQUAL( tc::idiv(2, -2, tc::roundCEIL), -1 );
	_ASSERTEQUAL( tc::idiv(-2, -2, tc::roundFLOOR), 1 );
	_ASSERTEQUAL( tc::idiv(-2, -2, tc::roundNEAREST), 1 );
	_ASSERTEQUAL( tc::idiv(-2, -2, tc::roundCEIL), 1 );

	_ASSERTEQUAL( tc::idiv(5, 2, tc::roundFLOOR), 2 );
	_ASSERTEQUAL( tc::idiv(5, 2, tc::roundNEAREST), 3 );
	_ASSERTEQUAL( tc::idiv(5, 2, tc::roundCEIL), 3 );
	_ASSERTEQUAL( tc::idiv(-5, 2, tc::roundFLOOR), -3 );
	_ASSERTEQUAL( tc::idiv(-5, 2, tc::roundNEAREST), -2 );
	_ASSERTEQUAL( tc::idiv(-5, 2, tc::roundCEIL), -2 );
	_ASSERTEQUAL( tc::idiv(5, -2, tc::roundFLOOR), -3 );
	_ASSERTEQUAL( tc::idiv(5, -2, tc::roundNEAREST), -2 );
	_ASSERTEQUAL( tc::idiv(5, -2, tc::roundCEIL), -2 );
	_ASSERTEQUAL( tc::idiv(-5, -2, tc::roundFLOOR), 2 );
	_ASSERTEQUAL( tc::idiv(-5, -2, tc::roundNEAREST), 3 );
	_ASSERTEQUAL( tc::idiv(-5, -2, tc::roundCEIL), 3 );

	_ASSERTEQUAL( tc::idiv(2, 5, tc::roundFLOOR), 0 );
	_ASSERTEQUAL( tc::idiv(2, 5, tc::roundNEAREST), 0 );
	_ASSERTEQUAL( tc::idiv(2, 5, tc::roundCEIL), 1 );
	_ASSERTEQUAL( tc::idiv(-2, 5, tc::roundFLOOR), -1 );
	_ASSERTEQUAL( tc::idiv(-2, 5, tc::roundNEAREST), 0 );
	_ASSERTEQUAL( tc::idiv(-2, 5, tc::roundCEIL), 0 );
	_ASSERTEQUAL( tc::idiv(2, -5, tc::roundFLOOR), -1 );
	_ASSERTEQUAL( tc::idiv(2, -5, tc::roundNEAREST), 0 );
	_ASSERTEQUAL( tc::idiv(2, -5, tc::roundCEIL), 0 );
	_ASSERTEQUAL( tc::idiv(-2, -5, tc::roundFLOOR), 0 );
	_ASSERTEQUAL( tc::idiv(-2, -5, tc::roundNEAREST), 0 );
	_ASSERTEQUAL( tc::idiv(-2, -5, tc::roundCEIL), 1 );

	_ASSERTEQUAL( tc::idiv(9,3,tc::roundBANKER), 3 ); 
	_ASSERTEQUAL( tc::idiv(8,3,tc::roundBANKER), 3 ); 
	_ASSERTEQUAL( tc::idiv(7,3,tc::roundBANKER), 2 ); 
	_ASSERTEQUAL( tc::idiv(6,3,tc::roundBANKER), 2 ); 
	_ASSERTEQUAL( tc::idiv(5,3,tc::roundBANKER), 2 ); 
	_ASSERTEQUAL( tc::idiv(4,3,tc::roundBANKER), 1 ); 
	_ASSERTEQUAL( tc::idiv(3,3,tc::roundBANKER), 1 ); 
	_ASSERTEQUAL( tc::idiv(2,3,tc::roundBANKER), 1 ); 
	_ASSERTEQUAL( tc::idiv(1,3,tc::roundBANKER), 0 ); 
	_ASSERTEQUAL( tc::idiv(0,3,tc::roundBANKER), 0 ); 
	_ASSERTEQUAL( tc::idiv(-1,3,tc::roundBANKER), 0 ); 
	_ASSERTEQUAL( tc::idiv(-2,3,tc::roundBANKER), -1 ); 
	_ASSERTEQUAL( tc::idiv(-3,3,tc::roundBANKER), -1 ); 
	_ASSERTEQUAL( tc::idiv(-4,3,tc::roundBANKER), -1 ); 
	_ASSERTEQUAL( tc::idiv(-5,3,tc::roundBANKER), -2 ); 
	_ASSERTEQUAL( tc::idiv(-6,3,tc::roundBANKER), -2 ); 
	_ASSERTEQUAL( tc::idiv(-7,3,tc::roundBANKER), -2 ); 
	_ASSERTEQUAL( tc::idiv(-8,3,tc::roundBANKER), -3 ); 
	_ASSERTEQUAL( tc::idiv(-9,3,tc::roundBANKER), -3 ); 

	_ASSERTEQUAL( tc::idiv(9,-3,tc::roundBANKER), -3 ); 
	_ASSERTEQUAL( tc::idiv(8,-3,tc::roundBANKER), -3 ); 
	_ASSERTEQUAL( tc::idiv(7,-3,tc::roundBANKER), -2 ); 
	_ASSERTEQUAL( tc::idiv(6,-3,tc::roundBANKER), -2 ); 
	_ASSERTEQUAL( tc::idiv(5,-3,tc::roundBANKER), -2 ); 
	_ASSERTEQUAL( tc::idiv(4,-3,tc::roundBANKER), -1 ); 
	_ASSERTEQUAL( tc::idiv(3,-3,tc::roundBANKER), -1 ); 
	_ASSERTEQUAL( tc::idiv(2,-3,tc::roundBANKER), -1 ); 
	_ASSERTEQUAL( tc::idiv(1,-3,tc::roundBANKER), 0 ); 
	_ASSERTEQUAL( tc::idiv(0,-3,tc::roundBANKER), 0 ); 
	_ASSERTEQUAL( tc::idiv(-1,-3,tc::roundBANKER), 0 ); 
	_ASSERTEQUAL( tc::idiv(-2,-3,tc::roundBANKER), 1 ); 
	_ASSERTEQUAL( tc::idiv(-3,-3,tc::roundBANKER), 1 ); 
	_ASSERTEQUAL( tc::idiv(-4,-3,tc::roundBANKER), 1 ); 
	_ASSERTEQUAL( tc::idiv(-5,-3,tc::roundBANKER), 2 ); 
	_ASSERTEQUAL( tc::idiv(-6,-3,tc::roundBANKER), 2 ); 
	_ASSERTEQUAL( tc::idiv(-7,-3,tc::roundBANKER), 2 ); 
	_ASSERTEQUAL( tc::idiv(-8,-3,tc::roundBANKER), 3 ); 
	_ASSERTEQUAL( tc::idiv(-9,-3,tc::roundBANKER), 3 ); 

	_ASSERTEQUAL( tc::idiv(14,4,tc::roundBANKER), 4 ); 
	_ASSERTEQUAL( tc::idiv(13,4,tc::roundBANKER), 3 ); 
	_ASSERTEQUAL( tc::idiv(12,4,tc::roundBANKER), 3 ); 
	_ASSERTEQUAL( tc::idiv(11,4,tc::roundBANKER), 3 ); 
	_ASSERTEQUAL( tc::idiv(10,4,tc::roundBANKER), 2 ); 
	_ASSERTEQUAL( tc::idiv(9,4,tc::roundBANKER), 2 ); 
	_ASSERTEQUAL( tc::idiv(8,4,tc::roundBANKER), 2 ); 
	_ASSERTEQUAL( tc::idiv(7,4,tc::roundBANKER), 2 ); 
	_ASSERTEQUAL( tc::idiv(6,4,tc::roundBANKER), 2 ); 
	_ASSERTEQUAL( tc::idiv(5,4,tc::roundBANKER), 1 ); 
	_ASSERTEQUAL( tc::idiv(4,4,tc::roundBANKER), 1 ); 
	_ASSERTEQUAL( tc::idiv(3,4,tc::roundBANKER), 1 ); 
	_ASSERTEQUAL( tc::idiv(2,4,tc::roundBANKER), 0 ); 
	_ASSERTEQUAL( tc::idiv(1,4,tc::roundBANKER), 0 ); 
	_ASSERTEQUAL( tc::idiv(0,4,tc::roundBANKER), 0 ); 
	_ASSERTEQUAL( tc::idiv(-1,4,tc::roundBANKER), 0 ); 
	_ASSERTEQUAL( tc::idiv(-2,4,tc::roundBANKER), 0 ); 
	_ASSERTEQUAL( tc::idiv(-3,4,tc::roundBANKER), -1); 
	_ASSERTEQUAL( tc::idiv(-4,4,tc::roundBANKER), -1 ); 
	_ASSERTEQUAL( tc::idiv(-5,4,tc::roundBANKER), -1 ); 
	_ASSERTEQUAL( tc::idiv(-6,4,tc::roundBANKER), -2 ); 
	_ASSERTEQUAL( tc::idiv(-7,4,tc::roundBANKER), -2 ); 
	_ASSERTEQUAL( tc::idiv(-8,4,tc::roundBANKER), -2 ); 
	_ASSERTEQUAL( tc::idiv(-9,4,tc::roundBANKER), -2 ); 
	_ASSERTEQUAL( tc::idiv(-10,4,tc::roundBANKER), -2 ); 
	_ASSERTEQUAL( tc::idiv(-11,4,tc::roundBANKER), -3 ); 
	_ASSERTEQUAL( tc::idiv(-12,4,tc::roundBANKER), -3 ); 
	_ASSERTEQUAL( tc::idiv(-13,4,tc::roundBANKER), -3 ); 
	_ASSERTEQUAL( tc::idiv(-14,4,tc::roundBANKER), -4 ); 

	_ASSERTEQUAL( tc::idiv(9,-4,tc::roundBANKER), -2 ); 
	_ASSERTEQUAL( tc::idiv(8,-4,tc::roundBANKER), -2 ); 
	_ASSERTEQUAL( tc::idiv(7,-4,tc::roundBANKER), -2 ); 
	_ASSERTEQUAL( tc::idiv(6,-4,tc::roundBANKER), -2 ); 
	_ASSERTEQUAL( tc::idiv(5,-4,tc::roundBANKER), -1 ); 
	_ASSERTEQUAL( tc::idiv(4,-4,tc::roundBANKER), -1 ); 
	_ASSERTEQUAL( tc::idiv(3,-4,tc::roundBANKER), -1 ); 
	_ASSERTEQUAL( tc::idiv(2,-4,tc::roundBANKER), 0 ); 
	_ASSERTEQUAL( tc::idiv(1,-4,tc::roundBANKER), 0 ); 
	_ASSERTEQUAL( tc::idiv(0,-4,tc::roundBANKER), 0 ); 
	_ASSERTEQUAL( tc::idiv(-1,-4,tc::roundBANKER), 0 ); 
	_ASSERTEQUAL( tc::idiv(-2,-4,tc::roundBANKER), 0 ); 
	_ASSERTEQUAL( tc::idiv(-3,-4,tc::roundBANKER), 1 ); 
	_ASSERTEQUAL( tc::idiv(-4,-4,tc::roundBANKER), 1 ); 
	_ASSERTEQUAL( tc::idiv(-5,-4,tc::roundBANKER), 1 ); 
	_ASSERTEQUAL( tc::idiv(-6,-4,tc::roundBANKER), 2 ); 
	_ASSERTEQUAL( tc::idiv(-7,-4,tc::roundBANKER), 2 ); 
	_ASSERTEQUAL( tc::idiv(-8,-4,tc::roundBANKER), 2 ); 
	_ASSERTEQUAL( tc::idiv(-9,-4,tc::roundBANKER), 2 ); 
}
