// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt


#include "assert_defs.h"
#include "trivial_functors.h"
#include "utility.h"

#include "../unittest.h"
#include "../array.h"
#include "../algorithm/break_or_continue.h"


namespace {
	using TypeBiggerThanPointer = std::array<int,sizeof(void*)/sizeof(int) + 1>;
	auto constexpr c_typebiggerthanpointer = TypeBiggerThanPointer();

	[[maybe_unused]] void static_test_make_constexpr_function() noexcept {
		// Fits in a pointer
		{
			auto constexpr fn = tc::constexpr_function<int{}>();
			static auto constexpr fnOracle = []() noexcept {
				auto constexpr _ = int();
				return _;
			}; 
			static_assert(std::same_as<decltype(fnOracle()), int>);
			static_assert(std::same_as<decltype(fn()), int>);
		}
		{
			struct SFoo {
				int m_n;
			};
			auto constexpr fn = MAKE_CONSTEXPR_FUNCTION(SFoo{});
			static auto constexpr fnOracle = []() noexcept {
				auto constexpr _ = SFoo{};
				return _;
			}; 
			static_assert(std::same_as<decltype(fnOracle()), SFoo>);
			static_assert(std::same_as<decltype(fn()), SFoo>);
		}
		{
			auto constexpr fn = MAKE_CONSTEXPR_FUNCTION(tc::constant<10>());
			static auto constexpr fnOracle = []() noexcept {
				auto constexpr _ = tc::constant<10>();
				return _;
			}; 
			static_assert(std::same_as<decltype(fnOracle()), tc::constant<10>>);
			static_assert(std::same_as<decltype(fn()), tc::constant<10>>);
		}
		{
			auto constexpr fn = MAKE_CONSTEXPR_FUNCTION(tc::constant<tc::break_>());
			static auto constexpr fnOracle = []() noexcept {
				auto constexpr _ = tc::constant<tc::break_>();
				return _;
			}; 
			static_assert(std::same_as<decltype(fnOracle()), tc::constant<tc::break_>>);
			static_assert(std::same_as<decltype(fn()), tc::constant<tc::break_>>);
		}

		// Doesn't fit in a pointer
		{
			auto constexpr fn = MAKE_CONSTEXPR_FUNCTION(c_typebiggerthanpointer);
			static auto constexpr fnOracle = []() noexcept ->decltype(auto) {
				return (c_typebiggerthanpointer);
			}; 
			static_assert(std::same_as<decltype(fnOracle()), TypeBiggerThanPointer const&>);
			static_assert(std::same_as<decltype(fn()), TypeBiggerThanPointer const&>);
		}
	}
}
