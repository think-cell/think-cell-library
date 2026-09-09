// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "assert_defs.h"
#include "type_traits.h"
#include "noncopyable.h"
#include "../container/insert.h"
#include "../range/concat_adaptor.h"
#include "../algorithm/algorithm.h"
#include "../unittest.h"

template <typename... T>
concept has_common_reference = requires { typename tc::common_reference_t<T...>; };

static_assert(std::same_as<tc::remove_rvalue_reference_t<int>, int>);
static_assert(std::same_as<tc::remove_rvalue_reference_t<int const>, int const>);
static_assert(std::same_as<tc::remove_rvalue_reference_t<int&>, int&>);
static_assert(std::same_as<tc::remove_rvalue_reference_t<int const&>, int const&>);
static_assert(std::same_as<tc::remove_rvalue_reference_t<int&&>, int>);
static_assert(std::same_as<tc::remove_rvalue_reference_t<int const&&>, int const>);
static_assert(std::same_as<tc::remove_rvalue_reference_t<tc::vector<int>>, tc::vector<int>>);
static_assert(std::same_as<tc::remove_rvalue_reference_t<tc::vector<int> const>, tc::vector<int> const>);
static_assert(std::same_as<tc::remove_rvalue_reference_t<tc::vector<int>&>, tc::vector<int>&>);
static_assert(std::same_as<tc::remove_rvalue_reference_t<tc::vector<int> const&>, tc::vector<int> const&>);
static_assert(std::same_as<tc::remove_rvalue_reference_t<tc::vector<int>&&>, tc::vector<int>>);
static_assert(std::same_as<tc::remove_rvalue_reference_t<tc::vector<int> const&&>, tc::vector<int> const>);

static_assert( tc::safely_convertible_to<int, double> );

static_assert( std::convertible_to<int, float> );
static_assert( sizeof(int)!=sizeof(float) || !tc::safely_convertible_to<int, float> );

static_assert( std::convertible_to<long long, double> );
static_assert( sizeof(long long)!=sizeof(double) || !tc::safely_convertible_to<long long, double> );

static_assert( std::convertible_to<double, int> );
static_assert( !tc::safely_convertible_to<double, int> );

static_assert( std::convertible_to<float, int> );
static_assert( !tc::safely_convertible_to<float, int> );

static_assert( std::convertible_to<int, unsigned int> );
static_assert( !tc::safely_convertible_to<int, unsigned int> );

static_assert( std::convertible_to<unsigned int, int> );
static_assert( !tc::safely_convertible_to<unsigned int, int> );

static_assert(std::convertible_to<int*, bool>);
static_assert(std::is_constructible<bool, int*>::value);
static_assert(!std::convertible_to<std::nullptr_t, bool>);
static_assert(std::is_constructible<bool, std::nullptr_t>::value);
static_assert(tc::safely_constructible_from<bool, int*>);
static_assert(tc::safely_constructible_from<bool, std::nullptr_t>);
static_assert(!tc::safely_convertible_to<int*, bool>);
static_assert(!tc::safely_convertible_to<std::nullptr_t, bool>);
static_assert(tc::safely_constructible_from<bool, bool>);
static_assert(tc::safely_convertible_to<bool, bool>);

// scoped enum (enum class)
enum class TEnumClass { a, b, c };
static_assert(!tc::safely_convertible_to<int, TEnumClass>);
static_assert(!tc::safely_convertible_to<TEnumClass, int>);
static_assert(!tc::safely_convertible_to<tc::constant<TEnumClass::a>, int>);
static_assert(!tc::safely_convertible_to<tc::constant<TEnumClass::a>&, int>);
static_assert(!has_common_reference<TEnumClass, int>);
static_assert(std::same_as<tc::common_type_t<tc::constant<TEnumClass::a>, tc::constant<TEnumClass::b>>, TEnumClass>);
static_assert(std::same_as<tc::common_reference_t<tc::constant<TEnumClass::a> const&, tc::constant<TEnumClass::b> const&>, TEnumClass>);

// unscoped enum (primitive enum)
enum TPrimitiveEnum { a, b, c };
static_assert(!tc::safely_convertible_to<int, TPrimitiveEnum>);
static_assert(std::convertible_to<TPrimitiveEnum, std::underlying_type_t<TPrimitiveEnum>>);
static_assert(!tc::safely_convertible_to<TPrimitiveEnum, std::underlying_type_t<TPrimitiveEnum>>);
static_assert(!tc::safely_convertible_to<tc::constant<a>, int>);
static_assert(!tc::safely_convertible_to<tc::constant<a>&, int>);
static_assert(!has_common_reference<TPrimitiveEnum, int>);
static_assert(std::same_as<tc::common_type_t<tc::constant<a>, tc::constant<b>>, TPrimitiveEnum>);
static_assert(std::same_as<tc::common_reference_t<tc::constant<a> const&, tc::constant<b> const&>, TPrimitiveEnum>);

enum TPrimitiveEnum2 { l, m };
static_assert(!tc::safely_convertible_to<TPrimitiveEnum, TPrimitiveEnum2>);
static_assert(!has_common_reference<TPrimitiveEnum, TPrimitiveEnum2>);

struct SBase {};
struct SDerived final : SBase {};
static_assert(std::convertible_to<SDerived, SBase>);
static_assert(!tc::safely_convertible_to<SDerived, SBase>);

static_assert(tc::safely_convertible_to<SDerived&, SDerived>);
static_assert(!tc::safely_convertible_to<SDerived&, SBase>);
static_assert(tc::safely_convertible_to<SDerived&, SBase&>);
static_assert(tc::safely_convertible_to<SDerived&, SBase const&>);
static_assert(!tc::safely_convertible_to<SDerived&, SBase&&>);
static_assert(tc::safely_convertible_to<SDerived&, SBase const&&>);

static_assert(tc::safely_convertible_to<SDerived const&, SDerived>);
static_assert(!tc::safely_convertible_to<SDerived const&, SBase>);
static_assert(!tc::safely_convertible_to<SDerived const&, SBase&>);
static_assert(tc::safely_convertible_to<SDerived const&, SBase const&>);
static_assert(!tc::safely_convertible_to<SDerived const&, SBase&&>);
static_assert(tc::safely_convertible_to<SDerived const&, SBase const&&>);

static_assert(tc::safely_convertible_to<SDerived, SDerived>);
static_assert(!tc::safely_convertible_to<SDerived, SBase>);
static_assert(!tc::safely_convertible_to<SDerived, SBase const&>);
static_assert(!tc::safely_convertible_to<SDerived, SBase&>);
static_assert(!tc::safely_convertible_to<SDerived, SBase&&>);
static_assert(!tc::safely_convertible_to<SDerived, SBase const&&>);

static_assert(tc::safely_convertible_to<SDerived&&, SDerived>);
static_assert(!tc::safely_convertible_to<SDerived&&, SBase>);
static_assert(!tc::safely_convertible_to<SDerived&&, SBase const&>);
static_assert(!tc::safely_convertible_to<SDerived&&, SBase&>);
static_assert(tc::safely_convertible_to<SDerived&&, SBase&&>);
static_assert(tc::safely_convertible_to<SDerived&&, SBase const&&>);

static_assert(tc::safely_convertible_to<SDerived const&&, SDerived>);
static_assert(!tc::safely_convertible_to<SDerived const&&, SBase>);
static_assert(!tc::safely_convertible_to<SDerived const&&, SBase const&>);
static_assert(!tc::safely_convertible_to<SDerived const&&, SBase&>);
static_assert(!tc::safely_convertible_to<SDerived const&&, SBase&&>);
static_assert(tc::safely_convertible_to<SDerived const&&, SBase const&&>);

struct SToInt final {
	operator int() const& noexcept;
};

static_assert(!std::convertible_to<SBase, int>);
static_assert(std::convertible_to<SToInt, int>);
static_assert(tc::safely_convertible_to<SToInt, int>);

static_assert(std::convertible_to<SToInt, int const&>);
static_assert(!tc::safely_convertible_to<SToInt, int const&>);

static_assert(!tc::safely_convertible_to<SToInt, int&&>);
static_assert(!tc::safely_convertible_to<SToInt, int const&&>);
static_assert(!tc::safely_convertible_to<SToInt&, int&&>);
static_assert(!tc::safely_convertible_to<SToInt&, int const&&>);
static_assert(!tc::safely_convertible_to<SToInt&&, int&&>);
static_assert(!tc::safely_convertible_to<SToInt&&, int const&&>);

static_assert(tc::safely_convertible_to<tc::string<char>&, tc::span<char>>);
static_assert(tc::safely_convertible_to<tc::string<char>&, tc::span<char const>>);
static_assert(!tc::safely_convertible_to<tc::string<char>, tc::span<char const>>);
static_assert(!tc::safely_convertible_to<tc::string<char> const, tc::span<char const>>);
static_assert(!tc::safely_convertible_to<tc::string<char>&&, tc::span<char const>>);
static_assert(!tc::safely_convertible_to<tc::string<char> const&&, tc::span<char const>>);
static_assert(tc::safely_convertible_to<tc::string<char> const&, tc::span<char const>>);
static_assert(!tc::safely_convertible_to<char const*, tc::span<char>>);
static_assert(tc::safely_convertible_to<char const*, tc::span<char const>>);
static_assert(tc::safely_convertible_to<char const* &, tc::span<char const>>);
static_assert(tc::safely_convertible_to<char const* &&, tc::span<char const>>);
static_assert(tc::safely_convertible_to<int(&)[3], tc::span<int const>>);
static_assert(tc::safely_convertible_to<int(&)[3], tc::span<int>>);
static_assert(tc::safely_convertible_to<tc::span<int>, tc::span<int>>);
static_assert(tc::safely_convertible_to<tc::span<int>, tc::span<int const>>);
static_assert(tc::safely_convertible_to<tc::span<int>&&, tc::span<int const>>);
static_assert(tc::safely_convertible_to<tc::span<int>&, tc::span<int const>>);
static_assert(tc::safely_convertible_to<tc::span<int> const&, tc::span<int const>>);
static_assert(!tc::safely_convertible_to<tc::span<char const>, decltype(tc::concat("abc", "def"))>);
static_assert(!tc::safely_convertible_to<tc::span<char const>, tc::vector<int>>);

static_assert(!tc::safely_convertible_to<tc::string<char>&, tc::span<char>&>);
static_assert(!tc::safely_convertible_to<tc::string<char>&, tc::span<char> const&>);

static_assert(tc::safely_constructible_from<tc::constant<0>, tc::constant<0>>);
static_assert(tc::safely_constructible_from<std::optional<tc::constant<0>>, tc::constant<0>>);
static_assert(tc::make<short>(tc::constant<3>()) == 3);
static_assert(tc::safely_constructible_from<short, tc::constant<3>>);
static_assert(tc::safely_constructible_from<float, tc::constant<3>>);
static_assert(!tc::safely_constructible_from<float, tc::constant<std::numeric_limits<int>::max()>>);

#ifdef TC_MAC
static_assert(tc::safely_constructible_from<void (^)(), void (^)()>);
static_assert(!tc::safely_constructible_from<void (^)(), int (^)()>);
static_assert(!tc::safely_constructible_from<void (^)(), void (^)(int)>);
static_assert(tc::safely_constructible_from<void (^)(), nullptr_t>);
static_assert(!tc::safely_constructible_from<void (^)(), int*>);
static_assert(!tc::safely_constructible_from<void (^)(), void*>);

namespace {
	using TVoidFunction = void (*)();
}
static_assert(!tc::safely_constructible_from<void (^)(), TVoidFunction>);

static_assert(tc::no_adl::is_objc_block<void (^)()>::value);
static_assert(tc::no_adl::is_objc_block<void (^)(int, char, bool)>::value);
static_assert(!tc::no_adl::is_objc_block<void (*)(int, char, bool)>::value);
#endif

struct A {};
struct B : A {
	operator int() noexcept {return 0;}
};
struct C : A {};

template<>
struct tc::no_adl::common_base_impl<B, C> { using type = A; };

static_assert(
	std::same_as<
		tc::common_reference_t<A&&, A&&>,
		A&&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<A&, A&&>,
		A const&&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<A&, B&>,
		A&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<A&&, B&&>,
		A&&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<A&, B&&>,
		A const&&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<A&, A&, A const&>,
		A const&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<A&&, A&&, B&&>,
		A&&
	>
);

static_assert(!has_common_reference<A, B>);
static_assert(std::same_as<tc::common_reference_t<B&, C&>, A&>);
static_assert(!has_common_reference<B, C>);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::span<char const>&, tc::span<char const> const&>,
		tc::span<char const> const&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::span<char>, tc::span<char const> const&>,
		tc::span<char const>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::span<char const>, tc::span<char const> const&>,
		tc::span<char const>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::span<char const>, tc::string<char>&>,
		tc::span<char const>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::span<char>, tc::string<char> const&>,
		tc::span<char const>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::span<char>, tc::span<char>>,
		tc::span<char>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::span<char>, tc::span<char const>>,
		tc::span<char const>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::vector<char>&, tc::vector<char> const&>,
		tc::vector<char> const&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<int(&)[17], int(&)[17]>,
		int(&)[17]
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<int const(&)[17], int(&)[17]>,
		int const(&)[17]
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<int(&)[17], int(&)[18]>,
		tc::span<int>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<int const(&)[17], int(&)[18]>,
		tc::span<int const>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::span<int>, int(&)[19]>,
		tc::span<int>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::span<int> const, int(&)[19]>,
		tc::span<int>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<int(&)[17], int(&)[18], int(&)[19]>,
		tc::span<int>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<int&, short&>,
		int
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::vector<char>&, tc::string<char>&>,
		std::conditional_t<
			std::same_as<tc::iterator_t<tc::vector<char>>, tc::iterator_t<tc::string<char>>>,
			tc::slice_t<tc::vector<char>&>,
			tc::span<char>
		>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::vector<char>&, tc::string<char> const&>,
		std::conditional_t<
			std::same_as<tc::iterator_t<tc::vector<char>>, tc::iterator_t<tc::string<char>>>,
			tc::slice_t<tc::vector<char> const&>,
			tc::span<char const>
		>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<const wchar_t (&)[6], tc::span<wchar_t>&&>,
		tc::span<wchar_t const>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::vector<char>&&, tc::vector<char>&>,
		tc::vector<char> const&&
	>
);

static_assert(
	!has_common_reference<tc::span<char>, tc::string<char>&&>
);

static_assert(
	!has_common_reference<tc::vector<char>&, tc::string<char>&&>
);

static_assert(
	!has_common_reference<char const*, tc::span<char>, tc::string<char> const&&>
);

static_assert(
	!has_common_reference<tc::vector<char>&&, tc::string<char>&>
);

static_assert(
	!has_common_reference<tc::span<char const>, tc::string<char>>
);

static_assert(
	std::same_as<tc::common_reference_t<char*, char const*>, char const*>
);
static_assert(
	std::same_as<tc::common_reference_t<char const*, char const(&)[10]>, tc::span<char const>>
);
static_assert(
	std::same_as<tc::common_reference_t<char(&)[3], char const(&)[10]>, tc::span<char const>>
);

static_assert(
	std::same_as<
		tc::common_reference_t<A&, A>,
		A
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<A&&, A>,
		A
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<A, A>,
		A
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<A&&, A&&>,
		A&&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<A&, A&>,
		A&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<A&, A&&>,
		A const&&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<A const&&, A&&>,
		A const&&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<A const&, A&>,
		A const&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<B const&, A volatile&>,
		A const volatile&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<B&, A volatile&&>,
		A const volatile&&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<B const&&, A volatile&>,
		A const volatile&&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<B const&&, B volatile&>,
		B const volatile &&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::vector<char>&, tc::vector<char> const&>,
		tc::vector<char> const&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<int(&)[17], int(&)[17]>,
		int(&)[17]
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<int const(&)[17], int(&)[17]>,
		int const(&)[17]
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<int&, short&>,
		int
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::vector<char>&&, tc::vector<char>&>,
		tc::vector<char> const&&
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::span<char const>>,
		tc::span<char const>
	>
);

static_assert(
	!has_common_reference<A, B>
);

static_assert(
	!has_common_reference<tc::vector<char>&&, tc::string<char>&>
);

static_assert(
	!has_common_reference<tc::vector<char>&&, tc::string<char>&, tc::span<char const>>
);

static_assert(
	!has_common_reference<tc::vector<char>, tc::string<char>&>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::vector<int>&, tc::slice_t<tc::vector<int>&>>,
		tc::slice_t<tc::vector<int>&>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::vector<int>&, tc::slice_t<tc::vector<int>>&>,
		tc::slice_t<tc::vector<int>&>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::slice_t<tc::vector<int>&>, tc::slice_t<tc::vector<int>>&>,
		tc::slice_t<tc::vector<int>&>
	>
);


static_assert(
	std::same_as<
		tc::common_reference_t<tc::span<int>, tc::slice_t<tc::vector<int>>&>,
		tc::span<int>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::inplace_vector<int, 3>&, tc::slice_t<tc::inplace_vector<int, 3>&>>,
		tc::slice_t<tc::inplace_vector<int, 3>&>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::inplace_vector<int, 3>&, tc::slice_t<tc::inplace_vector<int, 3>>&>,
		tc::slice_t<tc::inplace_vector<int, 3>&>
	>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::slice_t<tc::inplace_vector<int, 3>&>, tc::slice_t<tc::inplace_vector<int, 3>>&>,
		tc::slice_t<tc::inplace_vector<int, 3>&>
	>
);

static_assert(
	!has_common_reference<tc::inplace_vector<int, 3>, tc::slice_t<tc::inplace_vector<int, 3>&>>
);

static_assert(
	std::same_as<
		tc::common_reference_t<tc::vector<char>&, tc::string<char>&>,
		std::conditional_t<
			std::same_as<tc::iterator_t<tc::vector<char>>, tc::iterator_t<tc::string<char>>>,
			tc::slice_t<tc::vector<char>&>,
			tc::span<char>
		>
	>
);

namespace
{
	struct my_vector
	{
		tc::vector<int> impl;

		auto begin() & noexcept { return tc::begin(impl); }
		auto end() & noexcept { return tc::begin(impl); }
	};
}

static_assert(
	std::same_as<
		tc::common_reference_t<tc::vector<int>&, my_vector&>,
		tc::slice_t<tc::vector<int>&>
	>
);

static_assert(
	!has_common_reference<tc::vector<int>&, my_vector>
);

namespace
{
	template<typename Rng>
	consteval bool check_common_type_slice_take_drop() noexcept {
		// If we have different lvalue subranges, the result is a non-aggregating slice range.
		static_assert(std::same_as<tc::common_reference_t<tc::no_adl::take_range<Rng>&, tc::no_adl::drop_range<Rng>&>, tc::no_adl::slice_range<Rng&>>);
		static_assert(std::same_as<tc::common_reference_t<tc::no_adl::take_range<Rng>&, tc::no_adl::slice_range<Rng>&>, tc::no_adl::slice_range<Rng&>>);
		static_assert(std::same_as<tc::common_reference_t<tc::no_adl::slice_range<Rng>&, tc::no_adl::drop_range<Rng>&>, tc::no_adl::slice_range<Rng&>>);

		// If we have different (aggregating) rvalue subranges, the result is an (aggregating) slice range.
		// Because the we have rvalues, constructing an aggregating slice range is cheap, so it's fine.
		static_assert(std::same_as<tc::common_reference_t<tc::no_adl::take_range<Rng>, tc::no_adl::drop_range<Rng>>, tc::no_adl::slice_range<Rng>>);
		static_assert(std::same_as<tc::common_reference_t<tc::no_adl::take_range<Rng>, tc::no_adl::slice_range<Rng>>, tc::no_adl::slice_range<Rng>>);
		static_assert(std::same_as<tc::common_reference_t<tc::no_adl::slice_range<Rng>, tc::no_adl::drop_range<Rng>>, tc::no_adl::slice_range<Rng>>);

		// For the common type, the value category of the subranges doesn't matter and we always have a slice range.
		static_assert(std::same_as<tc::common_type_t<tc::no_adl::take_range<Rng>, tc::no_adl::drop_range<Rng>>, tc::no_adl::slice_range<Rng>>);
		static_assert(std::same_as<tc::common_type_t<tc::no_adl::take_range<Rng>, tc::no_adl::slice_range<Rng>>, tc::no_adl::slice_range<Rng>>);
		static_assert(std::same_as<tc::common_type_t<tc::no_adl::slice_range<Rng>, tc::no_adl::drop_range<Rng>>, tc::no_adl::slice_range<Rng>>);

		return true;
	}

	static_assert(check_common_type_slice_take_drop<tc::inplace_vector<int, 3>>()); // aggregating
	static_assert(check_common_type_slice_take_drop<tc::inplace_vector<int, 3> const&>()); // non-aggregating
}

namespace {
struct S;
tc::unordered_set<S const*> g_sets;

struct S{
	S() noexcept {
		tc::cont_must_emplace(g_sets, this);
	}

	S(S const& other) noexcept {
		tc::cont_must_emplace(g_sets, this);
	}

	S(S&& other) noexcept {
		tc::cont_must_emplace(g_sets, this);
	}

	~S() noexcept {
		tc::cont_must_erase(g_sets, this);
	}

	void foo() & noexcept {
		_ASSERT(tc::end(g_sets) != g_sets.find(this));
	}

	void foo() && noexcept {
		_ASSERT(tc::end(g_sets) != g_sets.find(this));
	}

	void foo() const& noexcept {
		_ASSERT(tc::end(g_sets) != g_sets.find(this));
	}

	void foo() const&& noexcept {
		_ASSERT(tc::end(g_sets) != g_sets.find(this));
	}

	friend bool operator<(S const& lhs, S const& rhs) noexcept {
		_ASSERT(tc::end(g_sets) != g_sets.find(std::addressof(lhs)));
		_ASSERT(tc::end(g_sets) != g_sets.find(std::addressof(rhs)));
		return true;
	}
};

S createS(int) noexcept {
	return S{};
}
}

#include "../algorithm/minmax.h"

static_assert(
	std::same_as<
		tc::common_type_t<int, short>,
		int
	>
);

static_assert(
	std::same_as<
		tc::common_type_t<tc::size_proxy<int>, short>,
		short
	>
);

static_assert(
	std::same_as<
		tc::common_type_t<int, tc::size_proxy<short>>,
		int
	>
);

static_assert(
	std::same_as<
		tc::common_type_t<int, tc::size_proxy<short>&>,
		int
	>
);

static_assert(
	std::same_as<
		tc::common_type_t<int, tc::size_proxy<short>&&>,
		int
	>
);

static_assert(
	std::same_as<
		tc::common_type_t<int, tc::size_proxy<short>, tc::size_proxy<long>>,
		int
	>
);

/*
// must not compile
static_assert(
	std::same_as<
		tc::common_type_t<int, unsigned int>,
		unsigned int
	>
);
*/

/*
// must not compile
static_assert(
	std::same_as<
		tc::common_type_t<char, char16_t>,
		int
	>
);
*/

/*
	must not compile (slicing)
static_assert(
	std::same_as<
		tc::common_type_t<B,A>,
		A
	>
);
*/

static_assert(
	std::same_as<
		decltype(tc::min(std::declval<tc::size_proxy<long>>(), std::declval<short>())),
		short
	>
);

TC_STATIC_UNIT_TEST_DEFINE(minTest) {
	tc::vector<int> vecn;

	static_assert(
		std::same_as<
			tc::common_reference_t<decltype(tc::size(vecn)),short>,
			short
		>
	);

	tc::discard(tc::implicit_cast<tc::common_reference_t<decltype(tc::size(vecn)),int>>(tc::size(vecn)));

	tc::discard(tc::min(tc::size(vecn),2));

	int a = 3;
	int b = 4;
	_ASSERTEQUAL(tc::min(a,b), 3);
	tc::min(a,b) = 7;
	_ASSERTEQUAL(a, 7);

	_ASSERTEQUAL(tc::min(a,2), 2);
	_ASSERTEQUAL(tc::min(5,b), 4);

	_ASSERTEQUAL(tc::min(1,a,b), 1);

	static_assert(
		std::same_as<
			decltype(tc::min(std::declval<std::int16_t>(), std::declval<std::int32_t>()))
			, std::int32_t
		>
	);

	static_assert(
		std::same_as<
			decltype(tc::min(std::declval<std::uint16_t>(), std::declval<std::int32_t>()))
			, std::int32_t
		>
	);
}

TC_UNIT_TEST_DEFINE(minTest_2) {
	{
		S s2[2];

		tc::for_each(
			tc::make_range_of_iterators(
				tc::transform(
					tc::transform(
						tc::iota(0,1),
						[&](int const n) noexcept -> S&& {
							return tc_move_always(s2[n]);
						}
					),
					tc::fn_min()
				)
			),
			[&](auto it) noexcept {
				tc_auto_cref( elem, *it );
				tc::discard(elem);
			}
		);
	}

	{
		S s;
		tc::min(s,S{}).foo();
	}


	tc_invoke(tc::projected(tc::fn_min(), tc_fn(createS)), 0, 1).foo();


	{
		S s2[2];
		tc_invoke(tc::projected(
			tc::fn_min(),
			[&](int const n) noexcept -> S&& {
				return tc_move_always(s2[n]);
			}
		), 0,1).foo();
	}

	{
		tc_invoke(tc::projected(
			tc::fn_min(),
			tc::fn_static_cast<S&&>()
		), createS(1), createS(2));
	}

	_ASSERT(tc::empty(g_sets));

	static_assert(
		std::same_as<
			decltype(tc::min(std::declval<int>(),std::declval<long>())),
			tc::common_type_t<int,long>
		>
	);

	static_assert(
		std::same_as<
			decltype(tc::min(std::declval<long>(),std::declval<int>())),
			tc::common_type_t<long,int>
		>
	);

	static_assert(
		std::same_as<
			decltype(tc::min(std::declval<unsigned long>(),std::declval<unsigned short>())),
			unsigned short
		>
	);
	static_assert(
		std::same_as<
			decltype(tc::min(std::declval<unsigned short>(),std::declval<unsigned long>())),
			unsigned short
		>
	);

	static_assert(
		std::same_as<
			decltype(tc::max(std::declval<unsigned long>(),std::declval<unsigned short>())),
			unsigned long
		>
	);
	static_assert(
		std::same_as<
			decltype(tc::max(std::declval<unsigned long>(),std::declval<unsigned short>())),
			unsigned long
		>
	);
}

static_assert(!tc::safely_constructible_from<tc::string<wchar_t>, wchar_t const* const&, wchar_t const* const&>);

namespace is_instance_test {
	template<typename, typename, typename> struct CTemplate1 : tc::nonmovable {};
	template<typename, typename, typename> struct CTemplate2 : tc::nonmovable {};

	using CInstantiation1 = CTemplate1<int, bool, void>;
	using CInstantiation2 = CTemplate2<bool, void, int>;

	static_assert(tc::instance<CInstantiation1, CTemplate1>);
	static_assert(std::same_as<boost::mp11::mp_list<int, bool, void>, typename tc::is_instance<CInstantiation1, CTemplate1>::arguments>);

	static_assert(!tc::instance<CInstantiation2, CTemplate1>);

	static_assert(!tc::instance<CInstantiation1, CTemplate2>);

	static_assert(tc::instance<CInstantiation2, CTemplate2>);
	static_assert(std::same_as<boost::mp11::mp_list<bool, void, int>, typename tc::is_instance<CInstantiation2, CTemplate2>::arguments>);
}

namespace is_instance_ttn_test {
	template<typename, typename, bool> struct CTemplate1 : tc::nonmovable {};
	template<typename, typename, bool> struct CTemplate2 : tc::nonmovable {};

	using CInstantiation1 = CTemplate1<int, bool, true>;
	using CInstantiation2 = CTemplate2<bool, void, false>;

	static_assert(tc::instance_tta<CInstantiation1, CTemplate1>);
	static_assert(std::same_as<tc::is_instance_tta<CInstantiation1, CTemplate1>::arguments, boost::mp11::mp_list<int, bool, tc::constant<true>>>);

	static_assert(!tc::instance_tta<CInstantiation2, CTemplate1>);

	static_assert(!tc::instance_tta<CInstantiation1, CTemplate2>);

	static_assert(tc::instance_tta<CInstantiation2, CTemplate2>);
	static_assert(std::same_as<tc::is_instance_tta<CInstantiation2, CTemplate2>::arguments, boost::mp11::mp_list<bool, void, tc::constant<false>>>);
}

namespace is_instance_or_derived_test {
	template<typename, typename> struct CTemplate1 : tc::nonmovable {};
	template<typename T> struct CTemplate1Int : CTemplate1<int, T> {};
	template<typename, typename> struct CTemplate2 : tc::nonmovable {
		// Catch-all constructor for implicit conversion, should be ignored.
		template<typename T> CTemplate2(T&&);
	};

	struct CInstantiation1 : CTemplate1Int<bool> {
		// Implicit conversions to unrelated type, should be ignored.
		operator CTemplate2<void, void>();
		operator CTemplate2<void, void>&();
		operator CTemplate2<void, void>*();
	};
	using CInstantiation2 = CTemplate2<bool, void>;

	static_assert(tc::instance_or_derived<CInstantiation1, CTemplate1>);
	static_assert(!tc::instance_or_derived<CInstantiation1&, CTemplate1>);
	static_assert(!tc::is_instance_or_derived<CInstantiation1&, CTemplate1>::value);
	static_assert(std::same_as<CTemplate1<int, bool>, typename tc::is_instance_or_derived<CInstantiation1, CTemplate1>::base_instance>);
	static_assert(std::same_as<boost::mp11::mp_list<int, bool>, typename tc::is_instance_or_derived<CInstantiation1, CTemplate1>::arguments>);

#if defined(_MSC_VER) && !defined(__clang__)
	static_assert(tc::instance_or_derived<CInstantiation1, CTemplate1 const volatile>);
	static_assert(std::same_as<CTemplate1<int, bool>, typename tc::is_instance_or_derived<CInstantiation1, CTemplate1 const volatile>::base_instance>);
	static_assert(std::same_as<boost::mp11::mp_list<int, bool>, typename tc::is_instance_or_derived<CInstantiation1, CTemplate1 const volatile>::arguments>);
#endif

	static_assert(tc::instance_or_derived<CInstantiation1 const volatile, CTemplate1>);
	static_assert(std::same_as<CTemplate1<int, bool>, typename tc::is_instance_or_derived<CInstantiation1 const volatile, CTemplate1>::base_instance>);
	static_assert(std::same_as<boost::mp11::mp_list<int, bool>, typename tc::is_instance_or_derived<CInstantiation1 const volatile, CTemplate1>::arguments>);

	static_assert(tc::instance_or_derived<CInstantiation1, CTemplate1Int>);
	static_assert(std::same_as<CTemplate1Int<bool>, typename tc::is_instance_or_derived<CInstantiation1, CTemplate1Int>::base_instance>);
	static_assert(std::same_as<boost::mp11::mp_list<bool>, typename tc::is_instance_or_derived<CInstantiation1, CTemplate1Int>::arguments>);

	static_assert(!tc::instance_or_derived<CInstantiation2, CTemplate1>);

	static_assert(!tc::instance_or_derived<CInstantiation1, CTemplate2>);

	static_assert(tc::instance_or_derived<CInstantiation2, CTemplate2>);
	static_assert(std::same_as<CTemplate2<bool, void>, typename tc::is_instance_or_derived<CInstantiation2, CTemplate2>::base_instance>);
	static_assert(std::same_as<boost::mp11::mp_list<bool, void>, typename tc::is_instance_or_derived<CInstantiation2, CTemplate2>::arguments>);

	struct CPrivateInstantiation1 : private CTemplate1<int, int> {
		operator CTemplate1<void, void>();
		operator CTemplate1<void, void>&();
		operator CTemplate1<void, void>*();
	};

	// static_assert(!tc::instance_or_derived<CPrivateInstantiation1, CTemplate1>);  // Does not compile.
	static_assert(!tc::instance_or_derived<CPrivateInstantiation1, CTemplate1Int>);
	static_assert(!tc::instance_or_derived<CPrivateInstantiation1, CTemplate2>);
}

namespace is_instance_or_derived2_test {
	TC_IS_INSTANCE_OR_DERIVED_TRAIT(2, ((typename)(T1))((typename)(T2))((bool)(b)), using first_argument = T1; using second_argument = T2; static constexpr auto third_argument = b;)

	template<typename, typename, bool> struct CTemplate1 : tc::nonmovable {};
	template<typename, typename, bool> struct CTemplate2 : tc::nonmovable {};

	using CInstantiation1 = CTemplate1<int, bool, true>;
	using CInstantiation2 = CTemplate2<bool, void, false>;

	static_assert(instance_or_derived2<CInstantiation1, CTemplate1>);
	static_assert(std::same_as<int, is_instance_or_derived2<CInstantiation1, CTemplate1>::first_argument>);
	static_assert(std::same_as<bool, is_instance_or_derived2<CInstantiation1, CTemplate1>::second_argument>);
	STATICASSERTEQUAL(true, TC_FWD(is_instance_or_derived2<CInstantiation1, CTemplate1>::third_argument));

	static_assert(!instance_or_derived2<CInstantiation2, CTemplate1>);

	static_assert(!instance_or_derived2<CInstantiation1, CTemplate2>);

	static_assert(instance_or_derived2<CInstantiation2, CTemplate2>);
	static_assert(std::same_as<bool, is_instance_or_derived2<CInstantiation2, CTemplate2>::first_argument>);
	static_assert(std::same_as<void, is_instance_or_derived2<CInstantiation2, CTemplate2>::second_argument>);
	STATICASSERTEQUAL(false, TC_FWD(is_instance_or_derived2<CInstantiation2, CTemplate2>::third_argument));

	template<typename T, bool b> struct CTemplate1Int : CTemplate1<int, T, b> {};

	struct CInstantiation3: CTemplate1Int<double, false> {
		operator CTemplate2<void, void, true>() const&;
		operator CTemplate2<void, void, true>&() const&;
		operator CTemplate2<void, void, true>*() const&;
	};

	static_assert(instance_or_derived2<CInstantiation3, CTemplate1>);
	static_assert(!instance_or_derived2<CInstantiation3, CTemplate2>);

	static_assert(std::same_as<int, is_instance_or_derived2<CInstantiation3, CTemplate1>::first_argument>);
	static_assert(std::same_as<double, is_instance_or_derived2<CInstantiation3, CTemplate1>::second_argument>);
	STATICASSERTEQUAL(false, TC_FWD(is_instance_or_derived2<CInstantiation3, CTemplate1>::third_argument));
}

namespace instance_or_derived_n_test {
	TC_IS_INSTANCE_OR_DERIVED_TRAIT(_n, ((auto)(val))((typename)(...)(T)))

	template<auto val>
	struct SNoVariadicBase {};

	template<auto val>
	struct SNoVariadicBase2: SNoVariadicBase<val> {};

	struct SNoVariadicDerived: SNoVariadicBase2<3> {};

	template<auto val, typename T>
	struct STypeBase {};

	template<typename T>
	struct STypeDerived: STypeBase<2, T> {};

	template<auto val, typename... T>
	struct SVariadicBase {};

	template<auto val, typename... T>
	struct SVariadicBase2: SVariadicBase<val, T...> {};

	struct SVariadicDerived: SVariadicBase2<true, int, double> {};

	static_assert(instance_or_derived_n<SNoVariadicDerived, SNoVariadicBase>);
	static_assert(instance_or_derived_n<SNoVariadicDerived, SNoVariadicBase2>);
	static_assert(instance_or_derived_n<SNoVariadicBase2<3>, SNoVariadicBase2>);
	static_assert(instance_or_derived_n<SNoVariadicBase2<3>, SNoVariadicBase>);
	static_assert(!instance_or_derived_n<SVariadicDerived, SNoVariadicBase>);

	static_assert(instance_or_derived_n<STypeDerived<int>, STypeBase>);
	static_assert(!instance_or_derived_n<STypeDerived<int>, SNoVariadicBase>);

	static_assert(instance_or_derived_n<SVariadicDerived, SVariadicBase>);
	static_assert(instance_or_derived_n<SVariadicDerived, SVariadicBase2>);
	static_assert(instance_or_derived_n<SVariadicBase2<3>, SVariadicBase2>);
	static_assert(instance_or_derived_n<SVariadicBase2<3>, SVariadicBase>);
	static_assert(instance_or_derived_n<SVariadicBase2<3, int>, SVariadicBase>);
	static_assert(!instance_or_derived_n<SNoVariadicDerived, SVariadicBase>);
}

namespace noncopyable_test {
	struct NonCopyable final : tc::noncopyable {};
	static_assert(!std::is_copy_constructible<NonCopyable>::value);
	static_assert(!std::is_copy_assignable<NonCopyable>::value);
	static_assert(std::is_trivially_move_constructible<NonCopyable>::value);
	static_assert(std::is_trivially_move_assignable<NonCopyable>::value);

	struct NonMovable final : tc::nonmovable {};
	static_assert(!std::is_copy_constructible<NonMovable>::value);
	static_assert(!std::is_copy_assignable<NonMovable>::value);
	static_assert(!std::is_move_constructible<NonMovable>::value);
	static_assert(!std::is_move_assignable<NonMovable>::value);
}

static_assert(std::same_as<tc::common_type_t<std::optional<int> const&, std::nullopt_t>, std::optional<int>>);
static_assert(std::same_as<tc::common_type_t<std::nullopt_t, std::optional<int>>, std::optional<int>>);
static_assert(std::same_as<tc::common_type_t<std::nullopt_t, std::nullopt_t>, std::nullopt_t>);
static_assert(std::same_as<tc::common_type_t<int, std::nullopt_t>, std::optional<int>>);
static_assert(std::same_as<tc::common_type_t<int const&, std::nullopt_t>, std::optional<int>>);
static_assert(std::same_as<tc::common_type_t<std::nullopt_t, int const&>, std::optional<int>>);
static_assert(std::same_as<tc::common_reference_t<int&, std::optional<int> const&>, tc::optional<int const&>>);
static_assert(std::same_as<tc::common_reference_t<tc::optional<int&>, std::optional<int> const&>, tc::optional<int const&>>);
static_assert(std::same_as<tc::common_reference_t<std::optional<int>, int const&>, std::optional<int>>);
static_assert(std::same_as<tc::common_reference_t<std::optional<int>, std::optional<short> const&>, std::optional<int>>);


static_assert(std::same_as<tc::common_reference_t<tc::tuple<int const&, int const&>, tc::tuple<int, int>>, tc::tuple<int, int>>);
static_assert(std::same_as<tc::common_reference_t<tc::tuple<int const&, int const&>, tc::tuple<int, int> const&>, tc::tuple<int const&, int const&>>);
static_assert(std::same_as<tc::common_reference_t<tc::tuple<int const&, int const&>, tc::tuple<int, int>&&>, tc::tuple<int const&&, int const&&>>);
static_assert(std::same_as<tc::common_type_t<tc::tuple<int const&, int const&>, tc::tuple<int, int>&&>, tc::tuple<int, int>>);
static_assert(std::same_as<tc::common_reference_t<int&, std::reference_wrapper<int>>, int&>);
static_assert(std::same_as<tc::common_reference_t<int&, std::reference_wrapper<int const>>, int const&>);
static_assert(std::same_as<tc::common_reference_t<std::reference_wrapper<int const>&, int&>, int const&>);
static_assert(std::same_as<tc::common_reference_t<int&&, std::reference_wrapper<int>&&>, int const&&>);
static_assert(std::same_as<tc::common_reference_t<std::reference_wrapper<int>&, std::reference_wrapper<int const> const&>, std::reference_wrapper<int const>>);
static_assert(std::same_as<tc::common_reference_t<tc::constant<0>&&, tc::constant<0>>, tc::constant<0>>);
static_assert(std::same_as<tc::common_reference_t<tc::constant<0>, std::nullopt_t>, std::optional<tc::constant<0>>>);

namespace {
	struct TC_IF_MSVC_WORKAROUND(SNamed) {
		int m_n;
	} c_unnamed{1};
}
static_assert(std::same_as<tc::common_reference_t<tc::tuple<decltype(c_unnamed)&>, tc::tuple<decltype(c_unnamed)> const&>, tc::tuple<decltype(c_unnamed) const&>>);

namespace derived_from_without_offset_test {
	struct B1 { int x; };
	struct B2 { int x; };
	struct D : B1, B2 { int x; };
	static_assert(tc::derived_from_without_offset<D, B1>);
	static_assert(!tc::derived_from_without_offset<D, B2>);
	static_assert(tc::derived_from_without_offset<D, D>);
	static_assert(!tc::derived_from_without_offset<B1, B2>);
	static_assert(!tc::derived_from_without_offset<B1, D>);
}

static_assert(tc::nothrow_constructible_from<tc::string<char>, tc::string<char> const&>);
static_assert(tc::nothrow_assignable_from<tc::string<char>&, tc::string<char> const&>);
static_assert(tc::nothrow_constructible_from<tc::vector<int>, tc::vector<int> const&>);
static_assert(tc::nothrow_assignable_from<tc::vector<int>&, tc::vector<int> const&>);
static_assert(tc::nothrow_constructible_from<std::optional<int>, std::optional<int> const&>);
static_assert(tc::nothrow_assignable_from<std::optional<int>&, std::optional<int> const&>);
static_assert(tc::nothrow_constructible_from<std::optional<int>, std::in_place_t, int>);
static_assert(tc::nothrow_constructible_from<std::optional<int>, int>);
static_assert(tc::nothrow_assignable_from<std::optional<int>&, int>);

static_assert(tc::safely_convertible_to<std::reference_wrapper<int>, int&>);
static_assert(tc::safely_convertible_to<std::reference_wrapper<int>, int const&>);
static_assert(tc::safely_convertible_to<std::reference_wrapper<int const>, int const&>);
static_assert(tc::safely_convertible_to<std::reference_wrapper<int> const&, int&>);
static_assert(!tc::safely_convertible_to<std::reference_wrapper<int>, int&&>);
static_assert(tc::safely_convertible_to<std::reference_wrapper<int>&, std::reference_wrapper<int> const&>);

static_assert(noexcept(tc::make<std::pair<tc::string<char>, tc::string<char>>>(std::declval<char const*>(), std::declval<tc::span<char const>>())));
static_assert(noexcept(tc::make<std::pair<tc::string<char>, tc::string<char>>>(std::declval<tc::tuple<char const*, tc::span<char const>>>())));
static_assert(noexcept(tc::make<std::pair<tc::string<char>, tc::string<char>>>(std::declval<char const*>(), std::declval<char const*>())));
static_assert(noexcept(tc::make<std::pair<tc::string<char>, tc::string<char>>>(std::declval<tc::tuple<char const*, char const*>>())));
