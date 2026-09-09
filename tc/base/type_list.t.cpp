// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "assert_defs.h"
#include "type_list.h"
#include "type_traits_fwd.h"
#include "../tuple.h"

static_assert(tc::is_constant<tc::constant<0>>);
static_assert(tc::is_constant_value<0, tc::constant<0>>);
static_assert(tc::is_constant_true<tc::constant<true>>);
static_assert(!tc::is_constant_true<bool>);

static_assert(std::same_as<tc::mp_only_if_singleton<boost::mp11::mp_list<int>>, int>);
static_assert(std::same_as<tc::mp_only_if_singleton<boost::mp11::mp_list<int, float>>, boost::mp11::mp_list<int, float>>);

static_assert(std::same_as<boost::mp11::mp_compose<std::add_const_t, std::add_pointer_t, std::add_volatile_t>::template fn<int>, int const* volatile>);
static_assert(std::same_as<tc::mp_chained<std::add_const_t, std::add_pointer_t, std::add_volatile_t>::template fn<int>, int volatile* const>);

static_assert(std::same_as<
	tc::mp_enumerate<boost::mp11::mp_list<int, float, char>, std::tuple<int*, float*, char*>>,
	boost::mp11::mp_list<
		boost::mp11::mp_list<tc::constant<0>, int, int*>,
		boost::mp11::mp_list<tc::constant<1>, float, float*>,
		boost::mp11::mp_list<tc::constant<2>, char, char*>
	>
>);

static_assert(!tc::mp_find_unique<boost::mp11::mp_list<int, float, void, char>, long>::found);
STATICASSERTEQUAL(TC_FWD(tc::mp_find_unique<boost::mp11::mp_list<int, float, void, char>, float>::index), 1);
static_assert(!tc::mp_find_unique_if<boost::mp11::mp_list<int, float, void, char>, std::is_pointer>::found);
STATICASSERTEQUAL(TC_FWD(tc::mp_find_unique_if<boost::mp11::mp_list<int, float, void, char>, std::is_void>::index), 2);

template<typename...> struct my_tuple {};

static_assert(std::same_as<tc::mp_common_prefix<boost::mp11::mp_list<int, float>, boost::mp11::mp_list<float, int>>, boost::mp11::mp_list<>>);
static_assert(std::same_as<tc::mp_common_prefix<boost::mp11::mp_list<int, int, float>, boost::mp11::mp_list<int, int, double>>, boost::mp11::mp_list<int, int>>);
static_assert(std::same_as<tc::mp_common_prefix<my_tuple<int, int, float>, boost::mp11::mp_list<int, int, double>>, boost::mp11::mp_list<int, int>>);
static_assert(std::same_as<tc::mp_common_prefix<my_tuple<int, int, float>, my_tuple<int, int, double>>, my_tuple<int, int>>);
static_assert(std::same_as<tc::mp_common_prefix<boost::mp11::mp_list<int, float, char>, boost::mp11::mp_list<int>, boost::mp11::mp_list<int, float, char, long>>, boost::mp11::mp_list<int>>);

static_assert(std::same_as<tc::mp_common_suffix<boost::mp11::mp_list<int, float, char>, boost::mp11::mp_list<long, float, char>>, boost::mp11::mp_list<float, char>>);

namespace {
	template<template<typename...> typename F, typename... List>
	concept has_mp_transform = requires { typename tc::mp_transform<F, List...>; };

	static_assert(std::same_as<tc::mp_transform<std::remove_cvref_t, std::tuple<int&, short const&, double const>>, std::tuple<int, short, double>>);
	static_assert(std::same_as<tc::mp_transform<tc::common_type_t, boost::mp11::mp_list<int, float>, tc::tuple<short, double>>, boost::mp11::mp_list<int, double>>);
	static_assert(std::same_as<tc::mp_transform<tc::common_type_t, boost::mp11::mp_list<int, float>, tc::tuple<short, double>, std::tuple<unsigned short, double>>, boost::mp11::mp_list<int, double>>);
	static_assert(std::same_as<tc::mp_transform<tc::common_type_t, boost::mp11::mp_list<int, float>, tc::tuple<short, double>, std::tuple<unsigned short, double>, std::tuple<short, float>>, boost::mp11::mp_list<int, double>>);
	static_assert(std::same_as<tc::mp_transform<tc::common_type_t, tc::tuple<>, boost::mp11::mp_list<>>, tc::tuple<>>);
	static_assert(!has_mp_transform<std::remove_cvref_t, boost::mp11::mp_list<int&, double const>, tc::tuple<short, int const&>>); // invalid transform
	static_assert(!has_mp_transform<tc::common_type_t, boost::mp11::mp_list<int*, float>, boost::mp11::mp_list<int, double>>); // invalid transform result
	static_assert(!has_mp_transform<tc::common_type_t, boost::mp11::mp_list<int, float>, boost::mp11::mp_list<int, double>, tc::tuple<unsigned short, double*>>); // invalid transform result
	static_assert(!has_mp_transform<tc::common_type_t, boost::mp11::mp_list<int, float>, boost::mp11::mp_list<int, double>, std::tuple<short, float>, tc::tuple<unsigned short, double*>>); // invalid transform result
	static_assert(!has_mp_transform<tc::common_type_t, boost::mp11::mp_list<short, float>, boost::mp11::mp_list<int, double, char>>); // size mismatch
}
