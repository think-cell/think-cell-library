// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "assert_defs.h"
#include "generic_macros.h"
#include "type_traits_fwd.h"

#include <boost/preprocessor/comparison/greater.hpp>

namespace tc {
	// customization point accessor_return_type
	namespace no_adl {
		template<typename T>
		struct accessor_return_type final { 
			static_assert(tc::decayed<T>);
			using const_ref_type = T;
			using ref_ref_type = T;
			using const_ref_ref_type = T;
		};

		template<typename T> requires
			std::is_union<std::remove_reference_t<T>>::value ||
			std::is_class<std::remove_reference_t<T>>::value ||
			std::is_array<std::remove_reference_t<T>>::value
		struct accessor_return_type<T> final {
			static_assert(std::is_array<T>::value || tc::decayed<T>);
			using const_ref_type = T const&;
			using ref_ref_type = T&&;
			using const_ref_ref_type = T const&&;
		};
	}
}

#define TC_DEFINE_MEMBER_WITHOUT_INIT(type, name) \
		type name;
#define TC_DEFINE_MEMBER_WITH_INIT(type, name, ...) \
		type name{__VA_ARGS__};

#define TC_DEFINE_MEMBER_BASE(type, ...) \
	TC_EXPAND(TC_EXPAND(BOOST_PP_IF(BOOST_PP_GREATER(BOOST_PP_VARIADIC_SIZE(__VA_ARGS__), 1), TC_DEFINE_MEMBER_WITH_INIT, TC_DEFINE_MEMBER_WITHOUT_INIT))(TC_FWD(type), __VA_ARGS__))

#define TC_DEFINE_ACCESSORS_BASE(type, funcname, invariant, name) \
	[[nodiscard]] constexpr typename tc::no_adl::accessor_return_type<type>::const_ref_type funcname() const& noexcept { invariant(name); return name; } \
	\
	template<TC_ENABLE_SFINAE> requires /*dummy constraint making this function preferred in overload resolution over the deleted function below*/true \
	[[nodiscard]] constexpr typename tc::no_adl::accessor_return_type<TC_SFINAE_TYPE(type)>::ref_ref_type funcname() && noexcept { invariant(name); return tc_move(name); } \
	\
	template<TC_ENABLE_SFINAE> /* needed to stay behind non-deleted function in overload resolution */ \
	[[nodiscard]] constexpr type&& funcname() && noexcept = delete; /* Visual Studio gives improper error message if it returns a dummy type */ \
	\
	template<TC_ENABLE_SFINAE> requires true \
	[[nodiscard]] constexpr typename tc::no_adl::accessor_return_type<TC_SFINAE_TYPE(type)>::const_ref_ref_type funcname() const&& noexcept { invariant(name); return tc_move_always_even_const(name); } \
	\
	template<TC_ENABLE_SFINAE> \
	[[nodiscard]] constexpr type const&& funcname() const&& noexcept = delete; /* Visual Studio gives improper error message if it returns a dummy type */

#define TC_DEFINE_MEMBER_INVARIANT(...) ([&](auto const& _) constexpr noexcept { \
	_ASSERTINITIALIZED(_); \
	__VA_ARGS__; \
})

#define TC_INTERNAL_MEMBER_AND_NAMED_ACCESSOR_INVARIANT(accessspecifierMember, type, accessspecifierAccessor, funcname, invariant, ... /* name(, value) */) \
	accessspecifierMember: \
	TC_DEFINE_MEMBER_BASE(TC_FWD(type), __VA_ARGS__) \
	accessspecifierAccessor: \
	TC_DEFINE_ACCESSORS_BASE(TC_FWD(type), TC_FWD(funcname), TC_DEFINE_MEMBER_INVARIANT(invariant), BOOST_PP_VARIADIC_ELEM(0, __VA_ARGS__)) \
	accessspecifierMember:

/********* private member, public accessor ******************************************************************/

#define TC_PRIVATE_MEMBER_PUBLIC_NAMED_ACCESSOR_INVARIANT(type, funcname, invariant, ... /* name(, value) */) \
	TC_INTERNAL_MEMBER_AND_NAMED_ACCESSOR_INVARIANT(private, TC_FWD(type), public, TC_FWD(funcname), TC_FWD(invariant), __VA_ARGS__)

#define TC_PRIVATE_MEMBER_PUBLIC_NAMED_ACCESSOR(type, funcname, ... /* name(, value) */) \
	TC_PRIVATE_MEMBER_PUBLIC_NAMED_ACCESSOR_INVARIANT(TC_FWD(type), TC_FWD(funcname), BOOST_PP_EMPTY(), __VA_ARGS__)

#define TC_PRIVATE_MEMBER_PUBLIC_ACCESSOR_INVARIANT(type, invariant, ... /* name(, value) */) \
	TC_PRIVATE_MEMBER_PUBLIC_NAMED_ACCESSOR_INVARIANT(TC_FWD(type), BOOST_PP_CAT(BOOST_PP_VARIADIC_ELEM(0, __VA_ARGS__), _), TC_FWD(invariant), __VA_ARGS__)

#define TC_PRIVATE_MEMBER_PUBLIC_ACCESSOR(type, ... /* name(, value) */) \
	TC_PRIVATE_MEMBER_PUBLIC_ACCESSOR_INVARIANT(TC_FWD(type), BOOST_PP_EMPTY(), __VA_ARGS__)

/********* private member, protected accessor ******************************************************************/

#define TC_PRIVATE_MEMBER_PROTECTED_NAMED_ACCESSOR_INVARIANT(type, funcname, invariant, ... /* name(, value) */) \
	TC_INTERNAL_MEMBER_AND_NAMED_ACCESSOR_INVARIANT(private, TC_FWD(type), protected, TC_FWD(funcname), TC_FWD(invariant), __VA_ARGS__)

#define TC_PRIVATE_MEMBER_PROTECTED_NAMED_ACCESSOR(type, funcname, ... /* name(, value) */) \
	TC_PRIVATE_MEMBER_PROTECTED_NAMED_ACCESSOR_INVARIANT(TC_FWD(type), TC_FWD(funcname), BOOST_PP_EMPTY(), __VA_ARGS__)

#define TC_PRIVATE_MEMBER_PROTECTED_ACCESSOR_INVARIANT(type, invariant, ... /* name(, value) */) \
	TC_PRIVATE_MEMBER_PROTECTED_NAMED_ACCESSOR_INVARIANT(TC_FWD(type), BOOST_PP_CAT(BOOST_PP_VARIADIC_ELEM(0, __VA_ARGS__), _), TC_FWD(invariant), __VA_ARGS__)

#define TC_PRIVATE_MEMBER_PROTECTED_ACCESSOR(type, ... /* name(, value) */) \
	TC_PRIVATE_MEMBER_PROTECTED_ACCESSOR_INVARIANT(TC_FWD(type), BOOST_PP_EMPTY(), __VA_ARGS__)

/********* protected member, protected accessor ******************************************************************/

#define TC_PROTECTED_MEMBER_PROTECTED_NAMED_ACCESSOR_INVARIANT(type, funcname, invariant, ... /* name(, value) */) \
	TC_INTERNAL_MEMBER_AND_NAMED_ACCESSOR_INVARIANT(protected, TC_FWD(type), protected, TC_FWD(funcname), TC_FWD(invariant), __VA_ARGS__)

#define TC_PROTECTED_MEMBER_PROTECTED_NAMED_ACCESSOR(type, funcname, ... /* name(, value) */) \
	TC_PROTECTED_MEMBER_PROTECTED_NAMED_ACCESSOR_INVARIANT(TC_FWD(type), TC_FWD(funcname), BOOST_PP_EMPTY(), __VA_ARGS__)

#define TC_PROTECTED_MEMBER_PROTECTED_ACCESSOR_INVARIANT(type, invariant, ... /* name(, value) */) \
	TC_PROTECTED_MEMBER_PROTECTED_NAMED_ACCESSOR_INVARIANT(TC_FWD(type), BOOST_PP_CAT(BOOST_PP_VARIADIC_ELEM(0, __VA_ARGS__), _), TC_FWD(invariant), __VA_ARGS__)

#define TC_PROTECTED_MEMBER_PROTECTED_ACCESSOR(type, ... /* name(, value) */) \
	TC_PROTECTED_MEMBER_PROTECTED_ACCESSOR_INVARIANT(TC_FWD(type), BOOST_PP_EMPTY(), __VA_ARGS__)

/********* protected member, public accessor ******************************************************************/

#define TC_PROTECTED_MEMBER_PUBLIC_NAMED_ACCESSOR_INVARIANT(type, funcname, invariant, ... /* name(, value) */) \
	TC_INTERNAL_MEMBER_AND_NAMED_ACCESSOR_INVARIANT(protected, TC_FWD(type), public, TC_FWD(funcname), TC_FWD(invariant), __VA_ARGS__)

#define TC_PROTECTED_MEMBER_PUBLIC_NAMED_ACCESSOR(type, funcname, ... /* name(, value) */) \
	TC_PROTECTED_MEMBER_PUBLIC_NAMED_ACCESSOR_INVARIANT(TC_FWD(type), TC_FWD(funcname), BOOST_PP_EMPTY(), __VA_ARGS__)

#define TC_PROTECTED_MEMBER_PUBLIC_ACCESSOR_INVARIANT(type, invariant, ... /* name(, value) */) \
	TC_PROTECTED_MEMBER_PUBLIC_NAMED_ACCESSOR_INVARIANT(TC_FWD(type), BOOST_PP_CAT(BOOST_PP_VARIADIC_ELEM(0, __VA_ARGS__), _), TC_FWD(invariant), __VA_ARGS__)

#define TC_PROTECTED_MEMBER_PUBLIC_ACCESSOR(type, ... /* name(, value) */) \
	TC_PROTECTED_MEMBER_PUBLIC_ACCESSOR_INVARIANT(TC_FWD(type), BOOST_PP_EMPTY(), __VA_ARGS__)

/********* public member, public accessor ******************************************************************/

#define TC_PUBLIC_MEMBER_PUBLIC_NAMED_ACCESSOR_INVARIANT(type, funcname, invariant, ... /* name(, value) */) \
	TC_INTERNAL_MEMBER_AND_NAMED_ACCESSOR_INVARIANT(public, TC_FWD(type), public, TC_FWD(funcname), TC_FWD(invariant), __VA_ARGS__)

#define TC_PUBLIC_MEMBER_PUBLIC_NAMED_ACCESSOR(type, funcname, ... /* name(, value) */) \
	TC_PUBLIC_MEMBER_PUBLIC_NAMED_ACCESSOR_INVARIANT(TC_FWD(type), TC_FWD(funcname), BOOST_PP_EMPTY(), __VA_ARGS__)

#define TC_PUBLIC_MEMBER_PUBLIC_ACCESSOR_INVARIANT(type, invariant, ... /* name(, value) */) \
	TC_PUBLIC_MEMBER_PUBLIC_NAMED_ACCESSOR_INVARIANT(TC_FWD(type), BOOST_PP_CAT(BOOST_PP_VARIADIC_ELEM(0, __VA_ARGS__), _), TC_FWD(invariant), __VA_ARGS__)

#define TC_PUBLIC_MEMBER_PUBLIC_ACCESSOR(type, ... /* name(, value) */) \
	TC_PUBLIC_MEMBER_PUBLIC_ACCESSOR_INVARIANT(TC_FWD(type), BOOST_PP_EMPTY(), __VA_ARGS__)

/********* private member, private accessor ******************************************************************/

#define TC_PRIVATE_MEMBER_PRIVATE_ACCESSOR_INVARIANT(type, invariant, ... /* name(, value) */) \
	TC_INTERNAL_MEMBER_AND_NAMED_ACCESSOR_INVARIANT(private, TC_FWD(type), private, BOOST_PP_CAT(BOOST_PP_VARIADIC_ELEM(0, __VA_ARGS__), _), TC_FWD(invariant), __VA_ARGS__)

#define TC_PRIVATE_MEMBER_PRIVATE_ACCESSOR(type, ... /* name(, value) */) \
	TC_PRIVATE_MEMBER_PRIVATE_ACCESSOR_INVARIANT(TC_FWD(type), BOOST_PP_EMPTY(), __VA_ARGS__)
