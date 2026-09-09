// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "return_decltype.h"
#include "move.h"

#if TC_USE_EXPLICIT_THIS_PARAMATER
#define TC_RVALUE_THIS_NAMED_OVERLOAD_BASE(METHOD, FUNC, SELFTYPE) \
	template<TC_ENABLE_SFINAE, typename Self, typename... Args> \
	TC_DEBUGINLINE constexpr auto METHOD(this Self&& self, Args&& ...args) return_decltype_allow_xvalue_MAYTHROW( \
		TC_SFINAE_TYPE(this_type)::FUNC( \
			static_cast<tc::same_cvref_t<this_type, SELFTYPE>>(self), \
			tc_move_if_owned(args)... \
		) \
	)

#define TC_RVALUE_THIS_NAMED_OVERLOAD_CONST(METHOD, FUNC) \
	TC_RVALUE_THIS_NAMED_OVERLOAD_BASE(METHOD, FUNC, tc::as_const_t<Self const>)

#define TC_RVALUE_THIS_NAMED_OVERLOAD_MOVABLE(METHOD, FUNC) \
	TC_RVALUE_THIS_NAMED_OVERLOAD_BASE(METHOD, FUNC, tc::as_const_t<Self>)

#define TC_RVALUE_THIS_NAMED_OVERLOAD_MOVABLE_MUTABLE_REF(METHOD, FUNC) \
	TC_RVALUE_THIS_NAMED_OVERLOAD_BASE(METHOD, FUNC, Self&&)
#else
#define TC_RVALUE_THIS_NAMED_OVERLOAD_CONST(METHOD, FUNC) \
	template<TC_ENABLE_SFINAE, typename... Args> TC_DEBUGINLINE constexpr auto METHOD(Args&& ...args) const& return_decltype_allow_xvalue_MAYTHROW(TC_SFINAE_TYPE(this_type)::FUNC(*this, tc_move_if_owned(args)...)) \
	template<TC_ENABLE_SFINAE, typename... Args> TC_DEBUGINLINE constexpr auto METHOD(Args&& ...args) const&& return_decltype_allow_xvalue_MAYTHROW(TC_SFINAE_TYPE(this_type)::FUNC(tc_move_always_even_const(*this), tc_move_if_owned(args)...))

#define TC_RVALUE_THIS_NAMED_OVERLOAD_MOVABLE(METHOD, FUNC) \
	TC_RVALUE_THIS_NAMED_OVERLOAD_CONST(METHOD, FUNC) \
	template<TC_ENABLE_SFINAE, typename... Args> TC_DEBUGINLINE constexpr auto METHOD(Args&& ...args) && return_decltype_allow_xvalue_MAYTHROW(TC_SFINAE_TYPE(this_type)::FUNC(tc_move_always(*this), tc_move_if_owned(args)...))

#define TC_RVALUE_THIS_NAMED_OVERLOAD_MOVABLE_MUTABLE_REF(METHOD, FUNC) \
	TC_RVALUE_THIS_NAMED_OVERLOAD_MOVABLE(METHOD, FUNC) \
	template<TC_ENABLE_SFINAE, typename... Args> TC_DEBUGINLINE constexpr auto METHOD(Args&& ...args) & return_decltype_allow_xvalue_MAYTHROW(TC_SFINAE_TYPE(this_type)::FUNC(*this, tc_move_if_owned(args)...))
#endif

// An underscore is appended to the static member function name because otherwise Visual Studio (as of version 19.15.26726) would trigger error C1202:
// "recursive type or function dependency context too complex", while using the return_decltype_* macros for sfinae

#define TC_RVALUE_THIS_OVERLOAD_CONST(METHOD) \
	TC_RVALUE_THIS_NAMED_OVERLOAD_CONST(METHOD, BOOST_JOIN(METHOD,_))

#define TC_RVALUE_THIS_OVERLOAD_MOVABLE(METHOD) \
	TC_RVALUE_THIS_NAMED_OVERLOAD_MOVABLE(METHOD, BOOST_JOIN(METHOD,_))

#define TC_RVALUE_THIS_OVERLOAD_MOVABLE_MUTABLE_REF(METHOD) \
	TC_RVALUE_THIS_NAMED_OVERLOAD_MOVABLE_MUTABLE_REF(METHOD, BOOST_JOIN(METHOD,_))
