// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "assert_defs.h"
#include <type_traits>
#include "tag_type.h"
#include "this_type.h"

namespace tc {
	TC_DEFINE_TAG_TYPE(unchecked_derived_cast_tag)
}

#define TC_STATIC_VIRTUAL_METHOD_NAME( Name ) \
	Name ## _Impl

#define TC_STATIC_VIRTUAL_DISPATCH_IMPL_NAME( Name ) \
	Name ## _Disp

#define TC_STATIC_VIRTUAL_FALLBACK_NAME( Name ) \
	Name ## _Fallback


#if TC_USE_EXPLICIT_THIS_PARAMATER
#define TC_STATIC_VIRTUAL_FORWARD_ALL_IMPL( Name, ExpandCall, DerivedCast, MaybeUncheckedDerivedCastTagWithComma ) \
	template<typename Derived_=std::conditional_t< std::same_as<Derived, void>, this_type, Derived>, typename Self, typename... Args> \
	TC_DEBUGINLINE constexpr auto Name(this Self&& self, Args&&... args) return_decltype_allow_xvalue_MAYTHROW( \
		ExpandCall( \
			Name, \
			TC_FWD(DerivedCast<Derived_>(static_cast<tc::same_cvref_t<this_type, Self>&&>(TC_MSVC_WORKAROUND_REF(self)))), \
			MaybeUncheckedDerivedCastTagWithComma tc_move_if_owned(args)... \
		) \
	)
#else
#define TC_STATIC_VIRTUAL_FORWARD_IMPL( Name, Decoration, ExpandCall, DerivedCast, MaybeUncheckedDerivedCastTagWithComma ) \
	template<typename Derived_=std::conditional_t< std::same_as<Derived, void>, this_type, Derived>, typename... Args> \
	TC_DEBUGINLINE constexpr auto Name(Args&&... args) Decoration return_decltype_allow_xvalue_MAYTHROW( \
		ExpandCall( \
			Name, \
			TC_FWD(DerivedCast<Derived_>(static_cast<this_type Decoration>(*this))), \
			MaybeUncheckedDerivedCastTagWithComma tc_move_if_owned(args)... \
		) \
	)

#define TC_STATIC_VIRTUAL_FORWARD_ALL_IMPL( Name, ExpandCall, DerivedCast, MaybeUncheckedDerivedCastTagWithComma ) \
	TC_STATIC_VIRTUAL_FORWARD_IMPL( Name, &, ExpandCall, DerivedCast, TC_FWD(MaybeUncheckedDerivedCastTagWithComma) ) \
	TC_STATIC_VIRTUAL_FORWARD_IMPL( Name, const&, ExpandCall, DerivedCast, TC_FWD(MaybeUncheckedDerivedCastTagWithComma) ) \
	TC_STATIC_VIRTUAL_FORWARD_IMPL( Name, &&, ExpandCall, DerivedCast, TC_FWD(MaybeUncheckedDerivedCastTagWithComma) ) \
	TC_STATIC_VIRTUAL_FORWARD_IMPL( Name, const&&, ExpandCall, DerivedCast, TC_FWD(MaybeUncheckedDerivedCastTagWithComma) )
#endif

#define TC_STATIC_VIRTUAL_COMMON( Name ) \
	using Name ## _derived_type = Derived; \
	using Name ## _declaring_type = this_type;

#define TC_STATIC_VIRTUAL_METHOD_CALL(Name, self, ...) \
	self.TC_STATIC_VIRTUAL_METHOD_NAME(Name)(__VA_ARGS__)

#define TC_STATIC_VIRTUAL( Name ) \
	TC_STATIC_VIRTUAL_COMMON( Name ) \
	TC_STATIC_VIRTUAL_FORWARD_ALL_IMPL( Name, TC_STATIC_VIRTUAL_METHOD_CALL, tc::derived_cast, /*MaybeUncheckedDerivedCastTagWithComma*/ )

#define TC_UNCHECKED_STATIC_VIRTUAL( Name ) \
	TC_STATIC_VIRTUAL( Name ) \
	TC_STATIC_VIRTUAL_FORWARD_ALL_IMPL( Name, TC_STATIC_VIRTUAL_METHOD_CALL, tc::unchecked_derived_cast, TC_FWD(tc::unchecked_derived_cast_tag,) )

// force implementation as static method, using TC_STATIC_FINAL_MOD(static, Name) 
#define TC_STATIC_STATIC_VIRTUAL( Name ) \
	using Name ## _derived_type = Derived; \
	using Name ## _declaring_type = this_type; \
	template<typename Derived_=Derived, typename... Args_> \
	TC_DEBUGINLINE static constexpr auto Name(Args_&& ...args) return_decltype_allow_xvalue_MAYTHROW( \
		Derived_:: TC_STATIC_VIRTUAL_METHOD_NAME(Name) (tc_move_if_owned(args)...) \
	)

#define TC_STATIC_STATIC_VIRTUAL_WITH_DEFAULT_IMPL( Name ) \
	TC_STATIC_STATIC_VIRTUAL( Name ) \
	static auto TC_STATIC_VIRTUAL_METHOD_NAME( Name )

#define TC_STATIC_VIRTUAL_WITH_DEFAULT_IMPL_MOD( Mod, Name ) \
	TC_STATIC_VIRTUAL( Name ) \
	Mod \
	auto TC_STATIC_VIRTUAL_METHOD_NAME( Name )

#define TC_STATIC_VIRTUAL_WITH_DEFAULT_IMPL( Name ) \
	TC_STATIC_VIRTUAL_WITH_DEFAULT_IMPL_MOD( BOOST_PP_EMPTY(), Name )

#define TC_STATIC_FINAL_MOD_DECLARING(Mod, Declaring, Name) \
	friend typename Declaring; \
	static_assert( \
		std::same_as< typename Declaring::Name ## _derived_type, this_type >, \
		"The class implementing the final static virtual method must be the Derived type of the class declaring the method." \
	); \
	Mod \
	auto TC_STATIC_VIRTUAL_METHOD_NAME( Name )

#define TC_STATIC_FINAL_DECLARING(Declaring, Name) \
	TC_STATIC_FINAL_MOD_DECLARING(BOOST_PP_EMPTY(), TC_FWD(Declaring), Name)

#define TC_STATIC_FINAL_MOD(Mod, Name) \
	TC_STATIC_FINAL_MOD_DECLARING(TC_FWD(Mod), this_type::Name ## _declaring_type, Name)

#define TC_STATIC_FINAL(Name) \
	TC_STATIC_FINAL_MOD(BOOST_PP_EMPTY(), Name)

#define TC_STATIC_OVERRIDE_MOD_DECLARING_BASE(Declaring, Name, ...) \
	friend typename Declaring; \
	__VA_ARGS__ \
	auto TC_STATIC_VIRTUAL_METHOD_NAME( Name )

#define TC_STATIC_OVERRIDE_MOD_DECLARING(Mod, Declaring, Name) \
	TC_STATIC_OVERRIDE_MOD_DECLARING_BASE(TC_FWD(Declaring), Name, \
		static_assert( \
			std::same_as<typename Declaring::Name ## _derived_type, Derived>, \
			"The Derived type of the class implementing a non-final static virtual method must be the same as the one of the class declaring the method." \
		); \
		Mod \
	)

#define TC_STATIC_OVERRIDE_DECLARING(Declaring, Name) \
	TC_STATIC_OVERRIDE_MOD_DECLARING(BOOST_PP_EMPTY(), TC_FWD(Declaring), Name)

#define TC_STATIC_OVERRIDE_MOD(Mod, Name) \
	TC_STATIC_OVERRIDE_MOD_DECLARING(TC_FWD(Mod), this_type::Name ## _declaring_type, Name)

#define TC_STATIC_OVERRIDE( Name ) \
	TC_STATIC_OVERRIDE_MOD( BOOST_PP_EMPTY(), Name )

#define TC_STATIC_VIRTUAL_DISPATCH_CALL(Name, self, ...) \
	TC_STATIC_VIRTUAL_DISPATCH_IMPL_NAME(Name)(self, __VA_ARGS__)

#define TC_STATIC_VIRTUAL_WITH_FALLBACK_MOD(Mod, Name) \
	TC_STATIC_VIRTUAL_COMMON( Name ) \
	template<typename Derived_, typename... Args> \
	TC_DEBUGINLINE static constexpr auto TC_STATIC_VIRTUAL_DISPATCH_IMPL_NAME(Name)(Derived_&& derived, Args&&... args) return_decltype_allow_xvalue_MAYTHROW( \
		tc_move_if_owned(derived).TC_STATIC_VIRTUAL_METHOD_NAME(Name)(tc_move_if_owned(args)...) \
	) \
	template<typename Derived_, typename... Args TC_REQUIRES_CWG2369_WORKAROUND( !requires { std::declval<Derived_>().TC_STATIC_VIRTUAL_METHOD_NAME(Name)( std::declval<Args>()... ); } ) \
	TC_DEBUGINLINE static constexpr auto TC_STATIC_VIRTUAL_DISPATCH_IMPL_NAME(Name)(Derived_&& derived, Args&&... args) return_decltype_allow_xvalue_MAYTHROW( \
		tc_move_if_owned(derived).TC_STATIC_VIRTUAL_FALLBACK_NAME(Name)(tc_move_if_owned(args)...) \
	) \
	TC_STATIC_VIRTUAL_FORWARD_ALL_IMPL( Name, TC_STATIC_VIRTUAL_DISPATCH_CALL, tc::derived_cast, /*MaybeUncheckedDerivedCastTagWithComma*/ ) \
	Mod \
	auto TC_STATIC_VIRTUAL_FALLBACK_NAME(Name)

#define TC_STATIC_VIRTUAL_WITH_FALLBACK(Name) \
	TC_STATIC_VIRTUAL_WITH_FALLBACK_MOD( BOOST_PP_EMPTY(), Name )


#if TC_USE_EXPLICIT_THIS_PARAMATER

#define TC_EXPLICIT_THIS this
#define TC_STATIC_VIRTUAL_FORWARD_METHOD_NAME TC_STATIC_VIRTUAL_METHOD_NAME

#define TC_STATIC_OVERRIDE_MOD_FORWARD TC_STATIC_OVERRIDE_MOD
#define TC_STATIC_FINAL_MOD_FORWARD TC_STATIC_FINAL_MOD

#else

#define TC_EXPLICIT_THIS
#define TC_STATIC_VIRTUAL_FORWARD_METHOD_NAME(Name) \
	Name ## _FwdImpl

#define TC_STATIC_OVERRIDE_OR_FINAL_MOD_FORWARD(Derived, Mod, Name) \
		friend typename this_type::Name ## _declaring_type; \
		static_assert(std::same_as<typename this_type::Name ## _declaring_type::Name ## _derived_type, Derived>); \
		TC_RVALUE_THIS_NAMED_OVERLOAD_MOVABLE_MUTABLE_REF(TC_STATIC_VIRTUAL_METHOD_NAME(Name), TC_STATIC_VIRTUAL_FORWARD_METHOD_NAME(Name)) \
		Mod static auto TC_STATIC_VIRTUAL_FORWARD_METHOD_NAME(Name)

#define TC_STATIC_OVERRIDE_MOD_FORWARD(Mod, Name) \
		TC_STATIC_OVERRIDE_OR_FINAL_MOD_FORWARD(Derived, TC_FWD(Mod), Name)
#define TC_STATIC_FINAL_MOD_FORWARD(Mod, Name) \
		TC_STATIC_OVERRIDE_OR_FINAL_MOD_FORWARD(/*Derived*/this_type, TC_FWD(Mod), Name)

#endif
