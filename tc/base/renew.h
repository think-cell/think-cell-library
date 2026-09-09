// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "assert_defs.h"
#include "make_fwd.h"
#include "enum.h"

#include <algorithm>
#include <typeinfo>

namespace tc {
	template<typename T >
	constexpr void assert_most_derived(T const& t) noexcept {
		if constexpr( !std::is_final<T>::value && std::is_polymorphic<T>::value ) { // The runtime check is not necessary if T is final, and not available if T is not polymorphic.
			if !consteval { // type_info::operator== is not constexpr
				_ASSERTEQUAL(typeid(t), typeid(T));
			}
		}
	}

	template< typename T >
	constexpr void destroy_static( T & t ) noexcept { // can call dtor on const&, but does not seem sensible
#ifdef _MSC_VER // Cannot call destructor on uninitialized int during constant evaluation in MSVC.
		if constexpr( !std::is_trivially_destructible<T>::value )
#endif
		{
			t.T::~T(); // Intentionally ignore dynamic type of T.
		}
#if defined(TC_DEBUG) && defined(TC_PRIVATE)
		if !consteval {
			tc::fill_with_dead_pattern(t);
		}
#endif
	}

	template <typename T, typename... Args> requires tc::safely_constructible_from<T, Args&&...>
	constexpr void construct(T& t, Args&&... args) noexcept(tc::nothrow_constructible_from<T, Args&&...>) {
tc_disable_warnings_begin(((MSVC)(4244))) // double to float is tc::safely_constructible_from but triggers warning/error 4244 with std::construct_at.
		std::construct_at(std::addressof(t), tc_move_if_owned(args)...);
tc_disable_warnings_end
	}

	template <typename T, typename... Args> requires (!tc::safely_constructible_from<T, Args&&...>) && tc::makeable_from<T, Args&&...>
	constexpr void construct(T& t, Args&&... args) noexcept(noexcept(tc::make<T>(std::declval<Args>()...))) {
		std::construct_at(std::addressof(t), tc::lazy_make<T>(tc_move_if_owned(args)...));
	}

	template<typename T> requires std::is_trivially_default_constructible<T>::value
	constexpr void construct_value(T& t) noexcept {
		std::construct_at(std::addressof(t));
	}

	template<typename T, typename... Args>
	constexpr auto construct_value(T& t, Args&&... args) return_decltype_MAYTHROW(
		tc::construct(t, tc_move_if_owned(args)...)
	)

	template< typename T >
	void renew_default(T& t) noexcept {
		static_assert( std::is_nothrow_default_constructible<T>::value );
		tc::assert_most_derived(t);
		tc::destroy_static(t);
		::new (static_cast<void*>(std::addressof(t))) T; // :: ensures that non-class scope operator new is used, cast to void* ensures that built-in placement new is used  (18.6.1.3)
	}

	template< typename T >
	TC_DEBUGINLINE constexpr void renew_value(T& t) noexcept {
		tc::assert_most_derived(t);
		tc::destroy_static(t);
		NOEXCEPT(tc::construct_value(t));
	}

	////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
	// tc::renew: reconstruct an object, and do not expect any exception during reconstruction.
	//   - TC_ASSIGN_BY_RENEW implementation
	//   - rebind a reference like object, e.g. std::tuple<T&>

	template< typename T, typename... Args >
	TC_DEBUGINLINE constexpr void renew(T& t, Args&&... args) noexcept {
		static_assert(!std::is_trivially_default_constructible<T>::value || 0 < sizeof...(Args), "You must decide between renew_default and renew_value!");
		tc::assert_most_derived(t);
		tc::destroy_static(t);
		NOEXCEPT(tc::construct(t, tc_move_if_owned(args)...));
	}

	////////////////////////////////////////////////////////////////////////////////////////////////////////////////////
	// tc::assign: efficient assignment with priority: 0.customization 1.assignment operator 2.noexcept dtor-ctor. MAYTHROW from 0/1
	// tc::assign_NOEXCEPT: NOEXCEPT efficient assignment with priority: 0.customization 1.assignment operator 2.dtor-ctor. noexcept
	// tc::assign_THROW: generic assignment with priority: 0.customization 1.assignment operator 2.noexcept dtor-ctor 3.move assign from tc::make. MAYTHROW from 0/1/3

	namespace assign_adl {
		TC_DEFINE_ADL_TAG_TYPE(adl_tag)
	}

	namespace assign_detail {
		TC_DEFINE_ENUM(EAssign, eassign, (EFFICIENT)(EFFICIENTNOEXCEPT)(GENERIC))
		TC_DEFINE_ENUM(EOverload, eoverload, (CUSTOMIZATION)(ASSIGNOPERATOR)(DTORCTOR)(ASSIGNMAKE)(NONE))

		TC_SELECT_OVERLOAD(((EAssign)(c_eassign))((typename)(Lhs))((typename)(...)(Rhs)),
			((0, eoverloadCUSTOMIZATION, requires { assign_impl(tc::assign_adl::adl_tag, std::declval<Lhs&>(), std::declval<Rhs>()...); }))
			((1, eoverloadASSIGNOPERATOR, tc::safely_assignable_from<Lhs&, tc::mp_only<boost::mp11::mp_list<Rhs&&...>>>))
			((2, eoverloadDTORCTOR,
				requires { tc::construct(std::declval<Lhs&>(), std::declval<Rhs>()...); } &&
				(
					eassignEFFICIENTNOEXCEPT==c_eassign ||
					std::is_nothrow_destructible<std::remove_reference_t<Lhs>>::value && noexcept(tc::construct(std::declval<Lhs&>(), std::declval<Rhs>()...))
				)
			))
			((3, eoverloadASSIGNMAKE,
				(eassignGENERIC==c_eassign) &&
				tc::makeable_from<tc::decay_t<Lhs>, Rhs&&...> &&
				tc::safely_assignable_from<Lhs&, std::remove_reference_t<Lhs>&&>
			))
			((4, eoverloadNONE))
		)

		// 0. prefer customization if exists.
		template<EAssign c_eassign, typename Lhs, typename... Rhs> requires (eoverloadCUSTOMIZATION == select_overload<c_eassign, Lhs, Rhs...>::value)
		constexpr void assign_impl(Lhs& lhs, Rhs&&... rhs) noexcept(eassignEFFICIENTNOEXCEPT==c_eassign || noexcept(assign_impl(tc::assign_adl::adl_tag, lhs, tc_move_if_owned(rhs)...))) {
			if constexpr(eassignEFFICIENTNOEXCEPT==c_eassign) {
				NOEXCEPT(assign_impl(tc::assign_adl::adl_tag, lhs, tc_move_if_owned(rhs)...));
			} else {
				assign_impl(tc::assign_adl::adl_tag, lhs, tc_move_if_owned(rhs)...);
			}
		}

		// 1. If lhs=tc_move_if_owned(rhs) is safely defined, we assume it provides basic exception guarantee and most efficient.
		template<EAssign c_eassign, typename Lhs, typename Rhs> requires (eoverloadASSIGNOPERATOR == select_overload<c_eassign, Lhs, Rhs>::value)
		TC_DEBUGINLINE constexpr void assign_impl(Lhs& lhs, Rhs&& rhs) noexcept(eassignEFFICIENTNOEXCEPT==c_eassign || tc::nothrow_assignable_from<Lhs&, Rhs&&>) {
			if constexpr(eassignEFFICIENTNOEXCEPT==c_eassign) {
				NOEXCEPT(lhs=tc_move_if_owned(rhs));
			} else {
				lhs=tc_move_if_owned(rhs);
			}
		}

		// 2. Otherwise, if tc::construct(lhs, tc_move_if_owned(rhs)...) exists and,
		//    1) dtor and tc::construct(...) are noexcept, or
		//    2) we need efficient NOEXCEPT assignment,
		//    we use dtor followed by ctor
		template<EAssign c_eassign, typename Lhs, typename... Rhs> requires (eoverloadDTORCTOR == select_overload<c_eassign, Lhs, Rhs...>::value)
		constexpr void assign_impl(Lhs& lhs, Rhs&&... rhs) noexcept {
			static_assert(!std::is_trivially_default_constructible<std::remove_reference_t<Lhs>>::value || 0 < sizeof...(Rhs), "You must decide between renew_default and renew_value!");
			tc::renew(lhs, tc_move_if_owned(rhs)...);
		}

		template<EAssign c_eassign, typename Lhs, typename Rhs> requires (eoverloadDTORCTOR == select_overload<c_eassign, Lhs, Rhs>::value && std::is_lvalue_reference<Rhs>::value && tc::derived_from<std::remove_reference_t<Rhs>, Lhs>)
		constexpr void assign_impl(Lhs& lhs, Rhs&& rhs) noexcept {
			_ASSERT(std::addressof(lhs)!=std::addressof(rhs)); // check against self assignment
			tc::renew(lhs, rhs);
		}

		// 3. Otherwise, if
		//    1) Lhs is tc::makeable_from Rhs... and
		//    2) move assignment is safely defined
		//    we move assign tc::make.
		//    - throw during make: original lhs is kept.
		//    - throw during move assignment: we assume move assignment provides basic exception guarantee.
		template<EAssign c_eassign, typename Lhs, typename... Rhs> requires (eoverloadASSIGNMAKE == select_overload<c_eassign, Lhs, Rhs...>::value)
		constexpr void assign_impl(Lhs& lhs, Rhs&&... rhs) noexcept(noexcept(lhs=tc::make<tc::decay_t<Lhs>>(tc_move_if_owned(rhs)...))) {
			static_assert(!std::is_trivially_default_constructible<std::remove_reference_t<Lhs>>::value || 0 < sizeof...(Rhs), "You must decide between renew_default and renew_value!");
			lhs=tc::make<tc::decay_t<Lhs>>(tc_move_if_owned(rhs)...);
		}
	}

	template<typename Lhs, typename... Rhs>
	TC_DEBUGINLINE constexpr auto assign_THROW(Lhs&& lhs, Rhs&&... rhs) return_decltype_allow_xvalue_MAYTHROW(
		tc::assign_detail::assign_impl<tc::assign_detail::eassignGENERIC>(lhs, tc_move_if_owned(rhs)...), tc_move_if_owned(lhs)
	)

	template<typename Lhs, typename... Rhs>
	TC_DEBUGINLINE constexpr auto assign(Lhs&& lhs, Rhs&&... rhs) return_decltype_allow_xvalue_MAYTHROW(
		tc::assign_detail::assign_impl<tc::assign_detail::eassignEFFICIENT>(lhs, tc_move_if_owned(rhs)...), tc_move_if_owned(lhs)
	)

	template<typename Lhs, typename... Rhs>
	TC_DEBUGINLINE constexpr Lhs&& assign_NOEXCEPT(Lhs&& lhs, Rhs&&... rhs) noexcept requires
		requires { tc::assign_detail::assign_impl<tc::assign_detail::eassignEFFICIENTNOEXCEPT>(lhs, tc_move_if_owned(rhs)...); }
	{
		tc::assign_detail::assign_impl<tc::assign_detail::eassignEFFICIENTNOEXCEPT>(lhs, tc_move_if_owned(rhs)...);
		return tc_move_if_owned(lhs);
	}

	template<tc::decayed T, typename... Args>
	constexpr T exchange(T& t, Args&&... args) noexcept(tc::nothrow_constructible_from<T, T&&> && noexcept(tc::assign_THROW(t, tc_move_if_owned(args)...)))
		requires
			std::is_move_constructible<T>::value &&
			requires { tc::assign_THROW(t, tc_move_if_owned(args)...); }
	{
		T tOld=tc_move_always(t); // MAYTHROW
		tc::assign_THROW(t, tc_move_if_owned(args)...); // MAYTHROW
		return tOld;
	}
}

#define TC_ASSIGN_BY_RENEW_IMPL(Lhs, Rhs, /*SelfAssignCheck*/...) \
	Lhs& operator=(Rhs rhs) & noexcept { \
		/*static_assert( std::convertible_to< S, T >, "assignment must correspond to implicit construction" ); */ \
		__VA_ARGS__ { \
			tc::renew(*this, tc_move_if_owned(rhs)); \
		} \
		return *this; \
	}

#define COPY_SELF_ASSIGN_CHECK(Lhs, Rhs) \
	static_assert(std::same_as<Lhs, std::remove_cvref_t<Rhs>> && std::is_lvalue_reference<Rhs>::value); \
	if(std::addressof(rhs)!=this)

// Self assignment check only need to be applied if std::remove_cvref_t<Rhs> and Lhs are the same type and Rhs is an lvalue reference, because
//   1. for rvalue references passed to the C++ library, the caller must ensure that they can be treated as temporaries, e.g., that they don't alias.
//      - https://eel.is/c++draft/res.on.arguments#note-2
//      - https://eel.is/c++draft/lib.types.movedfrom#2
//   2. values cannot alias.
//   3. for same type copy assignment, rhs must be unchanged. https://en.cppreference.com/w/cpp/named_req/CopyAssignable

// TC_ASSIGN_BY_RENEW:  assignment which has no danger of overlapping/self assignment. We must look case by case if Lhs and Rhs are different types and may overlap.
#define TC_ASSIGN_BY_RENEW(Lhs, Rhs) TC_ASSIGN_BY_RENEW_IMPL(TC_FWD(Lhs), TC_FWD(Rhs), static_assert(!std::same_as<Lhs, std::remove_cvref_t<Rhs>> || !std::is_lvalue_reference<Rhs>::value);)
// TC_COPY_ASSIGN_BY_RENEW: same type copy assignment. check against self assignment is always needed because of dtor->ctor.
#define TC_COPY_ASSIGN_BY_RENEW(Lhs, Rhs) TC_ASSIGN_BY_RENEW_IMPL(TC_FWD(Lhs), TC_FWD(Rhs), COPY_SELF_ASSIGN_CHECK(TC_FWD(Lhs), TC_FWD(Rhs)))

#define TC_ASSIGN_BY_SWAP(T) \
	T& operator=( T other ) & noexcept { \
		swap( *this, other ); /*not tc::swap, which may be implemented in terms of move, which would be circular*/ \
		return *this; \
	}
