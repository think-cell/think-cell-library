// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "assert_defs.h"
#include "functors.h"
#include "make_fwd.h"

#include <boost/integer.hpp>
tc_disable_warnings_begin(((CLANG)(-Wdeprecated-declarations))) // sprintf is deprecated in Xcode14.1 RC
#include <boost/filesystem/path.hpp>
tc_disable_warnings_end

#include <type_traits>

//-----------------------------------------------------------------------------------------------------------------------------

namespace tc {
	//-------------------------------------------------------------------------------------------------------------------------

	/////////////////////////////////////////////
	// base_cast
	// (cannot be implemented like derived_cast because when deriving protected, derived to base cast is often publicly inaccessible)

	#pragma push_macro("BASE_CAST_IMPL")
	#define BASE_CAST_IMPL(cvref) \
	template<typename Dst> requires std::is_class<Dst>::value \
	[[nodiscard]] TC_DEBUGINLINE constexpr Dst cvref base_cast(typename std::type_identity<Dst>::type cvref t) noexcept { \
		static_assert(std::same_as<std::remove_cvref_t<Dst>, Dst>); \
		return static_cast<Dst cvref>(t); \
	}
	BASE_CAST_IMPL(&)
	BASE_CAST_IMPL(&&)
	BASE_CAST_IMPL(*)
	BASE_CAST_IMPL(const&)
	BASE_CAST_IMPL(const&&)
	BASE_CAST_IMPL(const*)
	BASE_CAST_IMPL(volatile&)
	BASE_CAST_IMPL(volatile&&)
	BASE_CAST_IMPL(volatile*)
	BASE_CAST_IMPL(const volatile&)
	BASE_CAST_IMPL(const volatile&&)
	BASE_CAST_IMPL(const volatile*)
	#pragma pop_macro("BASE_CAST_IMPL")

	/////////////////////////////////////////////
	// is_type
	
	namespace is_type_default {
		template<typename T, typename U> requires (!tc::derived_from<U, T> && std::is_polymorphic<U>::value)
		constexpr bool is_type_impl(std::type_identity<T>, U const& u) noexcept {
			static_assert(tc::derived_from<T, U>);
			return nullptr != dynamic_cast<T const*>(std::addressof(u));
		}

		template<typename T, tc::derived_from<T> U>
		constexpr tc::constant<true> is_type_impl(std::type_identity<T>, U const& u) noexcept {
			return {};
		}
	}
	TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(internal_is_type, is_type)

	template<typename T>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto is_type(auto const& u) return_decltype_noexcept(
		tc::internal_is_type(std::type_identity<T>(), u)
	)

	/////////////////////////////////////////////
	// derived_cast
	
	namespace derived_cast_default {
		template<typename To, typename From>
		concept runtime_checked_derived_cast = !std::same_as<To, From> && requires { tc::is_type<To>(std::declval<From const&>()); };

		template<typename To, typename From>
		constexpr void check_derived_cast(From const& obj) noexcept {
			_ASSERT(tc::is_type<To>(obj));
		}

		template<typename To, typename From, bool bChecked>
		TC_DEBUGINLINE constexpr same_cvref_t< To, From&&> derived_cast_impl(std::type_identity<To>, From&& t, std::bool_constant<bChecked>) noexcept {
			static_assert( tc::derived_from<To, std::remove_reference_t<From>>, "derived_cast is for downcasts only.");
			if constexpr (bChecked && runtime_checked_derived_cast<To, From>) {
				check_derived_cast<To>(t);
			}
			return static_cast< apply_cvref_t< To, From&&> >(TC_MSVC_WORKAROUND_REF(t));
		}

		template<typename To, typename From, bool bChecked>
		TC_DEBUGINLINE constexpr same_cvref_t< To, From>* derived_cast_impl(std::type_identity<To>, From* pt, std::bool_constant<bChecked>) noexcept {
			static_assert( tc::derived_from<To, std::remove_pointer_t<From>>, "derived_cast is for downcasts only.");
			if constexpr (bChecked && runtime_checked_derived_cast<To, From>) {
				if (nullptr != pt) check_derived_cast<To>(*pt);
			}
			return static_cast< apply_cvref_t< To, From>* >(pt);
		}
	}
	TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(derived_cast_no_ref, derived_cast)

	template<typename To, typename From>
	[[nodiscard]] TC_DEBUGINLINE constexpr decltype(auto) derived_cast(From&& t) noexcept {
		static_assert(std::same_as<std::remove_reference_t<To>, To>);
		return tc::derived_cast_no_ref(std::type_identity<To>(), tc_move_if_owned(t), /*bChecked*/tc::constant<true>());
	}

	template<typename To, typename From>
	[[nodiscard]] TC_DEBUGINLINE constexpr decltype(auto) unchecked_derived_cast(From&& t) noexcept {
		static_assert(std::same_as<std::remove_reference_t<To>, To>);
		return tc::derived_cast_no_ref(std::type_identity<To>(), tc_move_if_owned(t), /*bChecked*/tc::constant<false>());
	}

	/////////////////////////////////////////////
	// to_underlying

	namespace to_underlying_default {
		template< tc::actual_char T >
		[[nodiscard]] TC_DEBUGINLINE constexpr auto to_underlying_impl(T t)
			return_decltype_noexcept( static_cast<typename boost::uint_t<sizeof(T)*8>::exact>(t) )

		template< tc::enum_type T >
		[[nodiscard]] TC_DEBUGINLINE constexpr auto to_underlying_impl( T e ) noexcept {
			return static_cast<std::underlying_type_t<T>>(e);
		}

		// No implicit conversions to bool
		template< std::same_as<bool> T >
		[[nodiscard]] TC_DEBUGINLINE constexpr auto to_underlying_impl(T b) noexcept {
			STATICASSERTEQUAL(sizeof(bool), sizeof(unsigned char));
			return static_cast<unsigned char>(b);
		}
	}

	TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(to_underlying)

	template<typename T>
	using underlying_type_t = decltype(tc::to_underlying(std::declval<T>()));

	namespace from_underlying_default {
		template< tc::actual_char T >
		[[nodiscard]] TC_DEBUGINLINE constexpr auto from_underlying_impl(std::type_identity<T>, underlying_type_t<T> t) noexcept {
			// We don't need to do any checks, the underlying type has the same size.
			return static_cast<T>(t);
		}

		template< tc::enum_type T >
		[[nodiscard]] TC_DEBUGINLINE constexpr auto from_underlying_impl(std::type_identity<T>, underlying_type_t<T> e) noexcept {
			// We cannot do checks on arbitrary enums; there's a specialization for contiguous enums.
			return static_cast<T>(e);
		}

		[[nodiscard]] constexpr auto from_underlying_impl(std::type_identity<bool>, underlying_type_t<bool> b) noexcept {
			_ASSERTANYOF(b, (0)(1));
			return static_cast<bool>(b);
		}
	}
	TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(from_underlying_no_cast, from_underlying)

	template<typename T, typename U>
		requires tc::makeable_from<tc::underlying_type_t<T>, U>
	[[nodiscard]] TC_DEBUGINLINE constexpr T from_underlying(const U& value) return_MAYTHROW(
		tc::from_underlying_no_cast(std::type_identity<T>{}, tc::make<tc::underlying_type_t<T>>(value))
	)

	/////////////////////////////////////////////
	// as_unsigned/signed

	template<typename T>
	[[nodiscard]] constexpr tc::make_unsigned_t<T> as_unsigned(T const t) noexcept {
		static_assert( tc::actual_integer_like<T> );
		_ASSERTE( 0<=t );
		return t;
	}

	template<typename T> requires tc::actual_integer_like<T> && (!tc::is_signed<T>::value)
	[[nodiscard]] TC_DEBUGINLINE constexpr T as_unsigned(T const t) noexcept {
		static_assert(std::same_as<tc::make_unsigned_t<T>, T>);
		return t;
	}

	template<typename T>
	[[nodiscard]] constexpr tc::make_signed_t<T> as_signed(T const t) noexcept {
		static_assert( tc::actual_integer_like<T> );
		_ASSERTE( t <= tc::as_unsigned(std::numeric_limits<tc::make_signed_t<T>>::max()) );
		return static_cast<tc::make_signed_t<T>>(t);
	}

	template<typename T> requires tc::actual_integer_like<T> && tc::is_signed<T>::value
	[[nodiscard]] TC_DEBUGINLINE constexpr tc::make_signed_t<T> as_signed(T const t) noexcept {
		return t;
	}

#define tc_decay_bitfield(...) \
	([&](auto char_const_volatile) noexcept { \
		using BitfieldBaseType = std::remove_reference_t<decltype((__VA_ARGS__))>; \
		static_assert( \
			(tc::actual_integer<BitfieldBaseType> || tc::enum_type<BitfieldBaseType>) && \
			/* Taking the address of a bit-field is disallowed and a non-const reference cannot bind to a bit-field. */ \
			!requires { reinterpret_cast<typename decltype(char_const_volatile)::type&>(__VA_ARGS__); }, \
			"\"" #__VA_ARGS__ "\" is not a bit field" \
		); \
		return __VA_ARGS__; \
	})(std::type_identity<char const volatile>{})

	/////////////////////////////////////////////
	// const casts

	tc_disable_warnings_begin(((MSVC)(4180))) // qualifier applied to function type has no meaning; ignored

		template <typename T>
		[[nodiscard]] TC_DEBUGINLINE constexpr T const& as_const(T& t) noexcept { // intention is to avoid side-effects
			return static_cast<T const&>(t);
		}
		template <typename T, unsigned Lifetime>
		[[nodiscard]] TC_DEBUGINLINE constexpr T const& as_const(tc::temporary<T, Lifetime>& tmp) noexcept {
			return static_cast<T const&>(tmp);
		}

		template <typename T> requires std::is_rvalue_reference<T&&>::value
		[[nodiscard]] TC_DEBUGINLINE constexpr T&& as_const(T&& t) noexcept { // needed in generic code when both values and references can occur
			static_assert(!std::is_lvalue_reference<T&&>::value);
			return static_cast<T&&>(t);
		}

		template<typename T>
		using as_const_t = decltype(tc::as_const(std::declval<T>()));

		template< typename T >
		[[nodiscard]] TC_DEBUGINLINE constexpr std::remove_const_t<T>& as_mutable(T& t) noexcept {
			return const_cast<std::remove_const_t<T>&>(t);
		}

	tc_disable_warnings_end

	template< typename T >
	[[nodiscard]] TC_DEBUGINLINE constexpr T const* as_const_ptr( T const* pt ) noexcept {
		return pt;
	}

	template< typename T >
	[[nodiscard]] TC_DEBUGINLINE constexpr T* as_mutable_ptr( T const* pt ) noexcept {
		return const_cast<T*>(pt);
	}

	/////////////////////////////////////////////
	// void_cast
	namespace void_cast_detail {
		template <typename Dst, typename Src>
		TC_DEBUGINLINE void Check(Src const* const p) noexcept {
			static_assert(std::is_void<Src>::value,"Src must be possibly qualified void*");
			static_assert(!std::is_reference<Dst>::value);
			// static_assert(!std::is_void<Dst>::value); // practical for generic code to allow it
			if constexpr (requires { requires 1 < alignof(Dst); }) {
				_ASSERT(0 == reinterpret_cast<std::uintptr_t>(p) % alignof(Dst));
			}
		}
	}

#pragma push_macro("DEFINE_VOID_CAST_OVERLOAD")
#undef DEFINE_VOID_CAST_OVERLOAD

#define DEFINE_VOID_CAST_OVERLOAD(cv) \
	template <typename Dst, typename Src> \
	[[nodiscard]] TC_DEBUGINLINE Dst cv* void_cast(Src cv* p) noexcept { \
		void_cast_detail::Check<Dst, Src>(p); \
		return static_cast<Dst cv*>(p); \
	}

	DEFINE_VOID_CAST_OVERLOAD()
	DEFINE_VOID_CAST_OVERLOAD(const)
	DEFINE_VOID_CAST_OVERLOAD(volatile)
	DEFINE_VOID_CAST_OVERLOAD(const volatile)

#pragma pop_macro("DEFINE_VOID_CAST_OVERLOAD")

	/////////////////////////////////////////////
	// implicit_cast

	template<typename TTarget, typename TSource> requires (!tc::actual_integer<std::remove_reference_t<TSource>>) && tc::safely_convertible_to<TSource&&, TTarget>
	[[nodiscard]] TC_DEBUGINLINE constexpr TTarget implicit_cast(TSource&& src) noexcept {
		return tc_move_if_owned(src);
	}

	// bit filed cannot bind to universal reference
tc_disable_warnings_begin(((MSVC)(4244))) // disable warning C4244: conversion from 'int' to 'float', possible loss of data
	template<typename TTarget, typename TSource> requires tc::actual_integer<TSource> && tc::safely_convertible_to<TSource&&, TTarget>
	[[nodiscard]] TC_DEBUGINLINE constexpr TTarget implicit_cast(TSource src) noexcept {
		return src;
	}
tc_disable_warnings_end

	/////////////////////////////////////////////
	// reluctant_implicit_cast
	// Returns a reference to its argument whenever possible, otherwise performs an implicit conversion.

	template<typename TTarget, typename TSource>
	[[nodiscard]] TC_DEBUGINLINE std::conditional_t<
		tc::reference_derived_from<TSource, TTarget>,
		TSource&&,
		TTarget
	> reluctant_implicit_cast(TSource&& src) noexcept {
		static_assert(std::same_as<std::remove_cvref_t<TTarget>, TTarget>);
		return tc_move_if_owned(src);
	}

	/////////////////////////////////////////////
	// as_c_str
	namespace as_c_str_detail::no_adl {
		template<typename Char>
		struct try_convert_impl {
			template<typename T> requires std::convertible_to<T&&, Char const*>
			TC_DEBUGINLINE static constexpr Char const* convert(T&& t) noexcept {
				return tc_move_if_owned(t);
			}

			// The overload to non mutable pointer has higher priority as it has more requirements.
			template<typename T> requires std::convertible_to<T&&, Char const*> && std::convertible_to<T&&, Char*>
			TC_DEBUGINLINE static constexpr Char* convert(T&& t) noexcept {
				return tc_move_if_owned(t);
			}
		};

		template<typename ... T>
		struct try_convert : try_convert_impl<T>... {
			using try_convert_impl<T>::convert...;
		};

		using try_convert_char_ptr = boost::mp11::mp_rename<tc::actual_char_types, try_convert>;
	}

	namespace as_c_str_default {
		template<typename Str> requires requires(Str&& str) { { str.c_str() } -> tc::actual_char_ptr; }
		TC_DEBUGINLINE constexpr auto* as_c_str_impl(Str&& str) noexcept {
			return str.c_str();
		}

		template<typename Str> requires
			(!requires(Str&& str) { { str.c_str() } -> tc::actual_char_ptr; }) // lower priority then overload above
			&& requires(Str&& str) { as_c_str_detail::no_adl::try_convert_char_ptr::convert(tc_move_if_owned(str)); }
		TC_DEBUGINLINE constexpr auto* as_c_str_impl(Str&& str) noexcept {
			return as_c_str_detail::no_adl::try_convert_char_ptr::convert(tc_move_if_owned(str));
		}
	}

	TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(as_c_str)

	namespace as_c_str_adl {
		template<tc::actual_char Char, typename Traits, typename Alloc>
		TC_DEBUGINLINE constexpr Char* as_c_str_impl(adl_tag_t, std::basic_string<Char, Traits, Alloc>& str) noexcept
		{
			return str.data(); // since C++ 11, performs same function as c_str(). cannot use tc::ptr_begin to avoid circular dependency
		}
		template<tc::actual_char Char, typename Traits, typename Alloc>
		TC_DEBUGINLINE constexpr Char* as_c_str_impl(adl_tag_t, std::basic_string<Char, Traits, Alloc>&& str) noexcept
		{
			return str.data(); // since C++ 11, performs same function as c_str(). cannot use tc::ptr_begin to avoid circular dependency
		}
	}
}

