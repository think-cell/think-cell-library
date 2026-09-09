// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "assert_defs.h"
#include "make_fwd.h"
#include "compare_fwd.h"
#include "../container/string.h"
#include "../atomic.h"

#include <boost/logic/tribool.hpp>

#include <optional>
#include <vector>
#include <memory> // std::addressof

namespace tc {
	template<typename T>
	concept dereferencable = requires { *std::declval<T>(); };

	template<typename T>
	concept optional_like = tc::makeable_from<bool, std::remove_reference_t<T> const&> && tc::dereferencable<T>;

	namespace optional_adl {
		template<typename T>
		struct optional;
	}
	using optional_adl::optional;

	template<typename T>
	concept optional_instance = (tc::instance<T, tc::optional> || tc::instance<T, std::optional>) && optional_like<T>;

	template<typename T>
	inline bool constexpr enable_ptr_like = std::is_pointer<std::remove_reference_t<T>>::value
		// Covers std::unique_ptr, std::shared_ptr, boost::interprocess::offset_ptr, RefT
		// element_type is blessed by std::pointer_traits
		|| requires { typename std::remove_reference_t<T>::element_type; };

	template<typename T>
	concept ptr_like = enable_ptr_like<T> && optional_like<T>;
}

namespace tc::no_adl {
	//////////////////////////
	// decay

	// std::vector<bool>::const_reference is bool (C++ standard)
	template<>
	struct decay_impl<std::vector<bool>::reference> {
		using type = bool;
	};
#ifndef TC_PRIVATE
	template<typename T>
	struct decay_impl<std::atomic<T>> {
		using type = tc::decay_t<T>; // recursive
	};
#endif
	template<typename T, auto c_orderDefault>
	struct decay_impl<tc::atomic<T, c_orderDefault>> {
		using type = tc::decay_t<T>; // recursive
	};

	template<typename First, typename Second>
	struct decay_impl<std::pair<First, Second>> {
		using type = std::pair<tc::decay_t<First>, tc::decay_t<Second>>;
	};

	//////////////////////////
	// is_value_safely_constructible

	template<typename TTarget, auto val>
	struct is_value_safely_constructible_from_constant
		: tc::constant<tc::safely_constructible_from<TTarget, decltype(val)>>
	{};

	template<tc::actual_integer_like TTarget, tc::actual_integer auto val>
	struct is_value_safely_constructible_from_constant<TTarget, val>
		: tc::constant<tc::in_range<TTarget>(val)>
	{};

	template<std::floating_point TTarget, tc::actual_integer auto val>
	struct is_value_safely_constructible_from_constant<TTarget, val>
		: tc::constant<tc::compare_detail::is_exactly_representable<TTarget>(val)>
	{};

	// std::integral_constant delegates to the underlying type
	template<typename TTarget, typename TConstant> requires
		tc::instance_tx<std::remove_reference_t<TConstant>, std::integral_constant> &&
		std::is_constructible<TTarget, typename std::remove_reference_t<TConstant>::value_type>::value
	struct is_value_safely_constructible<TTarget, TConstant>
		: is_value_safely_constructible_from_constant<TTarget, std::remove_reference_t<TConstant>{}()>
	{};

	//////////////////////////
	// is_class_safely_constructible

	template <typename TTarget, typename... Args>
	struct is_class_safely_constructible final : tc::constant<true> {};

	// allow only copy construction from other classes, everything else we do ourselves
	template <typename T, typename A, typename Arg0, typename... Args>
	struct is_class_safely_constructible<std::vector<T,A>, Arg0, Args...> final
		: tc::constant<
			0==sizeof...(Args) &&
			tc::actual_class<std::remove_reference_t<Arg0>>
		>
	{
	};

	// allow only copy construction from other classes, everything else we do ourselves
	template <typename C, typename T, typename A, typename Arg0, typename... Args>
	struct is_class_safely_constructible<std::basic_string<C,T,A>, Arg0, Args...> final
		: tc::constant<
			0==sizeof...(Args) &&
			( tc::actual_class<std::remove_reference_t<Arg0>> || std::convertible_to<Arg0, C const*> )
		>
	{
	};

	// Restrict optional constructors

	// We consider the constructor optional<TTarget>::optional(TSource&&) dubious and
	// prefer optional<TTarget>::optional(std::in_place, TSource&&).
	// However, it is consistent with allowing optional<TTarget>::operator=(TSource&&),
	// which may be more efficient than optional::emplace and is used in constructs like
	// tc::change(otarget, source).
	template <typename TTarget, typename TSource, typename TSourceNocvref = std::remove_cvref_t<TSource>>
	struct is_optional_safely_constructible : tc::constant<
		tc::safely_constructible_from<TTarget, TSource> ||
		( // class type might have a convert operator to std::optional
			tc::actual_class<TSourceNocvref> &&
			!safely_constructible_from_detail::object_constructible_from<TTarget, TSource> // in this case TTarget must not be constructible from the class type to avoid ambiguity
		)
	> {};

	template <typename TTarget, typename Nullopt>
	struct is_optional_safely_constructible<TTarget, /*TSource*/Nullopt, /*TSourceNocvref*/std::nullopt_t> : tc::constant<true> {};

	template <typename TTarget, typename Optional, typename T>
	struct is_optional_safely_constructible<TTarget, /*TSource*/Optional, /*TSourceNocvref*/std::optional<T>>
		: tc::constant<tc::safely_constructible_from<TTarget, tc::same_cvref_t<T, Optional>>>
	{};

	template <typename T, typename Arg0, typename... Args>
	struct is_class_safely_constructible<std::optional<T>, Arg0, Args...> final : std::conditional_t<
		std::same_as<std::remove_cvref_t<Arg0>, std::in_place_t>,
#ifdef __GNUC__ // workaround gcc12 internal compiler error
		std::integral_constant<bool, tc::safely_constructible_from<T, Args...>>,	
#else
		tc::constant<tc::safely_constructible_from<T, Args...>>,
#endif
		std::conjunction<tc::constant<0 == sizeof...(Args)>, is_optional_safely_constructible<T, Arg0>>
	> {};

	template<typename TFirst, typename TSecond, typename ArgFirst, typename ArgSecond>
	struct is_class_safely_constructible<std::pair<TFirst, TSecond>, ArgFirst, ArgSecond> final: tc::constant<
		tc::safely_constructible_from<TFirst, ArgFirst> &&
		tc::safely_constructible_from<TSecond, ArgSecond>
	> {};

	template<typename TFirst, typename TSecond, typename TPair> requires tc::instance<std::remove_reference_t<TPair>, std::pair>
	struct is_class_safely_constructible<std::pair<TFirst, TSecond>, TPair> final: tc::constant<
		tc::safely_constructible_from<TFirst, decltype((std::declval<TPair>().first))> &&
		tc::safely_constructible_from<TSecond, decltype((std::declval<TPair>().second))>
	> {};

	//////////////////////////
	// is_safely_convertible_to_reference specializations

	template <typename ReferenceWrapper, typename TTarget> requires tc::instance<std::remove_reference_t<ReferenceWrapper>, std::reference_wrapper>
	struct is_safely_convertible_to_reference<ReferenceWrapper, TTarget> final : tc::constant<
		tc::safely_convertible_to_detail::safely_convertible_to_reference_no_temporary<ReferenceWrapper, TTarget> ||
		tc::safely_convertible_to_detail::safely_convertible_to_reference<typename std::remove_reference_t<ReferenceWrapper>::type&, TTarget>
	> {};

	//////////////////////////
	// common_reference_impl

	template<template<typename> typename TQual, template<typename> typename UQual>
	struct common_reference_impl<bool, tc::decay_t<decltype(boost::indeterminate)>, TQual, UQual> {
		using type = boost::tribool;
	};

	template<typename T, typename U, template<typename> typename TQual, template<typename> typename UQual> requires
		(!tc::instance<T, std::reference_wrapper>) &&
		requires { typename tc::common_reference_t<TQual<T>, U&>; }
	struct common_reference_impl<T, std::reference_wrapper<U>, TQual, UQual> {
		using type = tc::common_reference_t<TQual<T>, U&>;
	};

	template<typename T, template<typename> typename TQual, template<typename> typename UQual>
	struct common_reference_impl<T, std::nullopt_t, TQual, UQual> : std::conditional<tc::optional_instance<T>, T, std::optional<T>> {};

	// Disambiguate common_type_t<tc::constant<...>, std::nullopt_t>
	template<typename T, T t, template<typename> typename TQual, template<typename> typename UQual>
	struct common_reference_impl<std::integral_constant<T, t>, std::nullopt_t, TQual, UQual> {
		static_assert(!std::same_as<T, std::nullopt_t>);
		static_assert(requires { requires !tc::optional_instance<T> || tc::make<bool>(t); });
		using type = std::optional<tc::constant<t>>;
	};

	template<tc::optional_instance TOptional, tc::optional_instance UOptional, template<typename> typename TQual, template<typename> typename UQual> requires
		requires { typename tc::common_reference_t<TQual<tc::mp_only<TOptional>>, UQual<tc::mp_only<UOptional>>>; }
	struct common_reference_impl<TOptional, UOptional, TQual, UQual> {
		using type = typename decltype([]() consteval noexcept {
			using T = tc::common_reference_t<TQual<tc::mp_only<TOptional>>, UQual<tc::mp_only<UOptional>>>;
			if constexpr (tc::decayed<T> && tc::instance<TOptional, std::optional> && tc::instance<UOptional, std::optional>) {
				return std::type_identity<std::optional<T>>();
			} else {
				return std::type_identity<tc::optional<T>>();
			}
		}())::type;
	};

	template<tc::optional_instance TOptional, typename U, template<typename> typename TQual, template<typename> typename UQual> requires
		(!tc::optional_instance<U>) &&
		(!std::same_as<U, std::nullopt_t>) &&
		(!tc::safely_convertible_to<TQual<TOptional>, U>) &&
		requires { typename tc::common_reference_t<TQual<tc::mp_only<TOptional>>, UQual<U>>; }
	struct common_reference_impl<TOptional, U, TQual, UQual> {
		using type = typename decltype([]() consteval noexcept {
			using T = tc::common_reference_t<TQual<tc::mp_only<TOptional>>, UQual<U>>;
			if constexpr (tc::decayed<T> && tc::instance<TOptional, std::optional>) {
				return std::type_identity<std::optional<T>>();
			} else {
				return std::type_identity<tc::optional<T>>();
			}
		}())::type;
	};

} // namespace tc::no_adl

namespace tc::nothrow_adl {
	// std::optional
	template<typename T, typename TOptional> requires
		tc::instance<std::remove_reference_t<TOptional>, std::optional> &&
		tc::nothrow_constructible_from<T, decltype(*std::declval<TOptional>())>
	void nothrow_constructible_impl(adl_tag_t, std::type_identity<std::optional<T>>, TOptional&& o) TC_UNEVALUATED;

	template<typename T, typename... Args> requires
		tc::nothrow_constructible_from<T, Args&&...>
	void nothrow_constructible_impl(adl_tag_t, std::type_identity<std::optional<T>>, std::in_place_t, Args&&... args) TC_UNEVALUATED;

	template<typename T, typename TValue> requires
		(!std::same_as<std::remove_cvref_t<TValue>, std::in_place_t>) &&
		tc::nothrow_constructible_from<T, TValue&&>
	void nothrow_constructible_impl(adl_tag_t, std::type_identity<std::optional<T>>, TValue&& val) TC_UNEVALUATED;

	// std::vector
	template<typename T, typename A> requires
		tc::nothrow_constructible_from<T, T const&>
	void nothrow_constructible_impl(adl_tag_t, std::type_identity<std::vector<T, A>>, std::vector<T, A> const& vec) TC_UNEVALUATED;

	// std::basic_string
	template<typename C, typename T, typename A>
	void nothrow_constructible_impl(adl_tag_t, std::type_identity<std::basic_string<C, T, A>>, std::basic_string<C, T, A> const& str) TC_UNEVALUATED;

	template<typename C, typename T, typename A, typename Rng> requires tc::safely_convertible_to<Rng&&, C const*> && tc::nothrow_constructible_from<C const*, Rng&&>
	void nothrow_constructible_impl(adl_tag_t, std::type_identity<std::basic_string<C, T, A>>, Rng&&) TC_UNEVALUATED;

	template<typename TTargetFirst, typename TTargetSecond, typename TSourceFirst, typename TSourceSecond> requires
		tc::nothrow_constructible_from<TTargetFirst, TSourceFirst&&> &&
		tc::nothrow_constructible_from<TTargetSecond, TSourceSecond&&>
	void nothrow_constructible_impl(adl_tag_t, std::type_identity<std::pair<TTargetFirst, TTargetSecond>>, TSourceFirst&&, TSourceSecond&&) TC_UNEVALUATED;
}

namespace tc {
#ifdef __clang__
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wundefined-var-template" // instantiation of variable 'uninitialized<D>' required here, but no definition is available
#pragma clang diagnostic ignored "-Wundefined-internal" // variable 'tc::(anonymous namespace)::uninitialized<(anonymous namespace)::CTestObjDerived>' has internal linkage but is not defined
#endif
	namespace {
		// Note: Using tc::uninitialized<T> causes clang warning
		//   > instantiation of variable 'tc::uninitialized<T>' required here, but no definition is available [-Wundefined-var-template]
		// at point of use.
		template<typename T> extern T uninitialized;
	}

	template<typename Derived, typename Base>
	consteval bool derived_from_without_offset_GCC_workaround() noexcept { // GCC fails to correctly evaluate the condition when inlined
		return static_cast<Base*>(std::addressof(tc::uninitialized<Derived>)) == static_cast<void*>(std::addressof(tc::uninitialized<Derived>));
	}
#ifdef __clang__
#pragma clang diagnostic pop
#endif

	template<typename Derived, typename Base>
	concept derived_from_without_offset = tc::derived_from<Derived, Base> && derived_from_without_offset_GCC_workaround<Derived, Base>();
}
