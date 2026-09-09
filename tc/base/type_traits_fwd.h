// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "generic_macros.h"
#include "move.h"
#include "type_list.h"
#include "tag_type.h"

#include <boost/preprocessor/facilities/empty.hpp>
#include <boost/preprocessor/facilities/overload.hpp>
#include <boost/preprocessor/logical/and.hpp>
#include <boost/integer.hpp>

#include <type_traits>
#include <limits>
#include <concepts>

#define STATICASSERTSAME(...) static_assert(false, "use `static_assert(std::same_as<" #__VA_ARGS__ ">)` instead")

#ifdef TC_MSVC_WORKAROUND
	// Can't use simple version on MSVC yet: https://developercommunity.visualstudio.com/t/static_assert-should-show-why-the-condit/11004073
	// Note that the definition uses `std::common_type_t` to allow mixing of `int`/`unsigned` values.
	#define STATICASSERTEQUAL(n1, n2, ...) static_assert(std::same_as< \
		std::integral_constant<std::common_type_t<decltype(n1), decltype(n2)>, (n1)>, \
		std::integral_constant<std::common_type_t<decltype(n1), decltype(n2)>, (n2)> \
	> __VA_OPT__(,) __VA_ARGS__)
#else
	#define STATICASSERTEQUAL(n1, n2, ...) static_assert((n1) == (n2) __VA_OPT__(,) __VA_ARGS__)
#endif

// Use as type of constructor arguments that are required for enabling / disabling constructor through SFINAE.
// To be replaced by template parameter default when Visual C++ supports template parameter defaults for functions.
struct unused_arg final {};

namespace tc {
	template <typename T, typename... U>
	concept either_of = (std::same_as<T, U> || ...);

	//////////////////////////
	// decay
	namespace no_adl {
		struct do_not_decay_arrays_or_slice_polymorphic_types {
			do_not_decay_arrays_or_slice_polymorphic_types() = delete;
			~do_not_decay_arrays_or_slice_polymorphic_types() = delete;
		};

		template<typename T>
		struct decay_impl { // customizable
			using type = std::decay_t<T>;
		};

		template<typename T> requires std::is_array<T>::value
		struct decay_impl<T> {
			using type = do_not_decay_arrays_or_slice_polymorphic_types;
		};

		template<typename T>
		struct decay {
			using type = typename decay_impl<std::remove_cvref_t<T>>::type;
		};

		template<typename T> requires std::is_reference<T>::value && std::is_polymorphic<std::remove_reference_t<T>>::value && (!std::is_final<std::remove_reference_t<T>>::value)
		struct decay<T> {
			using type = do_not_decay_arrays_or_slice_polymorphic_types;
		};
	}
	template<typename T>
	using decay_t = typename no_adl::decay<T>::type;

	//	auto a=b; uses std::decay
	// <=>
	//	auto a=decay_copy(b); uses tc::decay_t
	template<typename T>
	TC_DEBUGINLINE constexpr tc::decay_t<T&&> decay_copy(T&& t) noexcept {
		return tc_move_if_owned(t);
	}
	
	//////////////////////////
	// type classification concepts

	using actual_char_types = boost::mp11::mp_list<char, wchar_t, char8_t, char16_t, char32_t>;

	template<typename T>
	concept actual_char = boost::mp11::mp_set_contains<actual_char_types, std::remove_cv_t<T>>::value;

	template< typename T >
	concept actual_char_ptr = std::is_pointer<T>::value && tc::actual_char<std::remove_pointer_t<T>>;

	namespace char_like_detail {
		template<typename T>
		inline constexpr bool char_like_impl = tc::actual_char<T>; // Customizable
	}

	template<typename T>
	concept char_like = char_like_detail::char_like_impl<std::remove_cv_t<T>>;

	template< typename T >
	concept decayed = std::same_as< T, tc::decay_t<T> >;

	template<typename T>
	concept actual_integer = std::integral<T> && (!std::same_as<std::remove_cv_t<T>, bool>) && (!tc::actual_char<T>);

	template<typename T>
	concept actual_arithmetic = tc::actual_integer<T> || std::floating_point<T>;

	namespace actual_integer_like_detail {
		template<typename T>
		inline constexpr bool actual_integer_like_impl = tc::actual_integer<T>;
	}
	template<typename T>
	concept actual_integer_like = actual_integer_like_detail::actual_integer_like_impl<T>;

	namespace floating_point_like_detail {
		template<typename T>
		inline constexpr bool floating_point_like_impl = std::floating_point<T>;
	}
	template<typename T>
	concept floating_point_like = floating_point_like_detail::floating_point_like_impl<T>;

	template<typename T>
	concept enum_type = std::is_enum<T>::value;

	namespace actual_class_detail {
		template<typename T>
		bool constexpr actual_class_impl = std::is_class<T>::value;

		template<tc::actual_integer_like T>
		bool constexpr actual_class_impl<T> = false;
	}
	template<typename T>
	concept actual_class = actual_class_detail::actual_class_impl<T>;

	// std::is_signed is not customizable.
	// tc::is_signed works for user defined numerical types which customize std::numeric_limits, e.g. boost::multiprecision.
	template<typename T>
	struct is_signed: tc::constant<std::numeric_limits<T>::is_signed> {
		static_assert(std::numeric_limits<T>::is_specialized);
	};

	// tc::actual_signed_integer and tc::actual_unsigned_integer are needed to workaround MSVC compiler bugs:
	// https://developercommunity.visualstudio.com/t/MSVC-requires-expression-fails-to-short-/11115042
	// https://godbolt.org/z/TK3WPbT7h
	template<typename T>
	concept actual_signed_integer = tc::actual_integer<T> && tc::is_signed<T>::value;

	template<typename T>
	concept actual_unsigned_integer = tc::actual_integer<T> && (!tc::is_signed<T>::value);

	namespace no_adl {
		template<typename T>
		struct make_signed {};

		template<tc::actual_integer T>
		struct make_signed<T>: std::make_signed<T> {};

		template<typename T>
		struct make_unsigned {};

		template<tc::actual_integer T>
		struct make_unsigned<T>: std::make_unsigned<T> {};
	}

	template<typename T>
	using make_signed_t = typename no_adl::make_signed<T>::type;

	template<typename T>
	using make_unsigned_t = typename no_adl::make_unsigned<T>::type;

	// std::set is broken (TODO: fixed in VS17.4) with comparator with [[msvc::no_unique_address]] member: https://developercommunity.visualstudio.com/t/std::set-broken-under-VS-17124-with-n/10837331
	// We still want those types to model `tc::empty_type`, so specialize this trait to lie about their size.
	// The type has to be actually empty using clang!
	template<typename T>
	auto constexpr enable_empty_msvc_workaround = std::is_empty<T>::value;

	namespace empty_type_detail {
		template<typename T>
		constexpr bool is_empty() noexcept {
#ifdef TC_MSVC_WORKAROUND
			return enable_empty_msvc_workaround<T>;
#else
			static_assert(!enable_empty_msvc_workaround<T> || std::is_empty<T>::value, "a type is actually non-empty and it's not just the MSVC compiler bug");
			return std::is_empty<T>::value;
#endif
		}
	}
	template<typename T>
	concept empty_type = std::is_trivial<std::remove_cv_t<T>>::value && empty_type_detail::is_empty<std::remove_cv_t<T>>();

	//////////////////////////////////////////////////////////////////////////
	// least_uint_constant

	template<tc::actual_integer auto val>
	using int_value_least_t = std::conditional_t<
		0<=val,
		typename boost::int_max_value_t<val>::least,
		typename boost::int_min_value_t<val>::least
	>;

	template<tc::actual_integer auto val>
	using uint_value_least_t = typename boost::uint_value_t<val>::least;

	template<tc::actual_integer auto N> requires (0 <= N)
	using least_uint_constant = tc::constant<static_cast<tc::uint_value_least_t<N>>(N)>;

	//////////////////////////////////////////////////////////////////////////
	// TRAITFROMCONCEPT

	namespace no_adl {
		template<auto ConceptLambda>
		struct trait_from_concept {
			template<typename T>
			using trait = tc::constant<ConceptLambda.template operator()<T>()>;
		};
	}

	#define TRAITFROMCONCEPT(TheConcept) \
		tc::no_adl::trait_from_concept<[]<typename TraitFromConceptType /* prevent name shadow */> () consteval { return TheConcept<TraitFromConceptType>; }>::template trait

	//////////////////////////
	// static_verify

	template<bool b>
	bool constexpr static_verify = []() consteval noexcept { // not a concept because of https://developercommunity.visualstudio.com/t/MSVC-ignores-static_assert-inside-concep/10780672
		static_assert(b);
		return true;
	}();

	template<typename T>
	bool constexpr static_verify_complete = static_verify<requires { 0 < sizeof(T); }>;

	//////////////////////////
	// derived_from

	// 1. std::derived_from<X,X> is true only if X is a class type.
	// 2. use std::is_base_of for private/protected inheritance

	namespace derived_from_detail {
		// derived_from_impl_workaround not inlined because clang version < 16 does not support short-circuit evaluation in nested requirements.
		template<typename Derived, typename Base>
		concept derived_from_impl_workaround = std::same_as<Derived, Base>
			|| std::is_class<Derived>::value && tc::static_verify_complete<Derived> && std::derived_from<Derived, Base>;

		template<typename Derived, typename Base>
		bool constexpr derived_from_impl = derived_from_impl_workaround<Derived, Base>; // Customizable
	}

	template<typename Derived, typename Base>
	concept derived_from = derived_from_detail::derived_from_impl<std::remove_cv_t<Derived>, std::remove_cv_t<Base>>;

	namespace no_adl {
		template<template<typename...> typename A, template<typename...> typename B>
		struct is_same_template : tc::constant<false> {};

		template<template<typename...> typename A>
		struct is_same_template<A, A> : tc::constant<true> {};
	}
	template<template<typename...> typename A, template<typename...> typename B>
	concept same_template_as = no_adl::is_same_template<A, B>::value;
} // tc

	/////////////////////////////////////////////
	// is_instance

#define TC_IS_INSTANCE_TRAIT_IMPL(suffix, seq, seqTT, ...) \
namespace no_adl { \
	template<typename TInstance, template<TC_EXPAND seqTT> typename Template> struct is_instance ## suffix: tc::constant<false> {}; \
	template<typename TInstance, template<TC_EXPAND seqTT> typename Template> struct is_instance ## suffix<TInstance const, Template>: is_instance ## suffix<TInstance, Template> {}; \
	template<typename TInstance, template<TC_EXPAND seqTT> typename Template> struct is_instance ## suffix<TInstance volatile, Template>: is_instance ## suffix<TInstance, Template> {}; \
	template<typename TInstance, template<TC_EXPAND seqTT> typename Template> struct is_instance ## suffix<TInstance const volatile, Template>: is_instance ## suffix<TInstance, Template> {}; \
	template< \
		TC_PP_PARAMS_ENUM(seq), \
		template<TC_EXPAND seqTT> typename Template \
	> struct is_instance ## suffix<Template<TC_PP_PARAMS_ARG_ENUM(seq)>, Template> : tc::constant<true> { \
		__VA_ARGS__ \
	}; \
} \
using no_adl::is_instance ## suffix; \
template<typename TInstance, template<TC_EXPAND seqTT> typename Template> \
concept instance ## suffix = no_adl::is_instance ## suffix<TInstance, Template>::value;


#define TC_IS_INSTANCE_TRAIT(suffix, seq, ...) \
	TC_IS_INSTANCE_TRAIT_IMPL(suffix, seq, (TC_PP_PARAMS_TYPE_ENUM(seq)), __VA_ARGS__ )

namespace tc {
	// Each n in the suffix adds one non-type template parameter, each t a prefix type template parameter.
	TC_IS_INSTANCE_TRAIT(, ((typename)(...)(T)), using arguments = boost::mp11::mp_list<T...>;)
	TC_IS_INSTANCE_TRAIT(_a, ((auto)(V))((typename)(...)(T)), using arguments = boost::mp11::mp_list<tc::constant<V>, T...>; )
	TC_IS_INSTANCE_TRAIT(_ta, ((typename)(T1))((auto)(V))((typename)(...)(T)), using arguments = boost::mp11::mp_list<T1, tc::constant<V>, T...>;)
	TC_IS_INSTANCE_TRAIT_IMPL(_tx,
		((typename)(T1))((T1)(V))((typename)(...)(T)),
		(typename U, U, typename...),
		using arguments = boost::mp11::mp_list<T1, tc::constant<V>, T...>;)

	TC_IS_INSTANCE_TRAIT(_tta, ((typename)(T1))((typename)(T2))((auto)(V))((typename)(...)(T)), using arguments = boost::mp11::mp_list<T1, T2, tc::constant<V>, T...>;)
	TC_IS_INSTANCE_TRAIT(_ttta, ((typename)(T1))((typename)(T2))((typename)(T3))((auto)(V))((typename)(...)(T)), using arguments = boost::mp11::mp_list<T1, T2, T3, tc::constant<V>, T...>;)
	TC_IS_INSTANCE_TRAIT(_tttaa, ((typename)(T1))((typename)(T2))((typename)(T3))((auto)(V))((auto)(V2))((typename)(...)(T)), using arguments = boost::mp11::mp_list<T1, T2, T3, tc::constant<V>, tc::constant<V2>, T...>;)
}

	/////////////////////////////////////////////
	// is_instance_or_derived

#define TC_IS_INSTANCE_OR_DERIVED_TRAIT_DETECTOR_FALLBACK_IMPL(seq) \
	template<template<TC_PP_PARAMS_TYPE_ENUM(seq)> typename Template> \
	static tc::constant<false> detector(...);

#define TC_IS_INSTANCE_OR_DERIVED_TRAIT_DETECTOR_BASE_PTR_IMPL(suffix, seq, /*constraint for clang bug*/...) \
	template<template<TC_PP_PARAMS_TYPE_ENUM(seq)> typename Template, TC_PP_PARAMS_ENUM(seq)> __VA_ARGS__ \
	static BOOST_PP_CAT(is_instance_or_derived_found, suffix)<Template, TC_PP_PARAMS_ARG_ENUM(seq)> detector(Template<TC_PP_PARAMS_ARG_ENUM(seq)>*);

#define TC_IS_INSTANCE_OR_DERIVED_TRAIT_DETECTOR_IMPL(suffix, seq) \
	TC_IS_INSTANCE_OR_DERIVED_TRAIT_DETECTOR_BASE_PTR_IMPL(suffix, seq) \
	TC_IS_INSTANCE_OR_DERIVED_TRAIT_DETECTOR_FALLBACK_IMPL(seq)

#define TC_IS_INSTANCE_OR_DERIVED_TRAIT_DETECTOR_VARIADIC_IMPL(suffix, seq) \
	/* If the trait supports variadic templates and the testing template leads to an empty pack, the detector with a parameter pack triggers IFNDR: */ \
	/*     [every valid specialization of a variadic template requires an empty template parameter pack](https://timsong-cpp.github.io/cppwp/n4950/temp#res.general-6.3) */ \
	/*     https://godbolt.org/z/Pz54dvfEP */ \
	/* In this case, we provide an extra overload without the parameter pack. This non-pack overload wins overload resolution over the pack overload, thereby bypassing IFNDR. */ \
	template<template<TC_PP_PARAMS_TYPE_ENUM(TC_PP_SEQ_POP_BACK(seq))> typename Template, TC_PP_PARAMS_ENUM(TC_PP_SEQ_POP_BACK(seq))> \
	static BOOST_PP_CAT(is_instance_or_derived_found, suffix)<Template, TC_PP_PARAMS_ARG_ENUM(TC_PP_SEQ_POP_BACK(seq))> detector(Template<TC_PP_PARAMS_ARG_ENUM(TC_PP_SEQ_POP_BACK(seq))>*); \
	TC_IS_INSTANCE_OR_DERIVED_TRAIT_DETECTOR_BASE_PTR_IMPL(suffix, seq, TC_IF_CLANG(requires (0<sizeof...(TC_PP_PARAM_NAME(BOOST_PP_SEQ_HEAD(BOOST_PP_SEQ_REVERSE(seq))))) /* workaround clang 19 bug. TODO: fixed in clang 20. */)) \
	TC_IS_INSTANCE_OR_DERIVED_TRAIT_DETECTOR_FALLBACK_IMPL(seq)
	
#define TC_IS_INSTANCE_OR_DERIVED_TRAIT_DETECTOR(suffix, seq) \
	BOOST_PP_IF( \
		BOOST_PP_AND( \
			BOOST_PP_LESS(1, TC_PP_SEQ_SIZE(seq)), \
			BOOST_PP_EQUAL(TC_PP_SEQ_SIZE(BOOST_PP_SEQ_HEAD(BOOST_PP_SEQ_REVERSE(seq))), 3) \
		), \
		TC_IS_INSTANCE_OR_DERIVED_TRAIT_DETECTOR_VARIADIC_IMPL, \
		TC_IS_INSTANCE_OR_DERIVED_TRAIT_DETECTOR_IMPL \
	)(suffix, seq)

#define TC_IS_INSTANCE_OR_DERIVED_TRAIT(suffix, seq, ...) \
namespace no_adl { \
	template<template<TC_PP_PARAMS_TYPE_ENUM(seq)> typename Template, TC_PP_PARAMS_ENUM(seq)> \
	struct BOOST_PP_CAT(is_instance_or_derived_found, suffix) final: tc::constant<true> { \
		__VA_ARGS__ \
	}; \
	struct BOOST_PP_CAT(is_instance_or_derived_detector, suffix) final { \
		TC_IS_INSTANCE_OR_DERIVED_TRAIT_DETECTOR(suffix, seq) \
	}; \
} \
template<typename TInstance, template<TC_PP_PARAMS_TYPE_ENUM(seq)> typename Template> \
using BOOST_PP_CAT(is_instance_or_derived, suffix) = \
	decltype( \
		no_adl::BOOST_PP_CAT(is_instance_or_derived_detector, suffix)::detector<Template>( \
			std::declval<std::conditional_t<std::is_reference<TInstance>::value, /* anything that cannot bind to Template<...>* */ int*, std::remove_cvref_t<TInstance>*>>() \
		) \
	); \
template<typename TInstance, template<TC_PP_PARAMS_TYPE_ENUM(seq)> typename Template> \
concept instance_or_derived ## suffix = \
	BOOST_PP_CAT(is_instance_or_derived, suffix)<TInstance, Template>::value;

namespace tc {
	TC_IS_INSTANCE_OR_DERIVED_TRAIT(, ((typename)(...)(T)), using base_instance=Template<T...>;using arguments = boost::mp11::mp_list<T...>;)
	TC_IS_INSTANCE_OR_DERIVED_TRAIT(_tf, ((typename)(T1))((template<typename> typename)(F))((typename)(...)(T)), using base_instance=Template<T1, F, T...>; )

	/////////////////////////////////////////////
	// apply_cvref/same_cvref

	namespace no_adl {
		template<typename Dst, typename Src>
		struct apply_cvref {
			static_assert(std::same_as<Src, std::remove_cvref_t<Src>>, "Src must not be cv-qualified. Check if a template specialization of apply_cvref is missing.");
			using type = Dst;
		};

		#pragma push_macro("APPLY_CVREF_IMPL")
		#define APPLY_CVREF_IMPL(cvref) \
		template<typename Dst, typename Src> \
		struct apply_cvref<Dst, Src cvref> { \
			using type = Dst cvref; \
		};

		APPLY_CVREF_IMPL(&)
		APPLY_CVREF_IMPL(&&)
		APPLY_CVREF_IMPL(const&)
		APPLY_CVREF_IMPL(const&&)
		APPLY_CVREF_IMPL(const)
		APPLY_CVREF_IMPL(volatile&)
		APPLY_CVREF_IMPL(volatile&&)
		APPLY_CVREF_IMPL(volatile)
		APPLY_CVREF_IMPL(const volatile&)
		APPLY_CVREF_IMPL(const volatile&&)
		APPLY_CVREF_IMPL(const volatile)

		#pragma pop_macro("APPLY_CVREF_IMPL")

		template<typename Dst, typename Src>
		struct same_cvref : apply_cvref<Dst, Src> {
			static_assert(std::same_as<Dst, std::remove_cvref_t<Dst>>); // use non-cv-qualified non-reference Dst type or apply_cvref
		};

		struct cvref_carrier;
	}
	template<typename T>
	using cvref_of = typename no_adl::same_cvref<no_adl::cvref_carrier, T>::type;

	template< typename Dst, typename Src >
	using apply_cvref_t = typename no_adl::apply_cvref<Dst, tc::cvref_of<Src>>::type;

	template< typename Dst, typename Src >
	using same_cvref_t = typename no_adl::same_cvref<Dst, cvref_of<Src>>::type;

	template<typename T, bool bConst>
	using conditional_const_t = std::conditional_t<bConst, T const, T>;

	//////////////////////////
	// safely_convertible_to/assignable_from/constructible_from
	template<typename Derived, typename Base>
	auto constexpr enable_slicing = false;

	namespace no_adl {
		template <typename TTarget, typename... Args>
		struct is_class_safely_constructible;

		template <typename TTarget, typename... Args>
		struct is_value_safely_constructible_base : tc::constant<false> {};

		template <typename TTarget, typename Arg0, typename... Args> requires tc::actual_class<TTarget>
		struct is_value_safely_constructible_base<TTarget, Arg0, Args...>
			// prevent slicing
			: tc::constant<
				(0 < sizeof...(Args) || std::same_as<std::remove_cvref_t<Arg0>, TTarget> || !tc::derived_from<std::remove_cvref_t<Arg0>, TTarget> || tc::enable_slicing<std::remove_cvref_t<Arg0>, TTarget>) &&
				is_class_safely_constructible<TTarget, Arg0, Args...>::value
			>
		{
			static_assert(!std::is_reference<TTarget>::value);
		};

		// non-trivial default construction of classes is ok
		template <typename TTarget> requires (!std::is_trivially_default_constructible<TTarget>::value || tc::empty_type<TTarget>)
		struct is_value_safely_constructible_base<TTarget> : tc::constant<true> {
			static_assert(!std::is_reference<TTarget>::value);
		};

		template <typename TTarget, typename TSource> requires std::is_union<TTarget>::value
		struct is_value_safely_constructible_base<TTarget, TSource>
			// allow classes to control their convertibility to unions, we have conversion to CURRENCY somewhere
			: tc::constant<
				std::same_as<TTarget, std::remove_cvref_t<TSource>> || tc::actual_class<std::remove_reference_t<TSource>>
			>
		{
			static_assert(!std::is_reference<TTarget>::value);
		};

		template<typename TTarget, typename TSource>
		struct is_arithmetic_value_safely_constructible final
			: tc::constant<false>
		{};

		template<typename TTarget, typename TSource> requires tc::actual_class<std::remove_reference_t<TSource>>
		struct is_arithmetic_value_safely_constructible<TTarget, TSource> final
			: tc::constant<true>
		{
			static_assert(tc::actual_integer_like<TTarget> || std::floating_point<TTarget>);
		};

tc_disable_warnings_begin(
	((MSVC)(4018)) // signed/unsigned mismatch
	((MSVC)(4388)) // signed/unsigned mismatch
)

		template<typename TTarget, typename TSource>
		concept arithmetic_value_safely_constructible_from_arithmetic =
			(
				(
					(std::floating_point<TSource> && std::floating_point<TTarget>)
					||
					(tc::actual_integer_like<TSource> && tc::actual_integer_like<TTarget>)
				)
				&& (
					tc::is_signed<TSource>::value
					?	tc::is_signed<TTarget>::value
						&& std::numeric_limits<TSource>::max() <= std::numeric_limits<TTarget>::max()
						&& std::numeric_limits<TTarget>::lowest() <= std::numeric_limits<TSource>::lowest()
					:	// conversion to unsigned (Warning 4018 and 4388) is ok here:
						std::numeric_limits<TSource>::max() <= std::numeric_limits<TTarget>::max()
				)
			)
			|| (
				// comparison operators between boost::multiprecision integers and built-in floating point are not provided.
				tc::actual_integer<TSource> && std::floating_point<TTarget>	&&
				std::numeric_limits<TTarget>::is_iec559 &&
				std::numeric_limits<TSource>::max() <= std::numeric_limits<TTarget>::max() &&
				std::numeric_limits<TTarget>::lowest() <= std::numeric_limits<TSource>::lowest() &&
				std::numeric_limits<TSource>::digits <= std::numeric_limits<TTarget>::digits
			);

tc_disable_warnings_end

		template<typename TTarget, typename TSource> requires tc::actual_integer_like<std::remove_reference_t<TSource>> || std::floating_point<std::remove_reference_t<TSource>>
		struct is_arithmetic_value_safely_constructible<TTarget, TSource> final
			: tc::constant<arithmetic_value_safely_constructible_from_arithmetic<TTarget, std::remove_reference_t<TSource>>>
		{
			static_assert(tc::actual_integer_like<TTarget> || std::floating_point<TTarget>);
		};

		template<typename TSource>
		struct is_value_safely_constructible_base<bool, TSource>: tc::constant<
			// explicit conversion from bool/pointers/std::nullptr_t to bool is allowed in tc::no_adl::is_value_safely_constructible
			tc::either_of<std::remove_cvref_t<TSource>, bool, std::nullptr_t> ||
			std::is_pointer<std::remove_reference_t<TSource>>::value ||
			tc::actual_class<std::remove_reference_t<TSource>>
		> {
		};

		template<typename TTarget, typename TSource> requires tc::actual_char<TTarget>
		struct is_value_safely_constructible_base<TTarget, TSource>: tc::constant<
			std::same_as<TTarget, std::remove_cvref_t<TSource>> || // char types are only convertible within there own type
			tc::actual_class<std::remove_reference_t<TSource>>
		> {
		};

	
		template <typename TTarget, typename TSource> requires tc::actual_integer_like<TTarget> || std::floating_point<TTarget>
		struct is_value_safely_constructible_base<TTarget, TSource>
			// disable unwanted arithmetic conversions
			: tc::constant<
				is_arithmetic_value_safely_constructible<TTarget, TSource>::value
			>
		{
			static_assert(!std::is_reference<TTarget>::value);
		};

#ifdef TC_MAC
		template<typename T>
		struct is_objc_block : tc::constant<false> {};

		template<typename R, typename... Args>
		struct is_objc_block<R (^)(Args...)> : tc::constant<true> {};
#endif

		template <typename TTarget, typename TSource>
		requires std::is_enum<TTarget>::value
			|| std::is_pointer<TTarget>::value
			|| std::is_member_pointer<TTarget>::value
			|| std::same_as<TTarget,std::nullptr_t>
#ifdef TC_MAC
			|| is_objc_block<TTarget>::value
#endif
		
		struct is_value_safely_constructible_base<TTarget, TSource>
			// std::is_constructible does the right thing for enums, pointers, and std::nullptr_t
			: tc::constant<true>
		{
			static_assert(!std::is_reference<TTarget>::value);
		};

		template <typename TTarget, typename... Args>
		struct is_value_safely_constructible final : is_value_safely_constructible_base<TTarget, Args...> {}; // Has customizations
	}

	namespace safely_convertible_to_detail {
		// creates no reference to temporary
		// For target references that may bind to temporaries, i.e., const&, &&, const&&
		// prevent initialization by
		//  - value -> (const)&&
		//  - value or (const)&& -> const&
		// binding to reference is only allowed to same type or derived to base conversion
		template <typename TSource, typename TTarget>
		concept safely_convertible_to_reference_no_temporary =
				// 1. a mutable lvalue reference does not bind to temporary objects, so it is safe to allow it
				(std::is_lvalue_reference<TTarget>::value && !std::is_const<std::remove_reference_t<TTarget>>::value)
				|| 
				// 2. same type or derived to base (const)& -> const& does not bind to temporary objects
				// 3. same type or derived to base (const)& -> const&& does not bind to temporary objects
				// 4. same type or derived to base && -> (const)&& does not bind to temporary objects
				// 5. same type or derived to base const&& -> const&& does not bind to temporary objects
				(
					(
						std::is_lvalue_reference<TSource>::value
						|| (std::is_rvalue_reference<TSource>::value && std::is_rvalue_reference<TTarget>::value)
					)
					&&
					tc::derived_from<
						std::remove_reference_t<TSource>,
						std::remove_reference_t<TTarget>
					>
				);
	}

	namespace no_adl {
		template <typename TSource, typename TTarget>
		struct is_safely_convertible_to_reference final : tc::constant<
			safely_convertible_to_detail::safely_convertible_to_reference_no_temporary<TSource, TTarget>
		> {};
	}

	namespace safely_convertible_to_detail {
		template<typename TSource, typename TTarget>
		concept expanded_convertible_to =
			// 1. std::convertible_to
			std::convertible_to<TSource, TTarget> // void could only std::convertible_to or from void
			||
			// 2. or, if TTarget is const&&, consider std::convertible_to const& also convertible_to const&&. static_cast is needed in this case.
			(
				std::is_rvalue_reference<TTarget>::value &&
				std::is_const<std::remove_reference_t<TTarget>>::value &&
				std::convertible_to<TSource, std::remove_reference_t<TTarget>&>
			);

		// used when expanded_convertible_to is met
		template<typename TSource, typename TTarget>
		concept safely_convertible_to_reference = std::is_reference<TTarget>::value && no_adl::is_safely_convertible_to_reference<TSource, TTarget>::value;

		// used when expanded_convertible_to is met
		template<typename TSource, typename TTarget>
		concept safely_convertible_to_value =
			(!std::is_reference<TTarget>::value)
			&&
			!(
				std::same_as<std::remove_cv_t<TTarget>, bool> &&
				std::is_pointer<std::remove_reference_t<TSource>>::value
			) // pointers should not be implicitly convertible to bool (std::nullptr_t is already not std::convertible_to bool)
			&&
			no_adl::is_value_safely_constructible<std::remove_cv_t<TTarget>, TSource>::value;
	}

	// Disable unwanted conversions despite true==std::convertible_to<TSource, TTarget>
	// See some static_assert in type_traits.cpp.
	template<typename TSource, typename TTarget>
	concept safely_convertible_to =
		std::same_as<TTarget, TSource> // optimistically assume guaranteed copy elision
		||
		(
			safely_convertible_to_detail::expanded_convertible_to<TSource, TTarget>
			&&
			(
				safely_convertible_to_detail::safely_convertible_to_reference<TSource, TTarget>
				||
				safely_convertible_to_detail::safely_convertible_to_value<TSource, TTarget>
			)
		);

	// TODO: similar to std::convertible_to, implicit_uniform_construction_from should check if the function
	//		T F() { return { Arg1, Arg2, Arg3.... }; }
	// would compile. Currently, we only check the weaker expression
	//		G({ Arg1, Arg2, Arg3.... });
	// where G is a method accepting a value of T.
	namespace is_implicitly_constructible_detail {
		template<typename T>
		void check_construction(T); // unevaluated

		template<typename T, typename... Args>
		concept implicit_uniform_construction_from = requires { check_construction<T>({std::declval<Args>()...}); };

		template<typename TTarget, typename... Args>
		concept implicit_constructible_from_not_single_source =
			1 != sizeof...(Args) &&
			tc::actual_class<TTarget> &&
			implicit_uniform_construction_from<TTarget, Args...> &&
			tc::no_adl::is_value_safely_constructible<std::remove_cv_t<TTarget>, Args...>::value;

		template<typename TTarget, typename Arg0>
		concept implicit_constructible_from_single_source = tc::safely_convertible_to<Arg0,TTarget>;
	}

	template<typename TTarget, typename... Args>
	concept implicit_constructible_from =
		is_implicitly_constructible_detail::implicit_constructible_from_single_source<TTarget, tc::mp_only<boost::mp11::mp_list<Args...>>> ||
		is_implicitly_constructible_detail::implicit_constructible_from_not_single_source<TTarget, Args...>;

	namespace safely_constructible_from_detail {
		// We can't use std::is_constructible/std::constructible_from for types with private destructors.
		template<typename TTarget, typename ... Args>
		concept object_constructible_from = requires(Args&&... args) {
			// Note: Using the global placement new fails if TTarget is a reference type.
			::new(static_cast<void*>(nullptr)) TTarget(tc_move_if_owned(args)...);
		};

		template<typename TTarget, typename... Args>
		concept safely_constructible_from_not_single_source =
			// Require tc::actual_class<TTarget>:
			// - class types and const references to class types are is_constructible from two or more aguments. Initializing
			//	 a const reference using uniform initialization with multiple arguments would bind the reference to a temporary,
			//   which we do not allow,
			// - non-reference types may be std::is_constructible from zero arguments. We do not want this for native types like int.
			1!=sizeof...(Args) &&
			tc::actual_class<TTarget> &&
			object_constructible_from<TTarget, Args...> &&
			no_adl::is_value_safely_constructible<std::remove_cv_t<TTarget>, Args...>::value;

		template<typename TTarget, typename TSource>
		concept reference_safely_constructible_from =
			std::is_reference<TTarget>::value &&
			tc::safely_convertible_to<TSource, TTarget>;

		template<typename TTarget, typename TSource>
		concept value_safely_constructible_from_single_source =
			(!std::is_reference<TTarget>::value) &&
			(
				object_constructible_from<TTarget, TSource> ||
				std::same_as<TTarget, TSource> // optimistically assume guaranteed copy elision
			) &&
			(
				(
					std::floating_point<std::remove_cv_t<TTarget>> &&
					std::floating_point<std::remove_cvref_t<TSource>>
				) ||
				no_adl::is_value_safely_constructible<std::remove_cv_t<TTarget>, TSource>::value
			);

		template<typename TTarget, typename TSource>
		concept safely_constructible_from_single_source =
			reference_safely_constructible_from<TTarget, TSource> ||
			value_safely_constructible_from_single_source<TTarget, TSource>;
	}

	template<typename TTarget, typename... Args>
	concept safely_constructible_from =
		safely_constructible_from_detail::safely_constructible_from_single_source<TTarget, tc::mp_only<boost::mp11::mp_list<Args...>>> ||
		safely_constructible_from_detail::safely_constructible_from_not_single_source<TTarget, Args...>;

	template<typename TTarget, typename TSource>
	concept safely_assignable_from =
		std::is_assignable<TTarget, TSource>::value &&
		no_adl::is_value_safely_constructible<std::remove_reference_t<TTarget>, TSource>::value;

	namespace nothrow_adl {
		TC_DEFINE_ADL_TAG_TYPE(adl_tag)
	}

	namespace nothrow_detail {
		template<typename TTarget, typename... Args>
		concept nothrow_object_constructible_from = noexcept(::new(static_cast<void*>(nullptr)) TTarget(std::declval<Args>()...));

		template<typename TTarget, typename... Args>
		concept nothrow_value_constructible_from_customization = requires { nothrow_constructible_impl(tc::nothrow_adl::adl_tag, std::type_identity<std::remove_cv_t<TTarget>>{}, std::declval<Args>()...); };
	}

	template<typename TTarget, typename... Args>
	concept nothrow_constructible_from =
		(
			// reference type: same as std::is_nothrow_constructible
			std::is_reference<TTarget>::value &&
			std::is_nothrow_constructible<TTarget, Args...>::value
		) ||
		(
			std::is_object<TTarget>::value &&
			(
				nothrow_detail::nothrow_object_constructible_from<TTarget, Args...> || // expanded std::is_nothrow_constructible for class with private destructor
				std::same_as<TTarget, tc::mp_only<boost::mp11::mp_list<Args...>>> || // optimistically assume guaranteed copy elision
				nothrow_detail::nothrow_value_constructible_from_customization<TTarget, Args...> // from customization
			)
		);

	template<typename TTarget, typename TSource>
	concept nothrow_assignable_from =
		std::is_assignable<TTarget, TSource>::value &&
		(
			std::is_nothrow_assignable<TTarget, TSource>::value ||
			nothrow_detail::nothrow_value_constructible_from_customization<std::remove_reference_t<TTarget>, TSource>
		);
}

#ifdef _MSC_VER
#pragma push_macro("ENABLE_SLICING")
#define ENABLE_SLICING(Container) \
	_STD_BEGIN \
		template<typename> class _##Container##_const_iterator; \
		template<typename> class _##Container##_iterator; \
	_STD_END \
	namespace tc { \
		template<typename T> constexpr auto enable_slicing<std::_##Container##_iterator<T>, std::_##Container##_const_iterator<T>> = true; \
	}

ENABLE_SLICING(Deque)
ENABLE_SLICING(FList)
ENABLE_SLICING(List)
ENABLE_SLICING(String)
ENABLE_SLICING(Tree)
ENABLE_SLICING(Vb)
ENABLE_SLICING(Vector)

_STD_BEGIN
	template<typename, std::size_t> class _Array_const_iterator;
	template<typename, std::size_t> class _Array_iterator;
_STD_END
namespace tc {
	template<typename T, std::size_t N> constexpr auto enable_slicing<std::_Array_iterator<T, N>, std::_Array_const_iterator<T, N>> = true;
}

#pragma pop_macro("ENABLE_SLICING")
#endif

namespace tc {
	namespace no_adl {
		template<typename T0, typename T1>
		struct common_base_fallback {};

		template<typename T>
		struct common_base_fallback<T, T> {
			using type = T;
		};

		template<typename T0, typename T1> requires tc::derived_from<T0, T1>
		struct common_base_fallback<T0, T1> {
			using type = T1;
		};

		template<typename T0, typename T1> requires tc::derived_from<T1, T0>
		struct common_base_fallback<T0, T1> {
			using type = T0;
		};

		// Customization point: Customize for two non-cvref-qualified types `T0` and `T1` that share a common base class `T2`.
		template<typename T0, typename T1>
		struct common_base_impl : common_base_fallback<T0, T1> {};
	}

	// `tc::common_base_t`:
	//		a) input: non-cvref-qualified types
	//		b) result: the most-derived common base class of the types
	//		c) customization: specialize `no_adl::common_base_impl` (e.g. types derived from `Obj`)
	//		   This is only necessary if the common base class is neither one of the argument types.
	// Note: this is non-variadic as the default implementation is not-associative:
	// `common_base_t<common_base_t<Base, Derived1>, Derived2>` is `Base`, but `common_base_t<Base, common_base_t<Derived1, Derived2>>` does not exist.
	template<typename T0, typename T1> requires std::same_as<T0, std::remove_cvref_t<T0>> && std::same_as<T1, std::remove_cvref_t<T1>>
	using common_base_t = typename no_adl::common_base_impl<T0, T1>::type;

	namespace no_adl {
		template<typename T0, typename T1>
		struct actual_common_reference {};

		template<typename T>
		struct actual_common_reference<T, T> {
			using type = T;
		};

		template<typename T0, typename T1>
			requires std::is_reference<T0>::value && std::is_reference<T1>::value
				&& requires { typename tc::common_base_t<std::remove_cvref_t<T0>, std::remove_cvref_t<T1>>; }
		struct actual_common_reference<T0, T1> {
			using T0Value = std::remove_reference_t<T0>;
			using T1Value = std::remove_reference_t<T1>;

			template<typename ValueType>
			using referenceness = std::conditional_t<
				std::is_lvalue_reference<T0>::value && std::is_lvalue_reference<T1>::value,
				ValueType&,
				ValueType&&
			>;

			template<typename ValueType>
			using constness = std::conditional_t<
				std::is_const<T0Value>::value || std::is_const<T1Value>::value || std::is_rvalue_reference<T0>::value != std::is_rvalue_reference<T1>::value,
				std::add_const_t<ValueType>,
				ValueType
			>;

			template<typename ValueType>
			using volatileness = std::conditional_t<
				std::is_volatile<T0Value>::value || std::is_volatile<T1Value>::value,
				std::add_volatile_t<ValueType>,
				ValueType
			>;

			using type = referenceness<constness<volatileness<tc::common_base_t<std::remove_cv_t<T0Value>, std::remove_cv_t<T1Value>>>>>;
			static_assert(tc::safely_convertible_to<T0, type>);
			static_assert(tc::safely_convertible_to<T1, type>);
		};
	}

	// `tc::actual_common_reference_t`:
	//		a) input: any types
	//		b) result: a reference that binds* to all of those types (if one exists)
	//		c) customization: no
	// If the input types aren't references, `tc::actual_common_reference_t` does not exist. If it exists, it is always a reference.
	// *Note: It uses the think-cell rules where `tc::actual_common_reference_t<int&, int&&>` is `int const&&` even though that requires a `static_cast` to get there.
	template<typename ... T>
	using actual_common_reference_t = tc::mp_fold_with_front<boost::mp11::mp_list<T...>, boost::mp11::mp_quote_trait<no_adl::actual_common_reference>::template fn>;

	namespace no_adl {
		// Customization point: Customize for `T0` and `T1` with cvref qualification that are both safely convertible to a third type `T2`.
		template<typename T0, typename T1, template<typename> typename T0Qual, template<typename> typename T1Qual>
		struct common_reference_impl {};

		template<typename T0, typename T1, template<typename> typename T0Qual, template<typename> typename T1Qual>
		struct symmetric_common_reference_impl : common_reference_impl<T1, T0, T1Qual, T0Qual> {
			static_assert(std::same_as<T0, std::remove_cvref_t<T0>>);
			static_assert(std::same_as<T1, std::remove_cvref_t<T1>>);
		};
		template<typename T0, typename T1, template<typename> typename T0Qual, template<typename> typename T1Qual> requires requires { typename common_reference_impl<T0, T1, T0Qual, T1Qual>::type; }
		struct symmetric_common_reference_impl<T0, T1, T0Qual, T1Qual> : common_reference_impl<T0, T1, T0Qual, T1Qual> {
			static_assert(std::same_as<T0, std::remove_cvref_t<T0>>);
			static_assert(std::same_as<T1, std::remove_cvref_t<T1>>);
		};

		template<typename T0, typename T1> requires
			tc::safely_convertible_to<T0, std::common_type_t<T0, T1>> &&
			tc::safely_convertible_to<T1, std::common_type_t<T0, T1>>
		using safe_std_common_type_t = std::common_type_t<T0, T1>;

		template<typename T0, typename T1>
		consteval auto compute_common_reference() noexcept {
			if constexpr (std::same_as<T0, T1>) {
				// This branch makes sure that the `common_reference_impl` specializations don't need to worry about the same type.
				return std::type_identity<T0>{};
			} else if constexpr (requires { typename tc::actual_common_reference_t<T0, T1>; }) {
				return std::type_identity<tc::actual_common_reference_t<T0, T1>>{};
			} else if constexpr (requires {
				typename symmetric_common_reference_impl<
					std::remove_cvref_t<T0>,
					std::remove_cvref_t<T1>,
					boost::mp11::mp_bind_back<tc::apply_cvref_t, tc::cvref_of<T0>>::template fn,
					boost::mp11::mp_bind_back<tc::apply_cvref_t, tc::cvref_of<T1>>::template fn
				>::type;
			}) {
				using type = typename symmetric_common_reference_impl<
					std::remove_cvref_t<T0>,
					std::remove_cvref_t<T1>,
					boost::mp11::mp_bind_back<tc::apply_cvref_t, tc::cvref_of<T0>>::template fn,
					boost::mp11::mp_bind_back<tc::apply_cvref_t, tc::cvref_of<T1>>::template fn
				>::type;
				static_assert(tc::safely_convertible_to<T0, type>);
				static_assert(tc::safely_convertible_to<T1, type>);
				if constexpr (tc::decayed<T0> && tc::decayed<T1>) {
					static_assert(tc::decayed<type>);
				}
				return std::type_identity<type>{};
			} else if constexpr (!tc::either_of<tc::no_adl::do_not_decay_arrays_or_slice_polymorphic_types, tc::decay_t<T0>, tc::decay_t<T1>>) {
				if constexpr (requires { typename safe_std_common_type_t<tc::decay_t<T0>, tc::decay_t<T1>>; }) {
					using type = safe_std_common_type_t<tc::decay_t<T0>, tc::decay_t<T1>>;
					static_assert(tc::decayed<type>);
					return std::type_identity<type>{};
				} else if constexpr (requires { typename symmetric_common_reference_impl<tc::decay_t<T0>, tc::decay_t<T1>, std::type_identity_t, std::type_identity_t>::type; }) {
					using type = typename symmetric_common_reference_impl<tc::decay_t<T0>, tc::decay_t<T1>, std::type_identity_t, std::type_identity_t>::type;
					static_assert(tc::safely_convertible_to<tc::decay_t<T0>, type>);
					static_assert(tc::safely_convertible_to<tc::decay_t<T1>, type>);
					static_assert(tc::decayed<type>);
					return std::type_identity<type>{};
				} else {
					// No common reference.
				}
			} else {
				// No common reference.
			}
		}
		template<typename T0, typename T1>
		using common_reference = typename decltype(compute_common_reference<T0, T1>())::type;
	}

	// `tc::common_reference_t`:
	//		a) input: any types
	//		b) result: a (potentially cvref-qualified) type that all of those types are safely convertible to (if one exists)
	//		c) customization: specialize `no_adl::common_reference_impl` if you care about cvref-qualified types, `no_adl::common_type_impl` if decayed types are enough.
	//		This is only necessary if the common reference isn't one of the argument types.
	// The result is potentially a reference type, but can be a prvalue. It is only a reference type if all argument types are reference types.
	template<typename ... T>
	using common_reference_t = tc::mp_fold_with_front<boost::mp11::mp_list<T...>, no_adl::common_reference>;

	// `tc::common_type_t`:
	//		a) input: any types
	//		b) result: a decayed type that all of those types are safely convertible to (if one exists) 
	//		c) customization: yes (it is defined in terms of `tc::common_reference_t`)
	// Note: We decay the arguments to ensure that `tc::common_type_t<span, vector const&>` doesn't exist; the result is then decayed as well.
	template<typename ... T>
	using common_type_t = tc::common_reference_t<tc::decay_t<T>...>;

	namespace no_adl {
		// TODO: Consider `tc::conmmon_type_t<int, tc::constant<2ll>>`. Right now, it's `long` because of the type of `2ll`, but it could be `int` because of the value of `2ll`.
		template<typename T, typename U, U u, template<typename> typename TQual, template<typename> typename UQual> requires
			(!tc::instance_tx<T, std::integral_constant>)
		struct common_reference_impl<T, std::integral_constant<U, u>, TQual, UQual>: boost::mp11::mp_defer<tc::common_type_t, T, U> {};

		// TODO: Ideally, if the value of `t` and `u` is the same, we could still have an integral constant of the value, but unfortunately `std::integral_constant` is not inter-convertible.
		template<typename T, T t, typename U, U u, template<typename> typename TQual, template<typename> typename UQual> requires
			(!std::same_as<std::integral_constant<T, t>, std::integral_constant<U, u>>)
		struct common_reference_impl<std::integral_constant<T, t>, std::integral_constant<U, u>, TQual, UQual>: boost::mp11::mp_defer<tc::common_type_t, T, U> {};

		template<typename T, typename U, template<typename> typename TQual, template<typename> typename UQual> requires
			tc::safely_convertible_to<TQual<T>, decltype(compute_common_reference_impl<TQual, UQual>(std::type_identity<T>(), std::type_identity<U>()))> &&
			tc::safely_convertible_to<UQual<U>, decltype(compute_common_reference_impl<TQual, UQual>(std::type_identity<T>(), std::type_identity<U>()))>
		struct common_reference_impl<T, U, TQual, UQual> {
			using type = decltype(compute_common_reference_impl<TQual, UQual>(std::type_identity<T>(), std::type_identity<U>()));
		};
	} // namespace no_adl

	namespace no_adl {
		template <typename T>
		struct has_operator_arrow final : tc::constant<false> {};
		template <typename T> requires
			requires { std::declval<T>().operator->(); }
				|| std::is_pointer<std::decay_t<T>>::value && (
					// Pseudo destructor access is legal for scalars types.
					std::is_class<std::remove_pointer_t<std::decay_t<T>>>::value ||
					std::is_union<std::remove_pointer_t<std::decay_t<T>>>::value ||
					std::is_scalar<std::remove_pointer_t<std::decay_t<T>>>::value
				)
		struct has_operator_arrow<T> final : tc::constant<true> {};
	}
	using no_adl::has_operator_arrow;

	template <typename...>
	struct dependent_false : tc::constant<false> {};

	namespace no_adl {
		struct sfinae_dependency_dummy; /*undefined*/

		template<typename T, typename DummyT>
		struct sfinae_dependent_type;
		
		template<typename T>
		struct sfinae_dependent_type<T, sfinae_dependency_dummy> final {
			using type = T;
		};

		template<typename T, typename DummyT>
		using sfinae_dependent_type_t = typename sfinae_dependent_type<T, DummyT>::type;
	}

#define TC_ENABLE_SFINAE \
	typename EnableSfinaeDependencyT = tc::no_adl::sfinae_dependency_dummy

#define TC_SFINAE_TYPE(...) \
	tc::no_adl::sfinae_dependent_type_t<__VA_ARGS__, EnableSfinaeDependencyT>

#define TC_SFINAE_VALUE(...) \
	(TC_SFINAE_TYPE(void)(), __VA_ARGS__)

	namespace no_adl {
		template<typename F>
		struct is_noexcept_function : tc::constant<false> {};
		template<typename Ret, typename... Args>
		struct is_noexcept_function<Ret(Args...) noexcept> : tc::constant<true> {};
		template<typename Ret, typename... Args>
		struct is_noexcept_function<Ret(Args..., ...) noexcept> : tc::constant<true> {};

		template< typename T >
		struct is_noexcept_member_function_pointer_helper : tc::constant<false> {};
		template< typename T, typename U>
		struct is_noexcept_member_function_pointer_helper<T U::*> : is_noexcept_function<std::remove_cvref_t<T>> {};
 
		template< typename T >
		struct is_noexcept_member_function_pointer : is_noexcept_member_function_pointer_helper<T> {};
	}
	using no_adl::is_noexcept_function;
	using no_adl::is_noexcept_member_function_pointer;

	namespace no_adl {
		template<typename T, typename = void>
		struct is_equality_comparable : tc::constant<false> {};

		template<typename T> requires tc::safely_convertible_to<decltype(std::declval<T const&>() == std::declval<T const&>()), bool>
		struct is_equality_comparable<T> : tc::constant<true> {
			static_assert(std::same_as<
				decltype(std::declval<T const&>() == std::declval<T const&>()),
				decltype(std::declval<T const&>() != std::declval<T const&>())
			>);
		};
	}
	using no_adl::is_equality_comparable;
}
