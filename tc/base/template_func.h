// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "tag_type.h"
#include "type_list.h"
#include "generic_macros.h"
#include <boost/preprocessor/tuple/enum.hpp>

// We do want to return a tc::temporary<T, 0>, so can't use the return_decltype_* macros
#ifdef __GNUC__
// (We have to use decltype(auto) + requires due to a GCC compiler bug.)
#define return_invoke(...) noexcept(noexcept(__VA_ARGS__)) -> decltype(auto) requires requires { __VA_ARGS__; } { return (__VA_ARGS__); }
#else
// Prefer decltype((__VA_ARGS__)) because it avoids instantiation of function bodies to perform return type deduction.
#define return_invoke(...) noexcept(noexcept(__VA_ARGS__)) -> decltype((__VA_ARGS__)) { return (__VA_ARGS__); }
#endif

#define TC_DECLARE_TMPL_FUNC_WITH_CUSTOMIZATIONS_2(name, customization_point) \
	namespace customization_point ## _adl { \
		struct adl_tag_t; \
	} \
	namespace no_adl { \
		struct fn_ ## name; \
	} \
	extern inline no_adl::fn_ ## name const name;

#define TC_DECLARE_TMPL_FUNC_WITH_CUSTOMIZATIONS_1(name) \
	TC_DECLARE_TMPL_FUNC_WITH_CUSTOMIZATIONS_2(name, name)

#define TC_DECLARE_TMPL_FUNC_WITH_CUSTOMIZATIONS(...) \
	BOOST_PP_OVERLOAD(TC_DECLARE_TMPL_FUNC_WITH_CUSTOMIZATIONS_, __VA_ARGS__)(__VA_ARGS__)

// define a template function with possible customization overloads
// 1. overloads for our classes: second highest priority; customization name_impl(...) is defined in ADL namespace (prefer friend function)
// 2. overloads for external types: third highest priority; customization name_impl(adl_tag_t, ...) is defined in name_adl namespace with adl_tag_t as 1st parameter
// 3. default implementation(s): lowest priority; name_impl(...) is implemented in name_default namespace before this macro
#define TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS_2(name, customization_point) \
	namespace customization_point ## _default { \
		void customization_point ## _impl(tc::define_fn_dummy_t) noexcept; \
	} \
	namespace customization_point ## _adl { \
		TC_DEFINE_ADL_TAG_TYPE(adl_tag) \
		TC_DEFINE_ADL_TAG_TYPE(del_tag) \
	} \
	namespace customization_point ## _detail { \
		enum class EOverload { eoverloadADL, eoverloadADLTAG, eoverloadDEFAULT, eoverloadNONE }; \
		\
		template<typename... Args> \
		consteval EOverload select_overload() noexcept { \
			if constexpr(requires { customization_point ## _impl(std::declval<Args>()...); }) { \
				return EOverload::eoverloadADL; \
			} else if constexpr(requires { customization_point ## _impl(customization_point ## _adl::adl_tag, std::declval<Args>()...); }) { \
				return EOverload::eoverloadADLTAG; \
			} else if constexpr(requires { customization_point ## _impl(customization_point ## _adl::del_tag, std::declval<Args>()...); }) { \
				return EOverload::eoverloadNONE; \
			} else { \
				return EOverload::eoverloadDEFAULT; \
			} \
		} \
	} \
	\
	namespace no_adl { \
		struct [[nodiscard]] TC_EMPTY_BASES fn_ ## name { \
			using is_transparent=void; \
			\
			template<typename... Args> requires (customization_point ## _detail::EOverload::eoverloadADL == customization_point ## _detail::select_overload<Args...>()) \
			TC_DEBUGINLINE constexpr auto operator()(Args&&... args) const& return_invoke( \
				customization_point ## _impl(tc_move_if_owned(args)...) \
			) \
			\
			template<typename... Args> requires (customization_point ## _detail::EOverload::eoverloadADLTAG == customization_point ## _detail::select_overload<Args...>()) \
			TC_DEBUGINLINE constexpr auto operator()(Args&&... args) const& return_invoke( \
				customization_point ## _impl(customization_point ## _adl::adl_tag, tc_move_if_owned(args)...) \
			) \
			\
			template<typename... Args> requires (customization_point ## _detail::EOverload::eoverloadDEFAULT == customization_point ## _detail::select_overload<Args...>()) \
			TC_DEBUGINLINE constexpr auto operator()(Args&&... args) const& return_invoke( \
				customization_point ## _default:: customization_point ## _impl(tc_move_if_owned(args)...) \
			) \
		}; \
	} \
	inline no_adl::fn_ ## name constexpr name; \


#define TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS_1(name) \
	TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS_2(name, name)

#define TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(...) \
	BOOST_PP_OVERLOAD(TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS_, __VA_ARGS__)(__VA_ARGS__)

#define TC_SELECT_OVERLOAD_IMPL3(seqseqTemplate, nPriority, eoverload, ...) \
	template<TC_PP_PARAMS_ENUM(seqseqTemplate)> __VA_OPT__(requires) __VA_ARGS__ \
	struct select_overload_impl<nPriority, TC_PP_PARAMS_ARG_ENUM(seqseqTemplate)>: tc::constant<eoverload> {};

#define TC_SELECT_OVERLOAD_IMPL2(seqseqTemplate, ...) \
	TC_SELECT_OVERLOAD_IMPL3(seqseqTemplate, __VA_ARGS__)

#define TC_SELECT_OVERLOAD_IMPL(r, seqseqTemplate, tplOverloadParams) \
	TC_SELECT_OVERLOAD_IMPL2(seqseqTemplate, BOOST_PP_TUPLE_ENUM(tplOverloadParams))

#define TC_SELECT_OVERLOAD( \
	seqseqTemplate, /* ((typename)(T))((std::size_t)(N))((typename)(...)(Args)) */ \
	seqtplOverloadParams /* (( 0, eoverloadXXX, requires {...} ))(( 1, eoverloadYYY, some_concept<T, Args...>))(( 2, eoverloadNONE )) */ \
) \
	namespace no_adl { \
		template<int nPriority, TC_PP_PARAMS_ENUM(seqseqTemplate)> \
		struct select_overload_impl : select_overload_impl<nPriority+1, TC_PP_PARAMS_ARG_ENUM(seqseqTemplate)> {}; \
		TC_PP_SEQ_FOR_EACH(TC_SELECT_OVERLOAD_IMPL, seqseqTemplate, seqtplOverloadParams) \
	} \
	template<TC_PP_PARAMS_ENUM(seqseqTemplate)> \
	using select_overload=no_adl::select_overload_impl<0, TC_PP_PARAMS_ARG_ENUM(seqseqTemplate)>;

