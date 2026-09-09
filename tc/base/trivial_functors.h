// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "assert_defs.h"
#include "utility.h"

#include <boost/preprocessor/repetition/enum.hpp>
#include <boost/preprocessor/repetition/repeat.hpp>
#include <boost/preprocessor/arithmetic/inc.hpp>

#include <functional>

namespace tc {
	namespace no_adl {
#pragma push_macro("TC_UNUSED_ARGS_MAX")
#pragma push_macro("TC_UNUSED_ARG")
#pragma push_macro("TC_UNUSED_ARG_OVERLOADS")
#define TC_UNUSED_ARGS_MAX 20
#define TC_UNUSED_ARG(z, n, t) tc::unused
#define TC_UNUSED_ARG_OVERLOADS(macro) BOOST_PP_REPEAT(BOOST_PP_INC(TC_UNUSED_ARGS_MAX), macro,)
		struct noop {
#pragma push_macro("TC_NOOP_WITH_UNUSED_ARGS")
#define TC_NOOP_WITH_UNUSED_ARGS(z, n, t) constexpr void operator()(BOOST_PP_ENUM(n, TC_UNUSED_ARG, t)) const& noexcept {}
			TC_UNUSED_ARG_OVERLOADS(TC_NOOP_WITH_UNUSED_ARGS)
#pragma pop_macro("TC_NOOP_WITH_UNUSED_ARGS")

			template<typename... Args> requires (TC_UNUSED_ARGS_MAX < sizeof...(Args))
			constexpr auto operator()(Args const&...) const& noexcept {
				static_assert(tc::dependent_false<Args...>::value, "Please increase TC_UNUSED_ARGS_MAX.");
			}
		};

		template<typename T=void>
		struct never_called {
#pragma push_macro("TC_NEVER_CALLED_WITH_UNUSED_ARGS")
#define TC_NEVER_CALLED_WITH_UNUSED_ARGS(z, n, text) constexpr T operator()(BOOST_PP_ENUM(n, TC_UNUSED_ARG, text)) const& noexcept { _ASSERTFALSE; return tc::construct_default_or_terminate<T>(); }
			TC_UNUSED_ARG_OVERLOADS(TC_NEVER_CALLED_WITH_UNUSED_ARGS)
#pragma pop_macro("TC_NEVER_CALLED_WITH_UNUSED_ARGS")

			template<typename... Args> requires (TC_UNUSED_ARGS_MAX < sizeof...(Args))
			auto operator()(Args const&...) const& noexcept {
				static_assert(tc::dependent_false<Args...>::value, "Please increase TC_UNUSED_ARGS_MAX.");
			}
		};

		// Use tc::constexpr_function<val> for types that are qualified for non type template parameter. Otherwise use MAKE_CONSTEXPR_FUNCTION.
		template<auto val>
		struct constexpr_function /* not final */ {
			static_assert( sizeof(val)<=sizeof(void*) );

#pragma push_macro("TC_CONSTEPXR_FUNCTION_WITH_UNUSED_ARGS")
#define TC_CONSTEPXR_FUNCTION_WITH_UNUSED_ARGS(z, n, text) constexpr auto operator()(BOOST_PP_ENUM(n, TC_UNUSED_ARG, text)) const& noexcept { return val; }
			TC_UNUSED_ARG_OVERLOADS(TC_CONSTEPXR_FUNCTION_WITH_UNUSED_ARGS)
#pragma pop_macro("TC_CONSTEPXR_FUNCTION_WITH_UNUSED_ARGS")

			template< typename... Args > requires (TC_UNUSED_ARGS_MAX < sizeof...(Args))
			constexpr auto operator()(Args const&...) const& noexcept {
				static_assert(tc::dependent_false<Args...>::value, "Please increase TC_UNUSED_ARGS_MAX.");
			}
		};
#pragma pop_macro("TC_UNUSED_ARG_OVERLOADS")
#pragma pop_macro("TC_UNUSED_ARG")
#pragma pop_macro("TC_UNUSED_ARGS_MAX")
	}
	using no_adl::noop;
	using no_adl::never_called;
	using no_adl::constexpr_function;
}

// MAKE_CONSTEXPR_FUNCTION is guaranteed a constexpr function.
#define MAKE_CONSTEXPR_FUNCTION(...) \
	[]() noexcept { \
		/*bool_constant is needed, because otherwise MSVC doesn't correctly evaluate the `if constexpr`*/ \
		if constexpr (tc::constant<sizeof(decltype(__VA_ARGS__)) <= sizeof(void*)>::value) { \
			return [](auto&&...) noexcept { \
				auto constexpr _ = __VA_ARGS__; \
				return _; \
			}; \
		} else { \
			return [](auto&&...) noexcept -> decltype(auto) { \
				return tc_as_constexpr(__VA_ARGS__); \
			}; \
		} \
	}()	
