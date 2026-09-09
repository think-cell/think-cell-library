// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#ifdef TC_PRIVATE
	#include "Library/ErrorReporting/assert_fwd.h"
#else
	#include "fundamental.h"
	#include "move.h"
	#include <type_traits>
	#include <cstdlib>

	#ifndef _ASSERT
		#ifdef NDEBUG
			#define _ASSERT(...) TC_IF_CHECKS((TC_FWD(__VA_ARGS__) ? (void)0 : std::abort()))
		#else
			#include <cassert>
			#define _ASSERT(...) TC_IF_CHECKS(assert(TC_FWD(__VA_ARGS__)))
		#endif
	#endif
	#ifndef TRYASSERT
		#define TRYASSERT _ASSERT
	#endif
	#ifndef _ASSERTE
		#define _ASSERTE(...) (static_cast<void>(0))
	#endif
	#ifndef _ASSERTDEBUG
		#define _ASSERTDEBUG(...) TC_IF_DEBUG(_ASSERT((__VA_ARGS__)))
	#endif
	#ifndef _ASSERTFALSE
		#define _ASSERTFALSE _ASSERT(false)
	#endif
	#ifndef _ASSERTNORETURN
		#define _ASSERTNORETURN _ASSERT
	#endif
	#ifndef _ASSERTNORETURNFALSE
		#define _ASSERTNORETURNFALSE _ASSERTFALSE
	#endif
	#ifndef _ASSERTNOTIFY
		#define _ASSERTNOTIFY(...)
	#endif
	#ifndef _ASSERTTRACEFALSE
		#define _ASSERTTRACEFALSE
	#endif
	#ifndef _ASSERTNOTIFYFALSE
		#define _ASSERTNOTIFYFALSE _ASSERTTRACEFALSE
	#endif
	#ifndef _ASSERTNOTIFYFALSEPRINT
		#define _ASSERTNOTIFYFALSEPRINT(...) _ASSERTNOTIFYFALSE
	#endif
	#ifndef _ASSERTENOTIFY
		#define _ASSERTENOTIFY(...) (static_cast<void>(0))
	#endif
	#ifndef _ASSERTEQUAL
		#define _ASSERTEQUAL(a, b) _ASSERT((a)==(b))
	#endif
	#ifndef _ASSERTDEBUGEQUAL
		#define _ASSERTDEBUGEQUAL(a, b) TC_IF_DEBUG(_ASSERTEQUAL(a, b))
	#endif
	#ifndef _ASSERTANYOF
		#include <boost/preprocessor/seq/enum.hpp>
		#define _ASSERTANYOF(expr, values) [](auto const& e, auto const&... val) noexcept { _ASSERT( ((e == val) || ...) ); }(expr, BOOST_PP_SEQ_ENUM(values))
	#endif
	#ifndef _ASSERTDEBUGANYOF
		#define _ASSERTDEBUGANYOF(expr, values) TC_IF_DEBUG(_ASSERTANYOF(expr, values))
	#endif
	#ifndef _ASSERTINITIALIZED
		#define _ASSERTINITIALIZED( expr ) tc::discard(expr)
	#endif
	#ifndef _ASSERTPRINT
		#define _ASSERTPRINT( cond, ... ) _ASSERT( cond )
	#endif
	#ifndef VERIFYEQUAL
		namespace ErrorHandling {
			template <typename Expr, typename Const>
			constexpr Expr&& VerifyEqual(Expr&& expr, Const const& c) noexcept {
				_ASSERTEQUAL(expr, c);
				return tc_move_if_owned(expr);
			}
		}
		#define VERIFYEQUAL( expr, constant ) ErrorHandling::VerifyEqual(expr, constant)
	#endif
	#ifndef VERIFYDEBUGEQUAL
		#ifdef TC_DEBUG
			#define VERIFYDEBUGEQUAL VERIFYEQUAL
		#else
			#define VERIFYDEBUGEQUAL(a, b) a
		#endif
	#endif
	#ifndef VERIFYEQUALNOPRINT
		#define VERIFYEQUALNOPRINT VERIFYEQUAL
	#endif
	#ifndef VERIFY
		namespace ErrorHandling {
			template <typename Expr>
			constexpr Expr&& Verify(Expr&& expr) noexcept {
				_ASSERT(expr);
				return tc_move_if_owned(expr);
			}
		}
		#define VERIFY ErrorHandling::Verify
	#endif
	#ifndef VERIFYPRED
		namespace ErrorHandling {
			template <typename Expr, typename Pred>
			constexpr Expr&& VerifyPred(Expr&& expr, Pred pred) noexcept {
				_ASSERT(pred(expr));
				return tc_move_if_owned(expr);
			}
		}
		#define VERIFYPRED( expr, ... ) ErrorHandling::VerifyPred(expr, [&](auto const& _) noexcept { return (__VA_ARGS__); })
	#endif
	#ifndef VERIFYINITIALIZED
		#define VERIFYINITIALIZED( expr ) (expr)
	#endif
	#ifndef VERIFYNOTIFYEQUAL
		#define VERIFYNOTIFYEQUAL VERIFYEQUAL
	#endif
	#ifndef VERIFYNOTIFY
		#define VERIFYNOTIFY
	#endif
	#ifndef VERIFYNORETURN
		#define VERIFYNORETURN VERIFY
	#endif
	#ifndef VERIFYNOTIFYPRED
		#define VERIFYNOTIFYPRED(expr, ...) (expr)
	#endif
	#ifndef NOBADALLOC
		#define NOBADALLOC( expr ) (expr)
	#endif
	#ifndef NOEXCEPT
		#define NOEXCEPT( ... ) \
			[&]() noexcept -> decltype(auto) { \
				return (__VA_ARGS__); \
			}()
	#endif

	#define switch_no_default(...) \
	switch( auto const& /*lifetime extended until end of switch block*/ __switch=(__VA_ARGS__) ) \
	[[unlikely]] default: \
		if ( _ASSERTFALSE, false ) {std::abort(); /*never executed, but the compiler might complain about this code path not returning a value*/} \
		else

	namespace tc {
		template<typename T>
		T construct_default_or_terminate() noexcept {
			if constexpr( !std::is_void<T>::value ) {
				if constexpr( std::is_default_constructible<T>::value ) {
					try {
						return T();
					} catch ( ... ) {}
				}
				std::abort(); // same behavior as violated noexcept
			}
		}
	}
#endif
