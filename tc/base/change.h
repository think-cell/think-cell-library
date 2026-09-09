// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "assert_defs.h"
#include "compare_fwd.h"
#include "renew.h"
#include "../atomic.h"

namespace tc {
	template< typename Better, typename Var, typename Val  >
	constexpr auto assign_better( Better better, Var&& var, Val&& val ) noexcept(
		tc_conditional_noexcept(
			TC_FWD(!tc::is_constant_false<decltype(tc_invoke(std::declval<Better&>(), tc::as_const(std::declval<Val&>()), tc::as_const(std::declval<Var&>())))>),
			noexcept(tc::assign_THROW(std::declval<Var>(), std::declval<Val>()))
		)
	) {
		return tc::make_overload(
			[&](tc::constant<true> b) noexcept(noexcept(tc::assign_THROW(tc_move_if_owned(var), tc_move_if_owned(val)))) {
				tc::assign_THROW(tc_move_if_owned(var), tc_move_if_owned(val));
				return b;
			},
			[&](tc::constant<false> b) noexcept {
				return b;
			},
			[&](bool const b) noexcept(noexcept(tc::assign_THROW(tc_move_if_owned(var), tc_move_if_owned(val)))) {
				if (b) {
					tc::assign_THROW(tc_move_if_owned(var), tc_move_if_owned(val));
					return true;
				} else {
					return false;
				}
			}
		)( tc_invoke(better, tc::as_const(val), tc::as_const(var)) );
	}

	template< typename Var, typename Val >
	constexpr bool change( Var&& var, Val&& val ) return_MAYTHROW(
		tc::assign_better( tc::not_fn(tc::equal_to), tc_move_if_owned(var), tc_move_if_owned(val) ) // var==val, not val==var
	)
	#ifndef TC_PRIVATE
	template< typename Better, typename Var, typename Val >
	bool assign_better( Better better, std::atomic<Var>& atvar, Val&& val ) noexcept {
		Var varOld=atvar;
		_ASSERTINITIALIZED( varOld );
		while( better(tc::as_const(VERIFYINITIALIZED(val)), tc::as_const(varOld)) ) {
			 if( atvar.compare_exchange_weak( varOld, val ) ) return true;
		}
		return false;
	}
	#endif
	template< typename Better, typename Var, std::memory_order c_orderDefault, typename Val >
	bool assign_better( Better better, tc::atomic<Var, c_orderDefault>& atvar, Val&& val ) noexcept {
		Var varOld = atvar.load(std::memory_order_relaxed);
		_ASSERTINITIALIZED( varOld );
		while( better(tc::as_const(VERIFYINITIALIZED(val)), tc::as_const(varOld)) ) {
			 if( atvar.compare_exchange_weak( varOld, val ) ) return true;
		}
		return false;
	}
	#ifndef TC_PRIVATE
	template< typename Better, typename Var, typename Val0, typename... Val >
	bool assign_better( Better better, std::atomic<Var>&& atvar, Val0&& val0, Val&&... val ) noexcept =delete; // make passing rvalue ref an error
	#endif
	template< typename Better, typename Var, auto c_orderDefault, typename Val0, typename... Val >
	bool assign_better(Better better, tc::atomic<Var, c_orderDefault>&& atvar, Val0&& val0, Val&&... val) noexcept =delete; // make passing rvalue ref an error
	#ifndef TC_PRIVATE
	template< typename Var, typename Val >
	bool change( std::atomic<Var> & atvar, Val&& val ) noexcept {
		_ASSERTINITIALIZED( val );
		return !tc::equal_to(atvar.exchange(val),val);
	}
	#endif
	template< typename Var, std::memory_order c_orderDefault, typename Val >
	bool change(tc::atomic<Var, c_orderDefault>& atvar, Val&& val) noexcept {
		_ASSERTINITIALIZED( val );
		return !tc::equal_to(atvar.exchange(val), val);
	}
	#ifndef TC_PRIVATE
	template< typename Var, typename Val >
	bool change( std::atomic<Var>&& atvar, Val&& val ) noexcept; // make passing rvalue ref a linker error
	#endif
	template< typename Var, auto c_orderDefault, typename Val >
	bool change(tc::atomic<Var, c_orderDefault>&& atvar, Val&& val) noexcept; // make passing rvalue ref a linker error

	template< typename Better, typename Var, typename... Val> requires (1<sizeof...(Val))
	constexpr bool assign_better( Better better, Var&& var, Val&&... val) noexcept((... && noexcept(tc::assign_better(better, var, tc_move_if_owned(val))))) {
		bool b=false;
		static_cast<void>(std::initializer_list<bool>{(b=(tc::assign_better(better, var, tc_move_if_owned(val)) || b))...});
		return b;
	}

	template< typename Var, typename Val0, typename... Val >
	constexpr bool assign_max( Var&& var, Val0&& val0, Val&&... val ) return_MAYTHROW(
		tc::assign_better( tc::fn_greater(), tc_move_if_owned(var), tc_move_if_owned(val0), tc_move_if_owned(val)... ) // use operator< for comparison just like tc::min/max
	)

	template< typename Var, typename Val0, typename... Val>
	constexpr bool assign_min( Var&& var, Val0&& val0, Val&&... val ) return_MAYTHROW(
		tc::assign_better( tc::fn_less(), tc_move_if_owned(var), tc_move_if_owned(val0), tc_move_if_owned(val)... )
	)

	template<typename Var, typename Val>
	void change_with_or(Var&& var, Val&& val, bool& bChanged) noexcept(
		noexcept(tc::assign_THROW(tc_move_if_owned(var), tc_move_if_owned(val))) &&
		noexcept(tc::change(tc_move_if_owned(var), tc_move_if_owned(val)))
	) {
		// accessing an uninitialized variable is undefined behavior, so don't compare for equality if var is uninitialized!
		if( VERIFYINITIALIZED(bChanged) ) {
			_ASSERTINITIALIZED( val );
			tc::assign_THROW(tc_move_if_owned(var), tc_move_if_owned(val));
		} else {
			bChanged = tc::change( tc_move_if_owned(var), tc_move_if_owned(val) );
		}
	}

	TC_DEFINE_FN( tc::assign_max, fn_assign_max );
	TC_DEFINE_FN( tc::assign_min, fn_assign_min );

	template< typename Lhs, typename Rhs >
	[[nodiscard]] bool binary_equal( Lhs const& lhs, Rhs const& rhs ) noexcept {
		STATICASSERTEQUAL( sizeof(lhs), sizeof(rhs) );
		return 0==std::memcmp(std::addressof(lhs),std::addressof(rhs),sizeof(lhs));
	}
} // namespace tc
