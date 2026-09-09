// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "noncopyable.h"
#include "has_xxx.h"
#include "move.h"
#include "type_traits_fwd.h"
#include "../atomic.h"

// Defined as a macro, to preserve the short-circuiting semantics of && and ||
// Example:
//	bool b = ...;
//	tc_inplace(b) && bool_convertible_condition()
//	tc_inplace(b) || bool_convertible_condition()
#define tc_inplace(expr) \
	(expr)=VERIFYINITIALIZED(expr)


namespace tc {
	namespace inplace_adl {
		template< typename T >
		struct [[nodiscard]] inplace final : tc::noncopyable {
			TC_DEBUGINLINE constexpr explicit inplace(T& t) noexcept:m_t(VERIFYINITIALIZED(t)){}
			T& m_t;
		};
	}
	using inplace_adl::inplace;

#pragma push_macro("DEFINE_INPLACE_OPERATOR")
#pragma push_macro("DEFINE_INPLACE_OPERATOR_STD_ATOMIC")
#ifndef TC_PRIVATE
#define DEFINE_INPLACE_OPERATOR_STD_ATOMIC(op, name) \
	template< typename T > \
	T operator op(inplace<std::atomic<T>> t) noexcept { \
		static_assert( !has_mem_fn_ ## name<T> ); \
		auto tCurrent = t.m_t.load(std::memory_order_relaxed); \
		for (;;) { \
			auto const tNew = op tCurrent; \
			/* Intentional std::memory_order_seq_cst, because this is library code and the load prior to these operators would use std::memory_order_seq_cst. */ \
			/* Once we have tc::atomic it will use the atomic's specific memory ordering. */ \
			if (t.m_t.compare_exchange_weak(tCurrent, tNew)) { \
				return tNew; \
			} \
		} \
	}
#else
#define DEFINE_INPLACE_OPERATOR_STD_ATOMIC(op, name)
#endif
#define DEFINE_INPLACE_OPERATOR(op, name) \
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF( name, & ) \
	\
	namespace inplace_adl { \
		template< typename T > \
		TC_DEBUGINLINE constexpr T& operator op(inplace<T> t) noexcept { \
			t.m_t = op tc_move_always(t.m_t); \
			return t.m_t; \
		} \
		\
		template< has_mem_fn_ ## name T > \
		TC_DEBUGINLINE constexpr T& operator op(inplace<T> t) noexcept { \
			t.m_t.name(); \
			return t.m_t; \
		} \
		\
		DEFINE_INPLACE_OPERATOR_STD_ATOMIC(op, name) \
		\
		template< typename T, std::memory_order c_orderDefault > \
		T operator op(inplace<tc::atomic<T, c_orderDefault>> t) noexcept { \
			static_assert( !has_mem_fn_ ## name<T> ); \
			auto tCurrent = t.m_t.load(std::memory_order_relaxed); \
			for (;;) { \
				auto const tNew = op tCurrent; \
				if (t.m_t.compare_exchange_weak(tCurrent, tNew)) { \
					return tNew; \
				} \
			} \
		} \
	} \
	\
	template<typename T> \
	TC_DEBUGINLINE constexpr T name(T t) noexcept { \
		return op tc::inplace(t); \
	}

	DEFINE_INPLACE_OPERATOR(-, negate)
	DEFINE_INPLACE_OPERATOR(~, bitwise_not)
	DEFINE_INPLACE_OPERATOR(!, logical_not)
#pragma pop_macro("DEFINE_INPLACE_OPERATOR_STD_ATOMIC")
#pragma pop_macro("DEFINE_INPLACE_OPERATOR")
}
