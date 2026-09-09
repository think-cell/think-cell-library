// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "type_traits_fwd.h"

#ifdef TC_MSVC_WORKAROUND
// workaround MSVC compiler bug: https://developercommunity.visualstudio.com/t/conditional-operator-gives-wrong-result/10665330
namespace cond_workaround {
	template<typename T>
	concept rval_ref_ptr_or_null =
		std::is_rvalue_reference<T>::value &&
		(
			(std::is_pointer<std::remove_reference_t<T>>::value && !std::is_const<std::remove_reference_t<T>>::value) ||
			std::same_as<std::remove_cvref_t<T>, std::nullptr_t>
		);

	template<typename TResult, typename Lhs, typename Rhs>
	void check_types() noexcept {
		static_assert(
			std::is_reference<TResult>::value ||
			!cond_workaround::rval_ref_ptr_or_null<Lhs> ||
			!cond_workaround::rval_ref_ptr_or_null<Rhs>,
			"triggers MSVC compiler bug: https://developercommunity.visualstudio.com/t/conditional-operator-gives-wrong-result/10665330"
		);
	}
}
#endif

#define tc_conditional_impl(b, type, lhs, rhs) \
	( \
		TC_IF_MSVC_WORKAROUND(tc::constant<cond_workaround::check_types<type, decltype((lhs)), decltype((rhs))>>(),) \
		tc::make<bool>(b) ? static_cast<type>(lhs) : static_cast<type>(rhs) /* static_cast needed for conversion from const& to const&& */ \
	)

#define tc_conditional_typed(b, lhstype, lhs, rhstype, rhs) \
	tc_conditional_impl(TC_FWD(b), TC_FWD(tc::common_reference_t<lhstype, rhstype>), TC_FWD(lhs), TC_FWD(rhs))

// used in an expression, prvalue is forwarded as xvalue
#define tc_conditional_rvalue_as_ref(b, lhs, rhs) \
	tc_conditional_typed(b, decltype((lhs))&&, TC_FWD(lhs), decltype((rhs))&&, TC_FWD(rhs))

#define tc_conditional_prvalue_as_val(b, lhs, rhs) \
	tc_conditional_typed(b, decltype((lhs)), TC_FWD(lhs), decltype((rhs)), TC_FWD(rhs))
