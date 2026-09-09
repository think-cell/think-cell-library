// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "enum.h"
#include "utility.h"
#include "../algorithm/minmax.h"

namespace tc {
	////////////////////////////////////////////////
	// initialization of TTarget member/element by TSource

	TC_DEFINE_ENUM( econstruction_t, econstruction, (FORBIDDEN)(EXPLICIT)(IMPLICIT) );

	// Similar to http://www.open-std.org/jtc1/sc22/wg21/docs/papers/2015/n4387.html :
	// - implicit construction == is_constructible && is_convertible,
	// - explicit construction == is_constructible && !is_convertible.
	// However, we make some unsafe conversions explicit or do not allow them at all.
	// Moreover, we always allow implicit construction if TTarget is constructed from a TTarget prvalue.
	// TODO: explicit construction, if there is a sensible definition for tc::make<TTarget>(TSource) 
	template<typename TTarget, typename... Args>
	consteval auto construction_restrictiveness() noexcept {
		static_assert(!std::is_rvalue_reference<TTarget>::value);
		if constexpr( 1 == sizeof...(Args) ) {
			if constexpr( std::same_as<std::remove_cv_t<TTarget>, std::remove_cv_t<tc::mp_only<boost::mp11::mp_list<Args...>>>> ) {
				return tc::econstructionIMPLICIT;
			}
		}
		if constexpr( tc::makeable_from<TTarget, Args...> ) {
			if constexpr( tc::implicit_constructible_from<TTarget, Args...> ) {
				return tc::econstructionIMPLICIT;
			} else {
				return tc::econstructionEXPLICIT;
			}
		} else {
			return tc::econstructionFORBIDDEN;
		}
	}

	namespace no_adl {
		// initialize N elements of TTarget by forwarding one arg per element
		template<typename TTarget, typename... Args>
		struct elementwise_construction_restrictiveness;

		template<tc::econstruction_t econstruction, typename TTarget, typename... Args>
		struct elementwise_construction_restrictiveness_impl : tc::constant<tc::min(econstruction, elementwise_construction_restrictiveness<TTarget, Args...>::value)> {};

		template<typename TTarget, typename... Args>
		struct elementwise_construction_restrictiveness_impl<tc::econstructionFORBIDDEN, TTarget, Args...> : tc::constant<tc::econstructionFORBIDDEN> {};

		template<typename TTarget>
		struct elementwise_construction_restrictiveness<TTarget> final : tc::constant<tc::econstructionIMPLICIT> {};

		template<typename TTarget, typename Arg0, typename... Args>
		struct elementwise_construction_restrictiveness<TTarget, Arg0, Args...> final
			: elementwise_construction_restrictiveness_impl<tc::construction_restrictiveness<TTarget, Arg0>(), TTarget, Args...>
		{};
	}
	using no_adl::elementwise_construction_restrictiveness;
}
