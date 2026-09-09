// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "assert_defs.h"
#include "type_traits_fwd.h"

#include <bit>
#include <limits>

#if defined(_MSC_VER) && defined(_M_ARM64EC)
#include <intrin.h>
#endif

namespace tc {
	template<typename Uint>
	[[nodiscard]] constexpr int index_of_least_significant_bit(Uint u) noexcept {
		_ASSERT(0!=u); // do not inline with VERIFYPRED because it uses tc::check_initialized which can trigger for initialized bit masks
		return std::countr_zero(u);
	}

	template<typename Uint>
	[[nodiscard]] constexpr Uint least_significant_bit(Uint u) noexcept {
		static_assert( !tc::is_signed<Uint>::value );
tc_disable_warnings_begin(((MSVC)(4146))) // unary minus operator applied to unsigned type, result still unsigned
		return u & -u;
tc_disable_warnings_end
	}

	template<typename Uint>
	[[nodiscard]] constexpr int index_of_most_significant_bit(Uint u) noexcept {
		_ASSERT(0!=u); // do not inline with VERIFYPRED because it uses tc::check_initialized which can trigger for initialized bit masks
		// return std::bit_width() - 1;
		return std::numeric_limits<Uint>::digits - 1 - std::countl_zero(u);
	}

	template<typename Uint>
	[[nodiscard]] constexpr Uint most_significant_bit(Uint u) noexcept {
		// return std::bit_floor(u);
		if( 0 == u ) {
			return 0;
		} else {
			return Uint{1} << tc::index_of_most_significant_bit(u);
		}
	}
}
