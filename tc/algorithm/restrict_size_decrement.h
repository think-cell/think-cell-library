// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "size.h"

namespace tc
{
	namespace no_adl
	{
		struct[[maybe_unused]] SRestrictSizeDummy {
		};

#ifdef TC_CHECKS
		template< typename Rng >
		struct[[maybe_unused]] SRestrictSize {
		private:
			using size_type = decltype(tc::size_raw(std::declval<Rng const&>()));

		public:
			explicit constexpr SRestrictSize(Rng const& rng, size_type const nSizeMin, size_type const nSizeMax) noexcept
				: m_rng(rng)
				, m_nSizeMin(nSizeMin)
				, m_nSizeMax(nSizeMax) {
			}

			constexpr ~SRestrictSize() {
				auto const nSize = tc::size(m_rng);
				_ASSERTE(m_nSizeMin <= nSize);
				_ASSERTE(nSize <= m_nSizeMax);
			}

		private:
			Rng const& m_rng;
			size_type m_nSizeMin, m_nSizeMax;
		};
#endif
	}

	template<typename Rng>
	constexpr auto restrict_size_decrement(Rng const& rng, auto const nDecrementMin, auto const nDecrementMax) noexcept {
#ifdef TC_CHECKS
		if constexpr (tc::has_size<Rng const&>) {
			using size_type = decltype(tc::size_raw(std::declval<Rng const&>()));
			auto const nSize = tc::size(rng);
			return no_adl::SRestrictSize<Rng>(
				rng,
				tc_conditional_prvalue_as_val(nDecrementMax < nSize, tc::make<size_type>(nSize - nDecrementMax), tc::make<size_type>(0)),
				tc_conditional_prvalue_as_val(nDecrementMin < nSize, tc::make<size_type>(nSize - nDecrementMin), tc::make<size_type>(0))
			);
		} else
#endif
		{
			return no_adl::SRestrictSizeDummy{};
		}
	}

	template< typename Rng >
	TC_DEBUGINLINE constexpr auto restrict_size_decrement(Rng const& rng) noexcept {
		return restrict_size_decrement(rng, 1, 1);
	}

}
