// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/utility.h"
#include "../base/inplace.h"

namespace tc {
	namespace no_adl {
		struct any_accu final {
			constexpr any_accu() noexcept :
				m_b(false)
			{}

			constexpr explicit any_accu(bool b) noexcept :
				m_b(b)
			{}

			constexpr operator bool() const& noexcept {
				return m_b;
			}

			constexpr void operator()(bool const b) & noexcept {
				tc_inplace(m_b) || b;
			}

			template<typename LazyBool, std::enable_if_t<tc::instance<std::remove_reference_t<LazyBool>, tc::make_lazy>>* = nullptr>
			constexpr void operator()(LazyBool&& lazybool) noexcept(noexcept((tc_move_if_owned(lazybool)()))) {
				tc_inplace(m_b) || tc_move_if_owned(lazybool)();
			}

		private:
			bool m_b;
		};
	}

	using no_adl::any_accu;
}
