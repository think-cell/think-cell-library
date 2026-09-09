// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once
#include <chrono>
#include <type_traits>

namespace tc {
	namespace no_adl {
		struct stopwatch final {
		private:
		using Clock = std::conditional_t<std::chrono::high_resolution_clock::is_steady, std::chrono::high_resolution_clock, std::chrono::steady_clock>;

			Clock::time_point m_tp;
		public:
			stopwatch() noexcept
				: m_tp(Clock::now()) {}

			[[nodiscard]] Clock::duration elapsed() const& noexcept {
				return Clock::now() - m_tp;
			}
		};
	}
	using no_adl::stopwatch;
}
