// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "fundamental.h"

namespace tc {
	namespace no_adl {
		// Derived classes can be moved, but not copied.
		struct TC_EMPTY_BASES noncopyable {
		protected:
			constexpr noncopyable() noexcept = default;
			noncopyable(noncopyable&&) noexcept = default;
			noncopyable& operator=(noncopyable&&) noexcept = default;
		};

#if defined(__clang__) || defined(__GNUC__)
		// Apple clang has a codegen bug where non-trivial types are trivially copied by RVO https://feedbackassistant.apple.com/feedback/16020768.
		// To workaround, we need a base class that has a non-trivial copy constructor.

		// Public library unit test with GCC fails for the same reason on macOS Sonoma but works fine on macOS Sequoia.
		struct TC_EMPTY_BASES non_trivially_copyable {
			non_trivially_copyable() = default;
			constexpr non_trivially_copyable(non_trivially_copyable const&) noexcept {}
		};
#endif

		// Derived classes cannot be moved or copied.
		struct TC_EMPTY_BASES nonmovable
#if defined(__clang__) || defined(__GNUC__)
			: non_trivially_copyable
#endif
		{
			nonmovable& operator=(nonmovable&&) noexcept = delete;
		};
	}
	using no_adl::noncopyable;
	using no_adl::nonmovable;
}
