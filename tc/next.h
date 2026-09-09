// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "base/modified.h"

#include <cmath>

namespace tc {
	template <typename T>
	constexpr void next_inplace(T& t) noexcept(noexcept(++t)) {
		if constexpr (std::floating_point<T>) {
			t = std::nextafter(t, std::numeric_limits<T>::infinity());
		} else {
			++t;
		}
	}

	template <typename T>
	constexpr void prev_inplace(T& t) noexcept(noexcept(--t)) {
		if constexpr (std::floating_point<T>) {
			t = std::nextafter(t, -std::numeric_limits<T>::infinity());
		} else {
			--t;
		}
	}

	template <typename T>
	[[nodiscard]] constexpr auto next(T&& t) noexcept(noexcept(tc::next_inplace(tc::as_lvalue(tc::decay_copy(tc_unwrap_temporary(t)))))) {
		return tc_modified(tc_move_if_owned(t), next_inplace(_));
	}

	template <typename T>
	[[nodiscard]] constexpr auto prev(T&& t) noexcept(noexcept(tc::prev_inplace(tc::as_lvalue(tc::decay_copy(tc_unwrap_temporary(t)))))) {
		return tc_modified(tc_move_if_owned(t), prev_inplace(_));
	}
}
