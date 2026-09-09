// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "subranges_where.h"

namespace tc {
	[[nodiscard]] constexpr auto stride(auto&& rng, auto const n) noexcept {
		return tc::transform(
			tc::chunk_truncate(tc_move_if_owned(rng), n),
			tc_fn(tc::front)
		);
	}
}
