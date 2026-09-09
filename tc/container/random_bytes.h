// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once
#include "../base/make.h"
#include "../interval.h"
#include <random>

namespace tc {
	template<std::size_t N>
	[[nodiscard]] std::array<unsigned char, N> random_bytes() noexcept {
		// "In the Visual Studio implementation the values produced are non-deterministic and cryptographically secure" - https://learn.microsoft.com/en-us/cpp/standard-library/random-device-class
		// "arc4random() is used to implement std::random_device on Apple" - https://github.com/llvm/llvm-project/commit/d202c76441e114f933057492f4bf15aa0d444867
		// "These functions use a cryptographic pseudo-random number generator to generate high quality random bytes very quickly" - man arc4random() on macOS 15
		// Some of our use cases, including AES-GCM key generation and salt generation, require this to be cryptographically secure.
		std::random_device dev;
		std::uniform_int_distribution<int/*standard does not allow unsigned char here*/> dist(tc::all_values_interval<unsigned char>[tc::lo], tc::all_values_interval<unsigned char>[tc::hi]);
		tc_return_cast(tc::func_tag, tc_lazy(tc::make<unsigned char>(dist(dev))));
	}
}
