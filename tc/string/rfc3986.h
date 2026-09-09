// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "ascii.h"

namespace tc::rfc3986 {
	// https://tools.ietf.org/html/rfc3986#appendix-A:

	[[nodiscard]] constexpr bool is_unreserved(auto const ch) noexcept {
		// unreserved    = ALPHA / DIGIT / "-" / "." / "_" / "~"
		return tc::is_ascii_lower(ch)
			|| tc::is_ascii_upper(ch)
			|| tc::is_ascii_digit(ch)
			|| tc::char_ascii('-')==ch
			|| tc::char_ascii('.')==ch
			|| tc::char_ascii('_')==ch
			|| tc::char_ascii('~')==ch;
	}

	[[nodiscard]] constexpr bool is_subdelim(auto const ch) noexcept {
		// sub-delims    = "!" / "$" / "&" / "'" / "(" / ")" / "*" / "+" / "," / ";" / "="
		return tc::char_ascii('!')==ch
			|| tc::char_ascii('$')==ch
			|| tc::char_ascii('&')==ch
			|| tc::char_ascii('\'')==ch
			|| tc::char_ascii('(')==ch
			|| tc::char_ascii(')')==ch
			|| tc::char_ascii('*')==ch
			|| tc::char_ascii('+')==ch
			|| tc::char_ascii(',')==ch
			|| tc::char_ascii(';')==ch
			|| tc::char_ascii('=')==ch;
	}

	[[nodiscard]] constexpr bool is_unencoded_pchar(auto const ch) noexcept {
		//pchar         = unreserved / pct-encoded / sub-delims / ":" / "@"
		return tc::rfc3986::is_unreserved(ch)
			|| tc::rfc3986::is_subdelim(ch)
			|| tc::char_ascii(':')==ch
			|| tc::char_ascii('@')==ch;
	}
}

