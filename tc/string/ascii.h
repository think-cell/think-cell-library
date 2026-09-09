// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "char.h"
#include "../base/assert_defs.h"
#include "../base/make.h"
#include "../range/meta.h"
#include "../range/transform_adaptor.h"

#include <cstdint>

namespace tc {

	// cast may not be necessary, but let's avoid problems even in case of user-defined T
	template< typename T >
	[[nodiscard]] constexpr bool is_ascii_digit( T ch ) noexcept {
		return tc::char_ascii('0')<=ch && ch<=tc::char_ascii('9');
	}

	template< typename T >
	[[nodiscard]] constexpr bool is_ascii_xdigit( T ch ) noexcept {
		return is_ascii_digit(ch)
			|| (tc::char_ascii('A')<=ch && ch<=tc::char_ascii('F'))
			|| (tc::char_ascii('a')<=ch && ch<=tc::char_ascii('f'));
	}

	template< typename T >
	[[nodiscard]] constexpr bool is_ascii_upper( T ch ) noexcept {
		return tc::char_ascii('A')<=ch && ch<=tc::char_ascii('Z');
	}

	template< typename T >
	[[nodiscard]] constexpr bool is_ascii_lower( T ch ) noexcept {
		return tc::char_ascii('a')<=ch && ch<=tc::char_ascii('z');
	}

	template< typename T >
	[[nodiscard]] constexpr bool is_ascii_control( T ch ) noexcept {
		return (tc::char_ascii('\0')<=ch && ch<=tc::char_ascii('\x1f')) || tc::char_ascii('\x7f')==ch;
	}

	template< typename T >
	[[nodiscard]] constexpr bool is_ascii_blank( T ch ) noexcept {
		// in C locale, it is:
		// ' '	(0x20) space (SPC)
		// '\t'	(0x09) horizontal tab (TAB)
		return tc::char_ascii('\t')==ch || tc::char_ascii(' ')==ch;
	}

	template< typename T >
	[[nodiscard]] constexpr bool is_ascii_space( T ch ) noexcept {
		// in C locale, it is:
		// ' '	(0x20) space (SPC)
		// '\t'	(0x09) horizontal tab (TAB)
		// '\n'	(0x0A) newline (LF)
		// '\v'	(0x0B) vertical tab (VT)
		// '\f'	(0x0C) feed (FF)
		// '\r'	(0x0D) carriage return (CR)
		return tc::char_ascii('\t')<=ch && ch<=tc::char_ascii('\r') || tc::char_ascii(' ')==ch;
	}

	template< typename T >
	[[nodiscard]] constexpr T to_ascii_upper( T ch ) noexcept {
		if( tc::is_ascii_lower(ch) ) {
			return static_cast<T>( ch-('a'-'A') );
		} else {
			return ch;
		}
	}

	template< typename T >
	[[nodiscard]] constexpr T to_ascii_lower( T ch ) noexcept {
		if( tc::is_ascii_upper(ch) ) {
			return static_cast<T>( ch+('a'-'A') );
		} else {
			return ch;
		}
	}

	namespace ascii_byte_literals {
		constexpr auto operator""_asc(char const ch) noexcept {
			// Don't use hex or octal escapes; use the char code directly. For example, use 0x80 instead of '\x80'_asc
			// Other ASCII control characters may be added here as exceptions.
			_ASSERTE((0x20 <= ch && ch <= 0x7E) || ch == '\r' || ch == '\n' || ch == '\t');

			return tc::to_underlying(ch);
		}
	}
}
