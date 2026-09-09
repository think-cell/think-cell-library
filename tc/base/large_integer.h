// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "integer.h"

tc_disable_warnings_begin(
	((MSVC)(4459)) // declaration hides global declaration
	((CLANG)(-Wsign-conversion))
	((CLANG)(-Wconversion))
	((CLANG)(-Wcomma))
	((CLANG)(-Wunused-variable)) // boost_1_87_0/boost/multiprecision/detail/no_et_ops.hpp:449:79: error: unused variable 'precision_guard' [-Werror,-Wunused-variable]
)
#include <boost/multiprecision/cpp_int.hpp>
tc_disable_warnings_end

namespace tc {
	namespace no_adl {
		template <int c_nBits, boost::multiprecision::cpp_integer_type SignType>
		struct least_helper {
#ifdef TC_PRIVATE
			static_assert(c_nBits <= 128);
#endif
		private:
			// When used at fixed precision, the size of this type is always one machine word larger than you would expect for an N-bit integer.
			// The extra word stores both the sign, and how many machine words in the integer are actually in use.
			// This means you can use a wider integer type with only minor performance degradation even if most of the time the arithmetic could in fact be done with a narrower type.
			// https://www.boost.org/doc/libs/latest/libs/multiprecision/doc/html/boost_multiprecision/tut/ints/cpp_int.html
			static auto constexpr c_nBitsRounded = std::bit_ceil(tc::as_unsigned(c_nBits)); // Rounded to prevent unnecessary instantiations.

		public:
			using type = boost::multiprecision::number<boost::multiprecision::cpp_int_backend<
				c_nBitsRounded,
				c_nBitsRounded,
				SignType,
				boost::multiprecision::unchecked,
				void
			>>;
		};

		template <int c_nBits> requires (std::numeric_limits<std::intmax_t>::digits < c_nBits)
		struct int_least<c_nBits> final : least_helper<
			c_nBits, // not -1 due to signed magnitude representation
			boost::multiprecision::signed_magnitude
		> {};

		template <int c_nBits> requires (std::numeric_limits<std::uintmax_t>::digits < c_nBits)
		struct uint_least<c_nBits> final : least_helper<
			c_nBits,
			boost::multiprecision::unsigned_magnitude
		> {};
	}

	namespace actual_integer_like_detail {
		template<std::size_t MinBits, std::size_t MaxBits,boost::multiprecision::cpp_integer_type SignType,boost::multiprecision::cpp_int_check_type Checked,typename Alloc>
		inline constexpr bool actual_integer_like_impl<boost::multiprecision::number<
			boost::multiprecision::cpp_int_backend<
				MinBits,
				MaxBits,
				SignType,
				Checked,
				Alloc
			>
		>> = true;
	}
}
