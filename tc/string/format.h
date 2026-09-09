// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once
#include "../base/assert_defs.h"
#include "../base/make.h"
#include "../base/bit_cast.h"
#include "../algorithm/for_each.h"
#include "../algorithm/empty.h"
#include "../algorithm/minmax.h"
#include "../range/subrange.h"
#include "../range/concat_adaptor.h"
#include "../range/repeat_n.h"
#include "../interval.h"
#include "char.h"

namespace tc {
	template <tc::actual_integer T>
	[[nodiscard]] constexpr auto as_dec(T const t) noexcept {
		static auto constexpr c_nSize = (tc::is_signed<T>::value ? 1 : 0) + tc::max_digits10<T>;
		tc::inplace_vector<char, c_nSize> strBuffer;
		strBuffer.resize(strBuffer.capacity(), boost::container::default_init);
		auto const tocharsresult = std::to_chars(tc::ptr_begin(strBuffer), tc::ptr_end(strBuffer), t);
		_ASSERT(std::errc() == tocharsresult.ec);
		tc::take_first_inplace(strBuffer, tocharsresult.ptr - tc::ptr_begin(strBuffer));
		return tc::make<tc::inplace_vector<tc::char_ascii, c_nSize>>(tc_move(strBuffer));
	}

	template <tc::actual_integer T>
	[[nodiscard]] constexpr auto as_dec(tc::size_proxy<T> const& t) return_decltype_noexcept(
		tc::as_dec(t.m_t)
	)

	template <std::size_t n, tc::char_ascii chPad = tc::char_ascii('0'), tc::actual_integer T>
	[[nodiscard]] constexpr auto as_padded_dec(T const t) return_decltype_noexcept(
		tc::concat(
			tc::repeat_n(n - tc::min(n, tc::as_unsigned(0 == t ? 1 : tc::log10floor(t) + 1)), chPad),
			tc::as_dec(tc::as_unsigned(t))
		)
	)
	
	template <std::size_t n, tc::char_ascii chPad = tc::char_ascii('0'), tc::actual_integer T>
	[[nodiscard]] constexpr auto as_padded_dec(tc::size_proxy<T> const& t) return_decltype_noexcept(
		tc::as_padded_dec<n, chPad>(t.m_t)
	)

	TC_DEFINE_ENUM(casing, BOOST_PP_EMPTY(), (uppercase)(lowercase));

	namespace as_hex_adl {
		///////////////
		// Wrapper to print integers as hex
		template< typename T, unsigned int nWidth, tc::casing c>
		struct [[nodiscard]] as_hex_impl final {
			friend auto range_output_t_impl(as_hex_impl const&) TC_UNEVALUATED -> boost::mp11::mp_list<tc::char_ascii>;
		private:
			typename boost::uint_t< CHAR_BIT*sizeof(T) >::exact m_n;
		public:
			constexpr as_hex_impl( T const& n ) noexcept : m_n(tc::bit_cast< typename boost::uint_t< CHAR_BIT*sizeof(T) >::exact >(n)) {} // print the bit pattern of anything we get

			template<typename Sink>
			auto operator()(Sink sink) const& noexcept(noexcept(tc::yield(std::declval<Sink&>(), std::declval<tc::char_ascii>())))
				-> decltype(tc::yield(std::declval<Sink&>(), std::declval<tc::char_ascii>()))
			{
				static_assert( 0<nWidth );
				static_assert( nWidth<=(sizeof(m_n)*CHAR_BIT+3)/4 );
				using return_t = decltype(tc::yield(std::declval<Sink&>(), std::declval<tc::char_ascii>()));

				auto nShift=sizeof(m_n)*CHAR_BIT;
				do {
					nShift-=4;
				} while( nWidth*4<=nShift && 0==(m_n>>nShift) );
				for(;;) {
					auto const nDigit=(m_n>>nShift)&0xF;
					tc_return_if_break(tc::yield(sink, nDigit<10 ? tc::char_ascii('0')+nDigit : tc::char_ascii(tc::lowercase==c ? 'a' : 'A')+(nDigit-10)))
					if constexpr (!std::same_as<return_t, tc::constant<tc::break_>>) {
						if (0 == nShift) break;
						nShift -= 4;
					}
				}
				if constexpr (!std::same_as<return_t, tc::constant<tc::break_>>) {
					return tc::constant<tc::continue_>();
				}
			}
		};
	}
	using as_hex_adl::as_hex_impl;

	template< unsigned int nWidth, tc::casing c=tc::uppercase, typename T >
	constexpr auto as_hex(T const& t) return_ctor_noexcept(
		TC_FWD(as_hex_impl<T, nWidth, c>),
		(t)
	)

	template< tc::casing c=tc::uppercase, typename T >
	constexpr auto as_padded_hex(T const& t) return_ctor_noexcept(
		TC_FWD(as_hex_impl<T, (sizeof(T)*CHAR_BIT+3)/4, c>),
		(t)
	)

	//Do not use in XML, because the standard wants hexBinary to be padded to an even length
	template< tc::casing c=tc::uppercase, typename T >
	constexpr auto as_unpadded_hex(T const& t) return_ctor_noexcept(
		TC_FWD(as_hex_impl<T, 1, c>),
		(t)
	)

	//////////////////////////////////////////////////
	// conversion from string to number

	template< typename T, typename Rng >
	auto unsigned_integer_from_string_head(Rng&& rng) noexcept {
		auto pairnit=std::make_pair(tc::make<T>(0),tc::begin(rng));
		auto const itEnd=tc::end(rng);
		while( pairnit.second!=itEnd ) {
			unsigned int const nDigit=*pairnit.second-tc::make<tc::range_value_t<Rng&>>('0');
			if( 9<nDigit || (std::numeric_limits<T>::max()-static_cast<int>(nDigit))/10<pairnit.first ) break; // overflow
			pairnit.first*=10;
tc_disable_warnings_begin(((MSVC)(4244))) // conversion from 'const unsigned int' to 'uint16_t', possible loss of data
			pairnit.first+=nDigit;
tc_disable_warnings_end
			++pairnit.second;
		}
		return pairnit;
	}

	template< typename T, typename Rng >
	auto signed_integer_from_string_head(Rng&& rng) noexcept {
		auto pairnit=std::make_pair(tc::make<T>(0),tc::begin(rng));
		auto const itEnd=tc::end(rng);
		if( pairnit.second!=itEnd ) {
			if (tc::char_ascii('-') == *pairnit.second) {
				++pairnit.second;
				while (pairnit.second != itEnd) {
					unsigned int const nDigit = *pairnit.second - tc::make<tc::range_value_t<Rng&>>('0');
					if (9 < nDigit || pairnit.first < (std::numeric_limits<T>::lowest() + static_cast<int>(nDigit)) / 10) break; // underflow
					pairnit.first *= 10;
tc_disable_warnings_begin(((MSVC)(4244))) // conversion from 'const unsigned int' to 'uint16_t', possible loss of data
					pairnit.first -= nDigit;
tc_disable_warnings_end
					++pairnit.second;
				}
			} else if (tc::char_ascii('+') == *pairnit.second) {
				pairnit = unsigned_integer_from_string_head<T>(tc::begin_next<tc::return_drop>(rng));
			} else {
				pairnit = unsigned_integer_from_string_head<T>(rng);
			}
		}
		return pairnit;
	}

	struct integer_parse_exception final {};

	template< typename T, typename Rng >
	T signed_integer_from_string( Rng const& rng ) THROW(tc::integer_parse_exception) {
		if (tc::empty(rng)) throw tc::integer_parse_exception();
		auto pairnit=tc::signed_integer_from_string_head<T>(rng);
		if( pairnit.second!=tc::end(rng) ) throw tc::integer_parse_exception();
		return pairnit.first;
	}

	template< typename T, typename Rng >
	T unsigned_integer_from_string( Rng const& rng ) THROW(tc::integer_parse_exception) {
		if (tc::empty(rng)) throw tc::integer_parse_exception();
		auto pairnit=tc::unsigned_integer_from_string_head<T>(rng);
		if( pairnit.second!=tc::end(rng) ) throw tc::integer_parse_exception();
		return pairnit.first;
	}
}
