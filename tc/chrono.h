// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once
#include "base/assert_defs.h"
#include "base/make_fwd.h"
#include "algorithm/round.h"
#include "string/char.h"
#include "string/format.h"
#include "range/range_adaptor.h"
#include <chrono>

namespace tc::make_adl {
	template<tc::instance<std::chrono::duration> DurationDst, tc::instance<std::chrono::duration> DurationSrc>
	constexpr DurationDst make_impl(adl_tag_t, std::type_identity<DurationDst>, DurationSrc const& dur) noexcept {
		return VERIFYEQUAL(std::chrono::duration_cast<DurationDst>(dur), dur);
	}

	template<tc::instance<std::chrono::duration> DurationDst, tc::instance<std::chrono::duration> DurationSrc, tc::rounding Round>
#if 0
		requires
		tc::actual_integer_like<typename DurationDst::rep> &&
		(
			tc::actual_integer_like<DurationSrc::rep> ||
			std::floating_point<DurationSrc::rep>
		)
#endif
	constexpr DurationDst make_impl(adl_tag_t, std::type_identity<DurationDst>, DurationSrc const& dur, Round round) noexcept {
		return DurationDst(
			tc::scale_muldiv(
				tc::constant<tc::make<typename DurationDst::rep>(std::ratio_divide<typename DurationSrc::period, typename DurationDst::period>::type::num)>(), // use constant type to get least width integer type during calculation
				dur.count(),
				std::ratio_divide<typename DurationSrc::period, typename DurationDst::period>::type::den,
				round
			)
		);
	}

	template<typename Clock, tc::instance<std::chrono::duration> DurationDst, tc::instance<std::chrono::duration> DurationSrc>
	constexpr std::chrono::time_point<Clock, DurationDst> make_impl(adl_tag_t, std::type_identity<std::chrono::time_point<Clock, DurationDst>>, std::chrono::time_point<Clock, DurationSrc> const& tp) noexcept {
		return VERIFYEQUAL(std::chrono::time_point_cast<DurationDst>(tp), tp);
	}

	template<typename Clock, tc::instance<std::chrono::duration> DurationDst, tc::instance<std::chrono::duration> DurationSrc, tc::rounding Round>
	constexpr std::chrono::time_point<Clock, DurationDst> make_impl(adl_tag_t, std::type_identity<std::chrono::time_point<Clock, DurationDst>>, std::chrono::time_point<Clock, DurationSrc> const& tp, Round round) noexcept {
		return std::chrono::time_point<Clock, DurationDst>(tc::make<DurationDst>(tp.time_since_epoch(), round));
	}
}

namespace tc::chrono {
	using quarterhours = std::chrono::duration<int, std::ratio_divide<std::chrono::hours::period, std::ratio<4>>::type>;
	using halfdays = std::chrono::duration<int, std::ratio_multiply<std::chrono::hours::period, std::ratio<12>>::type>;
	using sys_milliseconds = std::chrono::sys_time<std::chrono::milliseconds>;

	template<typename DurationDst, typename DurationSrc>
	constexpr typename DurationDst::rep count(DurationSrc const& t) noexcept {
		return tc::implicit_cast<DurationDst>(t).count();
	}
	template<typename DurationDst, typename DurationSrc, tc::rounding Round>
	typename DurationDst::rep count(DurationSrc const& t, Round round) noexcept {
		return tc::make<DurationDst>(t, round).count();
	}
}

namespace tc {
	inline auto as_ISO8601(std::chrono::seconds dur_) noexcept {
		return tc::generator_range_output<tc::char_ascii>([dur_](auto sink) MAYTHROW {
			auto dur=dur_;
			if( dur<std::chrono::seconds::zero() ) {
				sink(tc::char_ascii('-'));
				-tc::inplace(dur);
			}

			sink(tc::char_ascii('P'));
			bool bAnyElement=false;
			if( std::chrono::days(1)<=dur ) {
				auto const durPrint=tc::make< std::chrono::days >( dur, tc::roundFLOOR );
				dur-=durPrint;
				tc::for_each(tc::concat(tc::as_dec(tc::chrono::count<std::chrono::days>(durPrint)), tc_ascii("D")), sink);
				bAnyElement=true;
			}
			if( std::chrono::seconds::zero()<dur || !bAnyElement ) {
				sink(tc::char_ascii('T'));
				if( std::chrono::hours(1)<=dur ) {
					auto const durPrint=tc::make< std::chrono::hours >( dur, tc::roundFLOOR );
					dur-=durPrint;
					tc::for_each(tc::concat(tc::as_dec(tc::chrono::count<std::chrono::hours>(durPrint)), tc_ascii("H")), sink);
					bAnyElement=true;
				}
				if( std::chrono::minutes(1)<=dur ) {
					auto const durPrint=tc::make< std::chrono::minutes >( dur, tc::roundFLOOR );
					dur-=durPrint;
					tc::for_each(tc::concat(tc::as_dec(tc::chrono::count<std::chrono::minutes>(durPrint)), tc_ascii("M")), sink);
					bAnyElement=true;
				}
				if( std::chrono::seconds::zero()<dur || !bAnyElement ) {
					tc::for_each(tc::concat(tc::as_dec(tc::chrono::count<std::chrono::seconds>(dur)), tc_ascii("S")), sink);
				}
			}
		});
	}
}
