// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt
#pragma once
#include "interval.h"
namespace tc {
	TC_DEFINE_TAG_TYPE(unchecked_tag);

	namespace linear_transform_detail {
		template<typename Src, typename Dst>
		constexpr void AssertValidScale(Src const& src, Dst const& dst) noexcept {
			_ASSERT(src != tc::make<Src>(tc::zero) || dst == tc::make<Dst>(tc::zero));
			if constexpr( std::floating_point<Src> ) {
				_ASSERT( tc::isfinite(src) );
			}
			if constexpr( std::floating_point<Dst> ) {
				_ASSERT( tc::isfinite(dst) );
			}
		}
	}

	namespace scale_transform_adl {
		template<typename Src, typename Dst = Src>
		struct [[nodiscard]] scale_transform final {
		private:
			TC_PRIVATE_MEMBER_PUBLIC_ACCESSOR(Src, m_src);
			TC_PRIVATE_MEMBER_PUBLIC_ACCESSOR(Dst, m_dst);
		public:
			constexpr scale_transform(tc::unchecked_tag_t, Src const& src, Dst const& dst) noexcept
				: m_src(src)
				, m_dst(dst)
			{}

			constexpr scale_transform(std::identity) noexcept
				: scale_transform(1, 1)
			{}

			constexpr scale_transform(Src const& src, Dst const& dst) noexcept
				: scale_transform(tc::unchecked_tag, src, dst)
			{
				linear_transform_detail::AssertValidScale(m_src, m_dst);
			}

			[[nodiscard]] constexpr Dst operator()(Src const& src) const& noexcept {
				if( tc::make<Src>(tc::zero) == m_src ) { // avoid division by zero when src == m_src == m_dst == 0
					_ASSERTEQUAL(src, m_src);
					return VERIFYDEBUGEQUAL(tc::make<Dst>(tc::zero), m_dst);
				} else {
					return tc::scale_muldiv(m_dst, src, m_src);
				}
			}
		};
	}
	using scale_transform_adl::scale_transform;

	namespace no_adl {
		template <typename Src, typename Dst, typename Shift>
		struct flip_and_shift_transform;

		template<typename Src, typename Dst = Src>
		struct [[nodiscard]] linear_interval_transform final {
		private:
			tc::interval<Src> m_intvlsrc;
			tc::interval<Dst> m_intvldst;

		public:
			template <typename OtherSrc, typename OtherDst>
			friend struct linear_interval_transform;
			template <typename OtherSrc, typename OtherDst, typename Shift>
			friend struct flip_and_shift_transform;

			constexpr linear_interval_transform() noexcept = default;

			constexpr linear_interval_transform(std::identity) noexcept
				: m_intvlsrc(0, 1)
				, m_intvldst(0, 1)
			{}

			template <typename OtherSrc, typename OtherDst>
			explicit constexpr linear_interval_transform(linear_interval_transform<OtherSrc,OtherDst> const& func) noexcept
				: tc_member_init( m_intvlsrc, func.m_intvlsrc )
				, tc_member_init( m_intvldst, func.m_intvldst )
			{}

			constexpr linear_interval_transform(tc::interval<Src> const& intvlsrc, tc::interval<Dst> const& intvldst) noexcept
				: m_intvlsrc(intvlsrc)
				, m_intvldst(intvldst)
			{
				if( m_intvlsrc.empty_inclusive() ) {
					m_intvlsrc.swap();
					m_intvldst.swap();
				}
				linear_transform_detail::AssertValidScale(m_intvlsrc.length(), m_intvldst.length());
			}

			template<typename Dst2, typename Shift>
			[[nodiscard]] constexpr linear_interval_transform<Src, Dst2> transform_output(flip_and_shift_transform<Dst, Dst2, Shift> const& func) const& noexcept;

			template <typename Dst2>
			[[nodiscard]] constexpr linear_interval_transform<Src, Dst2> transform_output(linear_interval_transform<Dst, Dst2> const& func) const& noexcept {
				return linear_interval_transform<Src, Dst2>(m_intvlsrc, m_intvldst.transform(func));
			}

			/* Desired properties of f = interval_transform(src, dst):
				exactness: f(s[lohi]) == d[lohi]
				monotonicity: cmp(f(t0),f(t1)) * cmp(t0,t1) * cmp(src[lo],src[hi]) * cmp(dst[lo],dst[hi]) >= 0, where cmp is an arithmetic three-way comparison function
				determinacy: !isnan(f(t)) || dst[lo]==dst[hi] && !isfinite(t)
				boundedness: !src.contains_inclusive(t) || isfinite(f(t))
				consistency: !src.contains_inclusive(t) || dst.contains_inclusive(f(t))
			*/
			[[nodiscard]] constexpr Dst operator()(Src const& src) const& noexcept {
				if constexpr( tc::floating_point_like<Dst> ) {
					auto const sign = tc::not_if(m_intvlsrc.midpoint() < src, tc::sign::pos); // Because midpoint() is rounded down, src has to be strictly greater than it before we use hi interval end (important for integral Src).
					return tc::best(
						tc::directed(tc::fn_less(), tc::negate_if(m_intvldst.empty_inclusive(), sign)),
						m_intvldst[tc::lo*sign] + length_transform()(src - m_intvlsrc[tc::lo*sign]),
						m_intvldst.midpoint()
					);
				} else {
					return m_intvldst[tc::lo] + length_transform()(src - m_intvlsrc[tc::lo]);
				}
			}

			constexpr tc::scale_transform<Src, Dst> length_transform() const& noexcept {
				return {tc::unchecked_tag, m_intvlsrc.length(), m_intvldst.length()}; // scale_transform's invariant is the same as ours; we already checked it in the constructor
			}

			[[nodiscard]] constexpr linear_interval_transform<Dst, Src> inverted() const& noexcept {
				return {m_intvldst, m_intvlsrc};
			}
		};

		template<typename Src, typename Dst>
		linear_interval_transform(tc::interval<Src> const&, tc::interval<Dst> const&) -> linear_interval_transform<Src, Dst>;
	}
	using no_adl::linear_interval_transform;

	namespace no_adl {
		template<typename Src, typename Dst = Src, typename Shift = tc::common_type_t<Src, Dst>>
		struct flip_and_shift_transform {
		private:
			tc::sign m_sign;
			Shift m_shift;

		public:
			constexpr flip_and_shift_transform() noexcept = default;

			constexpr flip_and_shift_transform(std::identity) noexcept
				: m_sign(tc::sign::pos)
				, m_shift()
			{}

			constexpr flip_and_shift_transform(tc::sign sign, Shift shift) noexcept
				: m_sign(sign)
				, m_shift(shift)
			{}

			[[nodiscard]] constexpr Dst operator()(Src const& src) const& noexcept {
				return src*m_sign + m_shift;
			}

			[[nodiscard]] constexpr flip_and_shift_transform<Dst, Src, Shift> inverted() const& noexcept {
				return {m_sign, -m_shift*m_sign};
			}

			template<typename Dst2>
			[[nodiscard]] constexpr linear_interval_transform<Src, Dst2> transform_output(linear_interval_transform<Dst, Dst2> const& func) const& noexcept {
				// tc::chained(func, *this) without intermediate rounding to Dst
				return {func.m_intvlsrc.transform(inverted()), func.m_intvldst};
			}

			template<typename Dst2, typename Shift2>
			[[nodiscard]] constexpr flip_and_shift_transform<Src, Dst2, tc::decay_t<decltype(std::declval<Shift>() + std::declval<Shift2>())>> transform_output(flip_and_shift_transform<Dst, Dst2, Shift2> const& func) const& noexcept {
				// tc::chained(func, *this) without intermediate rounding to Dst
				return {m_sign*func.m_sign, m_shift*func.m_sign + func.m_shift};
			}
		};
		template<typename Shift>
		flip_and_shift_transform(tc::sign sign, Shift shift) -> flip_and_shift_transform<Shift>;

		template<typename Src, typename Dst>
		template<typename Dst2, typename Shift>
		[[nodiscard]] constexpr linear_interval_transform<Src, Dst2> linear_interval_transform<Src,Dst>::transform_output(flip_and_shift_transform<Dst, Dst2, Shift> const& func) const& noexcept {
			// tc::chained(func, *this) without intermediate rounding to Dst
			return {m_intvlsrc, m_intvldst.transform(func)};
		}
	}
	using no_adl::flip_and_shift_transform;
}
