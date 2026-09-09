// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../range/range_return.h"
#include "../range/transform_adaptor.h"
#include "../range/concat_adaptor.h"
#include "../range/join_adaptor.h"
#include "../range/zip_any.h"
#include "../range/conditional_range.h"

namespace tc {
	namespace same_distance_ranges_detail {
		inline auto constexpr IsNotNullopt = []<typename T>(T const&) noexcept {
			return std::negation<std::is_same<T, std::nullopt_t>>{};
		};
		inline auto constexpr RemoveNulloptFromTuple = [](auto&& tpl) noexcept {
			return tc::filter(tc_move(tpl), IsNotNullopt);
		};
	}

	namespace no_adl {
		template<bool bIncludeOrigin, typename Rng>
		struct [[nodiscard]] same_distance_ranges_adaptor : tc::generator_range_adaptor<Rng> {
		private:
			static_assert(tc::stable_index_on_move<Rng>);
			tc::index_t<std::remove_reference_t<Rng>> m_idxHeadEnd;

			static constexpr auto OriginRange(auto& self) noexcept {
				return tc::single(tc::dereference_index(self.base_range(), self.m_idxHeadEnd));
			}

			static constexpr auto InternalRange(auto&& self, tc::index_t<std::remove_reference_t<Rng>>&& idxTailBegin) noexcept {
				return tc::transform(
					tc::zip_any(
						tc::reverse(tc::take(self.base_range(), tc_move_if_owned(self).m_idxHeadEnd)),
						tc::drop(self.base_range(), tc_move(idxTailBegin))
					),
					same_distance_ranges_detail::RemoveNulloptFromTuple
				);
			}
		public:
			TC_DEBUGINLINE constexpr same_distance_ranges_adaptor( auto&& rng, auto&& idxHeadEnd ) noexcept
				: same_distance_ranges_adaptor::generator_range_adaptor(tc::aggregate_tag, tc_move_if_owned(rng))
				, m_idxHeadEnd(tc_move_if_owned(idxHeadEnd))
			{}
			
			template<tc::reference_derived_from<same_distance_ranges_adaptor> Self>
			friend constexpr auto for_each_impl(Self&& self, auto sink) MAYTHROW {
				auto idxTailBegin = self.m_idxHeadEnd;
				if constexpr (bIncludeOrigin) {
					tc_return_if_break(tc::yield(sink, OriginRange(self)));
					tc::increment_index(self.base_range(), idxTailBegin);
				} else if (!tc::at_end_index(self.base_range(), idxTailBegin)) {
					tc::increment_index(self.base_range(), idxTailBegin);
				}
				return tc::for_each(InternalRange(tc_move_if_owned(self), tc_move(idxTailBegin)), tc_move(sink));
			}

			template<typename Self, std::enable_if_t<tc::reference_derived_from<Self, same_distance_ranges_adaptor>>* = nullptr> // use terse syntax when Xcode supports https://cplusplus.github.io/CWG/issues/2369.html
			friend auto range_output_t_impl(Self&& self) TC_UNEVALUATED -> boost::mp11::mp_unique<boost::mp11::mp_append<
				std::conditional_t<bIncludeOrigin, boost::mp11::mp_list<decltype(OriginRange(self))>, boost::mp11::mp_list<>>,
				tc::range_output_t<decltype(InternalRange(tc_move_if_owned(self), std::declval<tc::index_t<std::remove_reference_t<Rng>>>()))>
			>> {}
		};
	}

	template< bool bIncludeOrigin, typename Rng, typename It >
	constexpr auto same_distance_ranges(Rng&& rng, It&& itBorderBeforeOrigin) noexcept {
		return no_adl::same_distance_ranges_adaptor<bIncludeOrigin, Rng>(tc_move_if_owned(rng), tc::iterator_to_index<Rng>(tc_move_if_owned(itBorderBeforeOrigin)));
	}

	template < bool bIncludeOrigin, typename RangeReturn, typename Rng, typename It, typename Pred = std::identity>
	[[nodiscard]] constexpr decltype(auto) find_closest_if(Rng&& rng, It it, Pred pred = Pred()) noexcept {
		tc::storage_for_without_dtor<tc::iterator_cache<It>> oitc;
		tc_auto_cref(rngit, tc::make_range_of_iterators(rng));
		if (tc::break_ == tc::for_each(tc::join(tc::same_distance_ranges<bIncludeOrigin>(rngit, tc::iterator_t<decltype(rngit)>(tc_move(it)))), [&](auto&& itCandidate) noexcept {
			oitc.construct(tc_move_if_owned(itCandidate));
			if (tc::make<bool>(tc_invoke(pred, tc::as_const(**oitc)))) { return tc::break_; }
			oitc.destroy();
			return tc::continue_;
		})) {
			tc_scope_exit { oitc.destroy(); };
			return RangeReturn::pack_element(oitc->m_it_(), tc_move_if_owned(rng), **tc_move(oitc));
		} else {
			return RangeReturn::pack_no_element(tc_move_if_owned(rng));
		}
	}

	template < bool bIncludeOrigin, typename RangeReturn, typename Rng, typename Index, typename Pred = std::identity>
	[[nodiscard]] constexpr decltype(auto) find_closest_if_with_index(Rng&& rng, Index&& n, Pred&& pred = Pred()) noexcept {
		return find_closest_if<bIncludeOrigin, RangeReturn>(tc_move_if_owned(rng), tc::begin_next<tc::return_border>(rng, tc_move_if_owned(n)), tc_move_if_owned(pred));
	}
}
