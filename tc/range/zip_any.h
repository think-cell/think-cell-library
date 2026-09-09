// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "subrange.h"

namespace tc {
	namespace zip_any_detail::no_adl {
		template< typename Sink >
		struct FYieldUnmatchedFirstElem {
			using guaranteed_break_or_continue = guaranteed_break_or_continue_t<Sink>;
			Sink&& m_sink;
			constexpr auto operator()(auto&& elem) const& MAYTHROW {
				return tc::yield(m_sink, tc_move_if_owned(elem), std::nullopt);
			}
		};
		template< typename Sink >
		struct FYieldUnmatchedSecondElem {
			using guaranteed_break_or_continue = guaranteed_break_or_continue_t<Sink>;
			Sink&& m_sink;
			constexpr auto operator()(auto&& elem) const& MAYTHROW {
				return tc::yield(m_sink, std::nullopt, tc_move_if_owned(elem));
			}
		};
	}

	namespace no_adl {
		template<typename Rng0, typename Rng1>
		struct [[nodiscard]] zip_any_adaptor {
		private:
			static_assert(boost::mp11::mp_none_of_q<tc::range_output_t<Rng0>, boost::mp11::mp_bind_front<std::is_constructible, std::nullopt_t const&>>::value);
			static_assert(boost::mp11::mp_none_of_q<tc::range_output_t<Rng1>, boost::mp11::mp_bind_front<std::is_constructible, std::nullopt_t const&>>::value);
			TC_NO_UNIQUE_ADDRESS tc::range_adaptor_base_range<Rng0> m_adaptbaserng0;
			TC_NO_UNIQUE_ADDRESS tc::range_adaptor_base_range<Rng1> m_adaptbaserng1;

		public:
			TC_DEBUGINLINE constexpr zip_any_adaptor(tc::aggregate_tag_t, auto&& rng0, auto&& rng1) noexcept
				: m_adaptbaserng0{tc::aggregate_tag, tc_move_if_owned(rng0)}
				, m_adaptbaserng1{tc::aggregate_tag, tc_move_if_owned(rng1)}
			{}
			
			template<tc::reference_derived_from<zip_any_adaptor> Self, typename Sink>
			friend constexpr auto for_each_impl(Self&& self, Sink sink) MAYTHROW {
				auto idx0 = self.m_adaptbaserng0.base_begin_index();
				auto idx1 = self.m_adaptbaserng1.base_begin_index();
				for(;;) {
					if (tc::at_end_index(self.m_adaptbaserng0.base_range(), idx0)) {
						return tc::for_each(
							tc::drop(tc_move_if_owned(self).m_adaptbaserng1.base_range(), tc_move(idx1)),
							zip_any_detail::no_adl::FYieldUnmatchedSecondElem<Sink>{tc_move(sink)}
						);
					} else if (tc::at_end_index(self.m_adaptbaserng1.base_range(), idx1)) {
						return tc::for_each(
							tc::drop(tc_move_if_owned(self).m_adaptbaserng0.base_range(), tc_move(idx0)),
							zip_any_detail::no_adl::FYieldUnmatchedFirstElem<Sink>{tc_move(sink)}
						);
					} else {
						tc_return_if_break(tc::yield(sink, tc::dereference_index(self.m_adaptbaserng0.base_range(), idx0), tc::dereference_index(self.m_adaptbaserng1.base_range(), idx1)));
						tc::increment_index(self.m_adaptbaserng0.base_range(), idx0);
						tc::increment_index(self.m_adaptbaserng1.base_range(), idx1);
					}
				}
			}

			template<typename Self, std::enable_if_t<tc::reference_derived_from<Self, zip_any_adaptor>>* = nullptr> // use terse syntax when Xcode supports https://cplusplus.github.io/CWG/issues/2369.html
			friend auto range_output_t_impl(Self&& self) TC_UNEVALUATED -> boost::mp11::mp_append<
				boost::mp11::mp_list<
					tc::tuple<
						decltype(tc::dereference_index(self.m_adaptbaserng0.base_range(), std::declval<tc::index_t<Rng0>&>())),
						decltype(tc::dereference_index(self.m_adaptbaserng1.base_range(), std::declval<tc::index_t<Rng1>&>()))
					>
				>,
				boost::mp11::mp_transform_q<
					boost::mp11::mp_bind_front<tc::tuple, std::nullopt_t const&>,
					tc::range_output_t<decltype(tc::drop(std::declval<Self>().m_adaptbaserng1.base_range(), std::declval<tc::index_t<Rng1>>()))>
				>,
				boost::mp11::mp_transform_q<
					boost::mp11::mp_bind_back<tc::tuple, std::nullopt_t const&>,
					tc::range_output_t<decltype(tc::drop(std::declval<Self>().m_adaptbaserng0.base_range(), std::declval<tc::index_t<Rng0>>()))>
				>
			>{}
		};
	}

	template<typename Rng0, typename Rng1>
	constexpr auto zip_any(Rng0&& rng0, Rng1&& rng1) noexcept {
		return no_adl::zip_any_adaptor<Rng0, Rng1>(tc::aggregate_tag, tc_move_if_owned(rng0), tc_move_if_owned(rng1));
	}
}
