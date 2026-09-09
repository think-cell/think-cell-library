// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "join_adaptor.h"
#include "zip_range.h"

namespace tc {
	namespace interleave_zip_adaptor_detail {
		namespace no_adl {
			template <typename Sink, typename It, bool c_bReverse>
			struct interleave_zip_sink {
				static_assert(tc::decayed<Sink>);
				using guaranteed_break_or_continue = guaranteed_break_or_continue_t<Sink>;
				TC_NO_UNIQUE_ADDRESS Sink m_sink;
				bool& m_bFirst;
				It& m_itInner;
#ifdef TC_CHECKS
				It m_itInnerEndOrBegin;
#endif
				template<typename T>
				constexpr auto operator()(T&& elemOuter) const& noexcept(
					tc::nothrow_dereferenceable<It&> &&
					noexcept(tc::yield(m_sink, tc_ignore_noexcept(*m_itInner))) &&
					tc_conditional_noexcept(c_bReverse, noexcept(--m_itInner), tc::nothrow_incrementable<It&>) &&
					noexcept(tc::yield(m_sink, tc_move_if_owned(elemOuter)))
				) -> tc::common_type_t<decltype(tc::yield(m_sink, *m_itInner)), decltype(tc::yield(m_sink, tc_move_if_owned(elemOuter)))> {
					if( !tc::change(m_bFirst, false) ) {
						_ASSERT( m_itInner != m_itInnerEndOrBegin );
						if constexpr(c_bReverse) --m_itInner;
						tc_return_if_break(tc::yield(m_sink, *m_itInner));
						if constexpr(!c_bReverse) ++m_itInner;
					}
					return tc::yield(m_sink, tc_move_if_owned(elemOuter));
				}
			};
		}

		template<typename RngOuter, typename ItInner, typename Sink, bool c_bReverse>
		constexpr auto for_each_impl_generate_outer(RngOuter&& rngOuter, ItInner itInner, TC_IF_CHECKS(ItInner const itInnerEndOrBegin, ) Sink&& sink, tc::constant<c_bReverse>) noexcept(
			noexcept(tc::for_each(std::declval<RngOuter>(), std::declval<no_adl::interleave_zip_sink<tc::decay_t<Sink>, ItInner, c_bReverse>>()))
		) {
			auto breakorcontinue = tc::for_each(
				tc_move_if_owned(rngOuter),
				no_adl::interleave_zip_sink<tc::decay_t<Sink>, ItInner, c_bReverse>{tc_move_if_owned(sink), /*bFirst*/tc::as_lvalue(true), itInner TC_IF_CHECKS(, itInnerEndOrBegin)}
			);
			tc_return_if_break(breakorcontinue);
			_ASSERTEQUAL( itInner, itInnerEndOrBegin );
			tc_return_continue_if_not_constant_break(decltype(breakorcontinue));
		}

		template<typename It>
		constexpr auto for_each_impl_generate_inner(auto& rngOuter, It itOuterFrontOrBack, auto&& rngInner, auto const fndroportake, auto sink) noexcept(noexcept(
			tc::yield(sink, tc_ignore_noexcept(*itOuterFrontOrBack)),
			tc::for_each(tc::join(tc::zip(tc_move_if_owned(rngInner), fndroportake(rngOuter, tc_move(itOuterFrontOrBack)))), tc_move_if_owned(sink))
		)) -> tc::common_type_t<
			decltype(tc::yield(sink, *itOuterFrontOrBack)),
			decltype(tc::for_each(tc::join(tc::zip(tc_move_if_owned(rngInner), fndroportake(rngOuter, tc_move(itOuterFrontOrBack)))), tc_move_if_owned(sink))),
			tc::constant<tc::continue_>
		> {
			if(itOuterFrontOrBack) {
				tc_return_if_break( tc::yield(sink, *itOuterFrontOrBack) );
				return tc::for_each(tc::join(tc::zip(tc_move_if_owned(rngInner), fndroportake(rngOuter, tc_move(itOuterFrontOrBack)))), tc_move_if_owned(sink));
			} else {
				return tc::constant<tc::continue_>();
			}
		}

		inline auto constexpr fn_drop_after = [](auto& rng, auto&& itFront) noexcept { return tc::drop(rng, tc::border_after(itFront)); };
		inline auto constexpr fn_reverse_take_before = [](auto& rng, auto&& itBack) noexcept { return tc::reverse(tc::take(rng, tc::border_before(itBack))); };
	}

	namespace interleave_zip_adaptor_adl {
		template<typename RngOuter, typename RngInner, bool bHasIterators = tc::ranges_with_common_reference<RngOuter, RngInner> >
		struct interleave_zip_adaptor;

		template<typename RngOuter, typename RngInner>
		struct [[nodiscard]] interleave_zip_adaptor<RngOuter, RngInner, false> {
		protected:
			tc::reference_or_value<RngOuter> m_rngOuter;
			tc::reference_or_value<RngInner> m_rngInner;

		public:
			template<typename RngOuterRef, typename RngInnerRef>
			constexpr interleave_zip_adaptor(RngOuterRef&& rngOuter, RngInnerRef&& rngInner) noexcept
				: m_rngOuter(tc::aggregate_tag, tc_move_if_owned(rngOuter))
				, m_rngInner(tc::aggregate_tag, tc_move_if_owned(rngInner))
			{}

			template<tc::reference_derived_from<interleave_zip_adaptor> Self> requires (0 == tc::select_generator_index<RngOuter, RngInner>())
			friend constexpr auto for_each_impl(Self&& self, auto&& sink) return_MAYTHROW(
				interleave_zip_adaptor_detail::for_each_impl_generate_outer(
					*tc_move_if_owned(self).m_rngOuter,
					tc::begin(*self.m_rngInner),
					TC_IF_CHECKS(tc::end(*self.m_rngInner),)
					tc_move_if_owned(sink),
					/*bReverse*/tc::constant<false>()
				)
			)

			template<tc::reference_derived_from<interleave_zip_adaptor> Self> requires (1 == tc::select_generator_index<RngOuter, RngInner>())
			friend constexpr auto for_each_impl(Self&& self, auto&& sink) return_MAYTHROW(
				interleave_zip_adaptor_detail::for_each_impl_generate_inner(
					*self.m_rngOuter,
					tc::front<tc::return_element_or_null>(*self.m_rngOuter),
					*tc_move_if_owned(self).m_rngInner,
					interleave_zip_adaptor_detail::fn_drop_after,
					tc_move_if_owned(sink)
				)
			)

			template<tc::reference_derived_from<interleave_zip_adaptor> Self> requires (0 == tc::select_generator_index<RngOuter, RngInner>())
			friend constexpr auto for_each_reverse_impl(Self&& self, auto&& sink) return_MAYTHROW(
				interleave_zip_adaptor_detail::for_each_impl_generate_outer(
					tc::reverse(*tc_move_if_owned(self).m_rngOuter),
					tc::end(*self.m_rngInner),
					TC_IF_CHECKS(tc::begin(*self.m_rngInner),)
					tc_move_if_owned(sink),
					/*bReverse*/tc::constant<true>()
				)
			)

			template<tc::reference_derived_from<interleave_zip_adaptor> Self> requires (1 == tc::select_generator_index<RngOuter, RngInner>())
			friend constexpr auto for_each_reverse_impl(Self&& self, auto&& sink) return_MAYTHROW(
				interleave_zip_adaptor_detail::for_each_impl_generate_inner(
					*self.m_rngOuter,
					tc::back<tc::return_element_or_null>(*self.m_rngOuter),
					tc::reverse(*tc_move_if_owned(self).m_rngInner),
					interleave_zip_adaptor_detail::fn_reverse_take_before,
					tc_move_if_owned(sink)
				)
			)

			template<typename Self, std::enable_if_t<tc::reference_derived_from<Self, interleave_zip_adaptor> && (0 == tc::select_generator_index<RngOuter, RngInner>())>* = nullptr> // use terse syntax when Xcode supports https://cplusplus.github.io/CWG/issues/2369.html
			friend auto range_output_t_impl(Self&& self) TC_UNEVALUATED -> boost::mp11::mp_unique<boost::mp11::mp_append<tc::range_output_t<decltype(*tc_move_if_owned(self).m_rngOuter)>, tc::iterator_range_output_t<decltype(*self.m_rngInner)>>> {}

			template<typename Self, std::enable_if_t<tc::reference_derived_from<Self, interleave_zip_adaptor> && (1 == tc::select_generator_index<RngOuter, RngInner>())>* = nullptr> // use terse syntax when Xcode supports https://cplusplus.github.io/CWG/issues/2369.html
			friend auto range_output_t_impl(Self&& self) TC_UNEVALUATED -> boost::mp11::mp_unique<boost::mp11::mp_append<tc::range_output_t<decltype(*tc_move_if_owned(self).m_rngInner)>, tc::iterator_range_output_t<decltype(*self.m_rngOuter)>>> {}

			template<TC_ENABLE_SFINAE>
			constexpr auto size() const& return_decltype_MAYTHROW(
				tc::max(tc::size_raw(*TC_SFINAE_VALUE(m_rngOuter)) * 2u, 1u) - 1u
			)

			constexpr auto empty() const& return_MAYTHROW(
				tc::empty(*m_rngOuter)
			)
		};

		template<typename RngOuter, typename RngInner>
		struct interleave_zip_index final {
			bool m_bInner;
			tc::index_t<RngOuter> m_idxOuter;
			tc::index_t<RngInner> m_idxInner;

			friend constexpr bool operator==(interleave_zip_index const& lhs, interleave_zip_index const& rhs) noexcept {
				return lhs.m_bInner==rhs.m_bInner && lhs.m_idxOuter==rhs.m_idxOuter;
			}
		};

		template<typename RngOuter, typename RngInner>
		struct [[nodiscard]] interleave_zip_adaptor<RngOuter, RngInner, true>
			: interleave_zip_adaptor<RngOuter, RngInner, false>
			, tc::range_iterator_from_index<
				interleave_zip_adaptor<RngOuter, RngInner, true>,
				interleave_zip_index<RngOuter, RngInner>
			>
		{
		private:
			TC_DEFINE_THIS_TYPE;
		public:
			using typename tc::range_iterator_from_index<interleave_zip_adaptor<RngOuter, RngInner, true>, interleave_zip_index<RngOuter, RngInner>>::tc_index;
			using interleave_zip_adaptor<RngOuter, RngInner, false>::interleave_zip_adaptor;

			static consteval bool c_bHasStashingIndex() noexcept {
				return tc::has_stashing_index<std::remove_reference_t<RngOuter>>::value
					|| tc::has_stashing_index<std::remove_reference_t<RngInner>>::value;
			};
			friend auto prefers_for_each_impl(interleave_zip_adaptor const&) TC_UNEVALUATED -> tc::constant<true>;

			TC_STATIC_FINAL_MOD(constexpr, begin_index)() const& return_ctor_MAYTHROW(
				tc_index,
				{ /*m_bInner*/false, tc::begin_index(*this->m_rngOuter), tc::begin_index(*this->m_rngInner) }
			)

			TC_STATIC_FINAL_MOD(constexpr, end_index)() const& return_ctor_MAYTHROW(
				tc_index,
				{ /*m_bInner*/!tc::empty(*this->m_rngOuter), tc::end_index(*this->m_rngOuter), tc::end_index(*this->m_rngInner) }
			)

			TC_STATIC_FINAL_MOD(constexpr, increment_index)(tc_index& idx) const& noexcept(
				noexcept(tc::increment_index(*this->m_rngInner, idx.m_idxInner)) &&
				noexcept(tc::increment_index(*this->m_rngOuter, idx.m_idxOuter))
			) {
				if (idx.m_bInner) {
					tc::increment_index(*this->m_rngInner, idx.m_idxInner);
				} else {
					tc::increment_index(*this->m_rngOuter, idx.m_idxOuter);
				}
				!tc::inplace(idx.m_bInner);
			}

			TC_STATIC_FINAL_MOD(constexpr, decrement_index)(tc_index& idx) const& noexcept(
				noexcept(tc::decrement_index(*this->m_rngInner, idx.m_idxInner)) &&
				noexcept(tc::decrement_index(*this->m_rngOuter, idx.m_idxOuter))
			)
				requires tc::has_decrement_index<std::remove_reference_t<RngOuter>> && tc::has_decrement_index<std::remove_reference_t<RngInner>>
			{
				!tc::inplace(idx.m_bInner);
				if (idx.m_bInner) {
					tc::decrement_index(*this->m_rngInner, idx.m_idxInner);
				} else {
					tc::decrement_index(*this->m_rngOuter, idx.m_idxOuter);
				}
			}

			TC_STATIC_FINAL_MOD_FORWARD(constexpr, dereference_index)(TC_EXPLICIT_THIS auto&& self, auto&& idx) return_specifier_MAYTHROW(
				-> decltype(auto),
				tc_conditional_prvalue_as_val(idx.m_bInner
					/*?*/, tc::dereference_index(*tc_move_if_owned(self).m_rngInner, tc_move_if_owned(idx).m_idxInner)
					/*:*/, tc::dereference_index(*tc_move_if_owned(self).m_rngOuter, tc_move_if_owned(idx).m_idxOuter)
				)
			)
		};
	}

	template<typename RngOuter, typename RngInner>
	constexpr interleave_zip_adaptor_adl::interleave_zip_adaptor<RngOuter, RngInner> interleave_zip(RngOuter&& rngOuter, RngInner&& rngInner) noexcept {
		return {tc_move_if_owned(rngOuter), tc_move_if_owned(rngInner)};
	}
}
