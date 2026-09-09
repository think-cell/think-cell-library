// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../base/move.h"
#include "../base/conditional.h"
#include "../base/invoke.h"
#include "../base/trivial_functors.h"

#include "range_adaptor.h"
#include "meta.h"

namespace tc {
	namespace no_adl {
		template< typename Pred, typename Rng, bool HasIterator=tc::range_with_iterators< Rng > >
		struct take_while_adaptor;

		template< typename Pred, typename Rng >
		struct [[nodiscard]] take_while_adaptor<Pred, Rng, false> : tc::range_adaptor_base_range<Rng>, tc::range_output_from_base_range {
		protected:
			static_assert(tc::decayed<Pred>);
			TC_NO_UNIQUE_ADDRESS Pred m_pred;

		public:
			constexpr take_while_adaptor() = default;
			template< typename RngRef, typename PredRef >
			TC_DEBUGINLINE constexpr take_while_adaptor(RngRef&& rng, PredRef&& pred) noexcept
				: take_while_adaptor::range_adaptor_base_range(aggregate_tag, tc_move_if_owned(rng))
				, m_pred(tc_move_if_owned(pred))
			{}

			template<tc::reference_derived_from<take_while_adaptor> Self, typename Sink> 
			friend constexpr auto for_each_impl(Self&& self, Sink&& sink) noexcept(noexcept(
				tc::for_each(tc_move_if_owned(self).base_range(), [](auto&& t) noexcept(
					noexcept(tc_invoke(std::declval<Self&>().m_pred, tc::as_const(t))) &&
					noexcept(tc::yield(std::declval<Sink&>(), tc_move_if_owned(t)))
				) {})
			)) {
				tc::common_type_t<decltype(tc::for_each(tc_move_if_owned(self).base_range(), sink)),tc::constant<tc::continue_>> boc = tc::constant<tc::continue_>();
				tc::for_each(
					tc_move_if_owned(self).base_range(),
					[&](auto&& t) noexcept(
						noexcept(tc_invoke(std::declval<Self&>().m_pred, tc::as_const(t))) &&
						noexcept(tc::yield(std::declval<Sink&>(), tc_move_if_owned(t)))
					) -> tc::break_or_continue {
						if (tc_invoke(self.m_pred, tc::as_const(t))) {
							boc = tc::yield(sink, tc_move_if_owned(t));
							return boc;
						} else {
							return tc::break_;
						}
					}
				);
				return boc;
			}
		};
	}
}

template <typename Pred, typename Rng>
struct tc_take_while_index_range_adaptor_params final : tc_index_range_adaptor_params<
	/*Derived*/tc::no_adl::take_while_adaptor<Pred, Rng, true>,
	Rng,
	/*Flags*/tc::index_range_adaptor_flags::inherit_begin | tc::index_range_adaptor_flags::inherit_behavior
> {
	using Base = tc::no_adl::take_while_adaptor<Pred, Rng, false>;
};

namespace tc {
	namespace no_adl {
		template< typename Pred, typename Rng >
		struct [[nodiscard]] take_while_adaptor<Pred, Rng, true>
			: tc::no_adl::index_range_adaptor<
				tc_take_while_index_range_adaptor_params<Pred, Rng>
			>
		{
		private:
			TC_DEFINE_THIS_TYPE;
			using base_ = typename take_while_adaptor::index_range_adaptor;

		public:
			static consteval bool c_bHasStashingIndex() noexcept { return tc::has_stashing_index<std::remove_reference_t<Rng>>::value; }
			friend auto prefers_for_each_impl(take_while_adaptor const&) TC_UNEVALUATED -> tc::constant<true>;

			constexpr take_while_adaptor() = default;
			using base_::base_;

			constexpr auto TC_STATIC_VIRTUAL_METHOD_NAME(at_end_index)(tc::index_t<Rng> const& idx) const& return_MAYTHROW(
				tc::at_end_index(this->base_range(), idx) || !tc_invoke(this->m_pred, tc::as_const(tc::dereference_index(*this, idx)))
			)

			// The requires is needed as some concepts require begin/end to be SFINAE friendly.
			TC_DEBUGINLINE constexpr auto end() const& noexcept requires requires(Pred const& pred, tc::iterator_t<Rng> it) { tc_invoke(pred, tc::as_const(*it)); } {
				struct sentinel {
					take_while_adaptor const* self;

					constexpr bool operator==(tc::iterator_t<Rng> const& it) const& return_MAYTHROW(
						it == tc::end(self->base_range()) || !tc_invoke(self->m_pred, tc::as_const(*it))
					)
				};
				return sentinel{this};
			}
		};
	}
	using no_adl::take_while_adaptor;

	template<typename Pred, typename Rng>
	constexpr auto enable_stable_index_on_move<tc::take_while_adaptor<Pred, Rng, true>> = tc::stable_index_on_move<Rng>;

	template<typename Rng, typename Pred = std::identity>
	TC_DEBUGINLINE constexpr auto take_while(Rng&& rng, Pred&& pred = Pred())
		return_ctor_noexcept( TC_FWD( tc::take_while_adaptor<tc::decay_t<Pred>, Rng>), (tc_move_if_owned(rng),tc_move_if_owned(pred)) )
}
