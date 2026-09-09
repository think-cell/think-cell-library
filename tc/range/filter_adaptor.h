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
	namespace filter_detail {
		template<typename Pred, typename T>
		using is_constant_predicate = tc::constant<requires { tc::predicate_result_t<Pred, T>::value; }>;
		template<typename Pred, typename Rng>
		concept filter_is_tuple_range = tc::tuple_range<Rng> && boost::mp11::mp_all_of<tc::range_output_t<Rng>, boost::mp11::mp_bind_front<is_constant_predicate, Pred>::template fn>::value;

		template<typename Pred, typename Idx, typename Rng, typename CvRefRng>
		using same_predicate_result = std::is_same<
			tc::predicate_result_t<Pred, decltype(tc::at(std::declval<Rng>(), Idx()))>,
			tc::predicate_result_t<Pred, decltype(tc::at(std::declval<CvRefRng>(), Idx()))>
		>;

		template<typename Pred, typename Rng>
		consteval auto get_tuple_index_mapping() noexcept { // MSVC workaround: not a lambda for shorter symbol names
			struct result_t final { // don't want to depend on inplace_vector.h
				std::array<std::size_t, tc::constexpr_size<Rng>> m_anMap; // might be a bit too big, but it shouldn't appear in the binary either way
				std::size_t m_nSize = 0;
			} result{}; // constexpr requires initialization

			tc::for_each(std::make_index_sequence<tc::constexpr_size<Rng>()>{}, [&]<std::size_t I>(tc::constant<I> idx) TC_CONSTEVAL noexcept {
				static_assert(
					boost::mp11::mp_all_of<
						boost::mp11::mp_list<Rng&, Rng const&, Rng&&, Rng const&&>,
						boost::mp11::mp_bind_front<same_predicate_result, Pred, decltype(idx), Rng>::template fn
					>::value,
					"tc::filter's constexpr size must not depend on value category"
				);
				if constexpr (tc::predicate_result_t<Pred, decltype(tc::at(std::declval<Rng>(), idx))>::value) {
					result.m_anMap[result.m_nSize] = I;
					++result.m_nSize;
				}
			});

			return result;
		};

		template<typename Pred, typename Rng>
		auto constexpr tuple_index_mapping = get_tuple_index_mapping<Pred, Rng>();
	}

	namespace no_adl {
		template<typename Pred, typename Sink>
		struct filter_sink {
			static_assert(tc::decayed<Sink>);
			using guaranteed_break_or_continue = std::conditional_t<
				std::same_as<tc::constant<tc::continue_>, guaranteed_break_or_continue_t<Sink>>,
				tc::constant<tc::continue_>,
				tc::break_or_continue
			>; 
			Pred const& m_pred;
			TC_NO_UNIQUE_ADDRESS Sink m_sink;

			template<typename T> requires tc::predicate<Pred, T> && (!tc::is_constant<tc::predicate_result_t<Pred, T>>) && tc::sinkable<Sink, T>
			TC_DEBUGINLINE constexpr auto operator()(T&& t) const& return_MAYTHROW(
				tc::make<bool>(tc_invoke(m_pred, tc::as_const(t)))
						? tc::yield(m_sink, tc_move_if_owned(t))
						: tc::constant<tc::continue_>()
			)

			template<typename T> requires tc::predicate<Pred, T> && tc::is_constant_true<tc::predicate_result_t<Pred, T>> && tc::sinkable<Sink, T>
			TC_DEBUGINLINE constexpr auto operator()(T&& t) const& return_MAYTHROW(
				(tc_invoke(m_pred, tc::as_const(t)) /* side-effects */, tc::yield(m_sink, tc_move_if_owned(t)))
			)
			template<typename T> requires tc::predicate<Pred, T> && tc::is_constant_false<tc::predicate_result_t<Pred, T>>
			TC_DEBUGINLINE constexpr auto operator()(T&& t) const& return_MAYTHROW(
				(tc_invoke(m_pred, tc::as_const(t)) /* side-effects */, tc::constant<tc::continue_>())
			)
		};

		template< typename Pred, typename Rng, bool HasIterator=tc::range_with_iterators< Rng > >
		struct filter_adaptor;

		template< typename Pred, typename Rng >
		struct [[nodiscard]] filter_adaptor<Pred, Rng, false> : tc::generator_range_adaptor<Rng> {
		protected:
			static_assert(tc::decayed<Pred>);
			TC_NO_UNIQUE_ADDRESS Pred m_pred;

		public:
			constexpr filter_adaptor() = default;
			template< typename RngRef, typename PredRef >
			TC_DEBUGINLINE constexpr filter_adaptor(RngRef&& rng, PredRef&& pred) noexcept
				: filter_adaptor::generator_range_adaptor(aggregate_tag, tc_move_if_owned(rng))
				, m_pred(tc_move_if_owned(pred))
			{}

			template<typename Sink>
			TC_DEBUGINLINE constexpr auto adapted_sink(Sink&& sink, bool /*bReverse*/) const& noexcept {
				return filter_sink<Pred, tc::decay_t<Sink>>{m_pred, tc_move_if_owned(sink)};
			}

		private:
			template<typename T>
			using is_not_statically_skipped = tc::constant<!tc::is_constant_false<tc::predicate_result_t<Pred, T>>>;

		public:
			template<typename Self, std::enable_if_t<tc::reference_derived_from<Self, filter_adaptor>>* = nullptr> // use terse syntax when Xcode supports https://cplusplus.github.io/CWG/issues/2369.html
			friend auto range_output_t_impl(Self&&) TC_UNEVALUATED -> boost::mp11::mp_filter<
				is_not_statically_skipped,
				tc::range_output_t<decltype(std::declval<Self>().base_range())>
			> {}

			static constexpr auto size() noexcept requires filter_detail::filter_is_tuple_range<Pred, Rng> {
				return tc::least_uint_constant<filter_detail::tuple_index_mapping<Pred, Rng>.m_nSize>{};
			}

			template<typename RangeReturn, tc::reference_derived_from<filter_adaptor> Self, auto n> requires filter_detail::filter_is_tuple_range<Pred, Rng>
			friend constexpr decltype(auto) at_impl(std::type_identity<RangeReturn>, Self&& self, tc::constant<n>) noexcept {
				static_assert(0 <= n);
				static auto constexpr mapping = filter_detail::tuple_index_mapping<Pred, Rng>;
				if constexpr (n < mapping.m_nSize) {
					return tc::at<RangeReturn>(
						tc_rewrap_temporary(Self, tc_unwrap_temporary(tc_move_if_owned(self)).base_range()), tc::constant<mapping.m_anMap[n]>()
					);
				} else {
					return RangeReturn::pack_no_element(tc_unwrap_temporary(tc_move_if_owned(self)));
				}
			}
		};
	}
}

template <typename Pred, typename Rng>
struct tc_filter_index_range_adaptor_params : tc_index_range_adaptor_params<
	/*Derived*/tc::no_adl::filter_adaptor<Pred, Rng, true>,
	Rng,
	/*Flags*/tc::index_range_adaptor_flags::inherit_end | tc::index_range_adaptor_flags::inherit_dereference
> {
	using Base = tc::no_adl::filter_adaptor<Pred, Rng, false>;
};

namespace tc {
	namespace no_adl {
		template< typename Pred, typename Rng >
		struct [[nodiscard]] filter_adaptor<Pred, Rng, true>
			: tc::no_adl::index_range_adaptor<tc_filter_index_range_adaptor_params<Pred, Rng>>
		{
		private:
			TC_DEFINE_THIS_TYPE;
			using base_ = typename filter_adaptor::index_range_adaptor;

		public:
			using typename base_::tc_index;
			static consteval bool c_bHasStashingIndex() noexcept {
				return tc::has_stashing_index<std::remove_reference_t<Rng>>::value;
			}
			friend auto prefers_for_each_impl(filter_adaptor const&) TC_UNEVALUATED -> tc::constant<true>;

			constexpr filter_adaptor() = default;
			using base_::base_;

		private:
			constexpr void increment_until_kept(tc_index& idx) const& noexcept(
				noexcept(this->at_end_index(idx)) &&
				noexcept(tc::make<bool>(tc_invoke(this->m_pred, tc::as_const(this->dereference_index(idx))))) &&
				noexcept(tc::increment_index(this->base_range(), idx))
			) {
				// always call operator() const, which is assumed to be thread-safe
				while(!this->at_end_index(idx) && !tc::make<bool>(tc_invoke(this->m_pred, tc::as_const(this->dereference_index(idx))))) {
					tc::increment_index(this->base_range(), idx);
				}
			}

			TC_STATIC_FINAL_MOD(constexpr, begin_index)() const& noexcept(
				noexcept(this->base_begin_index()) &&
				noexcept(increment_until_kept(std::declval<tc_index&>()))
			) -> tc_index {
				tc_index idx=this->base_begin_index();
				increment_until_kept(idx);
				return idx;
			}

			TC_STATIC_FINAL_MOD(constexpr, increment_index)(tc_index& idx) const& noexcept(
				noexcept(tc::increment_index(this->base_range(), idx)) &&
				noexcept(increment_until_kept(idx))
			) -> void {
				tc::increment_index(this->base_range(), idx);
				increment_until_kept(idx);
			}

			TC_STATIC_FINAL_MOD(constexpr, decrement_index)(tc_index& idx) const& noexcept(
				noexcept(tc::decrement_index(this->base_range(), idx)) &&
				noexcept(tc::make<bool>(tc_invoke(this->m_pred, tc::as_const(this->dereference_index(idx)))))
			) -> void
				requires tc::has_decrement_index<Rng>
			{
				do {
					tc::decrement_index(this->base_range(), idx);
					// always call operator() const, which is assumed to be thread-safe
				} while(!tc::make<bool>(tc_invoke(this->m_pred, tc::as_const(this->dereference_index(idx)))));
			}

			TC_STATIC_FINAL_MOD(constexpr, middle_point)( tc_index & idx, tc_index const& idxEnd ) const& noexcept(
				noexcept(tc::middle_point(this->base_range(), idx, idxEnd)) &&
				noexcept(tc::make<bool>(tc_invoke(this->m_pred, tc::as_const(this->dereference_index(idx))))) &&
				noexcept(tc::decrement_index(this->base_range(), idx))
			) -> void
				requires tc::has_middle_point<Rng> && tc::has_decrement_index<Rng>
			{
				tc_index const idxBegin = idx;
				tc::middle_point(this->base_range(), idx, idxEnd);
			
				// always call operator() const, which is assumed to be thread-safe
				while(idxBegin != idx && !tc::make<bool>(tc_invoke(this->m_pred, tc::as_const(this->dereference_index(idx))))) {
					tc::decrement_index(this->base_range(), idx);
				}
			}
		};
	}
	using no_adl::filter_adaptor;

	template<typename Pred, typename Rng, bool HasIterator>
	constexpr auto enable_empty_msvc_workaround<tc::filter_adaptor<Pred, Rng, HasIterator>> = tc::empty_type<Pred> && tc::empty_type<tc::reference_or_value<Rng>>;

	template<typename Pred, typename Rng>
	constexpr auto enable_stable_index_on_move<tc::filter_adaptor<Pred, Rng, true>> = tc::stable_index_on_move<Rng>;

	template<typename Rng, typename Pred = std::identity>
	TC_DEBUGINLINE constexpr auto filter(Rng&& rng, Pred&& pred = Pred())
		return_ctor_noexcept( TC_FWD(tc::filter_adaptor<tc::decay_t<Pred>, Rng>), (tc_move_if_owned(rng),tc_move_if_owned(pred)) )

	template<typename Rng>
	TC_DEBUGINLINE constexpr auto filter(Rng&& rng, tc::constexpr_function<true>) return_decltype_allow_xvalue_noexcept(
		tc_move_if_owned(rng)
	)
}

