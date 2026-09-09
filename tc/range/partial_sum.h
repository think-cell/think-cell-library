// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../algorithm/for_each.h"
#include "../base/modified.h"
#include "range_adaptor.h"

namespace tc {
	/////////////////////////////////////////////////////
	// partial_sum
	namespace no_adl {
		template<typename Sink, typename Accu, typename AccuOp>
		struct partial_sum_sink { // MSVC workaround: not a lambda for shorter symbol names. clang workaround: not a lambda to avoid ICE.
			Sink const& m_sink;
			Accu& m_accu;
			AccuOp const& m_accuop;

			constexpr auto operator()(auto&& arg) const& MAYTHROW {
				tc_invoke(m_accuop, m_accu, tc_move_if_owned(arg));
				return tc::yield(m_sink, tc::as_const(m_accu));
			}
		};

		template<bool c_bIncludeInit>
		struct fn_partial_sum_size {
			constexpr auto operator()(auto n) const& noexcept {
				if constexpr (c_bIncludeInit) ++n;
				return n;
			}
		};

		template<typename Rng, typename T, typename AccuOp, bool c_bIncludeInit, bool HasIterator = tc::range_with_iterators<Rng>>
		struct partial_sum_adaptor;

		template <typename Rng, typename T, typename AccuOp, bool c_bIncludeInit>
		struct [[nodiscard]] partial_sum_adaptor<Rng, T, AccuOp, c_bIncludeInit, false> : protected tc::range_adaptor_base_range<Rng> {
		protected:
			tc::reference_or_value<T> m_init;
			tc::decay_t<AccuOp> m_accuop;
		public:
			friend auto range_output_t_impl(partial_sum_adaptor const&) TC_UNEVALUATED -> boost::mp11::mp_list<tc::decay_t<T> const&>;

			template <typename RngRef, typename TRef, typename AccuOpRef>
			TC_DEBUGINLINE constexpr partial_sum_adaptor(RngRef&& rng, TRef&& init, AccuOpRef&& accuop) noexcept
				: tc::range_adaptor_base_range<Rng>(aggregate_tag, tc_move_if_owned(rng))
				, m_init(aggregate_tag, tc_move_if_owned(init))
				, m_accuop(tc_move_if_owned(accuop))
			{}

			template <typename Sink>
			constexpr auto operator()(Sink sink) const& MAYTHROW {
				tc::decay_t<T> accu = *m_init;
				tc_return_break_or_continue(
					(tc_conditional_prvalue_as_val(
						c_bIncludeInit,
						tc::yield(sink, tc::as_const(accu)),
						tc::constant<tc::continue_>()
					))
					(tc::for_each(this->base_range(), no_adl::partial_sum_sink<decltype(sink), decltype(accu), decltype(m_accuop)>{sink, accu, m_accuop}))
				);
			}

			constexpr auto size() const& return_specifier_MAYTHROW(
				requires tc::has_size<Rng>,
				tc::compute_range_adaptor_size<no_adl::fn_partial_sum_size<c_bIncludeInit>{}>(this->base_range())
			)
		};

		namespace partial_sum_detail::no_adl {
			template <typename IndexBase, typename T, bool c_bIncludeInit>
			struct partial_sum_index final {
				using tc_index_base = IndexBase;
				tc::decay_t<T> m_accu;
				std::conditional_t<
					c_bIncludeInit,
					std::optional<IndexBase>,
					IndexBase
				> m_idx;

				friend constexpr bool operator==(partial_sum_index const& lhs, partial_sum_index const& rhs) noexcept {
					return lhs.m_idx == rhs.m_idx;
				}

				constexpr tc_index_base const& base_index() const& noexcept {
					if constexpr(c_bIncludeInit) {
						return *m_idx;
					} else {
						return m_idx;
					}
				}
			};
		}

		template <typename Rng, typename T, typename AccuOp, bool c_bIncludeInit>
		struct [[nodiscard]] partial_sum_adaptor<Rng, T, AccuOp, c_bIncludeInit, true>
			: partial_sum_adaptor<Rng, T, AccuOp, c_bIncludeInit, false>
			, tc::range_iterator_from_index<
				partial_sum_adaptor<Rng, T, AccuOp, c_bIncludeInit, true>,
				typename partial_sum_detail::no_adl::partial_sum_index<tc::index_t<std::remove_reference_t<Rng>>, T, c_bIncludeInit>
			>
		{
		private:
			TC_DEFINE_THIS_TYPE;
		public:
			static consteval bool c_bHasStashingIndex() noexcept { return true; }

			using typename this_type::range_iterator_from_index::tc_index;
			using partial_sum_adaptor<Rng, T, AccuOp, c_bIncludeInit, false>::partial_sum_adaptor;

		private:

			constexpr void impl_call_accuop(tc_index& idx) const& return_MAYTHROW(
				this->at_end_index(idx) ? void() : void(this->m_accuop(idx.m_accu, tc::dereference_index(this->base_range(), idx.base_index())))
			)

			TC_STATIC_FINAL_MOD(constexpr, begin_index)() const& noexcept(
				noexcept(tc_index(*this->m_init, this->base_begin_index())) &&
				noexcept(impl_call_accuop(std::declval<tc_index&>()))
			) requires (!c_bIncludeInit) {
				tc_index idx(*this->m_init, this->base_begin_index());
				impl_call_accuop(idx);
				return idx;
			}

			TC_STATIC_FINAL_MOD(constexpr, begin_index)() const& return_specifier_MAYTHROW(
				requires c_bIncludeInit,
				tc_index(*this->m_init, {})
			)

			TC_STATIC_FINAL_MOD(constexpr, at_end_index)(tc_index const& idx) const& return_specifier_MAYTHROW(
				requires (!c_bIncludeInit),
				tc::at_end_index(this->base_range(), idx.m_idx)
			)

			TC_STATIC_FINAL_MOD(constexpr, at_end_index)(tc_index const& idx) const& return_specifier_MAYTHROW(
				requires c_bIncludeInit,
				idx.m_idx && tc::at_end_index(this->base_range(), *idx.m_idx)
			)

			TC_STATIC_FINAL_MOD(constexpr, increment_index)(tc_index& idx) const& noexcept(
				noexcept(tc::increment_index(this->base_range(), idx.m_idx)) &&
				noexcept(impl_call_accuop(idx))
			) requires (!c_bIncludeInit) {
				tc::increment_index(this->base_range(), idx.m_idx);
				impl_call_accuop(idx);
			}

			TC_STATIC_FINAL_MOD(constexpr, increment_index)(tc_index& idx) const& noexcept(
				noexcept(tc::increment_index(this->base_range(), *idx.m_idx)) &&
				noexcept(this->base_begin_index()) &&
				noexcept(impl_call_accuop(idx))
			) requires c_bIncludeInit {
				if(idx.m_idx) {
					tc::increment_index(this->base_range(), *idx.m_idx);
				} else {
					idx.m_idx = this->base_begin_index();
				}
				impl_call_accuop(idx);
			}

			TC_STATIC_FINAL_MOD(static constexpr, dereference_index)(auto&& idx) return_specifier_MAYTHROW(
				-> decltype(auto),
				tc::as_const(tc_move_if_owned(idx).m_accu)
			)
		};
	}
	using no_adl::partial_sum_adaptor;

	template <typename Rng, typename T, typename AccuOp = tc::fn_assign_plus>
	TC_DEBUGINLINE constexpr auto partial_sum_excluding_init(Rng&& rng, T&& init, AccuOp&& accuop = AccuOp()) noexcept {
		return partial_sum_adaptor<Rng, T, AccuOp, /*c_bIncludeInit*/false>(tc_move_if_owned(rng), tc_move_if_owned(init), tc_move_if_owned(accuop));
	}

	template <typename Rng, typename T, typename AccuOp = tc::fn_assign_plus>
	TC_DEBUGINLINE constexpr auto partial_sum_including_init(Rng&& rng, T&& init, AccuOp&& accuop = AccuOp()) noexcept {
		return partial_sum_adaptor<Rng, T, AccuOp, /*c_bIncludeInit*/true>(tc_move_if_owned(rng), tc_move_if_owned(init), tc_move_if_owned(accuop));
	}
}
