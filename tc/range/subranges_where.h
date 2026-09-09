// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "unique_range_adaptor.h"
#include "range_return.h"

namespace tc {
	namespace no_adl {
		template<typename Derived, typename Rng, typename Pred>
		struct subranges_where_base_impl : tc::subrange_range_adaptor<Derived, Rng>
		{
		private:
			TC_DEFINE_THIS_TYPE;

		protected:
			static_assert(tc::decayed<Pred>);
			TC_NO_UNIQUE_ADDRESS Pred m_pred;

		public:
			using typename this_type::subrange_range_adaptor::tc_index;

			template<typename RngRef, typename PredRef>
			constexpr subranges_where_base_impl(RngRef&& rng, PredRef&& pred) noexcept
				: this_type::subrange_range_adaptor(tc::aggregate_tag, tc_move_if_owned(rng))
				, m_pred(tc_move_if_owned(pred))
			{}

		private:
			TC_STATIC_OVERRIDE_MOD(constexpr, begin_index)() const& noexcept -> tc_index {
				return find_next(this->base_begin_index());
			}

		protected:
			TC_STATIC_VIRTUAL(find_next)

			constexpr void internal_increment_index(tc_index& idx) const& noexcept {
				// assume m_pred already evaluated to false for idx.m_idxEnd
				tc::increment_index(this->base_range(), idx.m_idxEnd);
				idx = find_next(tc_move_always(idx).m_idxEnd);
			}
		};
		
		template<typename Rng, typename Pred>
		struct subranges_where_impl : subranges_where_base_impl<
			subranges_where_impl<Rng, Pred>,
			Rng,
			Pred
		> {
		private:
			TC_DEFINE_THIS_TYPE;
			using base = typename this_type::subranges_where_base_impl;
			
		public:
			using base::base;
			using typename base::tc_index;

		private:
			TC_STATIC_FINAL_MOD(constexpr, increment_index)(tc_index& idx) const& noexcept -> void {
				if (tc::at_end_index(this->base_range(), idx.m_idxEnd)) {
					_ASSERT( idx.m_idxBegin != idx.m_idxEnd );
					idx.m_idxBegin = idx.m_idxEnd;
				} else {
					this->internal_increment_index(idx);
				}
			}
			
			TC_STATIC_FINAL_MOD(constexpr, find_next)(tc::index_t<std::remove_reference_t<Rng>> baseidx) const& noexcept -> tc_index {
				for (;;) {
					if (tc::at_end_index(this->base_range(), baseidx)) return {baseidx, baseidx};
					if (tc::make<bool>(tc_invoke(this->m_pred, tc::as_const(tc::dereference_index(this->base_range(), baseidx))))) break;
					tc::increment_index(this->base_range(), baseidx);
				}
				
				auto baseidxStart = baseidx;
				do {
					tc::increment_index(this->base_range(), baseidx);
				} while (!tc::at_end_index(this->base_range(), baseidx) && tc::make<bool>(tc_invoke(this->m_pred, tc::as_const(tc::dereference_index(this->base_range(), baseidx)))));
				return {tc_move(baseidxStart), tc_move(baseidx)};
			}
		};
	}

	template<typename Rng, typename Pred>
	constexpr auto enable_stable_index_on_move<no_adl::subranges_where_impl<Rng, Pred>> = tc::stable_index_on_move<Rng>;

	template<typename Rng, typename Pred>
	constexpr auto subranges_where(Rng&& rng, Pred&& pred) return_decltype_noexcept(
		no_adl::subranges_where_impl<Rng, tc::decay_t<Pred>>(tc_move_if_owned(rng), tc_move_if_owned(pred))
	)

	template<typename RngT, typename RngTWithout>
	constexpr auto subranges_without(RngT&& rngt, RngTWithout&& rngtWithout) noexcept {
		return subranges_where(
			tc_move_if_owned(rngt),
			[rngtWithout = tc::reference_or_value<RngTWithout>(tc::aggregate_tag, tc_move_if_owned(rngtWithout))](auto const& t) noexcept {
				return !tc::find_first<tc::return_bool>(*rngtWithout, t);
			}
		);
	};

	namespace no_adl {
		template<typename Rng, typename Pred>
		struct split_terminated_adaptor : subranges_where_base_impl<
			split_terminated_adaptor<Rng, Pred>,
			Rng,
			Pred
		> {
		private:
			TC_DEFINE_THIS_TYPE;
			using base = typename this_type::subranges_where_base_impl;
			
		public:
			using base::base;
			using typename base::tc_index;

		private:
			TC_STATIC_FINAL_MOD(constexpr, increment_index)(tc_index& idx) const& noexcept -> void {
				_ASSERT(!tc::at_end_index(this->base_range(), idx.m_idxEnd)); // Assume base_range() always ends with a separator or is empty
				this->internal_increment_index(idx);
			}
			
			TC_STATIC_FINAL_MOD(constexpr, find_next)(tc::index_t<std::remove_reference_t<Rng>> baseidx) const& noexcept -> tc_index {
				auto baseidxStart = baseidx;
				if(!tc::at_end_index(this->base_range(), baseidx)) {
					for(;;) {
						if(tc::make<bool>(tc_invoke(this->m_pred, tc::as_const(tc::dereference_index(this->base_range(), baseidx))))) break;
						tc::increment_index(this->base_range(), baseidx);
						_ASSERT(!tc::at_end_index(this->base_range(), baseidx)); // Assume base_range() always ends with a separator or is empty
					}
				}
				return {tc_move(baseidxStart), tc_move(baseidx)};
			}
		};
	}

	template<typename Rng, typename Pred>
	constexpr auto enable_stable_index_on_move<no_adl::split_terminated_adaptor<Rng, Pred>> = tc::stable_index_on_move<Rng>;

	// Pre: rng must be empty or end with with element satisfying pred.
	// Post: All elements in returned range of subranges satisfy !pred.
	template<typename Rng, typename Pred>
	constexpr auto split_terminated_where(Rng&& rng, Pred&& pred) return_decltype_noexcept(
		no_adl::split_terminated_adaptor<Rng, tc::decay_t<Pred>>(tc_move_if_owned(rng), tc_move_if_owned(pred))
	)
	
	template<typename RngT, typename T>
	constexpr auto split_terminated(RngT&& rngt, T&& separator) noexcept {
		return tc::split_terminated_where(
			tc_move_if_owned(rngt),
			[separator = tc::reference_or_value<T>(tc::aggregate_tag, tc_move_if_owned(separator))](auto const& t) noexcept {
				return tc::equal_to(*separator, t);
			}
		);
	}
	
	namespace no_adl {
		template<typename Rng, typename Pred>
		struct split_adaptor
			: tc::range_iterator_from_index<
				split_adaptor<Rng, Pred>,
				std::optional<subrange_range_adaptor_detail::no_adl::subrange_range_index<tc::index_t<std::remove_reference_t<Rng>>>>
			>
			, protected tc::range_adaptor_base_range<Rng>
		{
		private:
			TC_DEFINE_THIS_TYPE;
			using base = tc::range_adaptor_base_range<Rng>;

			TC_NO_UNIQUE_ADDRESS Pred m_pred;

		public:
			using typename this_type::range_iterator_from_index::tc_index;
			static consteval bool c_bHasStashingIndex() noexcept { return false; }
			friend auto prefers_for_each_impl(split_adaptor const&) TC_UNEVALUATED -> tc::constant<true>;

			template<typename RngRef, typename PredRef>
			constexpr split_adaptor(RngRef&& rng, PredRef&& pred) noexcept
				: base(tc::aggregate_tag, tc_move_if_owned(rng))
				, m_pred(tc_move_if_owned(pred))
			{}

			template<tc::reference_derived_from<split_adaptor> Self, typename Sink> requires
				requires { tc::yield(std::declval<Sink&>(), std::declval<tc::slice_t<decltype(std::declval<Self&>().base_range())>>()); } // trailing return type doesn't compile with gcc14
			friend constexpr auto for_each_impl(Self&& self, Sink&& sink) MAYTHROW {
				// not tc::for_each_subrange_terminated_where - subtle difference at the end of a string - last segment is span<char> whereas for_each_subrange_terminated_where gives char*
				auto idx = tc::begin_index(self.base_range());
				auto idxBeginSegment = idx;
				while (!tc::at_end_index(self.base_range(), idx)) {
					if (self.m_pred(tc::as_const(tc::dereference_index(self.base_range(), idx)))) {
						tc_return_if_break(tc::yield(sink, tc::slice(self.base_range(), idxBeginSegment, idx)))
						tc::increment_index(self.base_range(), idx);
						idxBeginSegment = tc_move(idx);
					} else {
						tc::increment_index(self.base_range(), idx);
					}
				}
				return tc::yield(sink, tc::slice(self.base_range(), idxBeginSegment, idx));
			}

		private:
			TC_STATIC_FINAL_MOD(constexpr, begin_index)() const& noexcept -> tc_index {
				auto const idxBegin = tc::begin_index(this->base_range());
				return {{idxBegin, find_next(idxBegin)}};
			}

			TC_STATIC_FINAL_MOD(constexpr, end_index)() const& noexcept -> tc_index {
				return std::nullopt;
			}

			TC_STATIC_FINAL_MOD(constexpr, at_end_index)(tc_index const& idx) const& noexcept -> bool {
				return !idx;
			}

			TC_STATIC_FINAL_MOD_FORWARD(constexpr, dereference_index)(TC_EXPLICIT_THIS auto&& self, auto&& idx) noexcept -> decltype(auto) {
				_ASSERTE(idx);
				return tc::slice(tc_move_if_owned(self).base_range(), (*tc_move_if_owned(idx)).m_idxBegin, (*tc_move_if_owned(idx)).m_idxEnd);
			}

			auto constexpr find_next(tc::index_t<std::remove_reference_t<Rng>> idx) const& noexcept {
				while(!tc::at_end_index(this->base_range(), idx) && !tc_invoke(m_pred, tc::as_const(tc::dereference_index(this->base_range(), idx))))
					tc::increment_index(this->base_range(), idx);
				return idx;
			}
			
			TC_STATIC_FINAL_MOD(constexpr, increment_index)(tc_index& idx) const& noexcept -> void {
				if(tc::at_end_index(this->base_range(), VERIFY(idx)->m_idxEnd)) {
					idx = std::nullopt;
				} else {
					idx->m_idxBegin = idx->m_idxEnd;
					tc::increment_index(this->base_range(), idx->m_idxBegin);
					idx->m_idxEnd = find_next(idx->m_idxBegin);
				}
			}
		};
	}

	template<typename Rng, typename Pred>
	constexpr auto enable_stable_index_on_move<no_adl::split_adaptor<Rng, Pred>> = tc::stable_index_on_move<Rng>;

	template<typename Rng, typename Pred>
	constexpr auto split_where(Rng&& rng, Pred&& pred) return_decltype_noexcept(
		no_adl::split_adaptor<Rng, tc::decay_t<Pred>>(tc_move_if_owned(rng), tc_move_if_owned(pred))
	)

	template<typename RngT, typename T>
	constexpr auto split(RngT&& rngt, T&& separator) noexcept {
		return tc::split_where(
			tc_move_if_owned(rngt),
			[separator = tc::reference_or_value<T>(tc::aggregate_tag, tc_move_if_owned(separator))](auto const& t) noexcept {
				return tc::equal_to(*separator, t);
			}
		);
	}

	template<typename Rng, typename Pred, typename FuncTerminated, typename FuncUnterminated>
	constexpr auto for_each_subrange_terminated_where(Rng&& rng, Pred pred, FuncTerminated funcTerminated, FuncUnterminated&& funcUnterminated) MAYTHROW {
		auto itBegin = tc::begin(rng);
		while (auto orng = tc::find_first_if<tc::return_take_before_or_none>(tc::drop(rng, itBegin), pred)) {
			tc_return_if_break(tc::continue_if_not_break(funcTerminated, *orng))
			itBegin = tc::next(tc::end(*orng));
		}
		return tc::continue_if_not_break(tc_move_if_owned(funcUnterminated), tc::drop(rng,itBegin));
	}

	namespace no_adl {
		template<typename Rng, bool c_bTruncate>
		struct [[nodiscard]] chunk_impl : partition_range_adaptor<chunk_impl<Rng, c_bTruncate>, Rng>
		{
		private:
			TC_DEFINE_THIS_TYPE;
			using base_ = typename chunk_impl::partition_range_adaptor;

			tc::distance_to_index_t<Rng> m_nPartitionSize;

		public:
			using typename base_::tc_index;

			template<typename RhsRng>
			constexpr chunk_impl(RhsRng&& rng, auto const nPartitionSize) noexcept
				: this_type::partition_range_adaptor(tc::aggregate_tag, tc_move_if_owned(rng))
				, tc_member_init(m_nPartitionSize, nPartitionSize)
			{
				_ASSERT(0 < m_nPartitionSize);
			}

		private:
			TC_STATIC_FINAL_MOD(constexpr, FindPartitionEnd)(tc::index_t<std::remove_reference_t<Rng>>& idx) const& noexcept -> void {
				if constexpr (tc::has_advance_index<std::remove_reference_t<Rng>>) {
					if constexpr (c_bTruncate) {
						auto idxEnd = this->base_end_index();
						if (tc::distance_to_index(this->base_range(), idx, idxEnd) <= m_nPartitionSize) {
							idx = idxEnd;
							return;
						}
					}
					tc::advance_index(this->base_range(), idx, m_nPartitionSize);
				} else {
					auto it = tc::make_iterator(this->base_range(), idx);
					[[maybe_unused]] auto const nAdvanced = tc::advance_forward_bounded(it, m_nPartitionSize, tc::end(this->base_range()));
					if constexpr (!c_bTruncate) {
						_ASSERTEQUAL(nAdvanced, m_nPartitionSize);
					}
					idx = tc::iterator_to_index<Rng>(it);
				}
			}

			TC_STATIC_FINAL_MOD(constexpr, decrement_index)(tc_index& idx) const& noexcept -> void
				requires (!c_bTruncate) && tc::has_advance_index<std::remove_reference_t<Rng>>
			{
				idx.m_idxEnd = idx.m_idxBegin;
				tc::advance_index(this->base_range(), idx.m_idxBegin, -m_nPartitionSize);
			}

			TC_STATIC_FINAL_MOD(constexpr, advance_index)(tc_index& idx, tc::distance_to_index_t<Rng> const d) const& noexcept -> void
				requires (!c_bTruncate) && tc::has_advance_index<std::remove_reference_t<Rng>>
			{
				tc::advance_index(this->base_range(), idx.m_idxBegin, d*m_nPartitionSize);
				idx.m_idxEnd = idx.m_idxBegin;
				if(!tc::at_end_index(this->base_range(), idx.m_idxBegin)) {
					tc::advance_index(this->base_range(), idx.m_idxEnd, m_nPartitionSize);
				}
			}

			TC_STATIC_FINAL_MOD(constexpr, distance_to_index)(tc_index const& idxLhs, tc_index const& idxRhs) const& noexcept -> tc::distance_to_index_t<Rng>
				requires (!c_bTruncate) && tc::has_distance_to_index<std::remove_reference_t<Rng>>
			{
				auto const nBaseDistance = tc::distance_to_index(this->base_range(), idxLhs.m_idxBegin, idxRhs.m_idxBegin);
				_ASSERTDEBUGEQUAL(nBaseDistance % m_nPartitionSize, 0);
				return nBaseDistance / m_nPartitionSize;
			}
		};
	}

	template<typename Rng, bool c_bTruncate>
	constexpr auto enable_stable_index_on_move<no_adl::chunk_impl<Rng, c_bTruncate>> = tc::stable_index_on_move<Rng>;

	template<typename Rng>
	[[nodiscard]] constexpr auto chunk_no_truncate(Rng&& rng, auto const nPartitionSize) noexcept {
		return no_adl::chunk_impl<Rng, /*c_bTruncate*/false>(tc_move_if_owned(rng), nPartitionSize);
	}

	template<typename Rng>
	[[nodiscard]] constexpr auto chunk_truncate(Rng&& rng, auto const nPartitionSize) noexcept {
		return no_adl::chunk_impl<Rng, /*c_bTruncate*/true>(tc_move_if_owned(rng), nPartitionSize);
	}
}
