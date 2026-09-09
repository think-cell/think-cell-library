// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../range/meta.h"
#include "../range/range_return.h"
#include "../range/subrange.h"
#include "../container/container_traits.h"
#include "../storage_for.h"
#include "restrict_size_decrement.h"

namespace tc {
	namespace no_adl {
		/////////////////////////////////////////////////////
		// range_filter

		template<typename Cont>
		struct range_filter_base {};

		template<typename Cont> requires requires { typename Cont::value_type; }
		struct range_filter_base<Cont> {
			using value_type=typename Cont::value_type;
		};

		template<typename Cont>
		struct range_filter : range_filter_base<Cont>, tc::noncopyable {
			static_assert(tc::decayed<Cont>);
			static_assert(std::permutable<tc::iterator_t<Cont>> TC_IF_CLANG(|| std::same_as<Cont, std::vector<bool>> /* libcxx is lacking a const operator= on the bit reference proxy type*/), "cannot filter this container");
			static_assert(std::random_access_iterator<tc::iterator_t<Cont>>, "there is (probably) a better way of filtering this container");

		private:
			Cont& m_cont;
			tc::iterator_t<Cont> m_itOutput;
#ifdef TC_CHECKS
			tc::iterator_t<Cont> m_itFirstValid;
#endif

		public:
			explicit constexpr range_filter(Cont& cont) noexcept
				: m_cont(cont)
				, m_itOutput(tc::begin(cont))
#ifdef TC_CHECKS
				, m_itFirstValid(tc::begin(cont))
#endif
			{}

			explicit constexpr range_filter(Cont& cont, tc::iterator_t<Cont> itStart) noexcept
				: m_cont(cont)
				, m_itOutput(itStart)
#ifdef TC_CHECKS
				, m_itFirstValid(itStart)
#endif
			{}

			constexpr ~range_filter() {
				tc::take_inplace( m_cont, m_itOutput );
			}

			constexpr void keep(tc::iterator_t<Cont> it) & noexcept {
#ifdef TC_CHECKS
				// Filter without reordering
				_ASSERTE( 0<=std::distance(m_itFirstValid, it) );
				m_itFirstValid=it;
				++m_itFirstValid;
#endif
				if (it != m_itOutput) { // self assignment with r-value-references is not allowed (17.6.4.9)
					*m_itOutput=tc_move_always(*it);
				}
				++m_itOutput;
			}

			///////////////////////////////////
			// range interface for output range
			// no deep constness (analog to subrange)

			constexpr auto begin() const& noexcept {
				return tc::begin(m_cont);
			}

			constexpr auto end() const& noexcept {
				return m_itOutput;
			}

			constexpr void pop_back() & noexcept {
				_ASSERTE( tc::begin(m_cont)!=m_itOutput );
				--m_itOutput;
			}

			template <typename... Ts>
			constexpr auto& emplace_back(Ts&&... ts) & MAYTHROW {
				_ASSERTE( tc::end(m_cont)!=m_itOutput );
				tc::assign_THROW(*m_itOutput, tc_move_if_owned(ts)...); // MAYTHROW
				auto& ref = *m_itOutput;
				++m_itOutput;
				return ref;
			}
		};

		template<typename Cont> requires
			tc::has_efficient_erase<Cont>::value ||
			tc::has_mem_fn_lower_bound<Cont> ||
			tc::has_mem_fn_hash_function<Cont>
		struct range_filter<Cont> : tc::noncopyable {
			static_assert(tc::decayed<Cont>);

		private:
			Cont& m_cont;
			tc::iterator_t<Cont> m_itOutputEnd;

		public:
			explicit constexpr range_filter(Cont& cont) noexcept
				: m_cont(cont)
				, m_itOutputEnd(tc::begin(cont))
			{}

			constexpr range_filter(Cont& cont, tc::iterator_t<Cont> const& itStart) noexcept
				: m_cont(cont)
				, m_itOutputEnd(itStart)
			{}

			constexpr ~range_filter() {
				tc::take_inplace(m_cont, m_itOutputEnd);
			}

			constexpr void keep(tc::iterator_t<Cont> it) & noexcept {
#ifdef TC_CHECKS
				auto const nDistance = std::distance(m_itOutputEnd, it);
				_ASSERTE( 0<=nDistance );
				auto const rsize = restrict_size_decrement(m_cont, nDistance, nDistance);
#endif
				m_itOutputEnd=m_cont.erase(m_itOutputEnd,it);
				++m_itOutputEnd;
			}

			///////////////////////////////////////////
			// range interface for output range
			// no deep constness (analog to subrange)

			constexpr auto begin() const& noexcept {
				return tc::begin(m_cont);
			}

			constexpr auto end() const& noexcept {
				return m_itOutputEnd;
			}

			constexpr void pop_back() & noexcept requires (!tc::has_mem_fn_hash_function<Cont>) {
				_ASSERTE( m_itOutputEnd!=tc::begin(m_cont) );
				auto const rsize = restrict_size_decrement(m_cont);
				--m_itOutputEnd;
				m_itOutputEnd=m_cont.erase(m_itOutputEnd);
			}
		};

		template<tc::has_mem_fn_splice Cont>
		struct range_filter<Cont> : Cont, private tc::noncopyable {
			static_assert(tc::decayed<Cont>);

		private:
			Cont& m_contInput;

		public:
			explicit constexpr range_filter(Cont& cont) noexcept
				: m_contInput(cont)
			{}

			constexpr range_filter(Cont& cont, tc::iterator_t<Cont> const& itStart) noexcept
				: m_contInput(cont)
			{
				this->splice( tc::end(tc::base_cast<Cont>(*this)), m_contInput, tc::begin(m_contInput), itStart );
			}

			constexpr ~range_filter() {
				m_contInput=tc_move_always( tc::base_cast<Cont>(*this) );
			}

			constexpr void keep(tc::iterator_t<Cont> it) & noexcept {
				_ASSERTE( it!=tc::end(m_contInput) );
				this->splice( 
					tc::end(tc::base_cast<Cont>(*this)),
					m_contInput,
					m_contInput.erase( tc::begin(m_contInput), it )
				);
			}
		};
	} // no_adl
	using no_adl::range_filter;

	/////////////////////////////////////////////////////
	// filter_inplace

	template<typename Cont, typename Pred = std::identity>
	constexpr void filter_inplace(Cont & cont, tc::iterator_t<Cont> it, Pred pred = Pred()) noexcept(noexcept(tc_invoke(pred, *it))) {
		static_assert(!std::is_const<Cont>::value);
		for (auto const itEnd = tc::end(cont); it != itEnd; ++it) {
			if (!tc::make<bool>(tc_invoke(pred, *it))) {
				tc::range_filter< tc::decay_t<Cont> > rngfilter(cont, it);
				++it;
				while (it != itEnd) {
					// taking further action to destruct *it when returning false is legitimate use case, so do do not enforce const
					if (tc_invoke(pred, *it)) {
						rngfilter.keep(it++); // may invalidate it, so move away first
					} else {
						++it;
					}
				}
				break;
			}
		}
	}

	template<typename Cont, typename Pred = std::identity>
	constexpr void filter_inplace(Cont& cont, Pred&& pred = Pred()) return_MAYTHROW(
		tc::filter_inplace(cont, tc::begin(cont), tc_move_if_owned(pred))
	)

	/////////////////////////////////////////////////////
	// may_remove_current
	// This function is used together with tc::for_each when the loop body may remove (i.e. physically erase from the range that is being iterated over) the current element.
	// It eagerly increments the iterator to the next element before entering the loop body to ensure that increment is not called on a dangling iterator, but it does not work if `!tc::stable_next_iterator_on_erase`.
	template<typename Rng>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto may_remove_current(Rng&& rng) noexcept {
		static_assert(tc::stable_next_iterator_on_erase<Rng>);
		return tc::generator_range_output<std::add_rvalue_reference_t<decltype(*tc::as_lvalue(tc::begin(rng)))>>([m_rng = tc::make_reference_or_value(tc_move_if_owned(rng))](auto func) {
			// We used to use an explicit return type, but then clang crashes.
			using boc_t = tc::common_type_t<decltype(tc::yield(func, *tc::as_lvalue(tc::begin(rng)))), tc::constant<tc::continue_>>;

			auto it = tc::begin(*m_rng);
			auto const itEnd = tc::end(*m_rng);
			while (it != itEnd) {
				auto const rsize = restrict_size_decrement(*m_rng, 0, 1);
				auto const boc = tc::yield(func, *it++);
				if constexpr (std::same_as<decltype(boc), tc::constant<tc::break_> const>) {
					return tc::make<boc_t>(boc);
				} else if constexpr (std::same_as<decltype(boc), tc::break_or_continue const>) {
					if (boc == tc::break_) return tc::make<boc_t>(boc);
				}
			}
			return tc::make<boc_t>(tc::constant<tc::continue_>());
		});
	}
}
