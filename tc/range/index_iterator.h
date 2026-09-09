// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once
#include "../base/assert_defs.h"
#include "index_range.h"
#include "iterator_facade.h"
#include "../optional.h"

namespace tc {
	namespace nullable_iterator_adl {
		template<typename It>
		struct nullable_iterator_element;
		template<typename It>
		struct nullable_iterator_border;
	}
	using nullable_iterator_adl::nullable_iterator_element, nullable_iterator_adl::nullable_iterator_border;

	template<tc::decayed It> requires (!tc::instance<It, tc::nullable_iterator_border>)
	using element_t = std::conditional_t<tc::makeable_from<bool, It>, It, tc::nullable_iterator_element<It>>;
	template<tc::decayed It> requires (!tc::instance<It, tc::nullable_iterator_element>)
	using border_t = std::conditional_t<tc::makeable_from<bool, It>, It, tc::nullable_iterator_border<It>>;

	namespace nullable_iterator_adl {
		template<typename Derived, typename It>
		struct nullable_iterator_base : tc::iterator_facade<Derived, It> {
			static_assert(tc::decayed<It>);

		private:
			TC_DEBUGINLINE constexpr Derived& derived() noexcept {return tc::derived_cast<Derived>(*this);}
		public:
			using difference_type = std::iter_difference_t<It>;

			TC_DEBUGINLINE constexpr nullable_iterator_base() noexcept(std::is_nothrow_default_constructible<It>::value) : m_bValid(false) {}

			// no implicit conversion from It; we must ensure that It has the semantics of element rather than border before allowing the construction
			TC_DEBUGINLINE constexpr explicit nullable_iterator_base(It const& it) noexcept(std::is_nothrow_copy_constructible<It>::value) : nullable_iterator_base::iterator_facade(tc::aggregate_tag, it), m_bValid(true) {}
			TC_DEBUGINLINE constexpr explicit nullable_iterator_base(It && it) noexcept(std::is_nothrow_move_constructible<It>::value) : nullable_iterator_base::iterator_facade(tc::aggregate_tag, tc_move(it)), m_bValid(true) {}

			TC_DEBUGINLINE constexpr Derived& operator=(It const& it) & noexcept(std::is_nothrow_copy_assignable<It>::value) {
				It::operator=(it);
				m_bValid = true;
				return derived();
			}
			TC_DEBUGINLINE constexpr Derived& operator=(It && it) & noexcept(std::is_nothrow_move_assignable<It>::value) {
				It::operator=(tc_move(it));
				m_bValid = true;
				return derived();
			}

			TC_DEBUGINLINE constexpr explicit operator bool() const& noexcept {
				return m_bValid;
			}

			constexpr decltype(auto) operator*() const& noexcept(tc::nothrow_dereferenceable<It const&>) {
				_ASSERT(m_bValid);
				return *tc::base_cast<It>(*this);
			}
			constexpr decltype(auto) operator*() const&& noexcept(tc::nothrow_dereferenceable<It const>) {
				_ASSERT(m_bValid);
				return *tc::base_cast<It>(tc_move_always_even_const(*this));
			}
			constexpr decltype(auto) operator*() && noexcept(tc::nothrow_dereferenceable<It>) {
				_ASSERT(m_bValid);
				return *tc::base_cast<It>(tc_move_always(*this));
			}

			constexpr auto to_address() const& return_specifier_MAYTHROW(
				requires std::contiguous_iterator<It>,
				std::to_address(tc::base_cast<It>(*this))
			)

			constexpr void advance(tc::constant<1>) & noexcept(tc::nothrow_incrementable<It&>) {
				_ASSERT(m_bValid);
				++tc::base_cast<It>(*this);
			}
			constexpr void advance(tc::constant<-1>) & noexcept(noexcept(--std::declval<It&>())) requires requires(It& it) { --it; } {
				_ASSERT(m_bValid);
				--tc::base_cast<It>(*this);
			}
			constexpr void advance(std::iter_difference_t<It> const n) & noexcept(noexcept(std::declval<It&>() += n)) requires requires(It& it) { it += n; } {
				_ASSERT(m_bValid);
				tc::base_cast<It>(*this) += n;
			}

			constexpr std::iter_difference_t<It> distance_to(Derived const& other) code_return_requires_MAYTHROW(
				_ASSERTE(m_bValid && other.m_bValid),
				tc::base_cast<It>(other) - tc::base_cast<It>(*this)
			)

			TC_DEBUGINLINE friend constexpr bool operator==(Derived const& lhs, Derived const& rhs) return_MAYTHROW(
				tc::base_cast<It>(lhs) == tc::base_cast<It>(rhs)
			)

		protected:
			bool m_bValid;
		};

		template<typename It>
		struct nullable_iterator_element final : nullable_iterator_base<nullable_iterator_element<It>, It> {
			using base_ = nullable_iterator_base<nullable_iterator_element, It>;
			using base_::base_;
			using base_::operator=;

			constexpr auto element_base() const& noexcept requires requires(It const& it) { it.element_base(); } {
				using ItBase = element_t<tc::decay_t<decltype(tc::base_cast<It>(*this).element_base())>>;
				return this->m_bValid ? ItBase{ tc::base_cast<It>(*this).element_base() } : ItBase{};
			}
		};

		template<typename It>
		struct nullable_iterator_border final : nullable_iterator_base<nullable_iterator_border<It>, It> {
			using base_ = nullable_iterator_base<nullable_iterator_border, It>;
			using base_::base_;
			using base_::operator=;

			constexpr auto border_base() const& noexcept requires requires(It const& it) { it.border_base(); } {
				using ItBase = border_t<tc::decay_t<decltype(tc::base_cast<It>(*this).border_base())>>;
				return this->m_bValid ? ItBase{ tc::base_cast<It>(*this).border_base() } : ItBase{};
			}
		};
	}
	template <typename It>
	constexpr auto enable_slicing<nullable_iterator_adl::nullable_iterator_element<It>, It> = true;
	template <typename It>
	constexpr auto enable_slicing<nullable_iterator_adl::nullable_iterator_border<It>, It> = true;
	
	template<typename It>
	TC_DEBUGINLINE constexpr auto make_element(It&& it) noexcept {
		return element_t<tc::decay_t<It>>(tc_move_if_owned(it));
	}

	template<typename It>
	TC_DEBUGINLINE constexpr decltype(auto) border_before(It&& element) noexcept {
		static_assert(!tc::instance<tc::decay_t<It>, tc::nullable_iterator_adl::nullable_iterator_border>, "Iterator is already a border");
		if constexpr (tc::instance<tc::decay_t<It>, tc::nullable_iterator_adl::nullable_iterator_element>) {
			return tc::border_t<tc::mp_only<typename tc::is_instance<tc::decay_t<It>, tc::nullable_iterator_adl::nullable_iterator_element>::arguments>>(
				tc_move_if_owned(element)
			);
		} else {
			return tc::as_const(tc_move_if_owned(element));
		}
	}
	template<typename It>
	TC_DEBUGINLINE constexpr decltype(auto) border_after(It&& element) noexcept(tc::nothrow_incrementable<tc::decay_t<It>&>) {
		return tc::next(tc::border_before(tc_move_if_owned(element)));
	}

	template<typename It>
	TC_DEBUGINLINE constexpr decltype(auto) element_after(It&& border) noexcept {
		static_assert(!tc::instance<tc::decay_t<It>, tc::nullable_iterator_adl::nullable_iterator_element>, "Iterator is already an element");
		if constexpr (tc::instance<tc::decay_t<It>, tc::nullable_iterator_adl::nullable_iterator_border>) {
			return tc::element_t<tc::mp_only<typename tc::is_instance<tc::decay_t<It>, tc::nullable_iterator_adl::nullable_iterator_border>::arguments>>(
				tc_move_if_owned(border)
			);
		} else {
			return tc::as_const(tc_move_if_owned(border));
		}
	}

	template<typename It>
	TC_DEBUGINLINE constexpr decltype(auto) element_before(It&& border) noexcept(noexcept(--std::declval<tc::decay_t<It>&>())) {
		return tc::prev(tc::element_after(tc_move_if_owned(border)));
	}
}

namespace tc {
	TC_DEFINE_TAG_TYPE(begin_index_tag)
	TC_DEFINE_TAG_TYPE(end_index_tag)

	// Regarding constness:
	// const_iterators point to const ranges; non-const iterators point to non-const ranges.
	// The index type, iterator category, and difference_type must be the same regardless of whether the range is const.
	// The reference type, and pointer type may be different.
	// The value_type should be the same.
	// Other than dereference_index, base_range and creating subranges, all range functions are called on const references.
	namespace index_iterator_adl {
		template<typename IndexRange, bool bConst>
		struct index_iterator : tc::iterator_facade<index_iterator<IndexRange, bConst>> {
			static_assert(tc::decayed<IndexRange>);

			static consteval bool c_bHasStashingElement() noexcept {
				return IndexRange::c_bHasStashingIndex();
			}

		private:
			friend struct index_iterator<IndexRange,!bConst>;

			std::conditional_t<
				tc::empty_type<IndexRange>,
				tc::optional<IndexRange>,
				tc::ptr<tc::conditional_const_t<IndexRange, bConst>>
			> m_oidxrng;

		public: // TODO private
			using tc_index = index_t<IndexRange>;
			tc_index m_idx;

		public:
			constexpr index_iterator() noexcept
				: m_oidxrng()
				, m_idx()
			{}

			template<bool bConstOther> requires bConst || (!bConstOther)
			constexpr index_iterator(index_iterator<IndexRange,bConstOther> const& other) noexcept
				: m_oidxrng(other.m_oidxrng)
				, m_idx(other.m_idx)
			{}

			constexpr index_iterator(conditional_const_t<IndexRange, bConst>& idxrng, tc_index idx) noexcept
				: m_oidxrng(std::in_place, idxrng)
				, m_idx(tc_move(idx))
			{}

			constexpr index_iterator(conditional_const_t<IndexRange, bConst>& idxrng, begin_index_tag_t) noexcept(noexcept(tc::begin_index(idxrng)))
				: m_oidxrng(std::in_place, idxrng)
				, m_idx(tc::begin_index(idxrng))
			{}

			constexpr index_iterator(conditional_const_t<IndexRange, bConst>& idxrng, end_index_tag_t) noexcept(noexcept(tc::end_index(idxrng)))
				: m_oidxrng(std::in_place, idxrng)
				, m_idx(tc::end_index(idxrng))
			{}

			constexpr decltype(auto) get_range() const& noexcept {
				return *m_oidxrng;
			}
			constexpr tc_index const& get_index() const& noexcept {
				return m_idx;
			}
			TC_DEBUGINLINE constexpr tc_index&& get_index() && noexcept {
				return tc_move(m_idx);
			}

			friend constexpr index_iterator middle_point( index_iterator const& itBegin, index_iterator const& itEnd ) noexcept requires tc::has_mem_fn_middle_point<IndexRange> {
				index_iterator it=itBegin;
				_ASSERTE(itBegin.m_oidxrng);
				if constexpr (!tc::empty_type<IndexRange>) _ASSERTE(std::addressof(*itBegin.m_oidxrng) == std::addressof(*itEnd.m_oidxrng));
				tc::as_const(*itBegin.m_oidxrng).middle_point(it.m_idx,itEnd.m_idx);
				return it;
			}

			explicit constexpr operator bool() const& noexcept {
				tc_return_cast(m_oidxrng);
			}

			constexpr auto border_base() const& noexcept requires
				tc::has_mem_fn_base_range<IndexRange> && tc::has_mem_fn_border_base_index<IndexRange>
			{
				using It = tc::border_t<tc::decay_t<decltype(tc::make_iterator(m_oidxrng->base_range(), tc::as_const(*m_oidxrng).border_base_index(m_idx)))>>;
				if(m_oidxrng) {
					return It(tc::make_iterator(m_oidxrng->base_range(), tc::as_const(*m_oidxrng).border_base_index(m_idx)));
				} else {
					return It();
				}
			}

			constexpr auto element_base() const& noexcept requires
				tc::has_mem_fn_base_range<IndexRange> && tc::has_mem_fn_element_base_index<IndexRange>
			{
				using It = tc::element_t<tc::decay_t<decltype(tc::make_iterator(m_oidxrng->base_range(), tc::as_const(*m_oidxrng).element_base_index(m_idx)))>>;
				if(m_oidxrng) {
					return It(tc::make_iterator(m_oidxrng->base_range(), tc::as_const(*m_oidxrng).element_base_index(m_idx)));
				} else {
					return It();
				}
			}

#if TC_USE_EXPLICIT_THIS_PARAMATER
			TC_DEBUGINLINE constexpr decltype(auto) operator*(this auto&& self) return_MAYTHROW(
				(*tc::as_const(tc_move_if_owned(self)).m_oidxrng).dereference_index(
					tc::as_const(tc_move_if_owned(self)).m_idx
				)
			)
#else
			TC_DEBUGINLINE constexpr decltype(auto) operator*() const& return_MAYTHROW(
				m_oidxrng->dereference_index(m_idx)
			)
			// This is a non-orthodox operator* overload to enable optimizations. It does not affect the reference type.
			TC_DEBUGINLINE constexpr decltype(auto) operator*() const&& return_MAYTHROW(
				(*tc_move_always_even_const(m_oidxrng)).dereference_index(tc_move_always_even_const(m_idx))
			)
			TC_DEBUGINLINE constexpr decltype(auto) operator*() && return_MAYTHROW(
				(*tc_move_always(m_oidxrng)).dereference_index(tc_move_always(m_idx))
			)
#endif

			TC_DEBUGINLINE constexpr auto to_address() const& return_specifier_MAYTHROW(
				requires tc::has_mem_fn_index_to_address<IndexRange>,
				m_oidxrng->index_to_address(m_idx)
			)

			TC_DEBUGINLINE constexpr void advance(tc::constant<1>) return_void_MAYTHROW(
				tc::as_const(*m_oidxrng).increment_index(m_idx)
			)
			TC_DEBUGINLINE constexpr void advance(tc::constant<-1>) return_void_specifier_MAYTHROW(
				requires tc::has_mem_fn_decrement_index<IndexRange>,
				tc::as_const(*m_oidxrng).decrement_index(m_idx)
			)
			template<typename Rng = IndexRange>
			TC_DEBUGINLINE constexpr void advance(decltype(std::declval<Rng const&>().distance_to_index(std::declval<tc_index const&>(), std::declval<tc_index const&>())) const n)
				return_void_specifier_MAYTHROW(requires tc::has_mem_fn_advance_index<IndexRange>,
					tc::as_const(*m_oidxrng).advance_index(m_idx, n)
				)

			template<bool bConstOther> requires tc::has_mem_fn_distance_to_index<IndexRange>
			constexpr auto distance_to(index_iterator<IndexRange, bConstOther> const& itOther) const& code_return_MAYTHROW(
				TC_FWD(
					if constexpr (!tc::empty_type<IndexRange>) _ASSERTE(std::addressof(*m_oidxrng) == std::addressof(itOther.get_range()))
				),
				tc::as_const(*m_oidxrng).distance_to_index(m_idx, itOther.get_index())
			)

			TC_DEBUGINLINE constexpr bool operator==(std::default_sentinel_t) const& return_MAYTHROW(
				tc::as_const(*m_oidxrng).at_end_index(m_idx)
			)
			template <bool OtherConst> requires tc::is_equality_comparable<tc_index>::value
			TC_DEBUGINLINE constexpr bool operator==(index_iterator<IndexRange, OtherConst> const& rhs) const& code_return_MAYTHROW(
				TC_FWD(
					if constexpr (!tc::empty_type<IndexRange>) _ASSERTE(std::addressof(*m_oidxrng) == std::addressof(*rhs.m_oidxrng));
					_ASSERTDEBUG( m_oidxrng || m_idx == rhs.m_idx )
				),
				m_idx == rhs.m_idx
			)
		};
	}
	using index_iterator_adl::index_iterator;

	template <typename It>
	auto constexpr is_index_iterator = false;
	template<typename IndexRange, bool bConst>
	constexpr auto is_index_iterator<index_iterator<IndexRange, bConst>> = true;

	template <typename Rng> requires tc::empty_type<Rng> && is_index_iterator<tc::iterator_t<Rng>>
	constexpr auto enable_borrowed_range<Rng> = true;

	template<typename Rng, typename It>
	TC_DEBUGINLINE constexpr decltype(auto) iterator_to_index(It&& it) noexcept {
		if constexpr(tc::has_index<std::remove_reference_t<Rng>>) {
			return std::remove_reference_t<Rng>::iterator_to_index(tc_move_if_owned(it));
		} else {
			static_assert( requires {
				requires tc::reference_derived_from<It, tc::iterator_t<std::remove_cvref_t<Rng>>>
					|| tc::reference_derived_from<It, tc::iterator_t<std::remove_cvref_t<Rng> const>>;
			} );
			return tc_move_if_owned(it);
		}
	}
}
