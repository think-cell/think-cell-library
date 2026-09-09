// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../base/move.h"
#include "../base/trivial_functors.h"
#include "../base/modified.h"
#include "../base/invoke.h"
#include "../container/container_traits.h"
#include "../algorithm/size.h"
#include "../algorithm/size_bounded.h"
#include "range_return_fwd.h"
#include "../base/change.h"
#include "../base/rvalue_property.h"
#include "../optional.h"
#include "../storage_for.h"
#include "../base/scope.h"

#include "empty_range.h"
#include "index_range.h"
#include "meta.h"
#include "range_adaptor.h"

#include <type_traits>
#include <memory>
#include <deque>

namespace tc {
	namespace no_adl {
		template<typename It, typename... OptSentinel>
		struct iterator_range;
		template<typename Rng>
		struct slice_range;
		template<typename Rng>
		struct take_range;
		template<typename Rng>
		struct drop_range;
	}
}

template<typename Rng>
struct tc_slice_index_range_adaptor_params : tc_index_range_adaptor_params<
	tc::no_adl::slice_range<Rng>,
	Rng,
	tc::index_range_adaptor_flags::inherit_behavior
> {};

template<typename Rng>
struct tc_take_index_range_adaptor_params : tc_index_range_adaptor_params<
	tc::no_adl::take_range<Rng>,
	Rng,
	tc::index_range_adaptor_flags::inherit_behavior | tc::index_range_adaptor_flags::inherit_begin
> {};

template<typename Rng>
struct tc_drop_index_range_adaptor_params : tc_index_range_adaptor_params<
	tc::no_adl::drop_range<Rng>,
	Rng,
	tc::index_range_adaptor_flags::inherit_behavior | tc::index_range_adaptor_flags::inherit_end
> {};

namespace tc {
	//-------------------------------------------------------------------------------------------------------------------------
	// ptr_iterator_t/ptr_begin/ptr_end
	template<tc::contiguous_range Rng> requires tc::borrowed_range<Rng>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto ptr_begin(Rng&& rng) noexcept {
		return std::to_address(tc::begin(rng));
	}

	template<tc::contiguous_range Rng> requires tc::borrowed_range<Rng>
	[[nodiscard]] constexpr auto ptr_end(Rng&& rng) noexcept {
		if constexpr (tc::common_range<Rng>) {
			return std::to_address(tc::end(rng));
		} else {
			return tc::ptr_begin(rng) + tc::size_linear_raw(rng);
		}
	}

	template <tc::contiguous_range Rng>
	using ptr_iterator_t = decltype(tc::ptr_begin(std::declval<Rng&>()));
	
	//-------------------------------------------------------------------------------------------------------------------------
	// subrange types
	namespace subrange_detail {
		// We want to store rvalues by value and don't want lvalue references to empty types.
		// tc::reference_or_value correctly handles lvalue references to empty type already, but if we do it here, we canonicalize the type signature,
		// and allow passing prvalues empty ranges to the subrange type constructors.
		template<typename Rng>
		using subrange_reference_t = std::conditional_t<tc::empty_type<std::remove_cvref_t<Rng>>, std::remove_cvref_t<Rng>, tc::remove_rvalue_reference_t<Rng>>;

		template<typename Rng>
		TC_DEBUGINLINE static constexpr decltype(auto) whole_range(Rng&& rng) noexcept {
			if constexpr (tc::instance<std::remove_reference_t<Rng>, no_adl::slice_range> ||
				tc::instance<std::remove_reference_t<Rng>, no_adl::take_range> ||
				tc::instance<std::remove_reference_t<Rng>, no_adl::drop_range>
			) {
				return tc_move_if_owned(rng).base_range();
			} else {
				return tc_move_if_owned(rng);
			}
		}
		template<typename Rng>
		using whole_range_t = subrange_reference_t<decltype(subrange_detail::whole_range(std::declval<Rng>()))>;

		template<typename Rng>
		concept is_whole_range = std::same_as<whole_range_t<Rng>, subrange_reference_t<Rng>>;

		// When forwarding `Rhs` into `Rng`, do we first need to translate existing indices of `Rhs` because they might be invalidated?
		template <typename Rng, typename Rhs>
		auto constexpr require_index_translation = true;
		template <typename Rng, typename Rhs>
			requires tc::borrowed_range<Rng>
		constexpr auto require_index_translation<Rng, Rhs> = false; // Forwarding `Rhs` doesn't affect indices at all.
		template <typename Rng, typename Rhs>
			requires (!tc::borrowed_range<Rng>) && tc::stable_index_on_move<Rng>
				&& (!std::is_lvalue_reference<Rhs>::value && !std::is_const<std::remove_reference_t<Rhs>>::value)
		constexpr auto require_index_translation<Rng, Rhs> = false; // We perform a move but have a stable index.
	}
	namespace no_adl {
		template<typename It>
		struct iterator_storage {
		protected:
			It m_begin;	

		public:
			constexpr iterator_storage() noexcept = default; // deferred initialization
			TC_DEBUGINLINE constexpr explicit iterator_storage(tc::aggregate_tag_t, auto&& iterator) MAYTHROW
				: tc_member_init(m_begin, tc_move_if_owned(iterator))
			{}

			TC_DEBUGINLINE constexpr It begin() const& noexcept {
				return m_begin;
			}
		};
		// For non-copyable iterators (i.e. input iterators), we have to move the iterator upon calling begin.
		// In the standard, begin() is not const qualified in that case.
		// However, we have a lot of code that assumes that `tc::iterator_t<Rng const>` always exists if `tc::iterator_t<Rng>` exists, and types that are iteratable but not const-iterable are conceptually weird.
		// So we use mutable to provide a const qualified begin that moves, and add a debug assertion to catch misuse at runtime.
		template<typename It> requires (!std::copyable<It>)
		struct iterator_storage<It> {
		protected:
			mutable It m_begin;
			TC_IF_DEBUG(mutable bool m_bBeginCalled = false;)

		public:
			constexpr iterator_storage() noexcept = default; // deferred initialization
			TC_DEBUGINLINE constexpr explicit iterator_storage(tc::aggregate_tag_t, auto&& iterator) MAYTHROW
				: tc_member_init(m_begin, tc_move_if_owned(iterator))
			{}

			constexpr It begin() const& noexcept {
				_ASSERTDEBUG(tc::change(m_bBeginCalled, true));
				return tc_move(m_begin);
			}
		};

		template<typename Sentinel_>
		struct sentinel_storage {
		protected:
			using Sentinel = Sentinel_;
			Sentinel m_end;

		public:
			constexpr sentinel_storage() noexcept = default; // deferred initialization
			TC_DEBUGINLINE constexpr explicit sentinel_storage(tc::aggregate_tag_t, auto&& sentinel) MAYTHROW
				: m_end(tc_move_if_owned(sentinel))
			{}

			template <typename Rng> requires (!std::is_pointer<Sentinel>::value) && tc::safely_constructible_from<Sentinel, tc::sentinel_t<Rng>> 
			TC_DEBUGINLINE constexpr explicit sentinel_storage(tc::range_tag_t, Rng&& rng) MAYTHROW
				: m_end(tc::end(rng))
			{}

			template <typename Rng> requires std::is_pointer<Sentinel>::value && tc::safely_constructible_from<Sentinel, tc::ptr_iterator_t<Rng>> 
			TC_DEBUGINLINE constexpr explicit sentinel_storage(tc::range_tag_t, Rng&& rng) MAYTHROW
				: m_end(tc::ptr_end(rng))
			{}

			TC_DEBUGINLINE constexpr Sentinel end() const& noexcept {
				return m_end;
			}
		};
		template<tc::empty_type Sentinel_>
		struct sentinel_storage<Sentinel_> {
		protected:
			using Sentinel = Sentinel_;
		public:
			constexpr sentinel_storage() noexcept = default; // deferred initialization
			TC_DEBUGINLINE constexpr explicit sentinel_storage(tc::aggregate_tag_t, Sentinel) noexcept {}
			template <typename Rng> requires std::same_as<Sentinel, tc::sentinel_t<Rng>> 
			TC_DEBUGINLINE constexpr explicit sentinel_storage(tc::range_tag_t, Rng&&) noexcept {}

			TC_DEBUGINLINE constexpr Sentinel end() const& noexcept {
				return {};
			}
		};

		// Stores iterator and sentinel.
		template<typename It, typename... OptSentinel>
		struct iterator_range : private iterator_storage<It>, sentinel_storage<tc::mp_pack_at<sizeof...(OptSentinel), It, OptSentinel...>> {
		private:
			using typename iterator_range::sentinel_storage::Sentinel;

			static_assert(0 == sizeof...(OptSentinel) || 1 == sizeof...(OptSentinel) && !std::same_as<It, Sentinel>);
			// We don't want to store two index iterators.
			static_assert(!tc::is_index_iterator<It> || !tc::is_index_iterator<Sentinel>);
			// We also don't want to store nullable iterators.
			static_assert(!tc::instance_or_derived<It, tc::nullable_iterator_adl::nullable_iterator_base>);
			static_assert(!tc::instance_or_derived<Sentinel, tc::nullable_iterator_adl::nullable_iterator_base>);

		public:
			constexpr iterator_range() noexcept = default; // deferred initialization

			TC_DEBUGINLINE constexpr iterator_range(tc::empty_range) noexcept(std::is_nothrow_default_constructible<It>::value) requires std::is_default_constructible<It>::value && std::same_as<It, Sentinel> 
				: iterator_storage<It>(tc::aggregate_tag, It()), sentinel_storage<Sentinel>(tc::aggregate_tag, Sentinel())
			{}
			TC_DEBUGINLINE constexpr iterator_range(tc::empty_range) noexcept requires std::same_as<Sentinel, tc::zero_termination_sentinel> && tc::safely_constructible_from<It, std::iter_value_t<It> const*>
				: iterator_storage<It>(tc::aggregate_tag, std::addressof(tc_as_constexpr(std::iter_value_t<It>())))
			{
				static_assert(tc::make<It>(std::addressof(tc::as_lvalue(std::iter_value_t<It>()))) == tc::zero_termination_sentinel(), "default constructor of the value type doesn't result in the zero value?!");
			}
			TC_DEBUGINLINE constexpr iterator_range(tc::empty_range) noexcept requires std::same_as<Sentinel, tc::nullptr_or_zero_termination_sentinel> && tc::safely_constructible_from<It, std::nullptr_t>
				: iterator_storage<It>(tc::aggregate_tag, nullptr)
			{}

			template<typename Rng> requires
				std::same_as<std::remove_cvref_t<std::iter_reference_t<It>>, std::remove_cvref_t<std::iter_reference_t<tc::iterator_t<Rng>>>> && // prevent span<Derived> -> span<Base>
				tc::makeable_from<It, tc::iterator_t<Rng>> && tc::safely_constructible_from<sentinel_storage<Sentinel>, tc::range_tag_t, Rng>
			TC_DEBUGINLINE constexpr iterator_range(Rng&& rng) noexcept(noexcept(tc::begin(rng)) && noexcept(tc::end(rng)))
				: iterator_storage<It>(tc::aggregate_tag, tc::begin(rng)), sentinel_storage<Sentinel>(tc::range_tag, rng)
			{}

			template <typename Begin, typename End> requires
				tc::safely_constructible_from<It, Begin> && tc::safely_constructible_from<Sentinel, End> &&
				std::same_as<std::remove_cvref_t<decltype(*std::declval<It&>())>, std::remove_cvref_t<decltype(*std::declval<Begin&>())>> // prevent span<Derived> -> span<Base>
			TC_DEBUGINLINE constexpr iterator_range(Begin&& begin, End&& end) noexcept
				: iterator_storage<It>(tc::aggregate_tag, tc_move_if_owned(begin)), sentinel_storage<Sentinel>(tc::aggregate_tag, tc_move_if_owned(end))
			{}

			using iterator_storage<It>::begin;
			using sentinel_storage<Sentinel>::end;

			TC_DEBUGINLINE constexpr void take_inplace(auto&& it) & noexcept requires std::same_as<It, Sentinel> {
				this->m_end = tc_move_if_owned(it);
			}
			TC_DEBUGINLINE constexpr void drop_inplace(auto&& it) & noexcept {
				this->m_begin = tc_move_if_owned(it);
			}
			constexpr bool contains_iterator(auto const& it) const& noexcept {
				return this->m_begin<=it && it<this->m_end;
			}
		};
		template<typename Begin, typename End> requires std::same_as<tc::decay_t<Begin>, tc::decay_t<End>>
		iterator_range(Begin&&, End&&) -> iterator_range<tc::decay_t<Begin>>;

		template<typename Begin, typename End>
		iterator_range(Begin&&, End&&) -> iterator_range<tc::decay_t<Begin>, tc::decay_t<End>>;

		template <typename It, typename... OptSentinel, typename TSource>
		struct is_class_safely_constructible<iterator_range<It, OptSentinel...>, TSource> final
		: tc::constant<
			std::same_as<tc::decay_t<TSource>, tc::empty_range> ||
			tc::borrowed_range<TSource>
		>
		{};

		// Disable compiler generated special member functions.
		// Implicit construction from another subrange of the same type may still be possible via the user-defined constructor below.
		template<typename Rng>
		using subrange_copy_move_base = std::conditional_t<tc::borrowed_range<Rng>,
			tc::empty_chain<Rng>,
			std::conditional_t<tc::stable_index_on_move<Rng>,
				tc::noncopyable,
				tc::nonmovable
			>
		>;

		TC_DEFINE_ADL_TAG_TYPE(integer_tag)
		TC_DEFINE_ADL_TAG_TYPE(from_and_length_tag)
		TC_DEFINE_ADL_TAG_TYPE(index_tag)

		// Stores Rng + two indices.
		template<typename Rng>
		struct slice_range
			: tc::no_adl::index_range_adaptor<tc_slice_index_range_adaptor_params<Rng>>
			, subrange_copy_move_base<Rng>
		{
			static_assert(subrange_detail::is_whole_range<Rng> && std::same_as<Rng, subrange_detail::subrange_reference_t<Rng>> && !tc::instance<std::remove_reference_t<Rng>, iterator_range>,
				"Don't use slice_range directly."
			);

		private:
			TC_DEFINE_THIS_TYPE;
			using base_ = typename slice_range::index_range_adaptor;

			tc::index_t<Rng> m_idxBegin;
			tc::index_t<Rng> m_idxEnd;

		public:
			// ctor from rng/numeric begin/numeric length
			template<typename Rhs, typename N>
			constexpr slice_range(from_and_length_tag_t, Rhs&& wholerng, N const nFrom, N const nLength) noexcept
				: base_(aggregate_tag, tc_move_if_owned(wholerng))
				, m_idxBegin(tc::begin_index(this->base_range_best_access()))
				, m_idxEnd((tc::advance_index(this->base_range(), m_idxBegin, nFrom), m_idxBegin))
			{
				tc::advance_index(this->base_range(), m_idxEnd, nLength);
			}

		private:
			// ctor from baserng/begin/end (with translation)
			template<typename Rhs, typename IndexBegin, typename IndexEnd> requires subrange_detail::require_index_translation<Rng, Rhs>
			constexpr slice_range(index_tag_t, Rhs&& wholerng, IndexBegin&& idxBegin, IndexEnd&& idxEnd) noexcept
				: slice_range(from_and_length_tag,
					tc_move_if_owned(wholerng),
					tc::distance_to_index(wholerng, tc::begin_index(wholerng), idxBegin),
					tc::distance_to_index(wholerng, idxBegin, idxEnd)
				)
			{
				static_assert(tc::has_distance_to_index<Rng> && tc::has_advance_index<Rng>,
					"We require index translation but do not have a range where that's fast. Potential fixes: make Rng a random access range, specialize tc::enable_stable_index_on_move for Rng and move Rhs in, or specialize tc::enable_borrowed_range"
				);
			}
			// ctor from baserng/begin/end (no index translation)
			template<typename Rhs, typename IndexBegin, typename IndexEnd> requires (!subrange_detail::require_index_translation<Rng, Rhs>)
			TC_DEBUGINLINE constexpr slice_range(index_tag_t, Rhs&& wholerng, IndexBegin&& idxBegin, IndexEnd&& idxEnd) noexcept
				: base_(aggregate_tag, tc_move_if_owned(wholerng))
				, m_idxBegin(tc_move_if_owned(idxBegin))
				, m_idxEnd(tc_move_if_owned(idxEnd))
			{}

		public:
			// default ctor (for deferred initialization)
			constexpr slice_range() = default;

			// ctor from empty range
			TC_DEBUGINLINE constexpr slice_range(tc::empty_range) noexcept(std::is_nothrow_default_constructible<base_>::value) requires std::is_default_constructible<base_>::value
				: base_()
				, m_idxBegin()
				, m_idxEnd()
			{}

			// ctor from whole range
			template<typename Rhs> requires
				subrange_detail::is_whole_range<Rhs> && tc::safely_constructible_from<Rng, Rhs>
			constexpr slice_range(Rhs&& rng) noexcept(tc::nothrow_constructible_from<base_, aggregate_tag_t, Rhs> && noexcept(tc::begin_index(rng)) && noexcept(tc::end_index(rng)))
				: base_(aggregate_tag, tc_move_if_owned(rng))
				, m_idxBegin(tc::begin_index(this->base_range_best_access()))
				, m_idxEnd(tc::end_index(this->base_range_best_access()))
			{}

			// ctor from other subrange
			template <typename Rhs> requires
				(!subrange_detail::is_whole_range<Rhs>) && tc::safely_constructible_from<Rng, subrange_detail::whole_range_t<Rhs>> &&
				// If Rhs is the same subrange, we must not have a copy constructor we could have used instead.
				(!std::same_as<std::remove_cvref_t<Rhs>, slice_range> || !tc::borrowed_range<Rhs>)
			constexpr slice_range(Rhs&& rng) noexcept(noexcept(tc::begin_index(rng)) && noexcept(tc::end_index(rng)))
				: slice_range(index_tag, subrange_detail::whole_range(tc_move_if_owned(rng)), tc::begin_index(rng), tc::end_index(rng))
			{
				static_assert(std::is_reference<Rng>::value || std::is_rvalue_reference<Rhs&&>::value && !std::is_const<std::remove_reference_t<Rhs>>::value,
					"copying the aggregated subrange is too expensive; we should optimize it to copy only the referenced part"
				);
			}

			// ctor for tc::slice
			template<typename Rhs, typename Begin, typename End> requires
				tc::safely_constructible_from<Rng, subrange_detail::whole_range_t<Rhs>> &&
				tc::safely_constructible_from<tc::index_t<Rng>, decltype(tc::iterator_to_index<Rhs>(std::declval<Begin>()))> &&
				tc::safely_constructible_from<tc::index_t<Rng>, decltype(tc::iterator_to_index<Rhs>(std::declval<End>()))>
			TC_DEBUGINLINE constexpr explicit slice_range(Rhs&& rng, Begin&& begin, End&& end) noexcept
				: slice_range(index_tag, subrange_detail::whole_range(tc_move_if_owned(rng)), tc::iterator_to_index<Rhs>(tc_move_if_owned(begin)), tc::iterator_to_index<Rhs>(tc_move_if_owned(end)))
			{}

		public:
			TC_DEBUGINLINE constexpr auto TC_STATIC_VIRTUAL_METHOD_NAME(begin_index)() const& noexcept {
				return m_idxBegin;
			}
			TC_DEBUGINLINE constexpr auto TC_STATIC_VIRTUAL_METHOD_NAME(end_index)() const& noexcept {
				return m_idxEnd;
			}

			TC_DEBUGINLINE constexpr auto begin() & noexcept {
				return tc::make_iterator(this->base_range(), m_idxBegin);
			}
			TC_DEBUGINLINE constexpr auto end() & noexcept {
				return tc::make_iterator(this->base_range(), m_idxEnd);
			}

			TC_DEBUGINLINE constexpr auto begin() const& noexcept {
				return tc::make_iterator(this->base_range(), m_idxBegin);
			}
			TC_DEBUGINLINE constexpr auto end() const& noexcept {
				return tc::make_iterator(this->base_range(), m_idxEnd);
			}

			TC_DEBUGINLINE constexpr void take_inplace(auto&& it) & noexcept {
				m_idxEnd = tc::iterator_to_index<Rng>(tc_move_if_owned(it));
			}
			TC_DEBUGINLINE constexpr void drop_inplace(auto&& it) & noexcept {
				m_idxBegin = tc::iterator_to_index<Rng>(tc_move_if_owned(it));
			}
		};

		// Stores Rng + end index.
		template<typename Rng>
		struct take_range
			: tc::no_adl::index_range_adaptor<tc_take_index_range_adaptor_params<Rng>>
			, subrange_copy_move_base<Rng>
		{
			static_assert(subrange_detail::is_whole_range<Rng> && std::same_as<Rng, subrange_detail::subrange_reference_t<Rng>> && !tc::instance<std::remove_reference_t<Rng>, iterator_range>,
				"Don't use take_range directly."
			);

		private:
			TC_DEFINE_THIS_TYPE;
			using base_ = typename take_range::index_range_adaptor;

			tc::index_t<Rng> m_idxEnd;

		private:
			// ctor from rng/numeric end
			template<typename Rhs, typename N>
			constexpr take_range(integer_tag_t, Rhs&& wholerng, N const nTo) noexcept
				: base_(aggregate_tag, tc_move_if_owned(wholerng))
				, m_idxEnd(tc::begin_index(this->base_range_best_access()))
			{
				tc::advance_index(this->base_range(), m_idxEnd, nTo);
			}

			// ctor from baserng/end (with translation)
			template<typename Rhs, typename IndexEnd> requires subrange_detail::require_index_translation<Rng, Rhs>
			constexpr take_range(index_tag_t, Rhs&& wholerng, IndexEnd&& idxEnd) noexcept
				: take_range(integer_tag,
					tc_move_if_owned(wholerng),
					tc::distance_to_index(wholerng, tc::begin_index(wholerng), tc_move_if_owned(idxEnd))
				)
			{
				static_assert(tc::has_distance_to_index<Rng> && tc::has_advance_index<Rng>,
					"We require index translation but do not have a range where that's fast. Potential fixes: make Rng a random access range, specialize tc::enable_stable_index_on_move for Rng and move Rhs in, or specialize tc::enable_borrowed_range"
				);
			}
			// ctor from baserng/end (no index translation)
			template<typename Rhs, typename IndexEnd> requires (!subrange_detail::require_index_translation<Rng, Rhs>)
			TC_DEBUGINLINE constexpr take_range(index_tag_t, Rhs&& wholerng, IndexEnd&& idxEnd) noexcept
				: base_(aggregate_tag, tc_move_if_owned(wholerng))
				, m_idxEnd(tc_move_if_owned(idxEnd))
			{}

		public:
			// default ctor (for deferred initialization)
			constexpr take_range() = default;

			// ctor from whole range
			template<typename Rhs> requires
				subrange_detail::is_whole_range<Rhs> && tc::safely_constructible_from<Rng, Rhs>
			constexpr take_range(Rhs&& rng) noexcept(tc::nothrow_constructible_from<base_, aggregate_tag_t, Rhs> && noexcept(tc::end_index(rng)))
				: base_(aggregate_tag, tc_move_if_owned(rng))
				, m_idxEnd(tc::end_index(this->base_range_best_access()))
			{}

			// ctor from other take_range, but not from slice_range or drop_range since we only store one border
			template <typename Rhs> requires
				tc::instance<std::remove_reference_t<Rhs>, no_adl::take_range> && tc::safely_constructible_from<Rng, subrange_detail::whole_range_t<Rhs>> &&
				// If Rhs is the same take_range, we must not have a copy constructor we could have used instead.
				(!std::same_as<std::remove_cvref_t<Rhs>, take_range> || !tc::borrowed_range<Rhs>)
			constexpr take_range(Rhs&& rng) noexcept(noexcept(tc::end_index(rng)))
				: take_range(index_tag, subrange_detail::whole_range(tc_move_if_owned(rng)), tc::end_index(rng))
			{
				static_assert(std::is_reference<Rng>::value || std::is_rvalue_reference<Rhs&&>::value && !std::is_const<std::remove_reference_t<Rhs>>::value,
					"copying the aggregated subrange is too expensive; we should optimize it to copy only the referenced part"
				);
			}

			// ctor for tc::take
			template<typename Rhs, typename End> requires
				(subrange_detail::is_whole_range<Rhs> || tc::instance<std::remove_reference_t<Rhs>, no_adl::take_range>) &&
				tc::safely_constructible_from<Rng, subrange_detail::whole_range_t<Rhs>> &&
				tc::safely_constructible_from<tc::index_t<Rng>, decltype(tc::iterator_to_index<Rhs>(std::declval<End>()))>
			TC_DEBUGINLINE constexpr explicit take_range(Rhs&& rng, End&& end) noexcept
				: take_range(index_tag, subrange_detail::whole_range(tc_move_if_owned(rng)), tc::iterator_to_index<Rhs>(tc_move_if_owned(end)))
			{}

		public:
			TC_DEBUGINLINE constexpr auto TC_STATIC_VIRTUAL_METHOD_NAME(end_index)() const& noexcept {
				return m_idxEnd;
			}

			TC_DEBUGINLINE constexpr tc::iterator_t<Rng> end() & noexcept {
				return tc::make_iterator(this->base_range(), m_idxEnd);
			}
			// It's important that this returns tc::iterator_t<Rng const>; we don't want to provide a mutable iterator when aggregating a Rng.
			TC_DEBUGINLINE constexpr tc::iterator_t<Rng const> end() const& noexcept {
				return tc::make_iterator(this->base_range(), m_idxEnd);
			}

			TC_DEBUGINLINE constexpr void take_inplace(auto&& it) & noexcept {
				m_idxEnd = tc::iterator_to_index<Rng>(tc_move_if_owned(it));
			}
		};

		// Stores Rng + begin index.
		template<typename Rng>
		struct drop_range
			: tc::no_adl::index_range_adaptor<tc_drop_index_range_adaptor_params<Rng>>
			, subrange_copy_move_base<Rng>
		{
			static_assert(subrange_detail::is_whole_range<Rng> && std::same_as<Rng, subrange_detail::subrange_reference_t<Rng>> && !tc::instance<std::remove_reference_t<Rng>, iterator_range>,
				"Don't use drop_range directly."
			);

		private:
			TC_DEFINE_THIS_TYPE;
			using base_ = typename drop_range::index_range_adaptor;

			tc::index_t<Rng> m_idxBegin;

		private:
			// ctor from rng/numeric begin
			template<typename Rhs, typename N>
			constexpr drop_range(integer_tag_t, Rhs&& wholerng, N const nFrom) noexcept
				: drop_range(tc_move_if_owned(wholerng))
			{
				tc::advance_index(this->base_range(), m_idxBegin, nFrom);
			}

			// ctor from baserng/begin (with translation)
			template<typename Rhs, typename IndexBegin> requires subrange_detail::require_index_translation<Rng, Rhs>
			constexpr drop_range(index_tag_t, Rhs&& wholerng, IndexBegin&& idxBegin) noexcept
				: drop_range(integer_tag,
					tc_move_if_owned(wholerng),
					tc::distance_to_index(wholerng, tc::begin_index(wholerng), tc_move_if_owned(idxBegin))
				)
			{
				static_assert(tc::has_distance_to_index<Rng> && tc::has_advance_index<Rng>,
					"We require index translation but do not have a range where that's fast. Potential fixes: make Rng a random access range, specialize tc::enable_stable_index_on_move for Rng and move Rhs in, or specialize tc::enable_borrowed_range"
				);
			}
			// ctor from baserng/begin (no index translation)
			template<typename Rhs, typename IndexBegin> requires (!subrange_detail::require_index_translation<Rng, Rhs>)
			TC_DEBUGINLINE constexpr drop_range(index_tag_t, Rhs&& wholerng, IndexBegin&& idxBegin) noexcept
				: base_(aggregate_tag, tc_move_if_owned(wholerng))
				, m_idxBegin(tc_move_if_owned(idxBegin))
			{}

		public:
			// default ctor (for deferred initialization)
			constexpr drop_range() = default;

			// ctor from whole range
			template<typename Rhs> requires
				subrange_detail::is_whole_range<Rhs> && tc::safely_constructible_from<Rng, Rhs>
			constexpr drop_range(Rhs&& rng) noexcept(tc::nothrow_constructible_from<base_, aggregate_tag_t, Rhs> && noexcept(tc::begin_index(rng)))
				: base_(aggregate_tag, tc_move_if_owned(rng))
				, m_idxBegin(tc::begin_index(this->base_range_best_access()))
			{}

			// ctor from other drop_range, but not from slice_range or take_range since we only store one border
			template <typename Rhs> requires
				tc::instance<std::remove_reference_t<Rhs>, no_adl::drop_range> && tc::safely_constructible_from<Rng, subrange_detail::whole_range_t<Rhs>> &&
				// If Rhs is the same drop_range, we must not have a copy constructor we could have used instead.
				(!std::same_as<std::remove_cvref_t<Rhs>, drop_range> || !tc::borrowed_range<Rhs>)
			constexpr drop_range(Rhs&& rng) noexcept(noexcept(tc::begin_index(rng)))
				: drop_range(index_tag, subrange_detail::whole_range(tc_move_if_owned(rng)), tc::begin_index(rng))
			{
				static_assert(std::is_reference<Rng>::value || std::is_rvalue_reference<Rhs&&>::value && !std::is_const<std::remove_reference_t<Rhs>>::value,
					"copying the aggregated subrange is too expensive; we should optimize it to copy only the referenced part"
				);
			}

			// ctor for tc::drop
			template<typename Rhs, typename Begin> requires
				(subrange_detail::is_whole_range<Rhs> || tc::instance<std::remove_reference_t<Rhs>, no_adl::drop_range>) &&
				tc::safely_constructible_from<Rng, subrange_detail::whole_range_t<Rhs>> &&
				tc::safely_constructible_from<tc::index_t<Rng>, decltype(tc::iterator_to_index<Rhs>(std::declval<Begin>()))>
			TC_DEBUGINLINE constexpr explicit drop_range(Rhs&& rng, Begin&& begin) noexcept
				: drop_range(index_tag, subrange_detail::whole_range(tc_move_if_owned(rng)), tc::iterator_to_index<Rhs>(tc_move_if_owned(begin)))
			{}

		public:
			TC_DEBUGINLINE constexpr auto TC_STATIC_VIRTUAL_METHOD_NAME(begin_index)() const& noexcept {
				return m_idxBegin;
			}

			TC_DEBUGINLINE constexpr tc::iterator_t<Rng> begin() & noexcept {
				return tc::make_iterator(this->base_range(), m_idxBegin);
			}
			// It's important that this returns tc::iterator_t<Rng const>; we don't want to provide a mutable iterator when aggregating a Rng.
			TC_DEBUGINLINE constexpr tc::iterator_t<Rng const> begin() const& noexcept {
				return tc::make_iterator(this->base_range(), m_idxBegin);
			}

			TC_DEBUGINLINE constexpr void drop_inplace(auto&& it) & noexcept {
				m_idxBegin = tc::iterator_to_index<Rng>(tc_move_if_owned(it));
			}
		};
	}
	template<typename It, typename... OptSentinel>
	constexpr auto enable_borrowed_range<no_adl::iterator_range<It, OptSentinel...>> = true;

	template<typename Rng>
	constexpr auto enable_stable_index_on_move<no_adl::slice_range<Rng>> = tc::stable_index_on_move<Rng>;
	template<typename Rng>
	constexpr auto enable_stable_index_on_move<no_adl::take_range<Rng>> = tc::stable_index_on_move<Rng>;
	template<typename Rng>
	constexpr auto enable_stable_index_on_move<no_adl::drop_range<Rng>> = tc::stable_index_on_move<Rng>;
	template<typename Rng>
	constexpr auto enable_borrowed_range<no_adl::slice_range<Rng>> = tc::borrowed_range<Rng>;
	template<typename Rng>
	constexpr auto enable_borrowed_range<no_adl::take_range<Rng>> = tc::borrowed_range<Rng>;
	template<typename Rng>
	constexpr auto enable_borrowed_range<no_adl::drop_range<Rng>> = tc::borrowed_range<Rng>;

	template<typename Rng> requires (!subrange_detail::is_whole_range<Rng>)
	using subrange_arg_t = subrange_detail::whole_range_t<Rng>;

	//-------------------------------------------------------------------------------------------------------------------------
	// take/drop_inplace
	namespace subrange_detail {
		template<typename Cont, typename It>
		concept has_mem_fn_erase =
			tc::instance<Cont, std::vector> // otherwise, we instantiate the `std::vector::erase` signature, which hard-errors on incomplete types due to its conditional noexcept
			|| requires(Cont& cont, It&& it) { cont.erase(tc_move_if_owned(it), tc_move_if_owned(it)); };

		template<typename Cont, typename It>
		concept has_mem_fn_take_inplace = requires(Cont& cont, It&& itEnd) { cont.take_inplace(tc_move_if_owned(itEnd)); };

		template <typename Cont, typename It>
		concept has_mem_fn_drop_inplace = requires(Cont& cont, It&& itBegin) { cont.drop_inplace(tc_move_if_owned(itBegin)); };
	}

	template<typename Cont, typename It> requires subrange_detail::has_mem_fn_take_inplace<Cont, It>
	constexpr void take_inplace(Cont& cont, It&& itEnd) noexcept {
		cont.take_inplace(tc_move_if_owned(itEnd));
	}
	template<typename Cont, typename It> requires (!subrange_detail::has_mem_fn_take_inplace<Cont, It>) && subrange_detail::has_mem_fn_erase<Cont, It>
	constexpr void take_inplace(Cont& cont, It&& itEnd) noexcept {
		if constexpr (!std::is_move_assignable<typename Cont::value_type>::value && (tc::instance<Cont, std::vector> || tc::instance<Cont, std::deque>)) {
			if (tc::begin(cont) == itEnd) {
				cont.clear();
			} else {
				--itEnd;
				while (tc::prev(tc::end(cont)) != itEnd) {
					cont.pop_back();
				}
			}
		} else {
			cont.erase(tc_move_if_owned(itEnd), tc::end(cont));
		}
	}

	template<bool /*bAllowLinear*/ = true, typename Cont, typename It> requires subrange_detail::has_mem_fn_drop_inplace<Cont, It>
	constexpr void drop_inplace(Cont& cont, It&& itBegin) noexcept {
		cont.drop_inplace(tc_move_if_owned(itBegin));
	}
	template<bool bAllowLinear = true, typename Cont, typename It> requires (!subrange_detail::has_mem_fn_drop_inplace<Cont, It>)
		&& subrange_detail::has_mem_fn_erase<Cont, It> // we can erase
		&& (bAllowLinear || requires(Cont& cont) { cont.pop_front(); } || tc::has_efficient_erase<Cont>::value || tc::has_mem_fn_lower_bound<Cont>) // erase from the front is efficient
	constexpr void drop_inplace(Cont& cont, It&& itBegin) noexcept {
		cont.erase(tc::begin(cont), tc_move_if_owned(itBegin));
	}
	template<bool bAllowLinear = true, tc::actual_char_ptr CharPtr, typename It>
	constexpr void drop_inplace(CharPtr& pch, It&& itBegin) noexcept {
		if constexpr (requires { pch = tc_move_if_owned(itBegin); }) {
			pch = tc_move_if_owned(itBegin);
		} else {
			static_assert(tc::safely_convertible_to<It, tc::zero_termination_sentinel>);
			static_assert(bAllowLinear);
			while (*pch) {
				++pch;
			}
		}
	}

	//-------------------------------------------------------------------------------------------------------------------------
	// subrange creation
	namespace subrange_detail {
		template<typename IndexRange, bool bConstBegin, bool bConstEnd>
		constexpr decltype(auto) get_index_range(tc::index_iterator<IndexRange, bConstBegin> const& begin, tc::index_iterator<IndexRange, bConstEnd> const& end) noexcept {
			if constexpr (!tc::empty_type<IndexRange>) {
				_ASSERTE(std::addressof(begin.get_range()) == std::addressof(end.get_range()));
			}
			if constexpr (bConstEnd) {
				return begin.get_range();
			} else {
				return end.get_range();
			}
		}

		template<typename It>
		TC_DEBUGINLINE constexpr decltype(auto) make_non_null_border(It&& it) noexcept {
			static_assert(!tc::instance<tc::decay_t<It>, tc::nullable_iterator_adl::nullable_iterator_element>, "slice/take/drop must not take an element, only a border");
			if constexpr (tc::instance<tc::decay_t<It>, tc::nullable_iterator_adl::nullable_iterator_border>) {
				_ASSERT(it);
				return tc::base_cast<tc::mp_only<typename tc::is_instance<tc::decay_t<It>, tc::nullable_iterator_adl::nullable_iterator_border>::arguments>>(tc_move_if_owned(it));
			} else {
				return tc_move_if_owned(it);
			}
		}

		TC_DEFINE_TAG_TYPE(begin_tag);
		TC_DEFINE_TAG_TYPE(end_tag);

		// The `bOnlyDeduce` allows `decltype(tc::slice(...))` (aka `slice_t`) and variants to work without actually instantiating the constructor.
		// This prevents triggering an index translation `static_assert`.
		template<bool bOnlyDeduce, typename T, typename ... Args>
		TC_DEBUGINLINE constexpr T make_subrange_impl(Args&&... args) {
			if constexpr (bOnlyDeduce) {
				_ASSERTFALSE;
				return tc::construct_default_or_terminate<T>();
			} else {
				return T(tc_move_if_owned(args)...);
			}
		}

		// Returns `slice_range`/`take_range`/`drop_range` storing `[begin, end)` of `rng`.
		// Never returns `Rng` or `empty_range`, even if it is statically full or empty.
		template<bool bOnlyDeduce = false, typename Rng, typename It, typename Sentinel>
		constexpr auto make_subrange(Rng&& rng, It&& begin, Sentinel&& end) noexcept {
			using whole_range_t = subrange_detail::whole_range_t<Rng>;
			static auto constexpr c_bIsBeginTag = std::same_as<tc::decay_t<It>, begin_tag_t>;
			static auto constexpr c_bIsEndTag = std::same_as<tc::decay_t<Sentinel>, end_tag_t> || tc::end_sentinel_of<tc::decay_t<Sentinel>, Rng>;
			static_assert(!c_bIsBeginTag || !c_bIsEndTag);

			if constexpr (c_bIsBeginTag) { // take
				if constexpr (tc::instance<std::remove_reference_t<Rng>, tc::no_adl::slice_range> || tc::instance<std::remove_reference_t<Rng>, tc::no_adl::drop_range>) {
					return make_subrange_impl<bOnlyDeduce, tc::no_adl::slice_range<whole_range_t>>(tc_move_if_owned(rng), tc::begin(rng), tc_move_if_owned(end));
				} else {
					return make_subrange_impl<bOnlyDeduce, tc::no_adl::take_range<whole_range_t>>(tc_move_if_owned(rng), tc_move_if_owned(end));
				}
			} else if constexpr (c_bIsEndTag) { // drop
				if constexpr (tc::instance<std::remove_reference_t<Rng>, tc::no_adl::slice_range> || tc::instance<std::remove_reference_t<Rng>, tc::no_adl::take_range>) {
					return make_subrange_impl<bOnlyDeduce, tc::no_adl::slice_range<whole_range_t>>(tc_move_if_owned(rng), tc_move_if_owned(begin), tc::end(rng));
				} else {
					return make_subrange_impl<bOnlyDeduce, tc::no_adl::drop_range<whole_range_t>>(tc_move_if_owned(rng), tc_move_if_owned(begin));
				}
			} else { // slice
				return make_subrange_impl<bOnlyDeduce, tc::no_adl::slice_range<whole_range_t>>(tc_move_if_owned(rng), tc_move_if_owned(begin), tc_move_if_owned(end));
			}
		}

		// Optimization when we don't need to keep `rng` alive and don't have fat index iterators.
		// Store two iterators instead of a potentially big range + one/two iterators.
		template<bool /*bOnlyDeduce*/ = false, typename Rng, typename It, typename Sentinel>
			requires tc::borrowed_range<Rng> && (!tc::has_index<Rng>)
		constexpr auto make_subrange(Rng&& rng, It&& begin, Sentinel&& end) noexcept {
			if constexpr (std::same_as<tc::decay_t<It>, begin_tag_t>) {
				return make_subrange(tc_move_if_owned(rng), tc::begin(rng), tc_move_if_owned(end));
			} else if constexpr (std::same_as<tc::decay_t<Sentinel>, end_tag_t>) {
				return make_subrange(tc_move_if_owned(rng), tc_move_if_owned(begin), tc::end(rng));
			} else {
				static_assert(tc::safely_constructible_from<tc::iterator_t<Rng>, It&&>, "invalid iterator for range?");
				using BestSentinel = std::conditional_t<tc::safely_constructible_from<tc::iterator_t<Rng>, Sentinel&&>, tc::iterator_t<Rng>, tc::sentinel_t<Rng>>;
				static_assert(tc::safely_constructible_from<BestSentinel, Sentinel&&>, "invalid sentinel for range?");
				return std::conditional_t<
					std::same_as<tc::iterator_t<Rng>, BestSentinel>,
					tc::no_adl::iterator_range<tc::iterator_t<Rng>>,
					tc::no_adl::iterator_range<tc::iterator_t<Rng>, BestSentinel>
				>(
					subrange_detail::make_non_null_border(tc_move_if_owned(begin)),
					subrange_detail::make_non_null_border(tc_move_if_owned(end))
				);
			}
		}
	}

	template<typename It, typename Sentinel>
	[[nodiscard]] constexpr auto slice(It&& begin, Sentinel&& end) noexcept {
		static_assert(std::sentinel_for<tc::decay_t<Sentinel>, tc::decay_t<It>>, "cannot use indices for two argument slice");
		if constexpr (tc::is_index_iterator<tc::decay_t<It>>) {
			if constexpr (tc::is_index_iterator<tc::decay_t<Sentinel>>) {
				return no_adl::slice_range<subrange_detail::subrange_reference_t<decltype(subrange_detail::get_index_range(begin, end))>>(
					subrange_detail::get_index_range(begin, end), tc_move_if_owned(begin).get_index(), tc_move_if_owned(end).get_index()
				);
			} else {
				return no_adl::drop_range<subrange_detail::subrange_reference_t<decltype(begin.get_range())>>(begin.get_range(), tc_move_if_owned(begin).get_index());
			}
		} else {
			return no_adl::iterator_range(
				subrange_detail::make_non_null_border(tc_move_if_owned(begin)),
				subrange_detail::make_non_null_border(tc_move_if_owned(end))
			);
		}
	}

	template<bool bOnlyDeduce = false, typename Rng, typename It, typename Sentinel>
	[[nodiscard]] constexpr auto slice(Rng&& rng, It&& begin, Sentinel&& end) noexcept {
		if constexpr (!std::is_lvalue_reference<Rng>::value && requires { tc::take_inplace(rng, tc_move_if_owned(end)); } && requires { tc::drop_inplace</*bAllowLinear*/false>(rng, tc_move_if_owned(begin)); }) {
			// We assume that take does not invalidate iterators before the take end.
			tc::take_inplace(rng, tc_move_if_owned(end));
			tc::drop_inplace</*bAllowLinear*/false>(rng, tc_move_if_owned(begin));
			return tc_move_if_owned(rng);
		} else {
			return subrange_detail::make_subrange(tc_move_if_owned(rng), tc_move_if_owned(begin), tc_move_if_owned(end));
		}
	}

	namespace subrange_detail::no_adl {
		template<typename Begin, typename End>
		struct slice_t_impl {
			using type = decltype(tc::slice(std::declval<Begin>(), std::declval<End>()));
		};

		template<typename Rng>
		struct slice_t_from_range {};

		template<typename Rng> requires requires { typename tc::iterator_t<Rng>; }
		struct slice_t_from_range<Rng> {
			using type = decltype(tc::slice</* bOnlyDeduce */true>(std::declval<Rng>(), std::declval<tc::iterator_t<Rng>>(), std::declval<tc::iterator_t<Rng>>()));
		};

		template<typename Rng>
		struct slice_t_impl<Rng, void>: slice_t_from_range<Rng> {
		};
	}
	template<typename RngOrBegin, typename End = void>
	using slice_t = typename subrange_detail::no_adl::slice_t_impl<RngOrBegin, End>::type;

	template<bool bOnlyDeduce = false, typename Rng, typename It>
	[[nodiscard]] TC_DEBUGINLINE constexpr decltype(auto) take(Rng&& rng, It&& it) noexcept {
		if constexpr (tc::end_sentinel_of<tc::decay_t<It>, Rng>) {
			return tc_move_if_owned(rng);
		} else if constexpr (tc::inplace_modifiable<Rng> && requires(tc::decay_t<Rng>& rng) { tc::take_inplace(rng, tc_move_if_owned(it)); }) {
			return tc_modified(tc_move_if_owned(rng), tc::take_inplace(_, tc_move_if_owned(it)));
		} else {
			return subrange_detail::make_subrange<bOnlyDeduce>(tc_move_if_owned(rng), subrange_detail::begin_tag, tc_move_if_owned(it));
		}
	}
	template<typename Rng>
	using take_t = std::remove_cvref_t<decltype(tc::take</* bOnlyDeduce */true>(std::declval<Rng>(), std::declval<tc::iterator_t<Rng>>()))>;

	template<bool bOnlyDeduce = false, typename Rng, typename It>
	[[nodiscard]] TC_DEBUGINLINE constexpr decltype(auto) drop(Rng&& rng, It&& it) noexcept {
		if constexpr (tc::end_sentinel_of<tc::decay_t<It>, Rng>) {
			return tc::empty_range();
		} else if constexpr ((tc::actual_char_ptr<tc::decay_t<Rng>> || tc::inplace_modifiable<Rng>) && requires(tc::decay_t<Rng>& rng) { tc::drop_inplace</*bAllowLinear*/false>(rng, tc_move_if_owned(it)); }) {
			return tc_modified(tc_move_if_owned(rng), tc::drop_inplace</*bAllowLinear*/false>(_, tc_move_if_owned(it)));
		} else {
			return subrange_detail::make_subrange<bOnlyDeduce>(tc_move_if_owned(rng), tc_move_if_owned(it), subrange_detail::end_tag);
		}
	}
	template<typename Rng>
	using drop_t = std::remove_cvref_t<decltype(tc::drop</* bOnlyDeduce */true>(std::declval<Rng>(), std::declval<tc::iterator_t<Rng>>()))>;

	// Returns a range that can be used with `tc::take/drop_inplace`.
	template<tc::range_with_iterators Rng>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto sliceable(Rng&& rng) return_ctor_MAYTHROW(tc::slice_t<Rng>, (tc_move_if_owned(rng)))
	template<tc::range_with_iterators Rng>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto takeable(Rng&& rng) return_ctor_MAYTHROW(tc::take_t<Rng>, (tc_move_if_owned(rng)))
	template<tc::range_with_iterators Rng>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto droppable(Rng&& rng) return_ctor_MAYTHROW(tc::drop_t<Rng>, (tc_move_if_owned(rng)))

	template<typename T>
	[[nodiscard]] TC_MSVC_WORKAROUND_CONSTEVAL auto make_empty_range() noexcept {
		return tc::slice(std::add_pointer_t<T>(), std::add_pointer_t<T>());
	}

	//-------------------------------------------------------------------------------------------------------------------------
	// make counted range

	template<typename It, typename Count>
	[[nodiscard]] constexpr auto counted(It const& it, Count&& count) noexcept {
		static_assert(!std::is_array<It>::value, "use tc::begin_next<tc::return_take>(array, count)");
		return tc::slice(it, it + tc_move_if_owned(count));
	}
	// We treat arrays with unknown bound as pointers, not as ranges of unknown size.
	template<typename T, typename Count>
	[[nodiscard]] constexpr auto counted(T(&at)[], Count&& count) return_decltype_noexcept(
		tc::counted(std::addressof(at[0]), tc_move_if_owned(count))
	)
	// The WinAPI uses arrays of size 1 to emulate flexible array members; treat them as a pointer, not as a range of size 1.
	template<typename T, typename Count>
	[[nodiscard]] constexpr auto counted(T (&at)[1], Count&& count) return_decltype_noexcept(
		tc::counted(std::addressof(at[0]), tc_move_if_owned(count))
	)

	template<tc::actual_char T, std::size_t N>
	[[nodiscard]] constexpr auto as_array(T (&at)[N]) return_decltype_noexcept(
		tc::counted(std::addressof(at[0]), N)
	)

	////////////////////////////////
	// begin_next/end_prev
	template<tc::range_with_iterators Rng>
	[[nodiscard]] constexpr auto end_iterator(Rng&& rng) noexcept {
		if constexpr (tc::common_range<Rng>) {
			return tc::end(rng);
		} else {
			static_assert(!tc::has_size<Rng> || !requires(tc::iterator_t<Rng>& it, std::iter_difference_t<decltype(it)> n) { it += n; }, "why is this range not common?");
			auto it = tc::begin(rng);
			while (it != tc::end(rng)) {
				++it;
			}
			return it;
		}
	}

	template<typename RangeReturn, tc::range_with_iterators Rng, typename N = int>
	[[nodiscard]] constexpr auto linear_begin_next(
		Rng&& rng,
		N n = 1
	) noexcept {
		_ASSERTDEBUG(0 <= n);
		if constexpr (tc::has_size<Rng> && requires(tc::iterator_t<Rng>& it, std::iter_difference_t<decltype(it)> n) { it += n; }) {
			if(n <= tc::size(rng)) {
				return RangeReturn::pack_border(tc::begin(rng) + static_cast<std::iter_difference_t<tc::iterator_t<Rng>>>(n) /* no bounds checking necessary */, tc_move_if_owned(rng));
			} else {
				return RangeReturn::pack_no_border(tc_move_if_owned(rng));
			}
		} else if constexpr (TC_IF_DEBUG(false &&) RangeReturn::allowed_if_always_has_border && requires(tc::iterator_t<Rng>& it, std::iter_difference_t<decltype(it)> n) { it += n; }) {
			return RangeReturn::pack_border(tc::begin(rng) + static_cast<std::iter_difference_t<tc::iterator_t<Rng>>>(n) /* no bounds checking necessary */, tc_move_if_owned(rng));
		} else {
			auto it = tc::begin(rng);
			auto const itBound = tc::end(rng);
			while (0 < n) {
				if (it == itBound) {
					return RangeReturn::pack_no_border(tc_move_if_owned(rng), tc_move(it));
				}
				--n;
				++it;
			}
			return RangeReturn::pack_border(tc_move(it), tc_move_if_owned(rng));
		}
	}

	template<typename RangeReturn, tc::range_with_iterators Rng, typename N = int>
	[[nodiscard]] constexpr auto begin_next(
		Rng&& rng,
		N const n = 1
	) noexcept {
		if constexpr (!requires(tc::iterator_t<Rng>& it, std::iter_difference_t<decltype(it)> n) { it += n; } || (!tc::has_size<Rng> && !RangeReturn::allowed_if_always_has_border)) {
			_ASSERTNOTIFY(n <= 2);
		}
		return tc::linear_begin_next<RangeReturn>(tc_move_if_owned(rng), n);
	}

	template<typename RangeReturn, tc::range_with_iterators Rng, typename N = int>
	[[nodiscard]] constexpr auto linear_end_prev(
		Rng&& rng,
		N n = 1
	) noexcept {
		_ASSERTDEBUG(0 <= n);
		if constexpr (tc::has_size<Rng> && requires(tc::iterator_t<Rng>& it, std::iter_difference_t<decltype(it)> n) { it -= n; }) {
			if (n <= tc::size(rng)) {
				return RangeReturn::pack_border(tc::end_iterator(rng) - static_cast<std::iter_difference_t<tc::iterator_t<Rng>>>(n) /* no bounds checking necessary */, tc_move_if_owned(rng));
			} else {
				return RangeReturn::pack_no_border(tc_move_if_owned(rng));
			}
		} else {
			auto it = tc::end_iterator(rng);
			auto const itBound = tc::begin(rng);
			while (0 < n) {
				if (it == itBound) {
					return RangeReturn::pack_no_border(tc_move_if_owned(rng));
				}
				--n;
				--it;
			}
			return RangeReturn::pack_border(it, tc_move_if_owned(rng));
		}
	}

	template<typename RangeReturn, tc::range_with_iterators Rng, typename N = int>
		requires tc::common_range<Rng> // without it, even `n = 1` is linear
	[[nodiscard]] constexpr auto end_prev(
		Rng&& rng,
		N const n = 1
	) noexcept {
		if constexpr (!tc::has_size<Rng> || !requires(tc::iterator_t<Rng>& it, std::iter_difference_t<decltype(it)> n) { it -= n; }) {
			_ASSERTNOTIFY(n <= 2);
		}
		return tc::linear_end_prev<RangeReturn>(tc_move_if_owned(rng), n);
	}

	////////////////////////////////////////////////////////////////////////////////////
	// take/drop_*_first/last_n

	template<typename Cont, typename N = int>
	constexpr void take_first_inplace(Cont& cont, N const n = 1) noexcept {
		tc::take_inplace(cont, tc::begin_next<tc::return_border>(cont, n));
	}

	namespace take_first_detail {
		TC_DEFINE_ENUM(ETakePred, etakepred,
			(TAKEANDCONTINUE)
			(TAKEANDBREAK)
			(DONTTAKE)
		)
		namespace no_adl {
			template< typename Sink, typename TakePred >
			struct take_first_sink /*final*/ {
				static_assert(tc::decayed<Sink>);
				static_assert(tc::decayed<TakePred>);

				template<typename Sink2>
				constexpr take_first_sink(Sink2&& sink, TakePred& takepred, tc::break_or_continue& boc) noexcept
					: m_sink(tc_move_if_owned(sink))
					, m_takepred(takepred)
					, m_boc(boc)
				{}

				template< typename T >
				constexpr auto operator()(T&& t) const& noexcept(noexcept(tc::yield(m_sink, tc_move_if_owned(t)))) -> tc::common_type_t<
					decltype(tc::yield(std::declval<Sink const&>(), std::declval<T>())),
					tc::constant<tc::break_>
				> {
					auto const Take=[&]() MAYTHROW { return tc::yield(m_sink, tc_move_if_owned(t)); };
					switch_no_default(m_takepred.take(t)) {
						case etakepredTAKEANDCONTINUE: {
							auto boc=Take(); // MAYTHROW
							m_boc=boc;
							return boc; // allow return type to be tc::constant<tc::break_> if possible
						}
						case etakepredTAKEANDBREAK:
							m_boc=Take(); // MAYTHROW
							return tc::constant<tc::break_>();
						case etakepredDONTTAKE:
							m_boc=tc::continue_;
							return tc::constant<tc::break_>();
					}
				}

				template< typename Rng >
				constexpr auto chunk(Rng&& rng) const& noexcept(
					noexcept(tc::continue_if_not_break(tc::mem_fn_chunk(), m_sink, tc::take(tc_move_if_owned(rng), m_takepred.take_range(rng).first)))
				) -> tc::common_type_t<
					decltype(tc::continue_if_not_break(tc::mem_fn_chunk(), std::declval<Sink const&>(), tc::take(std::declval<Rng>(), tc::begin(std::declval<Rng&>())))),
					tc::constant<tc::break_>
				> {
					tc_auto_cref(pairitetakepred, m_takepred.take_range(rng)); // MAYTHROW
					auto boc=tc::continue_if_not_break(tc::mem_fn_chunk(), m_sink, tc::take(tc_move_if_owned(rng), pairitetakepred.first)); // MAYTHROW
					m_boc=boc;
					switch_no_default(pairitetakepred.second) {
						case etakepredTAKEANDCONTINUE: return boc;
						case etakepredTAKEANDBREAK: return tc::constant<tc::break_>();
					}
				}

			private:
				TC_NO_UNIQUE_ADDRESS Sink m_sink;
				TakePred& m_takepred;
				tc::break_or_continue& m_boc;
			};

			struct take_first_pred {
				explicit constexpr take_first_pred(std::size_t nCount) noexcept
					: m_nCount(VERIFYPRED(nCount, 0<_))
				{}

				constexpr ETakePred take(tc::unused) & noexcept {
					--VERIFYPRED(m_nCount, 0<_);
					return may_continue();
				}

				template<typename Rng>
				constexpr auto take_range(Rng /*const*/& rng) & noexcept(
					noexcept(tc::advance_forward_bounded(tc::as_lvalue(tc::begin(rng)), m_nCount, tc::end(rng)))
				) {
					auto it=tc::begin(rng); // MAYTHROW
					m_nCount-=tc::advance_forward_bounded(it, m_nCount, tc::end(rng)); // MAYTHROW
					return std::make_pair(it, may_continue());
				}

			protected:
				constexpr ETakePred may_continue() const& noexcept {
					return 0<m_nCount ? etakepredTAKEANDCONTINUE : etakepredTAKEANDBREAK;
				}

				std::size_t m_nCount;
			};
		}
	}

	namespace take_first_adaptor_adl {
		template< typename TakePred, bool bTruncate, typename Rng >
		struct take_first_adaptor : tc::range_adaptor_base_range<Rng>, tc::range_output_from_base_range {
			TC_DEBUGINLINE constexpr take_first_adaptor(Rng&& rng, std::size_t const n) noexcept
				: take_first_adaptor::range_adaptor_base_range(aggregate_tag, tc_move_if_owned(rng)), m_n(n)
			{
				static_assert(!tc::range_with_iterators<Rng>);
			}

			template<tc::reference_derived_from<take_first_adaptor> Self, typename Sink>
			friend constexpr auto for_each_impl(Self&& self, Sink&& sink) noexcept(noexcept(
				tc::for_each(
					tc_move_if_owned(self).base_range(),
					tc::take_first_detail::no_adl::take_first_sink<tc::decay_t<decltype(sink)>, TakePred>(tc_move_if_owned(sink), std::declval<TakePred&>(), std::declval<tc::break_or_continue&>())
				)
			)) {
				if(0<self.m_n) {
					TakePred takepred(self.m_n);
					tc::break_or_continue boc;
					if(tc::break_==tc::for_each(
						tc_move_if_owned(self).base_range(),
						tc::take_first_detail::no_adl::take_first_sink<tc::decay_t<decltype(sink)>, TakePred>(tc_move_if_owned(sink), takepred, boc)
					)) { // MAYTHROW
						return VERIFYINITIALIZED(boc);
					} else { // boc won't be initialized if rng is empty
						_ASSERT(bTruncate);
					}
				}
				return tc::continue_;
			}
		private:
			std::size_t m_n;
		};
	}

	template< std::same_as<tc::return_take> RangeReturn, typename Rng> requires (!tc::range_with_iterators<Rng>)
	[[nodiscard]] TC_DEBUGINLINE constexpr auto begin_next(Rng&& rng, std::size_t n=1) noexcept {
		return tc::take_first_adaptor_adl::take_first_adaptor<take_first_detail::no_adl::take_first_pred, /*bTruncate*/ false, Rng>(tc_move_if_owned(rng), n);
	}

	template< std::same_as<tc::return_take_or_all> RangeReturn, typename Rng> requires (!tc::range_with_iterators<Rng>)
	[[nodiscard]] TC_DEBUGINLINE constexpr auto begin_next(Rng&& rng, std::size_t n=1) noexcept {
		return tc::take_first_adaptor_adl::take_first_adaptor<take_first_detail::no_adl::take_first_pred, /*bTruncate*/ true, Rng>(tc_move_if_owned(rng), n);
	}

	template<typename Cont, typename N>
	constexpr void drop_first_inplace(Cont& cont, N const n) noexcept {
		tc::drop_inplace(cont, tc::begin_next<tc::return_border>(cont, n));
	}

	template< typename Cont >
	constexpr void drop_first_inplace(Cont& cont) noexcept {
		if constexpr( tc::has_mem_fn_pop_front<Cont> ) {
			cont.pop_front();
		} else {
			tc::drop_inplace(cont, tc::begin_next<tc::return_border>(cont));
		}
	}

	namespace no_adl {
		template< typename Sink >
		struct drop_first_sink /*final*/ {
			static_assert(tc::decayed<Sink>);

			template<typename Sink2>
			constexpr drop_first_sink(Sink2&& sink, std::size_t& nCount) noexcept
				: m_sink(tc_move_if_owned(sink))
				, m_nCount(nCount)
			{}

			template< typename T >
			constexpr auto operator()(T&& t) const& noexcept(noexcept(tc::yield(m_sink, tc_move_if_owned(t)))) -> tc::common_type_t<
				tc::constant<tc::continue_>,
				decltype(tc::yield(std::declval<Sink const&>(), std::declval<T>()))
			> {
				if(0<m_nCount) {
					--m_nCount;
					return tc::constant<tc::continue_>();
				} else {
					return tc::yield(m_sink, tc_move_if_owned(t)); // MAYTHROW
				}
			}

			template< typename Rng >
			constexpr auto chunk(Rng&& rng) const& noexcept(noexcept(
				m_sink.chunk(tc::drop(tc_move_if_owned(rng), tc::begin(rng)))
			)) -> tc::common_type_t<
				tc::constant<tc::continue_>,
				decltype(tc::continue_if_not_break(tc::mem_fn_chunk(), std::declval<Sink const&>(), tc::drop(std::declval<Rng>(), tc::begin(std::declval<Rng&>()))))
			> {
				auto it=tc::begin(rng);
				m_nCount-=tc::advance_forward_bounded(it, m_nCount, tc::end(rng));
				if(0<m_nCount) {
					_ASSERTE(tc::end(rng)==it);
					return tc::constant<tc::continue_>();
				} else {
					return tc::continue_if_not_break(tc::mem_fn_chunk(), m_sink, tc::drop(tc_move_if_owned(rng), tc_move(it))); // MAYTHROW
				}
			}

		private:
			TC_NO_UNIQUE_ADDRESS Sink m_sink;
			std::size_t& m_nCount;
		};
	}

	namespace drop_first_adaptor_adl {
		template<typename Rng>
		struct drop_first_adaptor : tc::range_adaptor_base_range<Rng>, tc::range_output_from_base_range {
			constexpr drop_first_adaptor(Rng&& rng, std::size_t const n) noexcept
				: drop_first_adaptor::range_adaptor_base_range(aggregate_tag, tc_move_if_owned(rng)), m_n(n) {}

			template<tc::reference_derived_from<drop_first_adaptor> Self, typename Sink>
			friend constexpr auto for_each_impl(Self&& self, Sink&& sink) noexcept(noexcept(
				tc::for_each(tc_move_if_owned(self).base_range(), no_adl::drop_first_sink<tc::decay_t<decltype(sink)>>(tc_move_if_owned(sink), std::declval<tc::decay_t<decltype(self.m_n)>&>()))
			)) {
				auto nCount=self.m_n;
				auto boc=tc::for_each(tc_move_if_owned(self).base_range(), no_adl::drop_first_sink<tc::decay_t<decltype(sink)>>(tc_move_if_owned(sink), nCount)); // MAYTHROW
				_ASSERTEQUAL(nCount, 0);
				return boc;
			}
		private:
			std::size_t m_n;
		};
	}

	template< std::same_as<tc::return_drop> RangeReturn, typename Rng> requires (!tc::range_with_iterators<Rng>)
	[[nodiscard]] constexpr auto begin_next(Rng&& rng, std::size_t const n=1) noexcept {
		return tc::drop_first_adaptor_adl::drop_first_adaptor<Rng>(tc_move_if_owned(rng), n);
	}

	template<typename Cont, typename N = int>
	constexpr void take_last_inplace(Cont& cont, N const n = 1) noexcept {
		tc::drop_inplace(cont, tc::end_prev<tc::return_border>(cont, n));
	}

	template<typename Cont, typename N>
	constexpr void drop_last_inplace(Cont& cont, N const n) noexcept {
		tc::take_inplace(cont, tc::end_prev<tc::return_border>(cont, n));
	}

	template< typename Cont>
	constexpr void drop_last_inplace(Cont& cont) noexcept {
		if constexpr( tc::has_mem_fn_pop_back<Cont> ) {
			cont.pop_back();
		} else {
			tc::take_inplace(cont, tc::end_prev<tc::return_border>(cont));
		}
	}

	//-------------------------------------------------------------------------------------------------------------------------
	// take_first_truncate...

	template<typename Cont, typename N>
	void take_first_truncate_inplace(Cont& rng, N const n) noexcept {
		auto it=tc::begin(rng);
		tc::advance_forward_bounded(it, n, tc::end(rng));
		tc::take_inplace(rng, tc_move(it));
	}


	//-------------------------------------------------------------------------------------------------------------------------
	// span
	template<typename T>
	using span = no_adl::iterator_range<T*>;

	// get a consecutive block of memory from range and return an iterator_range of pointers
	template<tc::contiguous_range Rng>
		requires tc::safely_convertible_to<Rng&&, no_adl::iterator_range<tc::ptr_iterator_t<Rng>>>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto as_span(Rng&& rng) noexcept 
		-> no_adl::iterator_range<tc::ptr_iterator_t<Rng>>
	{
		return tc_move_if_owned(rng);
	}

	// returns the longest contiguous slice beginning at `begin` not exceeding `end`
	namespace contiguous_slice_default {
		template<typename It>
			requires std::contiguous_iterator<It>
		[[nodiscard]] constexpr auto contiguous_slice_impl(It const& begin, It const& end) noexcept {
			return tc::slice(begin, end);
		}

		template<typename It, std::sentinel_for<It> Sentinel>
			requires std::contiguous_iterator<It>
		[[nodiscard]] constexpr auto contiguous_slice_impl(It const& begin, Sentinel const& end) noexcept {
			if constexpr (std::sized_sentinel_for<Sentinel, It>) {
				return tc::slice(begin, begin + (end - begin));
			} else {
				return tc::slice(begin, end);
			}
		}
	}
	TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(contiguous_slice)

	template<typename It, typename Sentinel = It>
	concept has_contiguous_slice = requires(It const& begin, Sentinel const& end) { tc::contiguous_slice(begin, end); };

	//-------------------------------------------------------------------------------------------------------------------------
	// range common reference
	namespace common_iterator_range_detail::no_adl {
		template<typename Rng1, typename Rng2>
		struct common_iterator_range {};

		template<typename Rng1, typename Rng2>
		using make_common_iterator_range_t = tc::slice_t<
			tc::common_type_t<tc::iterator_t<Rng1>, tc::iterator_t<Rng2>>,
			tc::common_type_t<tc::sentinel_t<Rng1>, tc::sentinel_t<Rng2>>
		>;
		// Rng have common iterator
		template<typename Rng1, typename Rng2>
			requires tc::safely_constructible_from<make_common_iterator_range_t<Rng1, Rng2>, Rng1>
				&& tc::safely_constructible_from<make_common_iterator_range_t<Rng1, Rng2>, Rng2>
		struct common_iterator_range<Rng1, Rng2> {
			using type = make_common_iterator_range_t<Rng1, Rng2>;
		};

		template<typename Rng1, typename Rng2>
		using make_common_ptr_iterator_range_t = tc::slice_t<
			tc::common_type_t<tc::ptr_iterator_t<Rng1>, tc::ptr_iterator_t<Rng2>>,
			tc::common_type_t<tc::ptr_iterator_t<Rng1>, tc::ptr_iterator_t<Rng2>>
		>;
		// Rng have common pointer iterator
		template<typename Rng1, typename Rng2>
			requires (!requires { typename make_common_iterator_range_t<Rng1, Rng2>; })
				&& tc::safely_constructible_from<make_common_ptr_iterator_range_t<Rng1, Rng2>, Rng1>
				&& tc::safely_constructible_from<make_common_ptr_iterator_range_t<Rng1, Rng2>, Rng2>
		struct common_iterator_range<Rng1, Rng2> {
			using type = make_common_ptr_iterator_range_t<Rng1, Rng2>;
		};

		// special case: empty_range
		template<typename Rng, typename EmptyRng> requires
			tc::safely_convertible_to<Rng&&, tc::slice_t<tc::iterator_t<Rng>, tc::sentinel_t<Rng>>> &&
			std::same_as<std::remove_cvref_t<EmptyRng>, tc::empty_range> &&
			tc::safely_constructible_from<tc::slice_t<tc::iterator_t<Rng>, tc::sentinel_t<Rng>>, tc::empty_range>
		struct common_iterator_range<Rng, EmptyRng> {
			using type = tc::slice_t<tc::iterator_t<Rng>, tc::sentinel_t<Rng>>;
		};
	}
	namespace no_adl {
		// If T0 and T1 have a common iterator range, that is their common reference.
		// Note that if both are char pointer, we would have an infinite recursion, because `common_iterator_range` delegates to the common type of the iterators which are char pointers.
		template <typename T0, typename T1, template<typename> typename T0Qual, template<typename> typename T1Qual> requires
			(!tc::actual_char_ptr<T0> || !tc::actual_char_ptr<T1>) &&
			(!tc::optional_instance<T0>) &&
			(!tc::optional_instance<T1>) &&
			requires { typename common_iterator_range_detail::no_adl::common_iterator_range<T0Qual<T0>, T1Qual<T1>>::type; }
		struct common_reference_impl<T0, T1, T0Qual, T1Qual> : common_iterator_range_detail::no_adl::common_iterator_range<T0Qual<T0>, T1Qual<T1>> {};

		// We need to handle take_range and drop_range specially as the aggregating case would not allow construction of a non-aggregating iterator_range.
		// The common reference is a slice_t of the underlying common reference.
		// This is either a no_adl::slice_range or a no_adl::iterator_range, depending on whether we need to aggregate the underlying ranges.
		template<typename Rng0, typename Rng1, template<typename> typename Rng0Qual, template<typename> typename Rng1Qual> requires
			std::same_as<Rng0Qual<take_range<Rng0>>, take_range<Rng0>> &&
			std::same_as<Rng1Qual<drop_range<Rng1>>, drop_range<Rng1>> &&
			requires { typename tc::common_reference_t<Rng0, Rng1>; }
		struct common_reference_impl<take_range<Rng0>, drop_range<Rng1>, Rng0Qual, Rng1Qual> {
			using type = tc::slice_t<tc::common_reference_t<Rng0, Rng1>>;
		};

		// (We don't need to handle slice_range + take/drop_range as that is already handled by the default common type).
	}
}
