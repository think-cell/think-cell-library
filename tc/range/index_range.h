// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../base/type_traits_fwd.h"
#include "../base/as_lvalue.h"
#include "../base/reference_or_value.h"
#include "../base/static_polymorphism.h"
#include "../base/has_xxx.h"
#include "../algorithm/break_or_continue.h"
#include "../container/container_traits.h"

#include <boost/mpl/has_xxx.hpp>
#include <type_traits>

namespace tc {

	/////////////////////////////////////////////
	// required for all index ranges
	TC_HAS_EXPR(index, (Rng), std::declval<typename std::decay_t<Rng>::tc_index>())

	namespace no_adl {
		template<typename Rng>
		struct index final {
			static_assert( !std::is_reference<Rng>::value );
			using type=tc::iterator_t<Rng>;
		};

		template<tc::has_index Rng>
		struct index<Rng> final  {
			static_assert( !std::is_reference<Rng>::value );
			using type=typename Rng::tc_index;
		};

		template<typename Rng>
		using index_t=typename index<std::remove_reference_t<Rng>>::type;
		
	}
	using no_adl::index_t;

	template<typename Rng> requires
		(!tc::has_index<Rng>) &&
		tc::borrowed_range<Rng>
	TC_DEBUGINLINE constexpr decltype(auto) begin_index(Rng&& rng) return_requires_MAYTHROW(
		tc::begin(rng)
	)

	template<tc::has_index Rng>
	TC_DEBUGINLINE constexpr decltype(auto) begin_index(Rng&& rng) return_requires_MAYTHROW(
		rng.begin_index()
	)

	template <typename Rng>
	concept index_range
		= tc::range_with_iterators<Rng> || (tc::has_index<Rng> && requires(Rng&& rng) { tc::begin_index(tc_move_if_owned(rng)); });

	template<typename Rng> requires
		(!tc::has_index<Rng>) &&
		tc::common_range<Rng> && // must appear after (!tc::has_index<Rng>)
		tc::borrowed_range<Rng>
	TC_DEBUGINLINE constexpr decltype(auto) end_index(Rng&& rng) return_requires_MAYTHROW(
		tc::end(rng)
	)

	template<tc::has_index Rng>
	TC_DEBUGINLINE constexpr decltype(auto) end_index(Rng&& rng) return_requires_MAYTHROW(
		rng.end_index()
	)

	template<typename Rng, typename It>
		requires (!tc::has_index<Rng>)
	TC_DEBUGINLINE constexpr bool at_end_index(Rng const& rng, It const& it) return_MAYTHROW(
		tc::end(rng) == it
	)

	template<tc::has_index Rng, typename Index>
	TC_DEBUGINLINE constexpr bool at_end_index(Rng const& rng, Index const& idx) return_MAYTHROW(
		rng.at_end_index(idx)
	)

	namespace use_iter_move_on_xvalue_dereference_index_default {
		template<typename Cont> requires (
			tc::appendable_sequence_container<Cont> ||
			tc::instance_ta<Cont, std::array> ||
			std::is_array<Cont>::value ||
			tc::extractable_range<Cont>
		)
		consteval auto use_iter_move_on_xvalue_dereference_index_impl(Cont const&&) { return tc::constant<true>(); }
	}
	TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(use_iter_move_on_non_borrowed_xvalue_dereference_index, use_iter_move_on_xvalue_dereference_index)

	template<typename Rng>
	bool constexpr use_iter_move_on_xvalue_dereference_index = decltype(tc::use_iter_move_on_non_borrowed_xvalue_dereference_index(std::declval<Rng>()))::value;

	template<tc::borrowed_range Rng>
	bool constexpr use_iter_move_on_xvalue_dereference_index<Rng> = false;

	namespace dereference_index_detail {
		template<typename Rng, typename It>
		TC_DEBUGINLINE constexpr decltype(*std::declval<It>()) dereference(It&& it) noexcept(
			tc::nothrow_dereferenceable<It> &&
			tc::nothrow_constructible_from<decltype(*std::declval<It>()), decltype(*tc_move_if_owned(it))>
		) {
			static_assert(!tc::has_index<Rng>);
			return *tc_move_if_owned(it);
		}

		template<typename Rng> requires tc::use_iter_move_on_xvalue_dereference_index<Rng>
		TC_DEBUGINLINE constexpr decltype(auto) dereference(auto&& it) code_return_MAYTHROW(
			static_assert(!tc::has_index<Rng>);,
			std::ranges::iter_move(tc_move_if_owned(it))
		)

		template<typename Rng>
		using reference_t = decltype(tc::dereference_index_detail::dereference<Rng>(std::declval<tc::iterator_t<Rng>&>()));
	}

	template<typename Rng, typename It, std::enable_if_t<!tc::has_index<Rng>, int> = 0>
	TC_DEBUGINLINE constexpr auto dereference_index(Rng&& rng, It&& it) return_specifier_MAYTHROW(
		TC_FWD(
			-> boost::mp11::mp_eval_if_c<
				tc::safely_convertible_to<
					decltype(tc::dereference_index_detail::dereference<Rng>(std::declval<It>())),
					tc::dereference_index_detail::reference_t<Rng>
				>,
				tc::dereference_index_detail::reference_t<Rng>,
				tc::decay_t, tc::dereference_index_detail::reference_t<Rng>
			>
		),
		tc::dereference_index_detail::dereference<Rng>(tc_move_if_owned(it))
	)

	template<tc::has_index Rng, typename Index>
	TC_DEBUGINLINE constexpr auto dereference_index(Rng&& rng, Index&& idx) return_decltype_allow_xvalue_MAYTHROW(
		tc_move_if_owned(rng).dereference_index(tc_move_if_owned(idx))
	)

	template<typename Rng>
	using range_element_reference_t = decltype(tc::dereference_index(std::declval<Rng>(), std::declval<tc::index_t<std::remove_reference_t<Rng>>>()));

	template<typename Rng, typename It>
		requires (!tc::has_index<Rng>)
	TC_DEBUGINLINE constexpr void increment_index(Rng const&, It& it) noexcept(tc::nothrow_incrementable<It&>) {
		++it;
	}

	template<tc::has_index Rng, typename Index>
	TC_DEBUGINLINE constexpr void increment_index(Rng const& rng, Index& idx) return_MAYTHROW(
		rng.increment_index(idx)
	)

	TC_HAS_EXPR(end_index, (Rng), tc::end_index(std::declval<Rng const&>()));

	TC_HAS_MEM_FN_XXX_CONCEPT_DEF(base_range, &)
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF(border_base_index, const&, std::declval<typename T::tc_index &>())
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF(element_base_index, const&, std::declval<typename T::tc_index &>())

	namespace no_adl {
		template<typename Rng>
		struct has_stashing_index : is_stashing_element<index_t<Rng>> {
			static_assert( !std::is_reference<Rng>::value );
		};

		template<tc::has_index Rng>
		struct has_stashing_index<Rng> : tc::constant<Rng::c_bHasStashingIndex()>  {
			static_assert( !std::is_reference<Rng>::value );
		};
	}
	using no_adl::has_stashing_index;

	/////////////////////////////////////////////
	// stable index range
	// If `tc::stable_index_on_move<Rng>`, `Rng` has indices and an index is not invalidated when the `Rng` object is moved.
	// This is true for:
	// * borrowed ranges, where the iterator indices are completely decoupled from `Rng` anyway
	// * `std::vector` (but not `std::string` due to SSO)
	// * ...
	template <typename Rng>
	auto constexpr enable_stable_index_on_move = false;

	template <typename Rng>
	concept stable_index_on_move
		= tc::index_range<Rng> && (std::is_lvalue_reference<Rng>::value || enable_stable_index_on_move<std::remove_cvref_t<Rng>>);

	template <typename Rng> requires tc::borrowed_range<Rng>
	constexpr auto enable_stable_index_on_move<Rng> = true;
	template <typename T, typename Alloc>
	constexpr auto enable_stable_index_on_move<std::vector<T, Alloc>> = true; // end iterator is not guaranteed by the standard but we assume it's still valid

	/////////////////////////////////////////////
	// bidirectional index ranges

	template<typename Rng, typename It>
		requires (!tc::has_index<Rng>)
	TC_DEBUGINLINE constexpr auto decrement_index(Rng const&, It& it) return_decltype_MAYTHROW(
		tc::discard(--it)
	)

	template<tc::has_index Rng, typename Index>
	TC_DEBUGINLINE constexpr auto decrement_index(Rng const& rng, Index& idx) return_decltype_MAYTHROW(
		rng.decrement_index(idx)
	)

	TC_HAS_MEM_FN_XXX_CONCEPT_DEF(decrement_index, const&, std::declval<typename T::tc_index &>())
	TC_HAS_EXPR(decrement_index, (Rng), tc::decrement_index(std::declval<Rng const&>(), std::declval<index_t<Rng>&>()))

	/////////////////////////////////////////////
	// index ranges with distance

	template<typename Rng, typename ItLhs, typename ItRhs>
		requires (!tc::has_index<Rng>)
	TC_DEBUGINLINE constexpr auto distance_to_index(Rng const&, ItLhs const& itLhs, ItRhs const& itRhs) return_decltype_MAYTHROW(
		itRhs - itLhs
	)

	template<tc::has_index Rng, typename IndexLhs, typename IndexRhs>
	TC_DEBUGINLINE constexpr auto distance_to_index(Rng const& rng, IndexLhs const& idxLhs, IndexRhs const& idxRhs) return_decltype_MAYTHROW(
		rng.distance_to_index(idxLhs,idxRhs)
	)

	TC_HAS_MEM_FN_XXX_CONCEPT_DEF(distance_to_index, const&, std::declval<typename T::tc_index const&>(), std::declval<typename T::tc_index const&>())
	TC_HAS_EXPR(distance_to_index, (Rng), tc::distance_to_index(std::declval<Rng const&>(), std::declval<index_t<Rng> const&>(), std::declval<index_t<Rng> const&>()));

	// It avoids extra SFINAE constraints if `tc::distance_to_index_t` exists even if `tc::distance_to_index` does not.
	// This is similar to how `std::iter_difference_t` exists for all iterators.
	namespace distance_to_index_detail {
		template<typename Rng, typename IndexLhs, typename IndexRhs>
		using distance_to_index_t = decltype(tc::distance_to_index(std::declval<Rng const&>(), std::declval<IndexLhs const&>(), std::declval<IndexRhs const&>()));
	}
	template<typename Rng, typename IndexLhs = tc::index_t<Rng>, typename IndexRhs = IndexLhs>
	using distance_to_index_t = boost::mp11::mp_eval_or<std::ptrdiff_t, distance_to_index_detail::distance_to_index_t, Rng, IndexLhs, IndexRhs>;

	/////////////////////////////////////////////
	// random access index ranges

	template<typename Rng, typename It, typename Difference>
		requires (!tc::has_index<Rng>) && requires(It& it, tc::distance_to_index_t<Rng, It> n) { it += n; }
	TC_DEBUGINLINE constexpr void advance_index(Rng const&, It& it, Difference&& d) return_void_MAYTHROW(
		it += tc::make<tc::distance_to_index_t<Rng, It>>(tc_move_if_owned(d))
	)

	template<tc::has_index Rng, typename Index, typename Difference>
	TC_DEBUGINLINE constexpr auto advance_index(Rng const& rng, Index& idx, Difference&& d) return_decltype_MAYTHROW(
		rng.advance_index(idx, tc::make<tc::distance_to_index_t<Rng, Index>>(tc_move_if_owned(d)))
	)

	TC_HAS_MEM_FN_XXX_CONCEPT_DEF(advance_index, const&, std::declval<typename T::tc_index &>(), std::declval<T const&>().distance_to_index(std::declval<typename T::tc_index const&>(), std::declval<typename T::tc_index const&>()))
	TC_HAS_EXPR(advance_index, (Rng), tc::advance_index(std::declval<Rng const&>(), std::declval<index_t<Rng> &>(), std::declval<tc::distance_to_index_t<Rng>>()));


	/////////////////////////////////////////////
	// contiguous index ranges

	template<typename Rng, typename It>
		requires (!tc::has_index<Rng>) && std::contiguous_iterator<std::decay_t<It>>
	TC_DEBUGINLINE constexpr auto index_to_address(Rng&&, It&& it) noexcept {
		return std::to_address(tc_move_if_owned(it));
	}

	template<tc::has_index Rng, typename Index>
	TC_DEBUGINLINE constexpr auto index_to_address(Rng&& rng, Index&& idx) return_decltype_noexcept(
		tc_move_if_owned(rng).index_to_address(tc_move_if_owned(idx))
	)

	TC_HAS_MEM_FN_XXX_CONCEPT_DEF(index_to_address, &&, std::declval<typename T::tc_index>())
	TC_HAS_EXPR(index_to_address, (Rng), tc::index_to_address(std::declval<Rng&&>(), std::declval<index_t<Rng>&&>()))

	/////////////////////////////////////////////
	// index ranges with middle point
	namespace iterator {
		tc_disable_warnings_begin(
			((CLANG)(-Wundefined-inline)) // the warning cannot be silenced by gcc
			((CLANG)(-Wundefined-internal))
		)
		template<typename It> constexpr It middle_point(It const&, It const&) noexcept;
		tc_disable_warnings_end
	}

	template<typename Rng, std::forward_iterator ItLhs, std::forward_iterator ItRhs>
		requires (!tc::has_index<Rng>)
	TC_DEBUGINLINE constexpr void middle_point(Rng const&, ItLhs& itLhs, ItRhs const& itRhs) return_void_MAYTHROW(
		itLhs = tc::iterator::middle_point(tc::as_const(itLhs), itRhs)
	)

	template<tc::has_index Rng, typename IndexLhs, typename IndexRhs >
	TC_DEBUGINLINE constexpr auto middle_point(Rng const& rng, IndexLhs& idxLhs, IndexRhs const& idxRhs) return_decltype_MAYTHROW(
		rng.middle_point(idxLhs,idxRhs)
	)

	TC_HAS_MEM_FN_XXX_CONCEPT_DEF(middle_point, const&, std::declval<typename T::tc_index &>(), std::declval<typename T::tc_index const&>());
	TC_HAS_EXPR(middle_point, (Rng), tc::middle_point(std::declval<Rng const&>(), std::declval<index_t<Rng> &>(), std::declval<index_t<Rng> const&>()));

	/////////////////////////////////////////////
	// make_iterator
	template<typename Rng, typename It > requires (!tc::has_index< std::remove_reference_t<Rng> >)
	TC_DEBUGINLINE constexpr decltype(auto) make_iterator(Rng&&, It&& it) noexcept {
		return tc_move_if_owned(it);
	}

	template<typename Rng, typename Index > requires tc::has_index< std::remove_reference_t<Rng> >
	TC_DEBUGINLINE constexpr decltype(auto) make_iterator(Rng&& rng, Index&& idx) noexcept {
		return tc_move_if_owned(rng).make_iterator(tc_move_if_owned(idx));
	}
}
