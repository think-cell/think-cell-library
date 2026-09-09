// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../base/functors.h"
#include "../base/tag_type.h"
#include "../base/this_type.h"
#include "../range/adjacent_adaptor.h"
#include "../range/make_range.h"
#include "../range/meta.h"
#include "../range/join_framed_adaptor.h"
#include "../range/subrange.h"
#include "../range/unique_range_adaptor.h"
#include "../range/iota_range.h"
#include "../range/concat_adaptor.h"
#include "../range/filter_adaptor.h"

#include "../container/container_traits.h"
#include "../container/container.h" // tc::vector
#include "../container/cont_algorithm.h"
#include "../container/insert.h"
#include "../container/cont_reserve.h"

#include "../storage_for.h"

#include "append.h"
#include "size.h"
#include "element.h"
#include "equal.h"
#include "quantifier.h"
#include "empty.h"
#include "minmax.h"
#include "compare.h"
#include "accumulate.h"
#include "size_bounded.h"
#include "find.h"
#include "filter_inplace.h"
#include "best_element.h"
#include "partition_iterator.h"
#include "partition_range.h"


#include <boost/preprocessor/repetition/enum.hpp>
#include <boost/utility.hpp>

#include <boost/multi_index_container_fwd.hpp>
#include <boost/multi_index/hashed_index_fwd.hpp>
#include <boost/multi_index/ordered_index_fwd.hpp>
#include <boost/intrusive/set.hpp>

#include <type_traits>
#include <set>
#include <map>
#include <utility>
#include <algorithm>

namespace tc {
	namespace no_adl {
		template<typename Less>
		struct less_no_invoke final { // MSVC workaround: not a lambda for shorter symbol names
			Less m_less;
			constexpr bool operator()(auto const& first, auto const& second) const& return_MAYTHROW(
				m_less(first, second)
			)
		};

		template<typename Less>
		struct greater_no_invoke final { // MSVC workaround: not a lambda for shorter symbol names
			Less m_less;
			constexpr bool operator()(auto const& first, auto const& second) const& return_MAYTHROW(
				m_less(second, first)
			)
		};
	}

	template< typename Rng, typename Less = tc::fn_less>
	[[nodiscard]] constexpr bool is_strictly_sorted(Rng const& rng, Less&& less = Less()) MAYTHROW {
		return tc::all_of(tc::adjacent<2>(rng), tc::no_adl::less_no_invoke<tc::decay_t<Less>>{tc_move_if_owned(less)});
	}

	template< typename Rng, typename Less = tc::fn_less>
	[[nodiscard]] constexpr bool is_sorted(Rng const& rng, Less&& less = Less()) MAYTHROW {
		return !tc::any_of(tc::adjacent<2>(rng), tc::no_adl::greater_no_invoke<tc::decay_t<Less>>{tc_move_if_owned(less)});
	}

	/////////////////////////////////////////////////////
	// sort
	template<typename Rng, typename Less = tc::fn_less>
	constexpr void sort_inplace(Rng&& rng, Less&& less = Less()) noexcept(noexcept(less(*tc::begin(rng), *tc::begin(rng)))) {
		if constexpr( tc::has_mem_fn_sort< Rng >) {
			static_assert( std::is_lvalue_reference<Rng>::value );
			rng.sort( tc_move_if_owned(less) );
		} else {
			std::sort( tc::begin(rng), tc::end(rng), tc_move_if_owned(less) );
		}
	}

	template<typename Rng, typename Less = tc::fn_less>
	void stable_sort_inplace(Rng&& rng, Less&& less = Less()) noexcept(noexcept(less(*tc::begin(rng), *tc::begin(rng)))) {
		std::stable_sort(tc::begin(rng), tc::end(rng), tc_move_if_owned(less));
	}

	template<typename TIntrusiveList, typename Less=tc::fn_less> requires
		tc::instance_or_derived<std::remove_reference_t<TIntrusiveList>, boost::intrusive::list> ||
		tc::instance_or_derived<std::remove_reference_t<TIntrusiveList>, boost::intrusive::slist>
	void stable_sort_inplace(TIntrusiveList&& list, Less&& less=Less()) noexcept(noexcept(less(*tc::begin(list), *tc::begin(list)))) {
		static_assert(std::is_lvalue_reference<TIntrusiveList>::value && !std::is_const<std::remove_reference_t<TIntrusiveList>>::value);
		// member function sort(pred) of boost::intrusive::list/slist is stable with constant memory overhead while std::stable_sort attempts to allocate an O(N) buffer
		// https://www.boost.org/doc/libs/1_87_0/doc/html/doxygen/classboost_1_1intrusive_1_1list.html
		// https://www.boost.org/doc/libs/1_87_0/doc/html/doxygen/classboost_1_1intrusive_1_1slist.html
		list.sort(tc_move_if_owned(less));
	}

	template< typename Less=tc::fn_less >
	constexpr void strictly_sort_inplace(auto&& rng, Less less=Less()) noexcept(noexcept(less(*tc::begin(rng), *tc::begin(rng)))) {
		tc::sort_inplace(rng, less);
		_ASSERT( tc::is_strictly_sorted(rng, less) );
	}

	namespace no_adl {
		template<typename Rng, bool bStable>
		struct sorted_index_adaptor;
	}
	using no_adl::sorted_index_adaptor;
}

template<typename Rng, bool bStable>
struct tc_sorted_index_range_adaptor_params final : tc_index_range_adaptor_params<
	/*Derived*/tc::sorted_index_adaptor<Rng, bStable>,
	/*Rng*/tc::vector<tc::index_t<std::remove_reference_t<Rng>>>,
	/*Flags*/tc::index_range_adaptor_flags::inherit_begin_end | tc::index_range_adaptor_flags::inherit_traversal
> {};

namespace tc {
	namespace no_adl {
		template<typename Rng, bool bStable>
		struct [[nodiscard]] sorted_index_adaptor final
			: tc::range_adaptor_base_range<Rng>
			, tc::no_adl::index_range_adaptor<tc_sorted_index_range_adaptor_params<Rng, bStable>>
			, private std::conditional_t<
				tc::borrowed_range<Rng>,
				tc::empty_chain<void>,
				std::conditional_t<
					tc::stable_index_on_move<Rng>,
					tc::noncopyable,
					tc::nonmovable
				>
			>
		{
		private:
			TC_DEFINE_THIS_TYPE;
			using base_range_base = tc::range_adaptor_base_range<Rng>;
			using index_base = typename this_type::index_range_adaptor;

		public:
			using base_range_base::base_range;
			using typename index_base::tc_index;

			static consteval bool c_bHasStashingIndex() noexcept { return false; }
			static consteval bool c_bHasStashingIndexUntransform() noexcept { return false; }

			template<typename LessOrComp>
			explicit constexpr sorted_index_adaptor(Rng&& rng, LessOrComp lessorcomp) noexcept
				: base_range_base(tc::aggregate_tag, tc_move_if_owned(rng))
				, index_base(tc::aggregate_tag, tc::make<tc::vector<tc::index_t<std::remove_reference_t<Rng>>>>(
					tc::transform(tc::make_range_of_iterators(base_range()), tc_fn_raw(tc::iterator_to_index<Rng>))
				))
			{
				tc::sort_inplace(
					this->index_base::base_range(),
					[&](auto const& idxLhs, auto const& idxRhs ) noexcept -> bool {
						tc_auto_cref(lhs, tc::dereference_index(base_range(), idxLhs));
						tc_auto_cref(rhs, tc::dereference_index(base_range(), idxRhs));
						if constexpr (bStable) {
							static_assert(tc::random_access_range<Rng>);
							tc_auto_cref(order, lessorcomp(lhs, rhs));
							static_assert(tc::is_comparison_category<std::remove_cvref_t<decltype(order)>>);
							if(std::is_eq(order)) {
								return 0<tc::distance_to_index(base_range(), idxLhs, idxRhs);
							} else if(std::is_lt(order)) {
								return true;
							} else {
								_ASSERTDEBUG(std::is_gt(order));
								return false;
							}
						} else {
							return lessorcomp(lhs, rhs);
						}
					}
				);
			}

		private:
			TC_STATIC_FINAL_MOD_FORWARD(TC_FWD(template<typename Self, typename Index> constexpr), dereference_index)(TC_EXPLICIT_THIS Self&& self, Index&& idx) return_decltype_MAYTHROW(
				tc::dereference_index(tc_move_if_owned(self).base_range(), *idx)
			)

		public:
			static constexpr decltype(auto) element_base_index(tc_index const& idx) noexcept {
				return *idx;
			}
			static constexpr decltype(auto) element_base_index(tc_index&& idx) noexcept {
				return *tc_move(idx);
			}

			constexpr decltype(auto) dereference_untransform(tc_index const& idx) const& noexcept {
				return base_range().dereference_untransform(*idx);
			}
		};
	}

	template<typename Rng, typename Less = tc::fn_less>
	[[nodiscard]] constexpr auto sorted_iterator_range(Rng& rng, Less&& less = Less()) noexcept {
		auto vecitSorted=tc::make<tc::vector>( tc::make_range_of_iterators(rng) );
		tc::sort_inplace(vecitSorted, tc::projected( tc_move_if_owned(less), tc::fn_indirection() ) );
		return vecitSorted;
	}

	template<typename Rng, typename Less = tc::fn_less>
	[[nodiscard]] constexpr auto sort(Rng&& rng, Less&& less = Less()) noexcept {
		return tc::sorted_index_adaptor<Rng, false/*bStable*/>(tc_move_if_owned(rng), tc_move_if_owned(less));
	}

	template<typename Rng, typename Less = tc::fn_less>
	[[nodiscard]] constexpr auto constexpr_sort(Rng&& rng, Less&& less = Less()) noexcept {
		auto a = tc::make_array(tc_move_if_owned(rng));
		tc::sort_inplace(a, tc_move_if_owned(less));
		return a;
	}

	template<typename Rng, typename Comp = tc::fn_compare>
	[[nodiscard]] constexpr auto stable_sort(Rng&& rng, Comp&& comp = Comp()) noexcept {
		return tc::sorted_index_adaptor<Rng, true/*bStable*/>(tc_move_if_owned(rng), tc_move_if_owned(comp));
	}
	
	namespace no_adl {
		template< typename Rng >
		struct [[nodiscard]] untransform_adaptor
			:  tc::index_range_adaptor<
				untransform_adaptor<Rng>,
				Rng, tc::index_range_adaptor_flags::inherit_begin_end | tc::index_range_adaptor_flags::inherit_traversal
			>
		{
		private:
			TC_DEFINE_THIS_TYPE;
			using base_ = typename untransform_adaptor::index_range_adaptor;

		public:
			using typename base_::tc_index;
			using base_::base_;

			static consteval bool c_bHasStashingIndex() noexcept {
				return std::remove_reference_t<Rng>::c_bHasStashingIndexUntransform();
			}

			TC_STATIC_FINAL_MOD_FORWARD(constexpr, dereference_index)(TC_EXPLICIT_THIS auto&& self, auto&& idx) MAYTHROW -> decltype(auto) {
				static_assert(std::is_lvalue_reference<decltype(self)>::value); // TODO Provide xvalue-aware dereference_untransform implementations.
				return tc_move_if_owned(self).base_range().dereference_untransform(tc_move_if_owned(idx));
			}
		};
	}

	template<tc::range_with_iterators Rng>
	[[nodiscard]] constexpr decltype(auto) untransform(Rng&& rng) noexcept {
		if constexpr (tc::instance_tta<std::remove_reference_t<Rng>, tc::transform_adaptor>) { // transform
			return tc_move_if_owned(rng).base_range();
		} else if constexpr (tc::borrowed_range<Rng> && tc::instance<tc::iterator_t<Rng>, tc::transform_iterator>) { // borrowed subrange of transform
			if constexpr (tc::instance<tc::sentinel_t<Rng>, tc::transform_iterator>) {
				// This unconditional unwrapping of `tc::end` works because `tc::transform` tries to keep the range common whenever possible.
				// So every time we add a `tc::transform_iterator` on `tc::begin`, we also add one add `tc::end`, when we can.
				// As such, everytime `tc::end` is a `tc::transform_iterator` it is on the same level as the `tc::begin` one.
				return tc::slice(tc::begin(rng).border_base(), tc::end(rng).border_base());
			} else {
				return tc::slice(tc::begin(rng).border_base(), tc::end(rng));
			}
		} else if constexpr (requires { requires tc::instance_tta<std::remove_reference_t<tc::subrange_arg_t<Rng>>, tc::transform_adaptor>; }) { // non-borrowed subrange of transform
			static_assert(tc::has_index<Rng> && !tc::instance<tc::iterator_t<Rng>, tc::transform_iterator>, "if it's using transform_iterator, it's borrowed");
			return tc::slice(untransform(tc_move_if_owned(rng).base_range()), tc::begin_index(rng), tc::end_index(rng));
		} else { // other ranges
			static_assert(requires { rng.dereference_untransform(tc::begin_index(rng)); }, "cannot untransform this range");
			return no_adl::untransform_adaptor<Rng>(tc::aggregate_tag, tc_move_if_owned(rng));
		}
	}

	///////////////////////////////////////
	// partition ranges into subranges

	template<typename Rng, typename Less = tc::less_key>
	[[nodiscard]] constexpr auto ordered_unique_range(Rng&& rng, Less&& less = Less()) noexcept {
		_ASSERTDEBUG( tc::is_sorted( rng, less ) );
		return tc::adjacent_unique_range( tc_move_if_owned(rng), tc::not_fn( tc_move_if_owned(less) ) );
	}

	template<typename Rng, typename FuncRngStart, typename FuncRngElement, typename Less = tc::less_key>
	constexpr auto generator_ordered_unique_range(Rng&& rng, FuncRngStart funcStart, FuncRngElement funcElem, Less&& less = Less()) noexcept {
		std::optional<tc::range_value_t<Rng>> oelem;
		tc::for_each(tc_move_if_owned(rng), [&](auto&& element) noexcept {
			if (!oelem || less(*oelem, element)) {
				tc_return_if_break(tc::continue_if_not_break(funcStart))
				tc::optional_emplace(oelem, element);
			}
			return tc::continue_if_not_break(funcElem,tc_move_if_owned(element));
		});
	}

	template<typename Rng, typename Comp = tc::fn_compare>
	[[nodiscard]] constexpr auto stable_sort_unique_range(Rng&& rng, Comp const& comp = Comp()) noexcept {
		return tc::ordered_unique_range( tc::stable_sort( tc_move_if_owned(rng), comp ), tc::less_from_three_way(comp) );
	}

	template<typename Rng, typename Less = tc::less_key>
	[[nodiscard]] constexpr auto sort_unique_range(Rng&& rng, Less const& less = Less()) noexcept {
		return tc::ordered_unique_range( tc::sort( tc_move_if_owned(rng), less ), less );
	}

	template<typename Rng, typename Less = tc::less_key>
	[[nodiscard]] constexpr auto sort_inplace_unique_range(Rng&& rng, Less&& less = Less()) noexcept {
		tc::sort_inplace( rng, std::ref(less) );
		return tc::ordered_unique_range( tc_move_if_owned(rng), tc_move_if_owned(less) );
	}

	template< typename Rng, typename Less, typename Accu >
	constexpr void accumulate_each_unique_range(Rng&& cont, Less less, Accu accu) noexcept {
		range_filter< tc::decay_t<Rng> > rngfilter( cont );
		tc::for_each(
			tc::ordered_unique_range(
				cont,
				tc_move(less)
			),
			[&accu,&rngfilter]( auto const& rngEqualSubRange ) noexcept {
				for(
					auto it=tc::begin_next<tc::return_border>(rngEqualSubRange);
					it!=tc::end(rngEqualSubRange);
					++it
				) {
					tc_invoke(accu,*tc::begin(rngEqualSubRange), *it);
				}
				rngfilter.keep( tc::begin(rngEqualSubRange) );
			}
		);
	}

	template< typename Rng, typename Less, typename Accu >
	constexpr void sort_accumulate_each_unique_range(Rng&& cont, Less less, Accu accu) noexcept {
		tc::sort_inplace( cont, less );
		tc::accumulate_each_unique_range(cont, tc_move(less), tc_move(accu));
	}

	template< typename Cont, typename Equals = decltype(tc::equal_to)>
	void front_unique_inplace(Cont& cont, Equals&& pred={}) noexcept(noexcept(pred(tc::front(cont), tc::front(cont)))) {
		tc::range_filter< tc::decay_t<Cont> > rngfilter(cont);
		tc::for_each(
			tc::transform(
				tc::front_unique_range(cont, tc_move_if_owned(pred)),
				tc_fn(tc::begin)
			),
			[&](auto it) noexcept {
				rngfilter.keep(tc_move(it));
			}
		);
	}

	/*
		In contrast to std::unique, tc::adjacent_unique / tc::adjacent_unique_inplace always compares adjacent elements. This allows implementing
		bidirectional tc::adjacent_unique, with tc::adjacent_unique_inplace yielding the same result.
	*/
	template< typename Cont, typename Equals=decltype(tc::equal_to)>
	constexpr void adjacent_unique_inplace(Cont & cont, Equals&& pred={}) noexcept(noexcept(pred(tc::front(cont), tc::front(cont)))) {
		tc::range_filter< tc::decay_t<Cont> > rngfilter(cont);
		// When this function is evaluated at compile time, the range returned by tc::make_range_of_iterators cannot use an rvalue as a base range.
		// This is because it stores the base range in a mutable field inside tc::reference_or_value.
		tc::for_each(
			tc::may_remove_current(tc::make_range_of_iterators(tc::as_lvalue(tc::adjacent_unique(cont, tc_move_if_owned(pred/*MAYTHROW*/))))),
			[&](auto it) noexcept {
				rngfilter.keep(it.element_base());
			}
		);
	}

	template<typename Cont, typename Less=tc::less_key>
	constexpr void ordered_unique_inplace( Cont& cont, Less less=Less() ) noexcept(noexcept(less(tc::front(cont), tc::front(cont)))) {
		_ASSERT( tc::is_sorted( cont, less ) );
		tc::adjacent_unique_inplace( cont, tc::not_fn( tc_move(less) ) );
	}

	template< typename Cont, typename Less=tc::less_key >
	constexpr void sort_unique_inplace(Cont& cont, Less less=Less()) noexcept(noexcept(less(tc::front(cont), tc::front(cont)))) {
		tc::sort_inplace( cont, less );
		tc::ordered_unique_inplace( cont, tc_move(less) );
	}

	template< typename Cont, typename Less=tc::less_key >
	void stable_sort_unique_inplace(Cont& cont, Less less=Less()) noexcept(noexcept(less(tc::front(cont), tc::front(cont)))) {
		tc::stable_sort_inplace( cont, less );
		tc::ordered_unique_inplace( cont, tc_move(less) );
	}

	template<typename Rng, typename Less>
	constexpr auto ordered_unique_begin_and_count(Rng&& rng, Less&& less) noexcept {
		return tc::transform(tc::ordered_unique_range( tc_move_if_owned(rng), tc_move_if_owned(less)), [&](auto const& rngSub) noexcept {
			return std::make_pair(tc::begin(rngSub), tc::size_linear(rngSub));
		});
	}

	template<typename RangeReturn, tc::range_with_iterators Rng> requires (!tc::all_values_type<tc::range_value_t<Rng>>)
	[[nodiscard]] constexpr auto plurality_element(Rng&& rng) noexcept {
		auto vecitSorted = tc::sorted_iterator_range(rng, tc::less_key()); // do not inline, oit->first points into vecitSorted
		if(auto oit = tc::max_element<tc::return_value_or_none>(
			tc::ordered_unique_begin_and_count(
				vecitSorted,
				tc::projected(tc::less_key(), fn_indirection())
			),
			tc_member(.second)
		)) {
			return RangeReturn::pack_element(tc_move_always(*oit->first), tc_move_if_owned(rng));
		} else {
			return RangeReturn::pack_no_element(tc_move_if_owned(rng));
		}
	}

	template< typename RangeReturn, typename Rng, typename Pred >
	[[nodiscard]] constexpr decltype(auto) trim_left_if(Rng&& rng, Pred&& pred) MAYTHROW {
		static_assert( RangeReturn::allowed_if_always_has_border );
		return tc_rewrap_temporary(Rng&&, RangeReturn::pack_border(
			tc::find_first_if<tc::return_border_before_or_end>( tc_unwrap_temporary(rng), tc::not_fn(tc_move_if_owned(pred)) ),
			tc_unwrap_temporary(tc_move_if_owned(rng))
		));
	}

	template< typename RangeReturn, typename Rng, typename Pred >
	[[nodiscard]] constexpr decltype(auto) trim_right_if(Rng&& rng, Pred&& pred) MAYTHROW {
		static_assert( RangeReturn::allowed_if_always_has_border );
		return tc_rewrap_temporary(Rng&&, RangeReturn::pack_border(
			tc::find_last_if<tc::return_border_after_or_begin>( tc_unwrap_temporary(rng), tc::not_fn(tc_move_if_owned(pred)) ),
			tc_unwrap_temporary(tc_move_if_owned(rng))
		));
	}

	template< typename Rng, typename Pred >
	[[nodiscard]] constexpr decltype(auto) trim_if(Rng&& rng, Pred&& pred) MAYTHROW {
		return tc_invoke(tc::chained(
			// clang crashes if we use return_decltype_allow_xvalue
			[&](auto&& rng)	-> decltype(auto) { return tc::trim_left_if<tc::return_drop>(tc_move_if_owned(rng), tc_move_if_owned(pred)); },
			[&](auto&& rng)	-> decltype(auto) { return tc::trim_right_if<tc::return_take>(tc_move_if_owned(rng), pred); }
		), tc_move_if_owned(rng));
	}

	template< typename RangeReturn, typename Rng, typename RngTrim >
	[[nodiscard]] constexpr decltype(auto) trim_left(Rng&& rng, RngTrim const& rngTrim) MAYTHROW {
		return tc::trim_left_if<RangeReturn>( tc_move_if_owned(rng), [&](auto const& _) noexcept { return tc::find_first<tc::return_bool>(rngTrim, _); } );
	}

	template< typename RangeReturn, typename Rng, typename RngTrim >
	[[nodiscard]] constexpr decltype(auto) trim_right(Rng&& rng, RngTrim const& rngTrim) MAYTHROW {
		return tc::trim_right_if<RangeReturn>( tc_move_if_owned(rng), [&](auto const& _) noexcept { return tc::find_first<tc::return_bool>(rngTrim, _); } );
	}

	template< typename Rng, typename RngTrim >
	[[nodiscard]] constexpr decltype(auto) trim(Rng&& rng, RngTrim const& rngTrim) MAYTHROW {
		return tc::trim_if( tc_move_if_owned(rng), [&](auto const& _) noexcept { return tc::find_first<tc::return_bool>(rngTrim, _); } );
	}

	template< typename Rng, typename T >
	[[nodiscard]] constexpr bool contains_single(Rng const& rng, T const& t) noexcept {
		return 1==size_bounded(rng,2) && tc::front( rng )==t;
	}

#ifdef TC_DEBUG
	namespace inplace_vector_adl {
		template< typename T, std::size_t N> struct inplace_vector;
	}
	using inplace_vector_adl::inplace_vector;
#endif

	template<typename Rng>
	void assert_no_null_terminator(Rng const& rng) noexcept {
		if constexpr( tc::actual_char< tc::range_value_t<Rng const&> > ) {
			_ASSERT( !tc::find_first<tc::return_bool>(rng, tc::make<tc::range_value_t<Rng const&>>('\0') ));
		}
	}

	template<typename Rng>
	void remove_null_terminator(Rng& rng) noexcept {
		static_assert( tc::actual_char< tc::range_value_t<decltype((rng))> > );
		_ASSERTEQUAL( tc::back(rng), tc::make< tc::range_value_t<decltype((rng))> >('\0') );
		tc::drop_last_inplace(rng);
		tc::assert_no_null_terminator(rng);
	}

	template<typename Char, std::size_t N>
	[[nodiscard]] constexpr Char const* take_null_terminated(Char const (&ach)[N]) noexcept {
		static_assert( tc::actual_char<Char> );
		_ASSERTDEBUG( tc::find_first<tc::return_bool>(tc::as_array(ach), Char()) );
		return ach;
	}

	template<typename Char, std::size_t N>
	[[nodiscard]] constexpr Char const* take_null_terminated(std::array<Char, N> const& ach) noexcept {
		static_assert( tc::actual_char<Char> );
		_ASSERTDEBUG( tc::find_first<tc::return_bool>(ach, Char()) );
		return tc::ptr_begin(ach);
	}

	namespace get_buffer_detail {
#if defined(TC_PRIVATE) && defined(TC_DEBUG) && !defined(__clang__)
		namespace no_adl {
			template<typename Cont>
			struct container_with_sentinel final {
				using type = Cont;
			};

			template<typename T, std::size_t N>
			struct container_with_sentinel<tc::inplace_vector<T, N>> final {
				using type = tc::inplace_vector<T, N + 1>;
			};
		}
#endif

		/* Calls func(pBuffer, nBufferSize) with buffers of increasing size; func may read into
		[pBuffer, pBuffer+nBufferSize) and return nSize, which is either the correct size of the
		buffer (if nSize <= nBufferSize) or an estimate otherwise. */
		template<typename Cont, typename Func>
		void append_buffer_allowing_nulls(Cont& cont, Func func) MAYTHROW {
			auto const nOffset = tc::size(cont);

#if defined(TC_PRIVATE) && defined(TC_DEBUG) && !defined(__clang__)
			tc::cont_reserve(cont, tc::size(cont)+1);
#endif

			for (;;) {
				tc::cont_extend(cont, cont.capacity(), boost::container::default_init); // Allow func to use the whole allocated buffer

				// sentinel to detect buffer overrun
				static auto constexpr nSentinel=
#if defined(TC_PRIVATE) && defined(TC_DEBUG) && !defined(__clang__)
					tc::make_size_proxy(1);
				_ASSERT(nOffset+nSentinel <= tc::size(cont));
				tc::for_each(tc::begin_next<tc::return_drop>(cont, nOffset), tc_fn(UNINITIALIZED));
#else
					tc::make_size_proxy(0);
#endif

				auto const nNeededBufferSize = func(tc::ptr_begin(cont)+nOffset, tc::size(cont)-nOffset-nSentinel);
#if defined(TC_PRIVATE) && defined(TC_DEBUG) && !defined(__clang__)
				tc::assert_uninitialized(tc::back(cont));
#endif

				auto const nSize = nOffset + nNeededBufferSize;
				if (nSize+nSentinel <= tc::size(cont)) {
					_ASSERT(0 <= nSize);
					tc::take_first_inplace(cont, nSize);
					TC_IF_CHECKS(if (!tc::empty(cont)) _ASSERTINITIALIZED(tc::back(cont));)
					return;
				}

				tc::take_first_inplace(cont, nOffset);
				tc::cont_reserve(cont, nSize+nSentinel); // The container must grow bigger, but let cont_reserve decide by how much
			}
		}

		/* Calls func(pBuffer, nBufferSize) with buffers of increasing size; func may read into
		[pBuffer, pBuffer+nBufferSize) and return nSize, which is either the correct size of the
		buffer (if nSize <= nBufferSize) or an estimate otherwise. */
		template<typename Cont, typename Func>
		Cont get_buffer_allowing_nulls(Func&& func) MAYTHROW {
			static_assert(tc::decayed<Cont>);

			// sentinel to detect buffer overrun
#if defined(TC_PRIVATE) && defined(TC_DEBUG) && !defined(__clang__)
			typename no_adl::container_with_sentinel<Cont>::type
#else
			Cont
#endif
				cont;
			if (0 == cont.capacity()) {
				tc::cont_reserve(cont, 8);
			}

			append_buffer_allowing_nulls(cont, tc_move_if_owned(func));
			if constexpr (std::same_as<Cont, decltype(cont)>) {
				return cont;
			} else {
				tc_return_cast( tc_move(cont) );
			}
		}

		template<typename Cont, typename Func>
		Cont get_truncating_buffer_allowing_nulls(Func func) noexcept {
			return tc::get_buffer_detail::get_buffer_allowing_nulls<Cont>([&](auto pBuffer, auto const nBufferSize) noexcept {
				auto nSize = func(pBuffer, nBufferSize);
				if (nSize == nBufferSize) {
					return nSize+1; // Any return value larger than nBufferSize causes a retry with a larger buffer
				} else {
					_ASSERT(nSize < nBufferSize);
					return nSize;
				}
			});
		}
	}

	template<typename Cont, typename Func>
	[[nodiscard]] Cont get_truncating_buffer(Func&& func) noexcept {
		auto cont=tc::get_buffer_detail::get_truncating_buffer_allowing_nulls<Cont>(tc_move_if_owned(func));
		tc::assert_no_null_terminator(cont);
		return cont;
	}

	template<typename Cont, typename Func>
	[[nodiscard]] Cont get_truncating_null_terminated_buffer(Func&& func) noexcept {
		auto cont=tc::get_buffer_detail::get_truncating_buffer_allowing_nulls<Cont>(tc_move_if_owned(func));
		tc::remove_null_terminator(cont);
		return cont;
	}

	template<typename Cont, typename Func>
	[[nodiscard]] Cont get_buffer(Func&& func) MAYTHROW {
		auto cont=tc::get_buffer_detail::get_buffer_allowing_nulls<Cont>(tc_move_if_owned(func)); // MAYTHROW
		tc::assert_no_null_terminator(cont);
		return cont;
	}

	template<typename Cont, typename Func>
	void append_buffer(Cont& cont, Func&& func) MAYTHROW {
		TC_IF_CHECKS(auto const nOffset = tc::size(cont));
		tc::get_buffer_detail::append_buffer_allowing_nulls<Cont>(cont, tc_move_if_owned(func)); // MAYTHROW
		TC_IF_CHECKS(tc::assert_no_null_terminator(tc::begin_next<tc::return_drop>(cont, nOffset)));
	}

	template<typename Cont, typename Func>
	[[nodiscard]] Cont get_null_terminated_buffer(Func&& func) MAYTHROW {
		auto cont=tc::get_buffer_detail::get_buffer_allowing_nulls<Cont>(tc_move_if_owned(func)); // MAYTHROW
		static_assert( tc::actual_char< tc::range_value_t<decltype((cont))> > );
		tc::remove_null_terminator(cont);
		return cont;
	}

	template<typename Cont, typename Func>
	[[nodiscard]] Cont get_buffer_may_be_null_terminated(Func&& func) MAYTHROW {
		auto cont = tc::get_buffer_detail::get_buffer_allowing_nulls<Cont>(tc_move_if_owned(func)); // MAYTHROW
		static_assert( tc::actual_char< tc::range_value_t<decltype((cont))> > );
		tc::take_inplace(cont, tc::ends_with<tc::return_border_or_end>(cont, tc::single(tc::make< tc::range_value_t<decltype((cont))> >('\0'))));
		tc::assert_no_null_terminator(cont);
		return cont;
	}


	template<typename... MultiIndexArgs, typename K, typename... ValueTypeCtorArgs >
	std::pair< tc::iterator_t<boost::multi_index::detail::hashed_index<MultiIndexArgs...>>, bool >
	multi_index_try_emplace_with_key(boost::multi_index::detail::hashed_index<MultiIndexArgs...>& hashed_index, K const& key, ValueTypeCtorArgs&& ... valuetypectorargs) MAYTHROW
	{
		if(auto it = tc::cont_find<tc::return_element_or_null>(hashed_index, key)) {
			return std::make_pair(tc_move(it), false);
		} else {
			return hashed_index.emplace(tc_move_if_owned(valuetypectorargs)...); // MAYTHROW
		}
	}

	template<typename... MultiIndexArgs, typename K, typename... ValueTypeCtorArgs >
	std::pair< tc::iterator_t<boost::multi_index::detail::ordered_index<MultiIndexArgs...>>, bool >
	multi_index_try_emplace_with_key(boost::multi_index::detail::ordered_index<MultiIndexArgs...>& ordered_index, K const& key, ValueTypeCtorArgs&& ... valuetypectorargs) MAYTHROW
	{
		auto it = tc::lower_bound<tc::return_border>(ordered_index, key);
		if (tc::end(ordered_index)==it || ordered_index.key_comp()(key, ordered_index.key_extractor()(*it))) {
			return std::make_pair(
				tc::cont_must_emplace_before(ordered_index, tc_move(it), tc_move_if_owned(valuetypectorargs)...), // MAYTHROW
				true
			);
		} else {
			return std::make_pair(tc_move(it), false);
		}
	}

	template<typename... MultiIndexArgs, typename K>
	std::pair<tc::iterator_t<boost::multi_index::detail::hashed_index<MultiIndexArgs...>>, bool>
	map_query_cache(boost::multi_index::detail::hashed_index<MultiIndexArgs...>& hashed_index, K&& key) MAYTHROW {
		if (auto it = tc::cont_find<tc::return_element_or_null>(hashed_index, tc::as_const(key))) {
			return std::make_pair(tc_move(it), false);
		} else {
			return hashed_index.emplace(tc_move_if_owned(key)); // MAYTHROW
		}
	}

	template<typename Cont, typename Key>
	void cont_must_erase(Cont& cont, Key&& key) noexcept {
		VERIFYEQUAL( cont.erase(tc_move_if_owned(key)), 1u );
	}

	template<typename Cont, typename Key>
	bool cont_try_erase(Cont& cont, Key&& key) noexcept {
		switch_no_default(cont.erase(tc_move_if_owned(key))) {
			case 0: return false;
			case 1: return true;
		};
	}

	template< typename Cont, typename SubRng >
	void cont_erase_range(Cont& cont, SubRng const& rng) noexcept {
		cont.erase(tc::begin(rng), tc::end(rng));
	}

	/////////////////////////////////////////////////////
	// remove_count_erase

	template<typename Cont, typename Pred>
	[[nodiscard]] auto remove_count_erase_if(Cont& cont, Pred pred) noexcept {
		decltype(tc::size_raw(cont)) count = 0;
		tc::filter_inplace( cont, [&]( auto&& t ) noexcept ->bool {
			bool const b=tc_invoke(pred, tc_move_if_owned(t));
			count += (b ? 1 : 0);
			return !b;
		} );
		return tc::make_size_proxy(count);
	}

	template<typename Cont, typename T>
	[[nodiscard]] auto remove_count_erase(Cont& cont, T const& t) noexcept {
		return remove_count_erase_if( cont, [&](auto const& _) noexcept { return tc::equal_to(_, t); } );
	}

	/////////////////////////////////////////////////////
	// reverse_inplace
	// inplace algorithms should accept only lvalue containers, but reverse_inplace is called with
	// subranges of containers, so it must accept rvalues.

	template<typename Rng>
	constexpr void reverse_inplace(Rng&& rng) noexcept {
		if constexpr( tc::has_mem_fn_reverse<Rng> ) {
			rng.reverse();
		} else {
			std::reverse(tc::begin(rng), tc::end(rng));
		}
	}

	template<typename Rng, typename Less = tc::less_key>
	[[nodiscard]] constexpr auto ordered_unique(Rng&& rng, Less less = Less()) noexcept code_return_decltype (
		_ASSERTDEBUG( tc::is_sorted( rng, less ) );,
		tc::adjacent_unique( tc_move_if_owned(rng), tc::not_fn( tc_move(less) ) )
	)

	template<typename Rng, typename Less = tc::less_key>
	[[nodiscard]] constexpr auto sort_inplace_unique(Rng&& rng, Less less = Less()) noexcept code_return_decltype(
		static_assert( !std::is_reference<Rng>::value );
		tc::sort_inplace( rng, less );,
		tc::ordered_unique( tc_move_if_owned(rng), tc_move(less) )
	)

	template<typename Rng, typename Less = tc::less_key>
	[[nodiscard]] constexpr auto sort_unique(Rng&& rng, Less less = Less()) return_decltype_noexcept(
		tc::ordered_unique(tc::sort(tc_move_if_owned(rng), less), less)
	)

	template<typename Rng, typename Less=tc::less_key>
	[[nodiscard]] constexpr auto constexpr_sort_unique(Rng&& rng, Less&& less=Less()) noexcept {
		return tc_modified(
			tc::make_inplace_vector<tc::constexpr_size<Rng>()>(tc_move_if_owned(rng)),
			tc::sort_unique_inplace(_, tc_move_if_owned(less))
		);
	}

	namespace find_first_or_unique_adl {
		template< TC_IF_CHECKS(bool c_bCheckUnique,) typename T, T... t, typename U >
		[[nodiscard]] constexpr bool find_first_or_unique_impl(adl_tag_t, std::type_identity<tc::return_bool>, TC_IF_CHECKS(tc::constant<c_bCheckUnique>,) std::integer_sequence<T, t...>, U const& u) noexcept {
#ifdef TC_CHECKS
			if constexpr (c_bCheckUnique) {
				// This assert is stronger than the usual find_unique precondition, which allows duplicates as long as they are not searched for.
				static_assert( tc::is_strictly_sorted(tc::constexpr_sort(tc::make_array(tc::aggregate_tag, t...))) );
			}
#endif
			return ((tc::equal_to(t, u)) || ...);
		}
	}

	template< typename RangeReturn, typename SetType, typename T, typename Less >
	void binary_find_unique(tc::unordered_set<SetType> const& rng, T const& t, Less less) noexcept = delete;

	namespace binary_find_first_or_unique_adl {
		template<bool bThreeWay, typename Pred>
		constexpr auto as_less(Pred& predLessOrThreeWay) noexcept {
			if constexpr(bThreeWay) {
				return tc::less_from_three_way(std::ref(predLessOrThreeWay));
			} else {
				return std::ref(predLessOrThreeWay);
			}
		}

		template<bool bThreeWay, typename Pred>
		constexpr auto as_greater(Pred& predLessOrThreeWay) noexcept {
			if constexpr(bThreeWay) {
				return tc::greater_from_three_way(std::ref(predLessOrThreeWay));
			} else {
				return tc::converse_relation(std::ref(predLessOrThreeWay));
			}
		}

		template< typename RangeReturn, tc::checks checks, bool c_bAssertUniqueness, typename Rng, typename T, typename Pred >
		[[nodiscard]] constexpr decltype(auto) binary_find_first_or_unique(Rng&& rng, T const& t, Pred predLessOrThreeWay) noexcept {
			// The result of tc::binary_find_unique must be unambiguous. In general, this means that rng is strictly
			// ordered. In some cases, it is convenient to allow multiple occurrences of the same item in
			// rng, which is not a problem as long as these items are not searched for.

			// preserve order of arguments for 3way predicates
			using ElementT = decltype(*tc::begin(rng));
			static auto constexpr c_bThreeWay = tc::is_comparison_category<decltype(predLessOrThreeWay(*tc::begin(rng), t))>;
			auto const less = binary_find_first_or_unique_adl::as_less<c_bThreeWay>(predLessOrThreeWay);
			if constexpr(tc::invocable<Pred, ElementT, ElementT>) {
				_ASSERTDEBUG( tc::is_sorted(rng, less) );
			}
			auto it=tc::lower_bound<tc::return_border, checks>(rng, t, less);
			if( it==tc::end( rng ) ) {
				return RangeReturn::pack_no_element(tc_move_if_owned(rng));
			} else {
				decltype(auto) ref=*it;
				auto const greater = binary_find_first_or_unique_adl::as_greater<c_bThreeWay>(predLessOrThreeWay);
				if (greater(tc::as_const(ref), t)) {
					return RangeReturn::pack_no_element(tc_move_if_owned(rng));
				} else {
#ifdef TC_CHECKS
					if constexpr(c_bAssertUniqueness) {
						auto itNext = tc::next(it);
						_ASSERT( tc::end(rng)==itNext || greater(tc::as_const(*itNext), t));
					}
#endif
					return RangeReturn::pack_element(it,tc_move_if_owned(rng),tc_move_if_owned(ref));
				}
			}
		}
	}
	
	template< typename RangeReturn, tc::checks checks = tc::checks_default, typename Rng, typename T, typename Pred >
	[[nodiscard]] constexpr decltype(auto) binary_find_unique(Rng&& rng, T const& t, Pred predLessOrThreeWay) noexcept {
		return binary_find_first_or_unique_adl::binary_find_first_or_unique<RangeReturn, checks, /*c_bAssertUniqueness*/ true>(tc_move_if_owned(rng), t, tc_move(predLessOrThreeWay));
	}
	
	template< typename RangeReturn, tc::checks checks = tc::checks_default, typename Rng, typename T >
	[[nodiscard]] constexpr decltype(auto) binary_find_unique(Rng&& rng, T const& t) noexcept {
		return tc::binary_find_unique<RangeReturn, checks>( tc_move_if_owned(rng), t, tc::fn_less() );
	}

	template< typename RangeReturn, tc::checks checks = tc::checks_default, typename Rng, typename T, typename Pred >
	[[nodiscard]] constexpr decltype(auto) binary_find_first(Rng&& rng, T const& t, Pred predLessOrThreeWay) noexcept {
		return binary_find_first_or_unique_adl::binary_find_first_or_unique<RangeReturn, checks, /*c_bAssertUniqueness*/ false>(tc_move_if_owned(rng), t, tc_move(predLessOrThreeWay));
	}

	template< typename RangeReturn, tc::checks checks = tc::checks_default, typename Rng, typename T >
	[[nodiscard]] constexpr decltype(auto) binary_find_first(Rng&& rng, T const& t) noexcept {
		return tc::binary_find_first<RangeReturn, checks>( tc_move_if_owned(rng), t, tc::fn_less() );
	}

	// would be cleaner to search on the distance metric (starting with lower_bound(rng,0)),
	// but subtraction may cause unnecessary overflows
	template< typename Rng, typename T >
	[[nodiscard]] auto binary_closest(Rng&& rng, T const& t) noexcept {
		auto it = tc::lower_bound<tc::return_border>(rng, t);
		if( tc::begin(rng)==it ) {
			return it;
		} else if( tc::end(rng)==it ) {
			return tc::prev(it);
		} else {
			auto itPrior = tc::prev(it);
			return (t - *itPrior) < (*it - t) ? itPrior : it;
		}
	}

	template< typename RngA, typename RngB, typename Comp, typename FuncElementA, typename FuncElementB, typename FuncElementBoth > 
	auto interleave_may_remove_current_iterator(RngA&& rngA, RngB&& rngB, Comp comp, FuncElementA fnElementA, FuncElementB fnElementB, FuncElementBoth fnElementBoth) noexcept -> tc::common_type_t<
		decltype(tc::yield(fnElementA, tc::begin(rngA), tc::begin(rngB))),
		decltype(tc::yield(fnElementB, tc::begin(rngA), tc::begin(rngB))),
		decltype(tc::yield(fnElementBoth, tc::begin(rngA), tc::begin(rngB)))
	> {
		auto itA = tc::begin(rngA);
		auto const itEndA = tc::end(rngA);
		auto itB = tc::begin(rngB);
		auto const itEndB = tc::end(rngB);
		if( itA==itEndA ) goto endA;
		if( itB==itEndB ) goto endB;
		for(;;) {
			if(tc_auto_cref(order, comp( tc::as_const(*itA), tc::as_const(*itB) )); std::is_lt(order)) {
				tc_return_if_break(tc::yield(fnElementA, itA++, itB))
				if( itA==itEndA ) goto endA;
			} else if(std::is_eq(order)) {
				tc_return_if_break(tc::yield(fnElementBoth, itA++, itB++))
				if( itA==itEndA ) goto endA;
				if( itB==itEndB ) goto endB;
			} else {
				_ASSERTDEBUG(std::is_gt(order));
				tc_return_if_break(tc::yield(fnElementB, itA, itB++))
				if( itB==itEndB ) goto endB;
			}
		}
	endB:
		while (itA != itEndA) tc_return_if_break(tc::yield(fnElementA, itA++, itEndB))
		tc_return_cast(tc::continue_);
	endA:
		while(itB != itEndB) tc_return_if_break(tc::yield(fnElementB, itEndA, itB++))
		tc_return_cast(tc::continue_);
	}

	template< typename RngA, typename RngB, typename Comp, typename FuncElementA, typename FuncElementB, typename FuncElementBoth >
	auto interleave_may_remove_current(RngA&& rngA, RngB&& rngB, Comp comp, FuncElementA fnElementA, FuncElementB fnElementB, FuncElementBoth fnElementBoth) noexcept {
		return interleave_may_remove_current_iterator(rngA, rngB, comp,
			[&](auto const& lhs, tc::unused /*rhs*/) noexcept { return tc_invoke(fnElementA, *lhs); },
			[&](tc::unused /*lhs*/, auto const& rhs) noexcept { return tc_invoke(fnElementB, *rhs); },
			[&](auto const& lhs, auto const& rhs) noexcept { return tc_invoke(fnElementBoth, *lhs, *rhs); }
		);
	}

	namespace interleave_2_detail {
		TC_DEFINE_TAG_TYPE(lhs_tag)
		TC_DEFINE_TAG_TYPE(rhs_tag)
		TC_DEFINE_TAG_TYPE(lhsrhs_tag)

		namespace no_adl {
			// MSVC (from 15.8 to 17.0.2) sometimes crashes when this is inlined as a lambda in interleave_2.
			template<typename RngRhs, typename Comp, typename Sink>
			struct interleave_2_sink {
				tc::iterator_t<RngRhs>& m_itrhs;
				tc::sentinel_t<RngRhs> const& m_endrhs;
				TC_NO_UNIQUE_ADDRESS Comp const m_comp;
				Sink const& m_sink;

				template<typename Lhs>
				constexpr auto operator()(Lhs&& lhs) const& noexcept(
					noexcept(tc::yield(m_sink, lhs_tag, std::declval<Lhs>())) &&
					noexcept(tc_invoke(m_comp, tc::as_const(lhs), tc::as_const(*m_itrhs))) &&
					noexcept(tc::yield(m_sink, rhs_tag, *m_itrhs)) &&
					noexcept(tc::yield(m_sink, lhsrhs_tag, std::declval<Lhs>(), *m_itrhs))
				) -> tc::common_type_t<
					decltype(tc::yield(m_sink, lhs_tag, std::declval<Lhs>())),
					decltype(tc::yield(m_sink, rhs_tag, *m_itrhs)),
					decltype(tc::yield(m_sink, lhsrhs_tag, std::declval<Lhs>(), *m_itrhs)),
					tc::constant<tc::continue_>
				> {
					for (;;) {
						if( m_itrhs == m_endrhs ) {
							return tc::yield(m_sink, lhs_tag, tc_move_if_owned(lhs));
						} else {
							decltype(auto) rhs = *m_itrhs;
							if(auto const order=tc_invoke(m_comp, tc::as_const(lhs), tc::as_const(rhs) ); std::is_lt(order)) {
								return tc::yield(m_sink, lhs_tag, tc_move_if_owned(lhs));
							} else if (std::is_gt(order)) {
								tc_return_if_break(tc::yield(m_sink, rhs_tag, tc_move_if_owned(rhs)))
								++m_itrhs;
							} else {
								tc_return_if_break(tc::yield(m_sink, lhsrhs_tag, tc_move_if_owned(lhs), tc_move_if_owned(rhs)))
								++m_itrhs;
								return tc::constant<tc::continue_>();
							}
						}
					}
				}
			};

			template<typename SinkLhs, typename SinkRhs, typename SinkLhsRhs>
			struct SDemultiplexByTagSink { // MSVC workaround: not a lambda for shorter symbol names
				SinkLhs const m_sinklhs;
				SinkRhs const m_sinkrhs;
				SinkLhsRhs const m_sinklhsrhs;
				template<typename... Args>
				constexpr auto operator()(lhs_tag_t, Args&&... args) const& return_decltype_MAYTHROW( m_sinklhs(tc_move_if_owned(args)...) )
				template<typename... Args>
				constexpr auto operator()(rhs_tag_t, Args&&... args) const& return_decltype_MAYTHROW( m_sinkrhs(tc_move_if_owned(args)...) )
				template<typename... Args>
				constexpr auto operator()(lhsrhs_tag_t, Args&&... args) const& return_decltype_MAYTHROW( m_sinklhsrhs(tc_move_if_owned(args)...) )
			};

			template<typename Sink>
			struct SExchangedRangeSink { // MSVC workaround: not a lambda for shorter symbol names
				TC_NO_UNIQUE_ADDRESS Sink const m_sink;
				template<typename Rhs>
				constexpr auto operator()(lhs_tag_t, Rhs&& rhs) const& return_decltype_MAYTHROW( tc_invoke(m_sink, rhs_tag, tc_move_if_owned(rhs)) )
				template<typename Lhs>
				constexpr auto operator()(rhs_tag_t, Lhs&& lhs) const& return_decltype_MAYTHROW( tc_invoke(m_sink, lhs_tag, tc_move_if_owned(lhs)) )
				template<typename Rhs, typename Lhs>
				constexpr auto operator()(lhsrhs_tag_t, Rhs&& rhs, Lhs&& lhs) const& return_decltype_MAYTHROW( tc_invoke(m_sink, lhsrhs_tag, tc_move_if_owned(lhs), tc_move_if_owned(rhs)) )
			};

			template<typename Comp>
			struct SExchangedRangeComp { // MSVC workaround: not a lambda for shorter symbol names
				TC_NO_UNIQUE_ADDRESS Comp const m_comp;
				constexpr auto operator()(auto const& rhs, auto const& lhs) const& return_MAYTHROW(
					tc::negate(tc_invoke(m_comp, lhs, rhs))
				)
			};
		}

		template< typename RngLhs, typename RngRhs, typename Comp, typename Sink>
			requires (0 == tc::select_generator_index<RngLhs, RngRhs>())
		constexpr auto internal_interleave_2(RngLhs&& rnglhs, RngRhs&& rngrhs, Comp&& comp, Sink const sink) noexcept(
			tc::nothrow_traversable<RngRhs&> &&
			noexcept(tc::for_each(rnglhs, no_adl::interleave_2_sink<RngRhs, decay_t<Comp>, Sink>{tc::as_lvalue(tc::begin(rngrhs)), tc::end(rngrhs), std::declval<Comp>(), sink})) &&
			noexcept(tc::yield(sink, rhs_tag, *tc::as_lvalue(tc::begin(rngrhs))))
		) {
			auto itrhs = tc::begin(rngrhs);
			auto const endrhs = tc::end(rngrhs);

			tc_return_if_break(tc::for_each(
				rnglhs,
				no_adl::interleave_2_sink<RngRhs, decay_t<Comp>, Sink>{itrhs, endrhs, tc_move_if_owned(comp), sink}
			));

			while (itrhs != endrhs) {
				tc_return_if_break(tc::yield(sink, rhs_tag, *itrhs))
				++itrhs;
			}
			return tc::implicit_cast<decltype(tc::for_each(rnglhs,
				std::declval<no_adl::interleave_2_sink<RngRhs, tc::decay_t<Comp>, Sink>>()
			))>(tc::constant<tc::continue_>());
		}

		template< typename RngLhs, typename RngRhs, typename Comp, typename Sink>
			requires (1 == tc::select_generator_index<RngLhs, RngRhs>())
		constexpr auto internal_interleave_2(RngLhs&& rnglhs, RngRhs&& rngrhs, Comp&& comp, Sink&& sink) return_MAYTHROW(
			interleave_2_detail::internal_interleave_2(
				tc_move_if_owned(rngrhs),
				tc_move_if_owned(rnglhs),
				no_adl::SExchangedRangeComp<tc::decay_t<Comp>>{tc_move_if_owned(comp)},
				no_adl::SExchangedRangeSink<tc::decay_t<Sink>>{tc_move_if_owned(sink)}
			)
		)
	}

	template<typename SinkLhs, typename SinkRhs, typename SinkLhsRhs>
	constexpr auto interleave_2(auto&& rnglhs, auto&& rngrhs, auto&& comp, SinkLhs&& sinklhs, SinkRhs&& sinkrhs, SinkLhsRhs&& sinklhsrhs) return_MAYTHROW(
		interleave_2_detail::internal_interleave_2(
			tc_move_if_owned(rnglhs),
			tc_move_if_owned(rngrhs),
			tc_move_if_owned(comp),
			interleave_2_detail::no_adl::SDemultiplexByTagSink<tc::decay_t<SinkLhs>, tc::decay_t<SinkRhs>, tc::decay_t<SinkLhsRhs>>{
				tc_move_if_owned(sinklhs),
				tc_move_if_owned(sinkrhs),
				tc_move_if_owned(sinklhsrhs)
			}
		)
	)

	namespace no_adl {
		template<typename Compare>
		struct SInterleaveImpl {
		private:
			tc::decay_t<Compare> m_compare;

			constexpr bool HasBetterElement(bool* const, tc::unused /*elemBest*/) const& noexcept {
				return false;
			}

			constexpr bool HasBetterElement(bool* const itb, auto const& elemBest, auto const& rng0, auto const&... rngs) const& noexcept {
				if (tc_auto_cref(elemFront0, tc::front<tc::return_element_or_null>(rng0))) {
					if(tc_auto_cref(order, m_compare(tc::as_const(*elemBest), tc::as_const(*elemFront0))); std::is_lt(order)) {
						*itb = false;
						return HasBetterElement(tc::next(itb), elemBest, rngs...);
					} else if(std::is_eq(order)) {
						bool b = HasBetterElement(tc::next(itb), elemBest, rngs...);
						*itb = !b;
						return b;
					} else {
						_ASSERTDEBUG(std::is_gt(order));
						*itb = !HasBetterElement(tc::next(itb), elemFront0, rngs...);
						return true;
					}
				} else {
					*itb = false;
					return HasBetterElement(tc::next(itb), elemBest, rngs...);
				}
			}

		public:
			constexpr bool FindBest(bool* const) const& noexcept {
				return false;
			}

			constexpr bool FindBest(bool* const itb, auto const& rng0, auto const&... rngs) const& noexcept {
				if (tc_auto_cref(elemFront, tc::front<tc::return_element_or_null>(rng0))) {
					*itb = !HasBetterElement(tc::next(itb), elemFront, rngs...);
					return true;
				} else {
					*itb = false;
					return FindBest(tc::next(itb), rngs...);
				}
			}

			constexpr SInterleaveImpl(Compare&& compare) noexcept
				: m_compare(tc_move_if_owned(compare))
			{}

			template<std::size_t... I>
			constexpr auto operator()(auto sink, std::index_sequence<I...>, auto&&... rng) const noexcept {
				bool ab[sizeof...(rng)];

				while (FindBest(tc::begin(ab), rng...)) {
					tc_return_if_break(tc::continue_if_not_break(sink, std::make_pair(tc::begin(rng), tc::at(ab, I))...));

					([&]() noexcept { if (tc::at(ab,I)) tc::drop_first_inplace(rng); }(), ...);
				}
				return tc::implicit_cast<
					decltype(tc::continue_if_not_break(sink, std::make_pair(tc::begin(rng), tc::at(ab, I))...))
				>(tc::constant<tc::continue_>());
			}
		};
	}

	constexpr auto interleave_n(auto&& compare, auto&& sink, auto&&... rng) noexcept {
		return no_adl::SInterleaveImpl<decltype(compare)>(tc_move_if_owned(compare))(
			tc_move_if_owned(sink),
			std::make_index_sequence<sizeof...(rng)>(),
			tc::droppable(tc_move_if_owned(rng))...
		);
	}

	[[nodiscard]] auto common_prefix(auto&& rngrng) noexcept {
		auto&& rngFront = tc::front(rngrng);
		return tc::accumulate(
			tc::begin_next<tc::return_drop>(rngrng),
			tc::take(tc_move_if_owned(rngFront), tc::end(rngFront)),
			[](auto& rngResult, auto const& rng) noexcept {
				tc::take_inplace(rngResult, std::ranges::mismatch(rngResult, rng).in1);
			}
		);
	}

	template< typename T, typename Rng >
	[[nodiscard]] auto make_variant_range_filter(Rng&& rng) noexcept {
		return tc::transform(
			tc::filter(
				tc_move_if_owned(rng),
				tc_fn_raw(std::holds_alternative<T>)
			),
			tc_fn_raw(tc::get<T>)
		);
	}

	// Create an infinite range by repeatedly applying funcIterate to t
	template <typename T, typename FuncIterate>
	auto iterate(T&& t, FuncIterate&& funcIterate) noexcept {
		return tc::generator_range_output<tc::decay_t<T> const&>([funcIterate=tc::make_reference_or_value(tc_move_if_owned(funcIterate)),t_=tc::make_reference_or_value(tc_move_if_owned(t))](auto func) noexcept {
			auto t = *t_;
			tc_return_if_break(tc::yield(func,tc::as_const(t)))
			for (;;) {
				tc_invoke(*funcIterate, t);
				tc_return_if_break(tc::yield(func,tc::as_const(t)))
			}
		});
	}

	[[nodiscard]] constexpr decltype(auto) concat_nonempty_with_separator(auto&& rngSep, auto&&... rngs) noexcept {
		return tc::join_with_separator(
			tc_move_if_owned(rngSep),
			tc::filter(tc::make_range(tc_move_if_owned(rngs)...), tc::not_fn(tc_fn(tc::empty)))
		);
	}

	template<typename RngSep, typename Rng0, typename... Rngs>
	[[nodiscard]] constexpr decltype(auto) concat_with_separator(RngSep&& rngSep, Rng0&& rng0, Rngs&&... rngs) noexcept {
		return tc::concat(tc_move_if_owned(rng0), tc::concat(/*copy if needed*/tc::implicit_cast<RngSep>(rngSep), tc_move_if_owned(rngs))...);
	}

	void fill(auto&& rng, auto const& value) MAYTHROW {
		tc::for_each(tc_move_if_owned(rng), [&](auto&& element) return_void_MAYTHROW(
			tc::assign(tc_move_if_owned(element), value)
		));
	}
}
