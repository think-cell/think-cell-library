// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../base/has_xxx.h"
#include "../base/integer.h"
#include "../range/meta.h"

#include <boost/mpl/has_xxx.hpp>
#include <boost/intrusive/list.hpp>
#include <boost/intrusive/slist.hpp>

namespace tc {
	template<typename Cont, typename... T>
	concept has_emplace_back = requires { std::declval<Cont&>().emplace_back(std::declval<T>()...); };

	// Todo: move those below into namespace

	TC_HAS_MEM_FN_XXX_CONCEPT_DEF( sort, &)
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF( reverse, &)
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF( splice, &, std::declval<tc::iterator_t<T const>>(), std::declval<T&>() ) // pretty good indication that datastructure is list-like: assume erase(itBegin,itEnd) is cheap and preserves iterators
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF( splice_after, &, std::declval<tc::iterator_t<T const>>(), std::declval<T&>() ) // pretty good indication that datastructure is forward_list-like
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF( assign, &, std::declval<tc::range_value_t<T&> const*>(), std::declval<tc::range_value_t<T&> const*>() )
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF( empty, /*not const&, files might flush*/ )
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF( data, const&)
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF( reserve, &, 1 )
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF( clear, & )
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF(pop_front, &)
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF(pop_back, &)
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF( hash_function, const&) // indicate the datastructure is a hashset/hashtable
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF( lower_bound, const&, std::declval<typename T::key_type const&>() ) // pretty good indication that datastructure is tree-like: assume erase(itBegin,itEnd) is cheap and preserves iterators
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF(capacity, const&)

	BOOST_MPL_HAS_XXX_TRAIT_DEF(efficient_erase)

	namespace has_mem_fn_push_back_detail {
		template<typename Cont>
		concept has_mem_fn_push_back_default = requires { std::declval<std::remove_cvref_t<Cont>&>().push_back(std::declval<typename Cont::value_type>()); };

		template<typename Cont>
		concept has_mem_fn_push_back_std_vector =
			std::is_move_constructible<typename Cont::value_type>::value && // MoveInsertable. short circuit needed
			has_mem_fn_push_back_default<Cont>;

		template<typename Cont>
		inline bool constexpr c_bHasMemFnPushBack = has_mem_fn_push_back_default<Cont>;

		template<typename Cont> requires tc::instance_or_derived<Cont, std::vector>
		bool constexpr c_bHasMemFnPushBack<Cont> = has_mem_fn_push_back_std_vector<Cont>;

		template<typename Cont> requires tc::instance_or_derived<Cont, boost::intrusive::list> || tc::instance_or_derived<Cont, boost::intrusive::slist>
		bool constexpr c_bHasMemFnPushBack<Cont> = requires { std::declval<std::remove_cvref_t<Cont>&>().push_back(std::declval<std::iter_reference_t<tc::iterator_t<Cont&>>>()); };
	}

	template<typename Cont>
	concept has_mem_fn_push_back = has_mem_fn_push_back_detail::c_bHasMemFnPushBack<std::remove_cvref_t<Cont>>;

	namespace no_adl {
		template<typename T>
		struct convertible_to_any final {
			operator T() &&; // not defined, only used in unevaluated context.
		};

		template <typename TTarget>
		struct is_value_safely_constructible<TTarget, convertible_to_any<TTarget>&&> : tc::constant<true> {};
	}

	namespace has_mem_fn_emplace_back_detail {
		template<typename Cont>
		concept has_mem_fn_emplace_back_default = requires { std::declval<Cont&>().emplace_back(std::declval<no_adl::convertible_to_any<typename Cont::value_type>>()); };

		template<typename Cont>
		concept has_mem_fn_emplace_back_std_vector =
			std::is_move_constructible<typename Cont::value_type>::value && // short circuit needed
			has_mem_fn_emplace_back_default<Cont>;

		template<typename Cont>
		bool constexpr c_bHasMemFnEmplaceBack = has_mem_fn_emplace_back_default<Cont>;

		template<typename Cont> requires tc::instance_or_derived<Cont, std::vector>
		bool constexpr c_bHasMemFnEmplaceBack<Cont> = has_mem_fn_emplace_back_std_vector<Cont>;
	}

	template<typename Cont>
	concept has_mem_fn_emplace_back = has_mem_fn_emplace_back_detail::c_bHasMemFnEmplaceBack<std::remove_cvref_t<Cont>>;

	template<typename Cont>
	concept appendable_sequence_container = tc::has_mem_fn_push_back<std::remove_cvref_t<Cont>> || tc::has_mem_fn_emplace_back<std::remove_cvref_t<Cont>>;

	// Modeled if after `cont.erase(it++)` `it` is not invalidated.
	// True for e.g. `std::list`, false for e.g. `std::vector`.
	template<typename Cont>
	concept stable_next_iterator_on_erase = (!requires(Cont& cont, tc::iterator_t<Cont> it) { cont.erase(it); })
		|| tc::has_efficient_erase<std::remove_cvref_t<Cont>>::value
		|| tc::has_mem_fn_lower_bound<std::remove_cvref_t<Cont>>
		|| tc::has_mem_fn_hash_function<std::remove_cvref_t<Cont>>
		|| tc::has_mem_fn_splice<std::remove_cvref_t<Cont>>;
}
