// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../base/make.h"
#include "../range/meta.h"
#include "../algorithm/element.h"
#include "../algorithm/for_each.h"
#include "../algorithm/find.h"
#include "container.h"
#include "container_traits.h"

#include <boost/intrusive/set.hpp>

namespace tc {
	// std::set/map returns pair with bool=inserted?
	template< typename It >
	It&& verify_inserted(std::pair<It,bool>&& pairitb) noexcept {
		_ASSERT(pairitb.second);
		return tc_move(pairitb).first;
	}

	// std::multiset/multimap always inserts and thus returns only iterator
	template< typename It >
	TC_DEBUGINLINE It&& verify_inserted(It&& it) noexcept {
		return tc_move_if_owned(it);
	}

	template< typename Cont, typename It>
	TC_DEBUGINLINE It&& verify_at_upper_bound(Cont const& cont, It&& it) noexcept {
		return tc_move_if_owned(it);
	}

	template< typename Cont, typename It> requires tc::instance<Cont, std::multiset> || tc::instance<Cont, std::multimap> || tc::instance<Cont, boost::intrusive::multiset>
	It&& verify_at_upper_bound(Cont const& cont, It&& it) noexcept {
#ifdef TC_DEBUG
		/* standard says: the inserted element has to be placed at upper bound */
		auto itNext = tc::next(it);
		_ASSERTDEBUG(tc::end(cont) == itNext || cont.value_comp()(*it, *itNext));
#endif
		return tc_move_if_owned(it);
	}

	template< typename Cont, typename TValue > // use extra template parameter instead of Cont::value_type to have both move and copy semantics
	auto intrusive_cont_must_insert(Cont& cont, TValue& val) MAYTHROW {
		return verify_inserted( verify_at_upper_bound( cont, NOBADALLOC(cont.insert(val)) ) );
	}

	template< tc::has_mem_fn_lower_bound Cont, typename... Args> requires tc::makeable_from<typename Cont::value_type, Args&& ... >
	auto cont_must_emplace_before(Cont& cont, tc::iterator_t<Cont const> itHint, Args&& ... args) MAYTHROW {
	#ifdef TC_CHECKS
		auto const c=cont.size();
	#endif
		auto it = tc::with_lazy_make<typename Cont::value_type>(
			[&](auto&&... args2) MAYTHROW -> decltype(auto) { return NOBADALLOC(cont.emplace_hint(itHint, tc_move_if_owned(args2)...)); },
			tc_move_if_owned(args)...
		); // MAYTHROW
		_ASSERTEQUAL( cont.size(), c+1 );
		_ASSERTEQUAL(tc::next(it), itHint);
		return it;
	}

	template< tc::has_mem_fn_lower_bound Cont, typename... Args>
	auto cont_must_emplace_back(Cont& cont, Args&& ... args) return_decltype_MAYTHROW(
		tc::cont_must_emplace_before(cont, tc::end(cont), tc_move_if_owned(args)...)
	)

	namespace cont_emplace_back_detail {
		template<typename RangeReturn, typename Cont, typename... T>
		consteval auto fn_cont_emplace_back() noexcept;
	}

	template<typename RangeReturn = tc::return_reference, tc::appendable_sequence_container Cont, typename... T>
	constexpr auto cont_emplace_back(Cont& cont, T&&... value) return_decltype_MAYTHROW(
		cont_emplace_back_detail::fn_cont_emplace_back<RangeReturn, Cont, T...>().template operator()<RangeReturn>(cont, tc_move_if_owned(value)...)
	)

	namespace cont_emplace_back_detail {
		inline auto constexpr fn_cont_emplace_back_via_emplace_back = []<typename RangeReturn, typename Cont, typename... T>(Cont& cont, T&&... value) noexcept(tc::nothrow_constructible_from<typename Cont::value_type, T...>) -> decltype(auto) {
			// decltype(auto) is necessary because for boost::multi_index*, .emplace_back returns a prvalue.
			// Using auto&& would use temporary lifetime extension which then leads to a dangling reference due to the decltype(auto).
			[[maybe_unused]] decltype(auto) ref = NOBADALLOC( cont.emplace_back(tc_move_if_owned(value)...) );
			if constexpr (std::same_as<RangeReturn, tc::return_reference>) {
				return ref;
			} else if constexpr (!std::same_as<RangeReturn, tc::return_void>) {
				return tc::back<RangeReturn>(cont);
			}
		};

		inline auto constexpr fn_cont_emplace_back_via_push_back = []<typename RangeReturn, typename Cont, typename... T>(Cont& cont, T&&... value) noexcept(tc::nothrow_constructible_from<typename Cont::value_type, T...>) -> decltype(auto) {
			if constexpr (1 == sizeof...(T)) {
				NOBADALLOC( cont.push_back(tc_move_if_owned(value)...) );
			} else {
				NOBADALLOC( cont.push_back(typename Cont::value_type(tc_move_if_owned(value)...)) );
			}
			if constexpr (!std::same_as<RangeReturn, tc::return_void>) {
				return tc::back<RangeReturn>(cont);
			}
		};

		inline auto constexpr fn_cont_emplace_back_via_lazy_make = []<typename RangeReturn, typename Cont, typename... T>(Cont& cont, T&&... value) return_decltype_MAYTHROW(
			tc::cont_emplace_back<RangeReturn>(cont, tc::lazy_make<typename Cont::value_type>(tc_move_if_owned(value)...))
		);

		template<typename RangeReturn, typename Cont, typename... T>
		consteval auto fn_cont_emplace_back() noexcept {
			if constexpr (tc::safely_constructible_from<typename Cont::value_type, T&&... > || (std::is_trivially_default_constructible<typename Cont::value_type>::value && 0 == sizeof...(T))) {
				if constexpr (tc::has_emplace_back<Cont, T...>) {
					return fn_cont_emplace_back_via_emplace_back;
				} else if constexpr (tc::has_mem_fn_push_back<Cont>) {
					return fn_cont_emplace_back_via_push_back;
				}
			} else if constexpr (tc::makeable_from<typename Cont::value_type, T&&...>) {
				return fn_cont_emplace_back_via_lazy_make;
			}
		}
	}

	template< typename Cont, typename... Args > requires tc::makeable_from<typename Cont::value_type, Args&&...>
	auto cont_must_emplace(Cont& cont, Args&& ... args) noexcept(noexcept(tc::make<typename Cont::value_type>(std::declval<Args>()...))) {
		return verify_inserted(verify_at_upper_bound(
			cont,
			tc::with_lazy_make<typename Cont::value_type>(
				[&](auto&&... args2) MAYTHROW -> decltype(auto) { return NOBADALLOC(cont.emplace(tc_move_if_owned(args2)...));},
				tc_move_if_owned(args)...
			) // MAYTHROW
		));
	}

	namespace no_adl {
		template<typename Cont>
		struct fn_cont_must_emplace { // MSVC workaround: not a lambda for shorter symbol names
			Cont& m_cont;
			TC_DEBUGINLINE void operator()(auto&& u) const&
				noexcept(noexcept(tc::cont_must_emplace(m_cont, tc_move_if_owned(u))))
				requires requires { tc::cont_must_emplace(m_cont, tc_move_if_owned(u)); }
			{
				tc::cont_must_emplace(m_cont, tc_move_if_owned(u));
			}
		};
	}


	template< typename Cont, typename Rng >
	void cont_must_insert_range(Cont& cont, Rng&& rng)
		noexcept(noexcept(tc::for_each(tc_move_if_owned(rng), no_adl::fn_cont_must_emplace<Cont>{cont})))
		requires requires { tc::for_each(tc_move_if_owned(rng), no_adl::fn_cont_must_emplace<Cont>{cont}); }
	{
		tc::for_each(tc_move_if_owned(rng), no_adl::fn_cont_must_emplace<Cont>{cont});
	}

	template< typename Cont, typename... Args > requires tc::makeable_from<typename Cont::value_type, Args&&...>
	auto cont_try_emplace(Cont& cont, Args&& ... args) noexcept(noexcept(tc::make<typename Cont::value_type>(std::declval<Args>()...))) {
		auto const pairitb = tc::with_lazy_make<typename Cont::value_type>(
			[&](auto&&... args2) MAYTHROW -> decltype(auto) { return NOBADALLOC(cont.emplace(tc_move_if_owned(args2)...)); },
			tc_move_if_owned(args)...
		); // MAYTHROW
		static_assert(std::same_as<decltype(pairitb.second), bool>);
		return pairitb;
	}

	namespace no_adl {
		template<typename Cont>
		struct fn_cont_try_emplace { // MSVC workaround: not a lambda for shorter symbol names
			Cont& m_cont;
			TC_DEBUGINLINE void operator()(auto&& u) const&
				noexcept(noexcept(tc::cont_try_emplace(m_cont, tc_move_if_owned(u))))
				requires requires { tc::cont_try_emplace(m_cont, tc_move_if_owned(u)); }
			{
				tc::cont_try_emplace(m_cont, tc_move_if_owned(u));
			}
		};
	}

	template< typename Cont, typename Rng >
	void cont_try_insert_range(Cont& cont, Rng&& rng)
		noexcept(noexcept(tc::for_each(tc_move_if_owned(rng), no_adl::fn_cont_try_emplace<Cont>{cont})))
		requires requires { tc::for_each(tc_move_if_owned(rng), no_adl::fn_cont_try_emplace<Cont>{cont}); }
	{
		/*
			It might be more efficient for a container to insert a range at once
			with insert(begin(rng),end(rng)), but on the other hand, it is more
			efficient to access a range as generator range: If filters and costly
			transforms are involved, a generator range needs to dereference only once.
		*/
		tc::for_each(tc_move_if_owned(rng), no_adl::fn_cont_try_emplace<Cont>{cont});
	}

	TC_DEFINE_TAG_TYPE(remove_duplicates_tag)

	template<template<typename...> typename TCont, typename Rng,
		// TODO CWG2369: use requires
		std::enable_if_t<
			tc::instance<TCont<tc::range_value_t<Rng&&>>, std::set> ||
			tc::instance<TCont<tc::range_value_t<Rng&&>>, std::unordered_set>
		>* = nullptr
	>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto make(Rng&& rng) code_return_requires_MAYTHROW(
		static_assert(std::same_as<typename TCont<tc::range_value_t<Rng&&>>::value_type, tc::range_value_t<Rng&&>>),
		tc::make<TCont<tc::range_value_t<Rng&&>>>(tc_move_if_owned(rng))
	)

	template<template<typename...> typename TCont, typename Rng,
		// TODO CWG2369: use requires
		std::enable_if_t<
			tc::instance<TCont<tc::range_value_t<Rng&&>>, std::set> ||
			tc::instance<TCont<tc::range_value_t<Rng&&>>, std::unordered_set>
		>* = nullptr
	>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto make(tc::remove_duplicates_tag_t, Rng&& rng) code_return_requires_MAYTHROW(
		static_assert(std::same_as<typename TCont<tc::range_value_t<Rng&&>>::value_type, tc::range_value_t<Rng&&>>),
		tc::make<TCont<tc::range_value_t<Rng&&>>>(tc::remove_duplicates_tag, tc_move_if_owned(rng))
	)

	// std::map::try_emplace enforces eager construction of the key_type object
	template<typename Key, typename Val, typename Compare, typename Alloc>
	auto map_try_emplace(tc::map<Key, Val, Compare, Alloc>& map, auto&& key, auto&& val) MAYTHROW
		-> std::pair<tc::iterator_t<tc::map<Key, Val, Compare, Alloc>>, bool>
	{
		if (auto it = map.lower_bound(tc::as_const(key)) /* can't use tc::lower_bound due to header dependency */; tc::end(map) == it || map.key_comp()(tc::as_const(key), it->first)) {
			return {
				tc::cont_must_emplace_before(map, tc_move(it), tc_move_if_owned(key), tc_move_if_owned(val)),
				true
			};
		} else {
			return {tc_move(it), false};
		}
	}

	template<typename Key, typename T, typename Hash, typename KeyEqual, typename Allocator>
	auto map_try_emplace(tc::unordered_map<Key, T, Hash, KeyEqual, Allocator>& map, auto&& key, auto&&... args) MAYTHROW
		-> std::pair<tc::iterator_t<tc::unordered_map<Key, T, Hash, KeyEqual, Allocator>>, bool>
	{
		if constexpr (std::same_as<std::remove_cvref_t<decltype(key)>, Key>) {
			return map.try_emplace(tc_move_if_owned(key), tc::lazy_make<T>(tc_move_if_owned(args)...));
		} else {
			#ifdef __cpp_lib_associative_heterogeneous_insertion
			#error Use map.try_emplace if safely_constructible_from
			#endif
			if (auto it = tc::cont_find<tc::return_element_or_null>(map, key)) {
				return {tc_move(it), false};
			} else {
				return {
					tc::cont_must_emplace(map, tc_move_if_owned(key), tc_move_if_owned(args)...),
					true
				};
			}
		}
	}

	template<typename Key, typename Val, typename Compare, typename Alloc>
	void map_emplace_or_assign(tc::map<Key, Val, Compare, Alloc>& map, auto&& key, auto&& val) MAYTHROW {
		if (auto it = map.lower_bound(key) /* can't use tc::lower_bound due to header dependency */; tc::end(map) == it || map.key_comp()(key, it->first)) {
			tc::cont_must_emplace_before(map, tc_move(it), tc_move_if_owned(key), tc_move_if_owned(val)); // MAYTHROW
		} else {
			tc::assign_THROW(it->second, tc_move_if_owned(val)); // MAYTHROW
		}
	}

	template<typename Key, typename T, typename Hash, typename KeyEqual, typename Allocator, typename ...Args, typename K>
	void map_emplace_or_assign(tc::unordered_map<Key, T, Hash, KeyEqual, Allocator>& map, K&& key, Args&& ...args) MAYTHROW {
		if (auto const pairitb = map.try_emplace(tc::reluctant_make<typename std::remove_reference_t<decltype(map)>::key_type>(tc_move_if_owned(key)), tc_move_if_owned(args)...); !pairitb.second ) { // MAYTHROW
			tc::assign_THROW( pairitb.first->second, tc_move_if_owned(args)... ); // MAYTHROW
		}
	}

	template<typename TTarget, typename Rng>
		requires tc::has_mem_fn_lower_bound<TTarget> || tc::has_mem_fn_hash_function<TTarget>
	[[nodiscard]] decltype(auto) reluctant_make(tc::remove_duplicates_tag_t, Rng&& rng) MAYTHROW {
		static_assert(std::same_as<std::remove_cvref_t<TTarget>, TTarget>);
		if constexpr( tc::reference_derived_from<Rng, TTarget> ) {
			return tc_move_if_owned(rng);
		} else {
			return tc::make<TTarget>(tc::remove_duplicates_tag, tc_move_if_owned(rng));
		}
	}

	namespace make_adl {
		template<typename TTarget, typename Rng>
			requires tc::has_mem_fn_lower_bound<TTarget> || tc::has_mem_fn_hash_function<TTarget>
		TTarget make_impl(adl_tag_t, std::type_identity<TTarget>, Rng&& rng) noexcept(noexcept(tc::cont_must_insert_range(std::declval<TTarget&>(), tc_move_if_owned(rng)))) {
			TTarget cont;
			// force each element to be inserted
			tc::cont_must_insert_range(cont, tc_move_if_owned(rng));
			return cont;
		}

		template<typename TTarget, typename Rng>
			requires tc::has_mem_fn_lower_bound<TTarget> || tc::has_mem_fn_hash_function<TTarget>
		TTarget make_impl(adl_tag_t, std::type_identity<TTarget>, tc::remove_duplicates_tag_t, Rng&& rng) noexcept(noexcept(tc::cont_try_insert_range(std::declval<TTarget&>(), tc_move_if_owned(rng)))) {
			TTarget cont;
			tc::cont_try_insert_range(cont, tc_move_if_owned(rng));
			return cont;
		}
	}
}
