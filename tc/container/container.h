// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once
#include "../base/assert_defs.h"
#include "../base/type_traits.h"
#include "../base/change.h"
#include "../algorithm/compare.h"
#include <vector>
#include <memory>
#include <stack>
#include <set>
#include <map>
#include <unordered_map>
#include <unordered_set>
#include <list>

namespace tc {
	template<typename T, typename Alloc=std::allocator<T> >
	using vector=std::vector<T,Alloc>;

	template<typename T, typename Alloc=std::allocator<T> >
	using simple_stack=std::stack<T, vector<T, Alloc> >;

	template<typename Rng, typename Compare=decltype(tc::less_from_three_way(tc::fn_lexicographical_compare_three_way())), typename Alloc=std::allocator<Rng>>
	using set_range=std::set<Rng, Compare, Alloc>;

	template<typename Rng, typename T, typename Compare=decltype(tc::less_from_three_way(tc::fn_lexicographical_compare_three_way())), typename Alloc=std::allocator<std::pair<Rng const, T>>>
	using map_range=std::map<Rng, T, Compare, Alloc>;

	template<typename Key, typename Compare=tc::less_key, typename Alloc=std::allocator<Key>>
	using set=std::set<Key, Compare, Alloc>;

	template<typename Key, typename T, typename Compare=tc::less_key, typename Alloc=std::allocator<std::pair<Key const, T>>>
	using map=std::map<Key, T, Compare, Alloc>;

#ifdef TC_PRIVATE
	template<typename Result, typename T>
	struct fn_hash_range;
	struct fn_equal;

	template<
		typename Rng,
		typename Hash=tc::fn_hash_range<std::size_t, tc::range_value_t<Rng&>>,
		typename KeyEqual=tc::fn_equal,
		typename Alloc=std::allocator<Rng>
	>
	using unordered_set_range=std::unordered_set<Rng, Hash, KeyEqual, Alloc>;

	template<
		typename Rng,
		typename T,
		typename Hash=tc::fn_hash_range<std::size_t, tc::range_value_t<Rng&>>,
		typename KeyEqual=tc::fn_equal,
		typename Alloc=std::allocator<std::pair<Rng const, T>>
	>
	using unordered_map_range=std::unordered_map<Rng, T, Hash, KeyEqual, Alloc>;

	template<typename Result, typename T>
	struct fn_hash;

	template<typename Key, typename Hash=tc::fn_hash<std::size_t, Key>, typename KeyEqual=tc::decay_t<decltype(tc::equal_to)>, typename Alloc=std::allocator<Key>>
	using unordered_set=std::unordered_set<Key, Hash, KeyEqual, Alloc>;

	template<typename Key, typename T, typename Hash=tc::fn_hash<std::size_t, Key>, typename KeyEqual=tc::decay_t<decltype(tc::equal_to)>, typename Alloc=std::allocator<std::pair<Key const, T>>>
	using unordered_map=std::unordered_map<Key, T, Hash, KeyEqual, Alloc>;
#else
	struct fn_equal;

	template<
		typename Rng,
		typename Hash=std::hash<Rng>,
		typename KeyEqual=tc::fn_equal,
		typename Alloc=std::allocator<Rng>
	>
	using unordered_set_range = std::unordered_set<Rng, Hash, KeyEqual, Alloc>;

	template<
		typename Rng,
		typename T,
		typename Hash=std::hash<Rng>,
		typename KeyEqual=tc::fn_equal,
		typename Alloc=std::allocator<std::pair<Rng const, T>>
	>
	using unordered_map_range = std::unordered_map<Rng, T, Hash, KeyEqual, Alloc>;

	using std::unordered_set;
	using std::unordered_map;
#endif

	namespace nothrow_range_detail {
		template<typename Iterator>
		concept nothrow_iterator_from_customization =
#ifdef __clang__
			tc::instance<std::remove_reference_t<Iterator>, std::__list_iterator> || // std::list::iterator
			tc::instance<std::remove_reference_t<Iterator>, std::__list_const_iterator> || // std::list::const_iterator
			tc::instance<std::remove_reference_t<Iterator>, std::__tree_const_iterator> || // std::set/multiset::iterator/const_iterator
			tc::instance<std::remove_reference_t<Iterator>, std::__map_iterator> || // std::map::iterator
			tc::instance<std::remove_reference_t<Iterator>, std::__map_const_iterator> || // std::map::const_iterator
			tc::instance<std::remove_reference_t<Iterator>, std::__hash_const_iterator> || // std::unordered_set::iterator/const_iterator
			tc::instance<std::remove_reference_t<Iterator>, std::__hash_map_iterator> || // std::unordered_map::iterator
			tc::instance<std::remove_reference_t<Iterator>, std::__hash_map_const_iterator> || // std::unordered_map::const_iterator
#endif
			tc::instance_ta<std::remove_reference_t<Iterator>, boost::intrusive::list_iterator> || // boost::intrusive::list::iterator/const_iterator
			tc::instance_ta<std::remove_reference_t<Iterator>, boost::intrusive::slist_iterator> // boost::intrusive::slist::iterator/const_iterator
		;

		template<nothrow_iterator_from_customization Iterator>
		bool constexpr nothrow_incrementable_impl<Iterator> = true;

		template<nothrow_iterator_from_customization Iterator>
		bool constexpr nothrow_dereferenceable_impl<Iterator> = true;
	}
}
