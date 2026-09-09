// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "../base/assert_defs.h"
#include "rebind_allocator.h"
#include "container.h"
#include "string.h"
#include "../inplace_vector.h"

namespace {
	template< typename T >
	struct other_allocator : std::allocator<T> {
		template<typename U>
		struct rebind final {
			using other = other_allocator<U>;
		};
	};

	template<typename Alloc>
	struct foo {};

	static_assert(std::same_as<
		tc::rebind_allocator<
			foo< std::allocator<unsigned char> >,
			other_allocator<unsigned char>
		>::type,
		foo< other_allocator<unsigned char> >
	>);

	static_assert(std::same_as<
		tc::rebind_allocator<
			int,
			other_allocator<unsigned char>
		>::type,
		int
	>);

	static_assert(std::same_as<
		tc::rebind_allocator<
			tc::vector<int>,
			other_allocator<unsigned char>
		>::type,
		tc::vector<
			int,
			other_allocator<int>
		>
	>);

	static_assert(std::same_as<
		tc::rebind_allocator<
			tc::string<char>,
			other_allocator<unsigned char>
		>::type,
		tc::string<
			char,
			other_allocator<char>
		>
	>);

	static_assert(std::same_as<
		tc::rebind_allocator<
			tc::map<char,int>,
			other_allocator<unsigned char>
		>::type,
		tc::map<
			char,
			int,
			tc::less_key,
			other_allocator<std::pair<const char,int>>
		>
	>);

	static_assert(std::same_as<
		tc::rebind_allocator<
			std::pair< tc::vector<char>, int >,
			other_allocator<unsigned char>
		>::type,
		std::pair< tc::vector<char, other_allocator<char>>, int >
	>);

	static_assert(std::same_as<
		tc::rebind_allocator<
			std::pair< tc::vector<char>, int >,
			other_allocator<unsigned char>
		>::type,
		std::pair< tc::vector<char, other_allocator<char>>, int >
	>);

	static_assert(std::same_as<
		tc::rebind_allocator<
			tc::map_range<
				tc::string<char>,
				tc::vector< tc::string<char> >
			>,
			other_allocator<unsigned char>
		>::type,
		tc::map_range<
			tc::string<
				char,
				other_allocator<char>
			>,
			tc::vector<
				tc::string<
					char,
					other_allocator<char>
				>,
				other_allocator<
					tc::string<
						char,
						other_allocator<char>
					>
				>
			>,
			decltype(tc::less_from_three_way(tc::fn_lexicographical_compare_three_way())),
			other_allocator< std::pair< const
				tc::string<
					char,
					other_allocator<char>
				>,
				tc::vector<
					tc::string<
						char,
						other_allocator<char>
					>,
					other_allocator<
						tc::string<
							char,
							other_allocator<char>
						>
					>
				>
			>>
		>
	>);

	
	static_assert(std::same_as<
		tc::rebind_allocator<
			tc::inplace_vector<
				tc::vector<int>,
				3
			>,
			other_allocator<unsigned char>
		>::type,
		tc::inplace_vector<
			tc::vector<int, other_allocator<int> >,
			3
		>
	>);

	static_assert(std::same_as<
		tc::rebind_allocator<
			tc::vector<int> const(&)[3],
			other_allocator<unsigned char>
		>::type,
		tc::vector<int, other_allocator<int> > const (&)[3]
	>);
}
