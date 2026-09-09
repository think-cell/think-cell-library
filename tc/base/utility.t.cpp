// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt


#include "assert_defs.h"
#include "enum.h"
#include "make.h"
#include "return_decltype.h"
#include "utility.h"
#include "type_traits.h"

namespace {
	namespace make_integer_sequence_test {
		static_assert(std::same_as<tc::make_integer_sequence<int, -1, 3>,  std::integer_sequence<int, -1, 0, 1, 2>>);
		static_assert(std::same_as<tc::make_integer_sequence<int, 2, 2>, std::integer_sequence<int>>);

		static_assert(std::same_as<tc::make_reverse_integer_sequence<int, -1, 3>, std::integer_sequence<int, 2, 1, 0, -1>>);
		static_assert(std::same_as<tc::make_reverse_integer_sequence<int, 2, 2>, std::integer_sequence<int>>);

		static_assert(std::same_as<tc::concat_integer_sequence<>, std::integer_sequence<bool>>);
		static_assert(std::same_as<tc::concat_integer_sequence<std::integer_sequence<char, 1, 2, 3>>, std::integer_sequence<char, 1, 2, 3>>);
		static_assert(std::same_as<tc::concat_integer_sequence<std::integer_sequence<int, 1, 2, 3>>, std::integer_sequence<int, 1, 2, 3>>);
		static_assert(std::same_as<tc::concat_integer_sequence<std::integer_sequence<unsigned, 1, 2, 3>, std::integer_sequence<std::size_t, 4, 5, 6>>, std::integer_sequence<std::size_t, 1, 2, 3, 4, 5, 6>>);
		static_assert(std::same_as<tc::concat_integer_sequence<std::integer_sequence<unsigned, 1, 2, 3>, std::integer_sequence<std::size_t, 4, 5, 6>, std::integer_sequence<unsigned char, 7>>, std::integer_sequence<std::size_t, 1, 2, 3, 4, 5, 6, 7>>);
		static_assert(std::same_as<tc::concat_index_sequence<>, std::index_sequence<>>);

		static_assert(std::same_as<tc::repeat_integer_sequence<std::index_sequence<0, 1, 2>, std::index_sequence<1, 2, 3>>, std::index_sequence<2, 3, 3>>);
		static_assert(std::same_as<tc::repeat_integer_sequence<std::index_sequence<>, std::integer_sequence<long>>, std::integer_sequence<long>>);
	}

	namespace is_contiguous_integer_sequence_test {
		static_assert(tc::contiguous_integer_sequence<std::make_index_sequence<0>>);
		static_assert(tc::contiguous_integer_sequence<std::make_index_sequence<1>>);
		static_assert(tc::contiguous_integer_sequence<std::make_index_sequence<2>>);
		static_assert(tc::contiguous_integer_sequence<std::make_index_sequence<10>>);

		static_assert(tc::contiguous_integer_sequence<tc::make_integer_sequence<int, 1, 1>>);
		static_assert(tc::contiguous_integer_sequence<tc::make_integer_sequence<int, 1, 5>>);
		static_assert(!tc::contiguous_integer_sequence<tc::make_reverse_integer_sequence<int, 1, 3>>);

		static_assert(tc::contiguous_integer_sequence<std::integer_sequence<int, -2, -1, 0, 1, 2, 3>>);
		static_assert(!tc::contiguous_integer_sequence<std::integer_sequence<int, 0, 2>>);
		static_assert(!tc::contiguous_integer_sequence<std::integer_sequence<int, 0, 2, 3>>);

		static_assert(!tc::contiguous_integer_sequence<int>);
	}

	namespace constant_test {
		static_assert( tc::constant<2>() == 2 );
		static_assert( std::same_as<tc::constant<2>, std::integral_constant<int,2>> );

		static_assert(std::same_as<tc::common_type_t<tc::constant<2>, long long>, long long>);
		static_assert(std::same_as<tc::common_type_t<tc::constant<2>, tc::constant<3ll>>, long long>);

		TC_DEFINE_ENUM(MyEnum,myenum,(ONE)(TWO))

		static_assert( tc::constant<myenumONE>() == myenumONE );
		static_assert( std::same_as<tc::constant<myenumONE>, std::integral_constant<MyEnum,myenumONE>> );

		static_assert(std::same_as<tc::common_type_t<tc::constant<myenumONE>, tc::constant<myenumONE>>, tc::constant<myenumONE>>);
		static_assert(std::same_as<tc::common_type_t<tc::constant<myenumONE>, tc::constant<myenumTWO>>, MyEnum>);

		static_assert( tc::make<tc::constant<myenumONE>>(myenumONE) == myenumONE );
		static_assert(std::same_as< decltype(tc::make<tc::constant<myenumONE>>(myenumONE)), tc::constant<myenumONE> >);
	}

	namespace decltype_return_test {
		struct A {
			int a;
			void access_a() & noexcept {
				static_assert(std::same_as<decltype(a), int>);
				static_assert(std::same_as<decltype((a)), int&>);
			}
			int& b;
			void access_b() & noexcept {
				static_assert(std::same_as<decltype(b), int&>);
				static_assert(std::same_as<decltype((b)), int&>);
			}
			int&& c;
			void access_c() & noexcept {
				static_assert(std::same_as<decltype(c), int&&>);
				static_assert(std::same_as<decltype((c)), int&>);
			}
		};
	}
}
