// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once 

#include <memory>
#include <type_traits>
#include <utility>

namespace tc {
#if TC_ARCH != TC_ARCH_X86 && !defined(__clang__)
	// forward declaration needed to workaround bug in VC++ 14.12.25827
	namespace inplace_vector_adl {
		template< typename T, std::size_t N > struct inplace_vector;
	}
	using inplace_vector_adl::inplace_vector;
#endif

	namespace no_adl {
		template< typename T, typename NewAlloc >
		struct rebind_allocator;

		template<typename T>
		concept allocator_type = requires { std::declval<T&>().deallocate(std::declval<T&>().allocate(0),0); };
		
		template< typename T, typename NewAlloc >
		struct rebind_allocator_plain;

		template< allocator_type T, typename NewAlloc >
		struct rebind_allocator_plain< T, NewAlloc > {
			using type =
				typename std::allocator_traits<NewAlloc>::template rebind_alloc< typename rebind_allocator<
					typename std::allocator_traits<T>::value_type
				, NewAlloc >::type >;
		};

		template< typename T, typename NewAlloc>
		struct rebind_allocator_of_template {
			using type = T;
		};

		template< template<typename...> typename T, typename... A0, typename NewAlloc>
		struct rebind_allocator_of_template< T<A0...>, NewAlloc> {
			using type = T<
				typename rebind_allocator< A0, NewAlloc >::type...
			>;
		};

		// for tc::inplace_vector, tc::array, std::array or SomeType<T, bool>...
		template< template<typename, auto> typename T, typename A0, auto a1, typename NewAlloc>
		struct rebind_allocator_of_template< T<A0, a1>, NewAlloc> {
			using type = T<
				typename rebind_allocator< A0, NewAlloc >::type,
				a1
			>;
		};

		// for C array
		template< typename T, std::size_t N, typename NewAlloc>
		struct rebind_allocator_of_template< T[N], NewAlloc> {
			using type = typename rebind_allocator< T, NewAlloc >::type[N];
		};

		template< typename T, typename NewAlloc > requires (!allocator_type<T>)
		struct rebind_allocator_plain< T, NewAlloc > {
			using type=typename rebind_allocator_of_template<T, NewAlloc>::type;
		};

		template< typename T, typename NewAlloc >
		struct rebind_allocator {
			using type = typename rebind_allocator_plain<T, NewAlloc>::type;
		};

		template< typename T, typename NewAlloc >
		struct rebind_allocator<T const, NewAlloc> {
			using type = typename rebind_allocator<T, NewAlloc>::type const;
		};

		template< typename T, typename NewAlloc >
		struct rebind_allocator<T volatile, NewAlloc> {
			using type = typename rebind_allocator<T, NewAlloc>::type volatile;
		};

		template< typename T, typename NewAlloc >
		struct rebind_allocator<T const volatile, NewAlloc> {
			using type = typename rebind_allocator<T, NewAlloc>::type const volatile;
		};

		template< typename T, typename NewAlloc >
		struct rebind_allocator<T&, NewAlloc> {
			using type = typename rebind_allocator<T, NewAlloc>::type&;
		};

		template< typename T, typename NewAlloc >
		struct rebind_allocator<T&&, NewAlloc> {
			using type = typename rebind_allocator<T, NewAlloc>::type&&;
		};
	}
	using no_adl::rebind_allocator;

	template<typename T, typename Alloc>
	using rebind_allocator_t = typename rebind_allocator<T, Alloc>::type;
}
