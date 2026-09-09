// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "assert_defs.h"
#include "rvalue_property.h"
#include "type_traits.h"
#include "../unittest.h"

namespace {
	struct A final {
		TC_DEFINE_THIS_TYPE;
		template<typename Self>
		static decltype(auto) test_(Self&& self) noexcept {
			return (tc_move_if_owned(self).i);
		}
		int i;
		
		TC_RVALUE_THIS_OVERLOAD_CONST(test);
	};

	static_assert(std::same_as<decltype(std::declval<A>().test()), int const&&>);
	static_assert(std::same_as<decltype(std::declval<A const>().test()), int const&&>);
	static_assert(std::same_as<decltype(std::declval<A&&>().test()), int const&&>);
	static_assert(std::same_as<decltype(std::declval<A const&&>().test()), int const&&>);
	static_assert(std::same_as<decltype(std::declval<A&>().test()), int const&>);
	static_assert(std::same_as<decltype(std::declval<A const&>().test()), int const&>);

	
	struct B final {
		TC_DEFINE_THIS_TYPE;
		template<typename Self>
		static decltype(auto) test_(Self&& self) noexcept {
			return (tc_move_if_owned(self).i);
		}
		int i;
		
		TC_RVALUE_THIS_OVERLOAD_MOVABLE(test);
	};
	
	static_assert(std::same_as<decltype(std::declval<B>().test()), int&&>);
	static_assert(std::same_as<decltype(std::declval<B const>().test()), int const&&>);
	static_assert(std::same_as<decltype(std::declval<B&&>().test()), int&&>);
	static_assert(std::same_as<decltype(std::declval<B const&&>().test()), int const&&>);
	static_assert(std::same_as<decltype(std::declval<B&>().test()), int const&>);
	static_assert(std::same_as<decltype(std::declval<B const&>().test()), int const&>);
	
	struct C final {
		TC_DEFINE_THIS_TYPE;
		template<typename Self>
		static decltype(auto) test_(Self&& self) noexcept {
			return (tc_move_if_owned(self).i);
		}
		int i;
		
		TC_RVALUE_THIS_OVERLOAD_MOVABLE_MUTABLE_REF(test);
	};
	
	static_assert(std::same_as<decltype(std::declval<C>().test()), int&&>);
	static_assert(std::same_as<decltype(std::declval<C const>().test()), int const&&>);
	static_assert(std::same_as<decltype(std::declval<C&&>().test()), int&&>);
	static_assert(std::same_as<decltype(std::declval<C const&&>().test()), int const&&>);
	static_assert(std::same_as<decltype(std::declval<C&>().test()), int&>);
	static_assert(std::same_as<decltype(std::declval<C const&>().test()), int const&>);
}
