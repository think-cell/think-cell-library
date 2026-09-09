// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "fundamental.h"
#include <type_traits>

#ifdef _MSC_VER

namespace tc::this_type_detail {
	template<typename T, typename U>
	consteval auto get_member_pointer_class(T U::*) -> U;
}

#define TC_DEFINE_THIS_TYPE \
	TC_ALWAYSINLINE void this_type_injector() {} /* not declaration only to work with explicitly instantiated class (avoiding C4661)  */ \
	using this_type = decltype(tc::this_type_detail::get_member_pointer_class(&this_type_injector))

#else

namespace tc::this_type_adl {
	// friend injection https://stackoverflow.com/a/79521082
	template <typename Key>
	struct reader { consteval auto friend get_this_type(reader<Key> const&); };

	template <typename Key, typename T>
	struct writer {
		using type=void;
		consteval auto friend get_this_type(reader<Key> const&) { return std::type_identity<T>(); }
	};
}

// actual macro
#define TC_DEFINE_THIS_TYPE \
	struct this_type_token; \
	auto this_type_injector() \
		-> tc::this_type_adl::writer< \
			this_type_token, \
			std::remove_pointer_t<decltype(this)> \
		>::type = delete; /* not declaration only to work with explicitly instantiated class  */ \
	using this_type = decltype(get_this_type(std::declval<tc::this_type_adl::reader<this_type_token>&>()))::type
#endif
