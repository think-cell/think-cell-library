// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "this_type.h"

struct S {
	TC_DEFINE_THIS_TYPE;
};

template<typename T>
struct Template {
	TC_DEFINE_THIS_TYPE;

	template<typename U>
	struct Nested {
		TC_DEFINE_THIS_TYPE;
	};
};

#define ASSERTTHISTYPE(...) \
	static_assert(std::is_same_v<__VA_ARGS__, __VA_ARGS__::this_type>)

ASSERTTHISTYPE(S);
ASSERTTHISTYPE(Template<void>);
ASSERTTHISTYPE(Template<S>);
ASSERTTHISTYPE(Template<S>::Nested<void>);
