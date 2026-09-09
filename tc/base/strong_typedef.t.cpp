// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "assert_defs.h"
#include "strong_typedef.h"
#include "../unittest.h"

tc_strong_typedef(T1, int);
tc_strong_typedef(T2, int);

namespace {
	tc_strong_typedef(T3, int);
}

namespace abc {
	tc_strong_typedef(T4, int);
}

static_assert(!std::same_as<T1, T2>);
static_assert(!std::same_as<T1, T3>);
static_assert(!std::same_as<T1, abc::T4>);

static_assert(!std::same_as<T2, T3>);
static_assert(!std::same_as<T2, abc::T4>);

static_assert(!std::same_as<T3, abc::T4>);
