// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "ref.h"

namespace {
	struct S : tc::nonmovable {};
}

static_assert(requires { tc::make<tc::function_ref<S() noexcept>>([]() noexcept { return S(); }); });
