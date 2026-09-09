// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "assert_defs.h"
#include "temporary.h"

#include "return_decltype.h"
#include "type_traits.h"

static_assert(std::same_as<tc::prvalue_as_temporary_t<int>, tc::temporary<int, 0>>);
static_assert(std::same_as<tc::prvalue_as_temporary_t<int&>, int&>);
static_assert(std::same_as<tc::prvalue_as_temporary_t<int&&>, int&&>);
static_assert(std::same_as<tc::prvalue_as_temporary_t<tc::temporary<int, 0>>, tc::temporary<int, 0>>);
static_assert(std::same_as<tc::prvalue_as_temporary_t<tc::temporary<int, 1>>, tc::temporary<int, 1>>);

static_assert(std::same_as<tc::return_temporary_t<int>, int>);
static_assert(std::same_as<tc::return_temporary_t<int&>, int&>);
static_assert(std::same_as<tc::return_temporary_t<int&&>, int&&>);
static_assert(std::same_as<tc::return_temporary_t<tc::temporary<int, 0>>, int>);
static_assert(std::same_as<tc::return_temporary_t<tc::temporary<int const, 0>>, int>);
static_assert(std::same_as<tc::return_temporary_t<tc::temporary<int, 1>>, tc::temporary<int, 1>>);

static_assert(std::same_as<tc::store_temporary_t<int>, int>);
static_assert(std::same_as<tc::store_temporary_t<int&>, int&>);
static_assert(std::same_as<tc::store_temporary_t<int&&>, int&&>);
static_assert(std::same_as<tc::store_temporary_t<tc::temporary<int, 0>>, int>);
static_assert(std::same_as<tc::store_temporary_t<tc::temporary<int const, 0>>, int>);
static_assert(std::same_as<tc::store_temporary_t<tc::temporary<int, 1>>, int>);

static_assert(std::same_as<tc::unwrap_temporary_t<int>, int>);
static_assert(std::same_as<tc::unwrap_temporary_t<int&>, int&>);
static_assert(std::same_as<tc::unwrap_temporary_t<int&&>, int&&>);
static_assert(std::same_as<tc::unwrap_temporary_t<tc::temporary<int, 0>>, int&&>);
static_assert(std::same_as<tc::unwrap_temporary_t<tc::temporary<int, 0>&&>, int&&>);
static_assert(std::same_as<tc::unwrap_temporary_t<tc::temporary<int, 0> const&&>, int&&>);
static_assert(std::same_as<tc::unwrap_temporary_t<tc::temporary<int, 0>&>, int&>);
static_assert(std::same_as<tc::unwrap_temporary_t<tc::temporary<int, 0> const&>, int&>);

static_assert(std::same_as<tc::rewrap_temporary_t<int, tc::temporary<int, 0>>, int>);
static_assert(std::same_as<tc::rewrap_temporary_t<int&, tc::temporary<int, 0>>, int&>);
static_assert(std::same_as<tc::rewrap_temporary_t<int&&, tc::temporary<int, 0>>, tc::temporary<int, 0>>);
static_assert(std::same_as<tc::rewrap_temporary_t<int&&, tc::temporary<int, 0>, tc::temporary<int, 1>>, tc::temporary<int, 0>>);

static_assert(std::same_as<tc::common_type_t<tc::temporary<int, 0>&&, short&, int const&&>, int>);

static_assert(std::same_as<tc::common_reference_t<tc::temporary<int, 0>, int&, int&&>, tc::temporary<int const, 0>>);
static_assert(std::same_as<tc::common_reference_t<tc::temporary<int, 0>&&, int&, int&&>, tc::temporary<int const, 0>>);
static_assert(std::same_as<tc::common_reference_t<tc::temporary<int, 0>, int&&>, tc::temporary<int, 0>>);
static_assert(std::same_as<tc::common_reference_t<tc::temporary<int, 0>, int, int&&>, int>);
static_assert(std::same_as<tc::common_reference_t<tc::temporary<int, 0>, tc::temporary<int, 1>>, tc::temporary<int, 0>>);

static_assert(std::same_as<tc::auto_cref_t<int>, int const>);
static_assert(std::same_as<tc::auto_cref_t<int&>, int const&>);
static_assert(std::same_as<tc::auto_cref_t<int&&>, int const>);
static_assert(std::same_as<tc::auto_cref_t<tc::temporary<int, 0>>, int const>);
static_assert(std::same_as<tc::auto_cref_t<tc::temporary<int const, 0>>, int const>);
static_assert(std::same_as<tc::auto_cref_t<tc::temporary<int, 1>>, tc::temporary<int const, 1> const>);
