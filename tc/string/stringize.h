// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#define TC_STRINGIZE(macro,text) TC_STRINGIZE_I(macro,text)
#define TC_STRINGIZE_I(macro,text) macro( #text )
