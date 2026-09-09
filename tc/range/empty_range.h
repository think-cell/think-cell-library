// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../algorithm/break_or_continue.h"
#include "../algorithm/element.h"
#include "meta.h"

namespace tc {
	namespace empty_range_adl {
		struct TC_EMPTY_BASES empty_range : tc::enable_structured_bindings {
			TC_DEBUGINLINE static constexpr auto size() noexcept {
				return tc::least_uint_constant<0>{};
			}

			TC_DEBUGINLINE constexpr auto operator()(tc::unused /*sink*/) const& noexcept {
				return tc::constant<tc::continue_>();
			}

			template<tc::decayed Cont> requires
				tc::instance_or_derived<Cont, std::basic_string> ||
				tc::instance_or_derived<Cont, std::vector>
			TC_DEBUGINLINE constexpr operator Cont() const& noexcept {
				return Cont();
			}
		};

		TC_DEBUGINLINE constexpr auto for_each_reverse_impl(empty_range const&, tc::unused /*sink*/) noexcept {
			return tc::constant<tc::continue_>();
		}

		auto range_output_t_impl(empty_range const&) TC_UNEVALUATED -> boost::mp11::mp_list<>;
	}
	using empty_range_adl::empty_range;
}
