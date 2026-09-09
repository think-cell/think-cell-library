// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "index_range.h"
#include "../algorithm/element.h"
#include "../base/rvalue_property.h"
#include "../base/this_type.h"

namespace tc {
	namespace no_adl {
		template<typename Enum>
		struct all_values;
	}
	using no_adl::all_values;

	namespace no_adl {
		template<typename Derived, typename Key>
		struct TC_EMPTY_BASES dense_map_view {
		private:
			TC_DEFINE_THIS_TYPE;
			static constexpr decltype(auto) subscript(auto&& self, Key const key) noexcept {
				auto&& derived = tc::derived_cast<Derived>(tc_move_if_owned(self));
				auto const n = tc::all_values<Key>::index_of(key);
				if constexpr( std::is_rvalue_reference<decltype(tc::at(tc_move_if_owned(derived), n))>::value ) {
					static_assert( tc::has_stashing_index<std::remove_reference_t<decltype(derived)>>::value );
					return tc::decay_copy(tc::at(tc_move_if_owned(derived), n));
				} else {
					return tc::at(tc_move_if_owned(derived), n);
				}
			}

		public:
			using dense_map_key_type = Key;

			TC_RVALUE_THIS_NAMED_OVERLOAD_MOVABLE_MUTABLE_REF(operator[], subscript)
		};

		template<typename Params, bool Enable = true>
		struct TC_EMPTY_BASES dense_map_view_adaptor {};
		template<typename Params> requires tc::dense_map_like<typename Params::Rng>
		struct dense_map_view_adaptor<Params, true> : dense_map_view<typename Params::Derived, typename std::remove_reference_t<typename Params::Rng>::dense_map_key_type> {};
	}
	using no_adl::dense_map_view;
}

