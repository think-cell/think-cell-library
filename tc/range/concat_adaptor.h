// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "join_adaptor.h"
#include "../tuple.h"

namespace tc {
	namespace concat_detail {
		namespace no_adl {
			struct fn_concat_impl final {
				[[nodiscard]] TC_DEBUGINLINE constexpr auto operator()() const& noexcept {
					return tc::empty_range();
				}

				template<typename Rng>
				[[nodiscard]] TC_DEBUGINLINE constexpr decltype(auto) operator()(Rng&& rng) const& noexcept {
					return tc_move_if_owned(rng);
				}
				// Ensures that tc_apply does not try to handle temporaries.
				template<tc::empty_type Rng>
				[[nodiscard]] TC_DEBUGINLINE constexpr auto operator()(Rng&& rng) const& noexcept {
					return rng;
				}

				template<typename... Rng> requires (1<sizeof...(Rng))
				[[nodiscard]] constexpr auto operator()(Rng&&... rng) const& noexcept {
					return tc::join(tc::tuple<Rng/* keep lvalue as reference, aggregate rvalue */...>{{ tc_move_if_owned(rng)... }});
				}
			};
		}
		using no_adl::fn_concat_impl;

		template<typename Rng>
		[[nodiscard]] TC_DEBUGINLINE constexpr decltype(auto) forward_range_as_tuple(Rng&& rng) noexcept {
			using is_join_adaptor = tc::is_instance_ta<std::remove_cvref_t<Rng>, tc::join_adaptor>;
			if constexpr (tc::safely_convertible_to<Rng&&, tc::empty_range>) {
				return tc::empty_range{};
			} else if constexpr (is_join_adaptor::value
				&& requires { // don't cause hard-errors if is_join_adaptor::value == false
					requires boost::mp11::mp_at_c<typename is_join_adaptor::arguments, 1>::value == tc::join_adaptor_detail::join_tuple_iterator;
				}
			){
				return tc_move_if_owned(rng).base_range();
			} else if constexpr (tc::empty_type<std::remove_reference_t<Rng>>) {
				return tc::make_tuple(tc_move_if_owned(rng));
			} else {
				return tc::tie(tc_move_if_owned(rng));
			}
		}
	}

	template<typename... Rng>
	[[nodiscard]] TC_DEBUGINLINE constexpr decltype(auto) concat(Rng&&... rng) noexcept {
		return tc_force_apply_pack(concat_detail::fn_concat_impl(), concat_detail::forward_range_as_tuple(tc_move_if_owned(rng)));
	}
}
