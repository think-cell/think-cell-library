// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "type_traits_fwd.h"
#include "../range/range_return_fwd.h"

namespace tc {
	namespace literal_range_adl {
		template <typename T, auto... Ts>
		struct literal_range;
	}
	using literal_range_adl::literal_range;

	TC_DEFINE_TAG_TYPE(take_impl_tag)

	namespace str_param_adl {
		template <typename Char, std::size_t N> requires tc::char_like<Char> && (!std::is_volatile<Char>::value)
		struct str_param final {
			consteval str_param(Char const (&str)[N]) noexcept {
				for(std::size_t i=0; i<N; ++i) m_str[i]=str[i]; // avoid using library functions to prevent circular dependency on _ASSERT
			}
			template <auto ... Cs>
			consteval str_param(literal_range<Char, Cs...>) noexcept {
				STATICASSERTEQUAL(sizeof...(Cs) + 1, N);
				std::size_t idx = 0;
				((m_str[idx++] = Cs), ...); // avoid using library functions to prevent circular dependency on _ASSERT
				m_str[idx] = Char();
			}
			consteval str_param(take_impl_tag_t, Char const* pch) noexcept {
				for(std::size_t i=0; i<N; ++i) m_str[i]=*pch++; // avoid using library functions to prevent circular dependency on _ASSERT
			}

			TC_DEBUGINLINE constexpr auto begin() const& noexcept {
				return &m_str[0];
			}

			TC_DEBUGINLINE constexpr auto end() const& noexcept {
				return &m_str[N-1];
			}

			TC_DEBUGINLINE static constexpr auto size() noexcept {
				return tc::least_uint_constant<N-1>{};
			}

			TC_DEBUGINLINE constexpr operator auto const&() const& noexcept {
				return m_str;
			}

			TC_DEBUGINLINE constexpr Char operator[](std::size_t idx) const& noexcept {
				return m_str[idx];
			}

			Char m_str[N];

			friend consteval auto use_iter_move_on_xvalue_dereference_index_impl(str_param const&&) noexcept { return tc::constant<true>(); }
		};

		template <typename Char, auto ... Cs>
		str_param(literal_range<Char, Cs...>) -> str_param<Char, sizeof...(Cs) + 1>;
	}
	using str_param_adl::str_param;

	template<std::same_as<tc::return_drop> RangeReturn, typename Char, std::size_t N, std::size_t M>
	consteval tc::str_param<Char, N - M> begin_next(tc::str_param<Char, N> str, tc::constant<M>) {
		static_assert(M <= N);
		return {tc::take_impl_tag, str.m_str + M};
	}
}
