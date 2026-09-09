// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once
#include "iota_range.h"

namespace tc {
	////////////////////////
	// repeat_n

	template<bool c_bAllowConstant = true, typename N>
	TC_DEBUGINLINE constexpr auto repeat_n_size(N n) noexcept {
		if constexpr(tc::actual_integer<N>) {
			return tc::as_unsigned(n);
		} else if constexpr(requires { requires tc::actual_integer<decltype(N::value)>; }) {
			if constexpr(c_bAllowConstant) {
				return tc::least_uint_constant<N::value>();
			} else {
				return tc::least_uint_constant<N::value>::value;
			}
		} else {
			return tc::make<std::size_t>(n);
		}
	}

	namespace no_adl {
		template <typename N, typename T>
		struct [[nodiscard]] TC_EMPTY_BASES repeat_n : tc::iota_range_adaptor<repeat_n<N, T>, decltype(tc::repeat_n_size</*c_bAllowConstant*/false>(std::declval<N>()))>
		{
		private:
			static_assert(std::same_as<N, decltype(tc::repeat_n_size(std::declval<N>()))>);
			TC_DEFINE_THIS_TYPE;
			TC_NO_UNIQUE_ADDRESS N m_n;
			TC_NO_UNIQUE_ADDRESS tc::reference_or_value<T> m_t;
		public:
			using typename this_type::index_range_adaptor::tc_index;

			constexpr repeat_n() = default;
			constexpr repeat_n(auto const n, auto&& t) noexcept
				: m_n(tc::repeat_n_size(n))
				, m_t(aggregate_tag, tc_move_if_owned(t))
			{}

			TC_DEBUGINLINE constexpr N size() const& noexcept {
				return m_n;
			}

		private:
			TC_STATIC_FINAL_MOD(constexpr static, begin_index)() noexcept -> tc_index {
				return 0;
			}

			TC_STATIC_FINAL_MOD(constexpr, end_index)() const& noexcept -> tc_index {
				return tc::make<tc_index>(m_n);
			}

			TC_STATIC_FINAL_MOD_FORWARD(
				TC_FWD(template<typename Self, typename Index> constexpr),
				dereference_index
			)(TC_EXPLICIT_THIS Self&& self, Index&& idx) return_decltype_allow_xvalue_noexcept(
				tc_rewrap_temporary(Self, *tc_unwrap_temporary(tc_move_if_owned(self)).m_t)
			)
		};
		template<typename N, typename T>
		repeat_n(N n, T&&) -> repeat_n<decltype(tc::repeat_n_size(n)), T>;
	}
	using no_adl::repeat_n;

	template<typename N, typename T>
	constexpr auto enable_empty_msvc_workaround<tc::repeat_n<N, T>> = tc::empty_type<N> && tc::empty_type<tc::reference_or_value<T>>;
}
