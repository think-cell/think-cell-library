// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "casts.h"
#include "../range/subrange.h"
#include "../array.h"

//-----------------------------------------------------------------------------------------------------------------------------

namespace tc {
	template<typename T, tc::contiguous_range Rng> requires std::same_as<unsigned char, tc::range_value_t<Rng&>> && tc::has_size<Rng>
	[[nodiscard]] auto as_typed_range(Rng&& rng) noexcept {
		static_assert(tc::decayed<T>);
		static_assert(std::is_trivially_copyable<T>::value);
		_ASSERTEQUAL(tc::size(rng)%sizeof(T), 0); // not using tc::idiv with tc::norounding because we don't want additional checks
		if constexpr (tc::safely_constructible_from<tc::span<unsigned char const>, Rng&&>) {
#if __cpp_lib_start_lifetime_as
			auto ptr = std::start_lifetime_as_array<T>(tc::ptr_begin(rng), tc::size(rng) / sizeof(T));
#else
			auto ptr = reinterpret_cast<T const*>(tc::ptr_begin(rng)); // TODO: undefined behavior, remove once we have C++23 everywhere
#endif
			return tc::slice(ptr, ptr + tc::size(rng) / sizeof(T));
		} else {
			struct typed_range_t final {
				explicit typed_range_t(Rng&& rng) noexcept : m_rng(tc_move(rng)) {}
				auto begin() const& noexcept {
#if __cpp_lib_start_lifetime_as
					return std::start_lifetime_as_array<T>(tc::ptr_begin(m_rng), tc::size(m_rng) / sizeof(T));
#else
					return reinterpret_cast<T const*>(tc::ptr_begin(m_rng)); // TODO: undefined behavior, remove once we have C++23 everywhere
#endif
				}
				auto end() const& noexcept { return begin() + tc::size(m_rng) / sizeof(T); }
			private:
				static_assert(!std::is_reference<Rng>::value);
				Rng m_rng;
			};
			return typed_range_t(tc_move(rng));
		}
	}

	namespace no_adl {
		template<typename Sink, typename T>
		struct typed_range_sink /*not final*/ {
			static_assert(tc::decayed<Sink>);
			using guaranteed_break_or_continue = guaranteed_break_or_continue_t<Sink>;
			Sink m_sink;

			auto chunk(tc::span<unsigned char const> rng) const& return_decltype_MAYTHROW(
				tc::for_each(tc::as_typed_range<T>(rng), m_sink) // MAYTHROW
			)

			template<typename S, std::enable_if_t<std::same_as<S, unsigned char> && 1==sizeof(T)>* = nullptr>
			auto operator()(S byte) const& return_decltype_MAYTHROW(
				chunk(tc::single(byte)) // MAYTHROW
			)
		};

		template<typename T, typename Source>
		struct typed_range_adaptor : tc::generator_range_adaptor<Source> {
			friend auto range_output_t_impl(typed_range_adaptor const&) TC_UNEVALUATED -> boost::mp11::mp_list<T const&>;
			using tc::generator_range_adaptor<Source>::generator_range_adaptor;

			template<typename Sink>
			static auto adapted_sink(Sink&& sink, tc::constant<false> /*bReversed*/) noexcept {
				return typed_range_sink<tc::decay_t<Sink>, T>{tc_move_if_owned(sink)};
			}
		};
	}

	template<typename T, typename Rng>
	[[nodiscard]] auto typed_range(Rng&& rng) noexcept {
		return no_adl::typed_range_adaptor<T, Rng>{tc::aggregate_tag, tc_move_if_owned(rng)};
	}
}
