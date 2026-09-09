// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "meta.h"
#include "../base/casts.h"
#include "../algorithm/element.h"

namespace tc {
	namespace literal_range_detail {
		template <typename T, auto... Ts>
		inline constexpr T const array[] = {T(Ts)...};

		template <tc::actual_char T, auto... Ts>
#if defined(__clang__) && !defined(TC_DEBUG)
		// We make it static, so it matches a string literal.
		// That way, compilers are able to de-duplicate it: https://godbolt.org/z/9hjjxrTnx
		// This de-duplicate only works with clang release build
		static
#else
		inline
#endif
		constexpr T const c_str[] = {T(Ts)..., T()};
	}

	namespace literal_range_adl {
		// Note that Ts... does not have the type of T but can be some other type, that can be used to construct T in the array initializer.
		// This keeps the instantiated name of the type small - for example, a value of tc::char_ascii is something like `tc::char_ascii<template-params>{tc::additive<>{}, value}`,
		// but if passed as `char` it is just `value`.
		template <typename T, auto... Ts>
		struct literal_range final : tc::enable_structured_bindings {
			// The return type should be an array reference so we don't lose type information.
			// However, there is a bug in the current MSVC version, that doesn't allow decltype(auto): https://developercommunity.visualstudio.com/t/decltypeauto-strips-reference-of-array-types/218527
			TC_CLANG_WORKAROUND_CONSTEVAL static auto as_array() noexcept -> T const (&)[sizeof...(Ts) + (tc::actual_char<T> ? 1 : 0)]{
				if constexpr (tc::actual_char<T>) {
					return literal_range_detail::c_str<T, Ts...>;
				} else {
					return literal_range_detail::array<T, Ts...>;
				}
			}

			// Implicit conversion to C string, if it's a C string.
			template <std::same_as<T const*> Target>
			TC_DEBUGINLINE constexpr operator Target() const& noexcept
				requires tc::actual_char<T> && (tc::strlen(literal_range::as_array()) == sizeof...(Ts))
			{
				return as_array(); // decays to pointer
			}

			TC_DEBUGINLINE constexpr T const* begin() const& noexcept {
				return as_array();
			}
			TC_DEBUGINLINE constexpr T const* end() const& noexcept {
				return as_array() + sizeof...(Ts);
			}

			TC_DEBUGINLINE static constexpr auto size() noexcept {
				return tc::least_uint_constant<sizeof...(Ts)>{};
			}

			template<typename RangeReturn, auto n>
			TC_DEBUGINLINE friend constexpr decltype(auto) at_impl(std::type_identity<RangeReturn>, literal_range const& self, tc::constant<n>) noexcept {
				static_assert(0 <= n);
				if constexpr (n < sizeof...(Ts)) {
					if constexpr (!RangeReturn::requires_iterator) {
						// Optimization: avoid instantiating the array in runtime storage.
						return RangeReturn::template pack_element<literal_range>(tc_as_constexpr(as_array()[n]));
					} else {
						return tc::at<RangeReturn>(as_array(), tc::constant<n>());
					}
				} else {
					return RangeReturn::pack_no_element(self);
				}
			}
		};
	}
	using literal_range_adl::literal_range;

	template <typename T, auto... Ts>
	constexpr auto enable_borrowed_range<tc::literal_range<T, Ts...>> = true;

	template <auto... Ts>
	constexpr literal_range<tc::common_type_t<decltype(Ts)...>, Ts...> literal_range_of = {};

	template<std::array a, std::size_t... I>
	consteval auto make_literal_range_impl(std::index_sequence<I...>) noexcept
		-> tc::literal_range<tc::range_value_t<decltype(a)>, a[I]...>
	{
		return {};
	}

	template<std::array a>
	consteval auto make_literal_range() noexcept {
		return tc::make_literal_range_impl<a>(std::make_index_sequence<tc::size_raw(a)>());
	}

	namespace literal_range_detail {
		template <typename T>
		auto constexpr is_literal_range = false;
		template <typename T, auto... Ts>
		constexpr auto is_literal_range<literal_range<T, Ts...>> = true;
	}
	template <typename T>
	concept is_literal_range = literal_range_detail::is_literal_range<tc::decay_t<T>>;
}
