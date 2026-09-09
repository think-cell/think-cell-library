// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "make_fwd.h"
#include "compare_fwd.h"
#include "casts.h"
#include "noncopyable.h"
#include "trivial_functors.h"
#include "../tuple.h"
#include <type_traits>
#include <optional>

namespace tc {
	namespace make_adl {
		template<tc::actual_char TTarget, tc::actual_char TSource>
		constexpr TTarget make_impl(adl_tag_t, std::type_identity<TTarget>, TSource src) noexcept {
			static_assert(tc::decayed<TTarget>);
			_ASSERTE(tc::char_in_range<TSource>(tc::to_underlying(src)));
			_ASSERTE(tc::char_in_range<TTarget>(tc::to_underlying(src)));
			return static_cast<TTarget>(src);
		}

		template<tc::actual_integer TTarget, std::floating_point TSource>
		constexpr TTarget make_impl(adl_tag_t, std::type_identity<TTarget>, TSource src) noexcept {
			TTarget target=static_cast<TTarget>(src);
			_ASSERTDEBUG(target==src); // default round-to-zero from floating point to integer is wrong most of the time, so we force rounding first
			return target;
		}

		template<std::floating_point TTarget, tc::actual_integer TSource>
		constexpr TTarget make_impl(adl_tag_t, std::type_identity<TTarget>, TSource src) noexcept {
			return static_cast<TTarget>(src); // silence warning for int to float conversion
		}

		template<tc::actual_integer_like TTarget, tc::actual_integer_like TSource>
		constexpr TTarget make_impl(adl_tag_t, std::type_identity<TTarget>, TSource src) noexcept {
			_ASSERTE(tc::in_range<TTarget>(src));
			return static_cast<TTarget>(src);
		}

		template<typename TTarget, tc::actual_integer TSource, TSource val> requires
			std::floating_point<TTarget> ||
			tc::actual_integer_like<TTarget>
		constexpr TTarget make_impl(adl_tag_t, std::type_identity<TTarget>, std::integral_constant<TSource, val>) noexcept {
			return tc::make<TTarget>(val);
		}

		template<typename T>
		std::streamoff make_impl(adl_tag_t, std::type_identity<std::streamoff>, std::fpos<T> const& pos) noexcept {
			return pos;
		}

		// tc::constant

		template<typename T, T t, typename TSource> requires tc::makeable_from<T, TSource&&>
		constexpr tc::constant<t> make_impl(adl_tag_t, std::type_identity<std::integral_constant<T, t>>, TSource&& source) noexcept {
			_ASSERTE(t == tc::make<T>(tc_move_if_owned(source)));
			return {};
		}
	}

	namespace return_cast_detail {
		namespace no_adl {
			template<typename... Args>
			struct [[nodiscard]] return_cast_impl final : tc::nonmovable {
				tc::tuple<Args&&...> m_tuple;
				template<tc::makeable_from<Args...> TTarget>
				TC_DEBUGINLINE constexpr operator TTarget() && return_MAYTHROW(
					tc_apply(tc::fn_make<std::remove_cv_t<TTarget>>(), tc_move(m_tuple))
				)

				TC_DEBUGINLINE constexpr return_cast_impl&& operator+() && noexcept {
					return static_cast<return_cast_impl&&>(*this);
				}
			};
		}

		template<typename... Args>
		TC_DEBUGINLINE constexpr no_adl::return_cast_impl<Args...> return_cast(Args&&... args) noexcept {
			return { {}, tc::tie(tc_move_if_owned(args)...) };
		}
	}

	// operator+ casts to xvalue to disallow tc_return_cast in function with auto return type.
	#define tc_return_cast/*(...)*/ \
		return +tc::return_cast_detail::return_cast /*(__VA_ARGS__)*/

	TC_DEFINE_FN_TMPL( tc::reluctant_make, (typename), fn_reluctant_make )

	namespace no_adl {
		template<typename TTarget, typename... Args>
		struct [[nodiscard]] lazy_make final : tc::nonmovable {
			tc::tuple<Args&&...> m_tuple;
			// std::remove_cv affects only values and leaves const/volatile references untouched, which is what we want.
			TC_DEBUGINLINE constexpr operator TTarget() && return_MAYTHROW(
				tc_apply(tc::fn_make<std::remove_cv_t<TTarget>>(), tc_move(m_tuple))
			)
		};

		template <typename TTarget, typename... Args>
		struct is_value_safely_constructible<TTarget, lazy_make<TTarget, Args...>&&> : tc::constant<true> {};
	}

	template<typename T, typename... Args> requires tc::makeable_from<T, Args&&...>
	TC_DEBUGINLINE constexpr tc::no_adl::lazy_make<T, Args...> lazy_make(Args&&... args) noexcept {
		return { {}, tc::tie(tc_move_if_owned(args)...) };
	}

	template<typename T, typename Arg> requires tc::makeable_from<T, Arg&&>
	TC_DEBUGINLINE constexpr decltype(auto) reluctant_lazy_make(Arg&& arg) noexcept {
		if constexpr(tc::safely_constructible_from<T, Arg&&>) {
			return tc_move_if_owned(arg);
		} else {
			return tc::lazy_make<T>(tc_move_if_owned(arg));
		}
	}

	namespace detail {
		template<typename T, typename Func, typename... Args, std::enable_if_t<static_cast<bool>(tc::safely_constructible_from<T, Args&&...>)>* = nullptr> // TODO CWG2369: https://cplusplus.github.io/CWG/issues/2369.html; static_cast to workaround gcc bug
		TC_DEBUGINLINE constexpr auto with_lazy_make_impl(Func func, Args&&... args) return_decltype_MAYTHROW(
			func(tc_move_if_owned(args)...)
		)

		template<typename T, typename Func, typename... Args, std::enable_if_t<!static_cast<bool>(tc::safely_constructible_from<T, Args&&...>)>* = nullptr> // TODO CWG2369: https://cplusplus.github.io/CWG/issues/2369.html; static_cast to workaround gcc bug
		TC_DEBUGINLINE constexpr auto with_lazy_make_impl(Func func, Args&&... args) return_decltype_MAYTHROW(
			func(tc::lazy_make<T>(tc_move_if_owned(args)...))
		)
	}

	template<typename T, typename Func, typename... Args>
	TC_DEBUGINLINE constexpr auto with_lazy_make(Func&& func, Args&&... args) return_decltype_MAYTHROW(
		tc::detail::with_lazy_make_impl<T>(tc_move_if_owned(func), tc_move_if_owned(args)...)
	)

	namespace make_adl {
		// std::pair

		template<typename TTargetFirst, typename TTargetSecond, typename TSourceFirst, typename TSourceSecond>
			 requires tc::makeable_from<TTargetFirst, TSourceFirst&&>
				&& tc::makeable_from<TTargetSecond, TSourceSecond&&>
		constexpr auto make_impl(adl_tag_t, std::type_identity<std::pair<TTargetFirst, TTargetSecond>>, TSourceFirst&& first, TSourceSecond&& second)
			noexcept(
				noexcept(tc::make<TTargetFirst>(tc_move_if_owned(first))) &&
				noexcept(tc::make<TTargetSecond>(tc_move_if_owned(second)))
			)
		{
			return std::pair<TTargetFirst, TTargetSecond>(
				tc::reluctant_lazy_make<TTargetFirst>(tc_move_if_owned(first)),
				tc::reluctant_lazy_make<TTargetSecond>(tc_move_if_owned(second))
			);
		}

		// std::optional

		template<typename T, typename... TSource> requires tc::makeable_from<T, TSource&&...>
		constexpr std::optional<T> make_impl(adl_tag_t, std::type_identity<std::optional<T>>, std::in_place_t, TSource&&... src) noexcept(noexcept(tc::make<T>(tc_move_if_owned(src)...))) {
			return tc::with_lazy_make<T> (
				[](auto&&... args) return_ctor_MAYTHROW(std::optional<T>, (std::in_place, tc_move_if_owned(args)...)),
				tc_move_if_owned(src)...
			);
		}

		template<typename T, typename TSource>
		constexpr auto make_impl(adl_tag_t, std::type_identity<std::optional<T>>, TSource&& source) return_decltype_MAYTHROW(
			source ? tc::make<std::optional<T>>(std::in_place, *tc_move_if_owned(source)) : std::nullopt
		)

		template<typename TSource> requires std::same_as<tc::decay_t<TSource>, std::nullopt_t>
		constexpr auto make_impl(adl_tag_t, std::type_identity<bool>, TSource&&) noexcept {
			return false;
		}
	}

	template<typename T, typename... Args>
	constexpr T& optional_emplace(std::optional<T>& o, Args&& ... args) noexcept(noexcept(tc::make<T>(tc_move_if_owned(args)...))) {
		return tc::with_lazy_make<T>(
			[&](auto&&... args2) MAYTHROW -> T& {
				return o.emplace(tc_move_if_owned(args2)...);
			},
			tc_move_if_owned(args)...
		);
	}
}
