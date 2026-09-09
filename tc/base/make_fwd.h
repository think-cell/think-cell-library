// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "type_traits_fwd.h"
#include "template_func.h"
#include "invoke.h"
#include <array>

//////////////////////////////////////////////////////////////////
// generic initialization and assignment between different types
//
// Copy/move/assignment cannot be overloaded for third party types
// or builtins.
//
// If tc::make<T, S> is used to convert a builtin numeric type S into
// another builtin numeric type T, rounding and range checks are
// applied.
//
// For other types, the default behavior of make is
//   A a(tc::make<A>(b))                       is equivalent to   A(a) ,
//   a=tc::make<remove_reference<A>::type>(b)  is equivalent to   a=b ,
// i.e., the argument b is forwarded to the copy/move/assignment operators
// of A.
//
// Specialize make if additional conversions for specific target
// types are required.

namespace tc {
	TC_DEFINE_TAG_TYPE(fill_tag)
	TC_DEFINE_TAG_TYPE(range_tag)

	namespace no_adl {
		template<typename T>
		struct char_limits;

		template<>
		struct char_limits<char> {
			static constexpr std::size_t c_nMaxCodeUnitsPerCodePoint = 4;

			[[nodiscard]] static constexpr bool interval_in_range(unsigned int nFirst, unsigned int nLast) noexcept {
				return nLast <= 0x7F;
			}
		};

		template<>
		struct char_limits<char16_t> {
			static constexpr std::size_t c_nMaxCodeUnitsPerCodePoint = 2;

			[[nodiscard]] static constexpr bool interval_in_range(unsigned int nFirst, unsigned int nLast) noexcept {
				return nLast <= 0xD7FF || (0xE000 <= nFirst && nLast <= 0xFFFF);
			}
		};

		template<>
		struct char_limits<char32_t> {
			static constexpr std::size_t c_nMaxCodeUnitsPerCodePoint = 1;

			[[nodiscard]] static constexpr bool interval_in_range(unsigned int nFirst, unsigned int nLast) noexcept {
				return nLast <= 0xD7FF || (0xE000 <= nFirst && nLast <= 0x10FFFF);
			}
		};

		struct char_limits_undefined_dummy {};

		template<>
		struct char_limits<wchar_t> :
			std::conditional_t<
				2 == sizeof(wchar_t),
				char_limits<char16_t>,
				std::conditional_t<
					4 == sizeof(wchar_t),
					char_limits<char32_t>,
					char_limits_undefined_dummy
				>
			>
		{};

	}
	using no_adl::char_limits;

	template <typename T>
	[[nodiscard]] constexpr bool char_in_range(unsigned int const n) noexcept {
		return char_limits<T>::interval_in_range(n, n);
	}

	namespace make_default {
		// This is the default make, not a specialization, because aggregate initialization must have lower priority than other specializations which could also be aggregate types
		// Aggregate types are tc::safely_constructible_from same type (copy/move). This is handled in the default make below.
		template<typename TTarget, typename... Args> requires tc::actual_class<TTarget> && std::is_aggregate<TTarget>::value
		constexpr auto make_impl(std::type_identity<TTarget>, Args&&... args)
			return_decltype_MAYTHROW( TTarget{tc_move_if_owned(args)...} )

		template<typename T, std::size_t N, typename... Args>
		std::array<T, N> make_impl(std::type_identity<std::array<T, N>>, Args&&... args) = delete; // explicitly delete direct list construction of std::array
	}

	TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(make_no_arg, make)

	namespace no_adl {
		template<typename TTarget>
		struct fn_make { // not final, for tc::overload
			template<typename... Args, std::enable_if_t<!tc::safely_constructible_from<std::remove_cv_t<TTarget>, Args&&...>>* = nullptr>
			TC_DEBUGINLINE constexpr auto operator()(Args&&... args) const&
				return_decltype_MAYTHROW(tc::make_no_arg(std::type_identity<std::remove_cv_t<TTarget>>(), tc_move_if_owned(args)...))

			template<typename... Args> requires tc::safely_constructible_from<std::remove_cv_t<TTarget>, Args&&...>
			TC_DEBUGINLINE constexpr std::remove_cv_t<TTarget> operator()(Args&&... args) const& noexcept(tc::nothrow_constructible_from<std::remove_cv_t<TTarget>, Args&&...>) {
				return std::remove_cv_t<TTarget>(tc_move_if_owned(args)...); // TTarget could be reference
			}
		};
	}
	using no_adl::fn_make;

	template<typename TTarget>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto make(auto&&... args) return_decltype_MAYTHROW(
		tc_invoke_pack(tc::fn_make<TTarget>(), tc_move_if_owned(args))
	)

#ifdef TC_MSVC_WORKAROUND // MSVC Heisenbug? Without the following static_asserts, noexcept(tc::make<bool>(std::declval<bool qualifier>())) later in the code may be false.
	static_assert(noexcept(tc::make<bool>(std::declval<bool&>())));
	static_assert(noexcept(tc::make<bool>(std::declval<bool const&>())));
	static_assert(noexcept(tc::make<bool>(std::declval<bool>())));
	static_assert(noexcept(tc::make<bool>(std::declval<bool const>())));
#endif

	template<typename TTarget, typename... Args>
	concept makeable_from = requires { tc::make<TTarget>(std::declval<Args>()...); };

	// Using decltype(this->member) ensures casting to the correct type even if member is shadowed (but disallows base classes).
	#define tc_member_init(member, ...) member(tc::make<decltype(this->member)>(__VA_ARGS__))

	// Attention: tc_base_init_by_make incurs an extra move on clang:
	//   https://bugs.llvm.org/show_bug.cgi?id=34516
	//  which is RESOLVED WONTFIX because of
	//    https://www.open-std.org/jtc1/sc22/wg21/docs/cwg_active.html#2403
	#define tc_base_init_by_make(base, ...) base(tc::make<base>(__VA_ARGS__))

	namespace no_adl {
		struct bool_context final {
			template< typename T >
			TC_DEBUGINLINE constexpr bool_context(T const& t) noexcept
				: tc_member_init(m_b, t)
			{}
			TC_DEBUGINLINE constexpr operator bool() const& noexcept { return m_b; }
		private:
			bool m_b;
		};
	}
	using no_adl::bool_context;

	template<typename TTarget, typename TSource>
	[[nodiscard]] TC_DEBUGINLINE constexpr decltype(auto) reluctant_make(TSource&& src) noexcept {
		static_assert(std::same_as<std::remove_cvref_t<TTarget>, TTarget>);
		if constexpr( tc::reference_derived_from<TSource, TTarget> ) {
			return tc_move_if_owned(src);
		} else {
			return tc::make<TTarget>(tc_move_if_owned(src));
		}
	}

	//////////////////////////////////////////////////////////////////////////
	// concepts
	template<typename Func, typename T>
	using predicate_result_t = tc::invoke_result_t<Func const&, std::remove_cvref_t<T> const&>;

	template<typename Func, typename T>
	concept predicate = tc::invocable<Func const&, std::remove_cvref_t<T> const&>
		&& requires(Func const& f, std::remove_cvref_t<T> const& t) { tc::make<bool>(tc_invoke(f, t)); };
}
