// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "return_decltype.h"

#include <utility>

namespace tc {
	//////////////////////////////////////////////////////////////////////////
	// make_integer_sequence/make_reverse_integer_sequence

	namespace offset_integer_sequence_impl {
		template<typename TIndex, TIndex IdxFrom, TIndex IdxTo, bool bIncreasing>
		struct offset_integer_sequence final {
		private:
			static_assert(IdxFrom <= IdxTo);

			template<TIndex IdxFirst, TIndex... Is>
			static constexpr std::integer_sequence<TIndex, (bIncreasing ? IdxFirst + Is : IdxFirst - Is)...> make(std::integer_sequence<TIndex, Is...>);
		public:
			using type = decltype(make<(bIncreasing ? IdxFrom : IdxTo - 1)>(std::make_integer_sequence<TIndex, IdxTo - IdxFrom>()));
		};
	}

	template<typename TIndex, TIndex IdxFrom, TIndex IdxTo>
	using make_integer_sequence = typename offset_integer_sequence_impl::offset_integer_sequence<TIndex, IdxFrom, IdxTo, /* bIncreasing */ true>::type;

	template<typename TIndex, TIndex IdxFrom, TIndex IdxTo>
	using make_reverse_integer_sequence = typename offset_integer_sequence_impl::offset_integer_sequence<TIndex, IdxFrom, IdxTo, /* bIncreasing */ false>::type;

	namespace concat_integer_sequence_impl {
		template <typename T, T ... Lhs, typename U, U ... Rhs>
		std::integer_sequence<tc::common_type_t<T, U>, Lhs..., Rhs...> operator+(std::integer_sequence<T, Lhs...>, std::integer_sequence<U, Rhs...>);
		template <typename T, T ... Lhs>
		std::integer_sequence<T, Lhs...> operator+(std::integer_sequence<T, Lhs...>, std::integer_sequence<bool>); // std::integer_sequence<bool> is the identity element

		template <typename ... Sequence>
		consteval auto concat_integer_sequence(Sequence... seqs) noexcept {
			// We initialize with std::integer_sequence<bool> as the default type for empty sequences.
			return (seqs + ... + std::integer_sequence<bool>{});
		}
	}
	template <typename ... Sequence>
	using concat_integer_sequence = decltype(concat_integer_sequence_impl::concat_integer_sequence(Sequence{}...));
	template <typename ... Sequence>
	using concat_index_sequence = concat_integer_sequence<std::index_sequence<>, Sequence...>;

	namespace repeat_integer_sequence_impl {
		template <std::size_t Count, auto Value>
		struct repeat_one {
			template <std::size_t ... Idx>
			static auto get(std::index_sequence<Idx...>) {
				return std::integer_sequence<std::remove_const_t<decltype(Value)>, ((void)Idx, Value)...>{};
			}
			using type = decltype(get(std::make_index_sequence<Count>{}));
		};

		template <typename Counts, typename Sequence>
		struct repeat_integer_sequence;
		template <std::size_t ... Counts, typename T, T ... Values>
		struct repeat_integer_sequence<std::index_sequence<Counts...>, std::integer_sequence<T, Values...>> {
			using type = concat_integer_sequence<std::integer_sequence<T>, typename repeat_one<Counts, Values>::type...>;
		};
	}
	// repeat_integer_sequence<index_sequence<2, 1, 2>, index_sequence<1, 2, 3>> -> index_sequence<1, 1, 2, 3, 3>
	template <typename Counts, typename Sequence>
	using repeat_integer_sequence = typename repeat_integer_sequence_impl::repeat_integer_sequence<Counts, Sequence>::type;

	//////////////////////////////////////////////////////////////////////////
	// contiguous_integer_sequence

	namespace is_contiguous_integer_sequence_impl {
		template<typename TIndex, TIndex IFirst, TIndex... Is>
		consteval std::is_same<std::integer_sequence<TIndex, IFirst, Is...>, tc::make_integer_sequence<TIndex, IFirst, IFirst + sizeof...(Is) + 1>> is_contiguous_integer_sequence(std::integer_sequence<TIndex, IFirst, Is...>);

		template<typename TIndex>
		consteval tc::constant<true> is_contiguous_integer_sequence(std::integer_sequence<TIndex>);

		consteval tc::constant<false> is_contiguous_integer_sequence(...);
	}

	template<typename IntSequence>
	concept contiguous_integer_sequence = decltype(is_contiguous_integer_sequence_impl::is_contiguous_integer_sequence(std::declval<IntSequence>()))::value;

	//////////////////////////////////////////////////////////////////////////
	// select_nth

#ifdef __cpp_pack_indexing
	template<std::size_t N>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto&& select_nth(auto&&... args) noexcept requires(N < sizeof...(args)) {
		return tc_move_if_owned(args...[N]);
	}
#else
	template<std::size_t N>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto&& select_nth(auto&& a0, auto&&... args) noexcept requires(N < 1 + sizeof...(args)) {
		if constexpr (0 == N) {
			return tc_move_if_owned(a0);
		} else {
			return tc::select_nth<N - 1>(tc_move_if_owned(args)...);
		}
	}
	template<std::size_t N>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto&& select_nth(auto&& a0, auto&& a1, auto&&... args) noexcept requires(N < 2 + sizeof...(args)) {
		if constexpr (0 == N) {
			return tc_move_if_owned(a0);
		} else if constexpr (1 == N) {
			return tc_move_if_owned(a1);
		} else {
			return tc::select_nth<N - 2>(tc_move_if_owned(args)...);
		}
	}
	template<std::size_t N>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto&& select_nth(auto&& a0, auto&& a1, auto&& a2, auto&&... args) noexcept requires(N < 3 + sizeof...(args)) {
		if constexpr (0 == N) {
			return tc_move_if_owned(a0);
		} else if constexpr (1 == N) {
			return tc_move_if_owned(a1);
		} else if constexpr (2 == N) {
			return tc_move_if_owned(a2);
		} else {
			return tc::select_nth<N - 3>(tc_move_if_owned(args)...);
		}
	}
	template<std::size_t N>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto&& select_nth(auto&& a0, auto&& a1, auto&& a2, auto&& a3, auto&&... args) noexcept requires(N < 4 + sizeof...(args)) {
		if constexpr (0 == N) {
			return tc_move_if_owned(a0);
		} else if constexpr (1 == N) {
			return tc_move_if_owned(a1);
		} else if constexpr (2 == N) {
			return tc_move_if_owned(a2);
		} else if constexpr (3 == N) {
			return tc_move_if_owned(a3);
		} else {
			return tc::select_nth<N - 4>(tc_move_if_owned(args)...);
		}
	}
#endif

	//////////////////////////////////////////////////////////////////////////
	// forward_like

	template<typename Cvref, typename T>
	[[nodiscard]] TC_DEBUGINLINE constexpr decltype(auto) forward_like(T& t) noexcept {
		return static_cast<tc::apply_cvref_t<T, Cvref>&&>(t);
	}

	namespace no_adl {
		struct deduce_tag;
	}
	using no_adl::deduce_tag;
}

//////////////////////////////////////////////////////////////////////////
// swap
//
// Must be outside the tc namespace, so that it won't call tc::swap recursively.
// tc::swap could still be called via ADL, if a type is missing an ADL barrier namespace.
namespace tc_swap_impl
{
	using std::swap;

	template<typename T>
	TC_DEBUGINLINE constexpr void swap_impl(T&& a, T&& b) return_MAYTHROW(
		swap(tc_move_if_owned(a), tc_move_if_owned(b))
	)

	namespace named_swap
	{
		// Note: Using two template arguments here ensures that if this function and std::swap are both visible (via "using namespace") then
		// std::swap is chosen because it is more specialized.
		// T1 and T2 still have to be the same type because swap_impl takes two parameters with the same type.
		template<typename T1, typename T2>
		TC_DEBUGINLINE constexpr void swap(T1&& a, T2&& b) return_MAYTHROW(
			swap_impl(tc_move_if_owned(a), tc_move_if_owned(b))
		)
	}
}

namespace tc
{
	// Introduces a tc::swap name in a way that is invisible to ADL.
	using tc_swap_impl::named_swap::swap;
}

namespace tc {
	[[nodiscard]] consteval auto as_consteval(auto t) noexcept {
		return t;
	}
}

#if __cpp_constexpr < 202211L
namespace tc::as_constexpr_no_adl {
	template<typename TInit>
	struct SValueHolder final {
		static auto constexpr value = TInit::value();
	};
}

#define tc_as_constexpr(...) \
	([]() noexcept -> auto const& { \
		struct SConstexprInit final { \
			static consteval auto value() noexcept { return __VA_ARGS__; } \
		}; \
		return tc::as_constexpr_no_adl::SValueHolder<SConstexprInit>::value; \
	}())
#else
#define tc_as_constexpr(...) \
	([]() TC_CLANG_WORKAROUND_CONSTEVAL noexcept -> auto const& { \
		static auto constexpr value = __VA_ARGS__; \
		return value; \
	}())
#endif

#define tc_define_str_literal(var, str) \
	decltype(auto) constexpr var = str; // decltype(var) -> Char const (&)[N]; not using Char const constexpr var[] = str because string pooling won't work for this copy.

namespace tc {
	// Pass cheaply-copied types by value and others by reference to const.
	template<typename T>
	using in_arg_opt_t = std::conditional_t<
		requires { requires sizeof(std::remove_cvref_t<T>) <= sizeof(void*) * 2 && std::is_trivially_constructible<std::remove_cvref_t<T>, T&&>::value; },
		std::remove_cvref_t<T>,
		std::conditional_t<
			std::is_lvalue_reference<T>::value,
			std::remove_reference_t<T> const&,
			T&&
		>
	>;
}

//////////////////////////////////////////////////////////////////////////
// make_lazy/tc_lazy

namespace tc {
	namespace make_lazy_adl {
		template<typename Func>
		struct make_lazy /*not final*/ : Func {
			static_assert(tc::decayed<Func>);

			constexpr make_lazy() = default;
			TC_DEBUGINLINE constexpr explicit make_lazy(Func func) noexcept : Func(tc_move(func)) {}

			TC_DEBUGINLINE constexpr operator decltype(std::declval<Func const&>()())() const&& noexcept(noexcept(std::declval<Func const&>()())) { // return_MAYTHROW doesn't compile with VS17.13.
				return (*this)();
			}
		};
	}
	using make_lazy_adl::make_lazy;

	namespace lazy_detail {
		template<bool bReference, typename T>
		TC_DEBUGINLINE decltype(auto) lvalue_or_decay(T&& t) noexcept {
			if constexpr (bReference) {
				return tc::lvalue_or_decay(tc_move_if_owned(t));
			}
		}
	}
}

#if 1
	// lazy rvalues are returned by value - avoid decltype on __VA_ARGS__, because expression usually contains lambdas
	#define tc_lazy( ... ) tc::make_lazy([&](auto&&...) MAYTHROW -> decltype(auto) { return tc::lvalue_or_decay(__VA_ARGS__); })
	// tc_lazy_prvalue allows copy elision
	#define tc_lazy_prvalue( ... ) tc::make_lazy([&](auto&&...) MAYTHROW { \
		static_assert(requires { tc::discard(__VA_ARGS__); }); /*verify __VA_ARGS__ is single argument*/ \
		return __VA_ARGS__; \
	})
	#define tc_lazy_noexcept( ... ) tc::make_lazy([&](auto&&...) noexcept -> decltype(auto) { static_assert(noexcept(tc::lvalue_or_decay(__VA_ARGS__))); return tc::lvalue_or_decay(__VA_ARGS__); })
	#define tc_lazy_NOEXCEPT( ... ) tc::make_lazy([&](auto&&...) noexcept -> decltype(auto) { return NOEXCEPT(tc::lvalue_or_decay(__VA_ARGS__)); })
#else // TODO: MSVC19.40, Xcode16 and gcc13 all have trouble with this implementation
	// MSVC bug since VS17.6: https://developercommunity.visualstudio.com/t/regression-lambda-evaluation-in-uneval/10782170
	// clang bug since clang15: https://github.com/llvm/llvm-project/issues/114755
	// gcc bug if used with tc_as_constexpr: https://gcc.gnu.org/bugzilla/show_bug.cgi?id=101911
	#define tc_lazy( ... ) tc::make_lazy([&](auto&&...) MAYTHROW -> decltype(auto) { \
		if constexpr (std::is_reference<decltype((__VA_ARGS__))>::value) { \
			/* If __VA_ARGS__ is a nonmovable prvalue, calling tc::lvalue_or_decay(__VA_ARGS__) directly is not allowed even if the block is discarded. */ \
			return tc::lazy_detail::lvalue_or_decay<std::is_reference<decltype((__VA_ARGS__))>::value>(__VA_ARGS__); \
		} else { \
			static_assert(requires { tc::discard(__VA_ARGS__); }); /*verify __VA_ARGS__ is single argument*/ \
			return __VA_ARGS__; \
		} \
	})
	#define tc_lazy_prvalue(...) tc_lazy(__VA_ARGS__)
#endif

//////////////////////////////////////////////////////////////////////////
// tc::unused

namespace tc {
	namespace no_adl {
		struct unused final {
			constexpr unused() noexcept = default;
			template<typename T>
			TC_DEBUGINLINE constexpr unused(T const&) noexcept {}
		};
	}
	using no_adl::unused;

	 // TODO C++23 replace by std::abs(...) when it becomes constexpr

	template<typename T>
	constexpr T constexpr_abs(T t) noexcept {
		if( 0 <= t ) {
			return t;
		} else {
			return -t;
		}
	}
}
