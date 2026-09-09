// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once 

#include <boost/preprocessor/repetition/repeat_from_to.hpp>
#include "type_traits_fwd.h"
#include "utility.h"
#include "../algorithm/size.h"
#include "../range/iota_range.h"

namespace tc {
	namespace invoke_with_constant_detail {
		template<typename IndexSeq, typename Func, typename... Args>
		struct traits;

		template<typename TIndex, TIndex... Is, typename Func, typename... Args>
		struct traits<std::integer_sequence<TIndex, Is...>, Func, Args...> final {
			using result_type = tc::common_reference_t<
				decltype(std::declval<Func>()(tc::constant<Is>(), std::declval<Args>()...))...
			>;
			static consteval bool nothrow() noexcept {
				return (... && noexcept(static_cast<result_type>(std::declval<Func>()(tc::constant<Is>(), std::declval<Args>()...))));
			}
		};

		template<typename IndexSeq, typename Func, typename... Args>
		struct invoke_with_constant_impl {};

#ifdef _MSC_VER // MSVC does not convert if else chains into jump tables.
#define TC_INVOKE_WITH_CONSTANT_SWITCH_IMPL_MAX 16
#define TC_INVOKE_WITH_CONSTANT_SWITCH_CASE_IMPL(z, n, unusedParam) \
		case I ## n: return static_cast<typename traits_t::result_type>( \
			static_cast<Func&&>(func)(tc::constant<I ## n>(), \
			static_cast<Args&&>(args)... \
		)); /*not using tc_move_if_owned as this is repeated 120 times */

#define TC_INVOKE_WITH_CONSTANT_SWITCH_IMPL(z, n, d) \
		template<typename TIndex, BOOST_PP_ENUM_PARAMS(n, TIndex I), typename Func, typename... Args> \
		struct invoke_with_constant_impl<std::integer_sequence<TIndex, BOOST_PP_ENUM_PARAMS(n, I)>, Func, Args...> final { \
			using traits_t = traits<std::integer_sequence<TIndex, BOOST_PP_ENUM_PARAMS(n, I)>, Func, Args...>; \
			static constexpr typename traits_t::result_type invoke(Func&& func, TIndex nIndex, Args&&... args) noexcept(traits_t::nothrow()) { \
				switch(nIndex) { \
				default: _ASSERTNORETURNFALSE; std::abort(); \
				BOOST_PP_REPEAT(n, TC_INVOKE_WITH_CONSTANT_SWITCH_CASE_IMPL, unusedParam) \
				} \
			} \
		};

		BOOST_PP_REPEAT_FROM_TO(1, TC_INVOKE_WITH_CONSTANT_SWITCH_IMPL_MAX, TC_INVOKE_WITH_CONSTANT_SWITCH_IMPL, _)
#undef TC_INVOKE_WITH_CONSTANT_SWITCH_IMPL
#undef TC_INVOKE_WITH_CONSTANT_SWITCH_CASE_IMPL

		template<typename TResult, typename TIndex, TIndex I, typename Func, typename... Args>
		TResult invoke_impl(Func&& func, Args&&... args) return_MAYTHROW(
			static_cast<TResult>(tc_move_if_owned(func)(tc::constant<I>(), tc_move_if_owned(args)...))
		)

		template<typename TIndex, TIndex I, TIndex... Is>
		inline constexpr TIndex IdxFirst = I;
#endif

		template<typename TIndex, TIndex... Is, typename Func, typename... Args>
#ifdef TC_INVOKE_WITH_CONSTANT_SWITCH_IMPL_MAX
			requires (TC_INVOKE_WITH_CONSTANT_SWITCH_IMPL_MAX <= sizeof...(Is))
#endif
		struct invoke_with_constant_impl<std::integer_sequence<TIndex, Is...>, Func, Args...> {
		private:
			using traits_t = traits<std::integer_sequence<TIndex, Is...>, Func, Args...>;
			template<TIndex I, TIndex... IsRemaining>
			static constexpr typename traits_t::result_type invoke_if_cascade_impl(Func&& func, TIndex nIndex, Args&&... args) noexcept(traits_t::nothrow()) {
				if(I == nIndex) {
					return static_cast<typename traits_t::result_type>(tc_move_if_owned(func)(tc::constant<I>(), tc_move_if_owned(args)...));
				} else if constexpr (0 != sizeof...(IsRemaining)) {
					return invoke_if_cascade_impl<IsRemaining...>(tc_move_if_owned(func), nIndex, tc_move_if_owned(args)...); // MAYTHROW
				} else {
					_ASSERTNORETURNFALSE;
					std::abort();
				}
			}
		public:
			static constexpr typename traits_t::result_type invoke(Func&& func, TIndex nIndex, Args&&... args) noexcept(traits_t::nothrow()) {
#ifdef TC_INVOKE_WITH_CONSTANT_SWITCH_IMPL_MAX
				if consteval { // TODO if consteval: VS17.12 does not support c++23 if consteval.
#endif
					return invoke_if_cascade_impl<Is...>(tc_move_if_owned(func), nIndex, tc_move_if_owned(args)...); // MAYTHROW
#ifdef TC_INVOKE_WITH_CONSTANT_SWITCH_IMPL_MAX
				} else {
					static constexpr std::add_pointer_t<typename traits_t::result_type(Func&&, Args&&...)> c_apfn[] = {
						invoke_impl<typename traits_t::result_type, TIndex, Is, Func, Args...>...
					};
					auto const nTableIndex = nIndex - IdxFirst<TIndex, Is...>;
					_ASSERTNORETURN(0 <= nTableIndex && nTableIndex < tc::size(c_apfn));

					return c_apfn[nTableIndex](tc_move_if_owned(func), tc_move_if_owned(args)...); // MAYTHROW
				}
#endif
			}
		};
#ifdef TC_INVOKE_WITH_CONSTANT_SWITCH_IMPL_MAX
#undef TC_INVOKE_WITH_CONSTANT_SWITCH_IMPL_MAX
#endif
	}

	template<tc::contiguous_integer_sequence ContiguousIntegerSequence, typename Func, typename... Args> requires (0==ContiguousIntegerSequence::size())
	void constexpr invoke_with_constant(Func&& func, typename ContiguousIntegerSequence::value_type nIndex, Args&&... args) noexcept = delete;

	template<tc::contiguous_integer_sequence ContiguousIntegerSequence, typename Func, typename... Args> requires (0<ContiguousIntegerSequence::size())
	TC_DEBUGINLINE decltype(auto) constexpr invoke_with_constant(Func&& func, typename ContiguousIntegerSequence::value_type nIndex, Args&&... args) return_MAYTHROW(
		invoke_with_constant_detail::invoke_with_constant_impl<ContiguousIntegerSequence, Func, Args...>::invoke(
			tc_move_if_owned(func),
			nIndex,
			tc_move_if_owned(args)...
		)
	)

	template<typename Enum, typename Func, typename... Args>
	decltype(auto) invoke_with_constant(Func func, Enum e, Args&&... args) MAYTHROW {
		return tc::invoke_with_constant<std::make_index_sequence<tc::size(tc::all_values<Enum>())>>(
			[&](auto constn) MAYTHROW -> decltype(auto) {
				return tc_invoke_pack(func, tc::constant<tc_at_nodebug(tc::all_values<Enum>(), decltype(constn)::value)>(), tc_move_if_owned(args));
			},
			tc::all_values<Enum>().index_of(e)
		);
	}
}
