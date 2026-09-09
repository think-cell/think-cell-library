// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "utility.h"
#include "tag_type.h"
#include "template_func.h"
#include "../range/range_return_fwd.h"

#include <boost/preprocessor/punctuation/comma_if.hpp>
#include <boost/preprocessor/seq/seq.hpp>
#include <boost/preprocessor/seq/for_each_i.hpp>
#include <boost/preprocessor/variadic/to_seq.hpp>

namespace tc {
	namespace no_adl {
		template<typename Rng>
		struct constexpr_size_impl;
	}

	template<typename Rng>
	concept has_constexpr_size = requires { no_adl::constexpr_size_impl<std::remove_cvref_t<Rng>>::value; };

	template<typename Rng>
	concept dense_map_like = has_constexpr_size<Rng> // allows overloading on both has_constexpr_size and dense_map_like
		&& requires { typename std::remove_reference_t<Rng>::dense_map_key_type; };

	TC_DECLARE_TMPL_FUNC_WITH_CUSTOMIZATIONS(at_range_return, at)

	template<typename RangeReturn, typename Rng, typename N = tc::constant<0>>
	concept has_at =
		requires(Rng&& rng, N const n) { tc::at_range_return(std::type_identity<RangeReturn>{}, tc_move_if_owned(rng), n); };

	template<typename Rng>
	concept tuple_range = tc::has_constexpr_size<Rng> && (0 == no_adl::constexpr_size_impl<std::remove_cvref_t<Rng>>::value || tc::has_at<no_adl::return_reference, Rng>);

	//////////////////////////////////////////////////////////////////////////
	// invoke
	namespace invoke_detail {
		namespace no_adl {
			template <bool bForceExpand, typename Arg>
			struct expanded final : std::false_type {
				using indices = std::index_sequence<0>;

				template <std::size_t I>
				TC_DEBUGINLINE static constexpr Arg&& select(Arg&& arg) noexcept {
					STATICASSERTEQUAL(I, 0);
					return tc_move_if_owned(arg);
				}
			};

			template<bool bForceExpand, typename Tuple>
				requires tc::tuple_range<tc::remove_ref_temporary_t<Tuple>> && (bForceExpand || (!tc::dense_map_like<tc::remove_ref_temporary_t<Tuple>>))
			struct expanded<bForceExpand, Tuple> final : std::true_type {
				using indices = std::make_index_sequence<tc::no_adl::constexpr_size_impl<tc::remove_cvref_temporary_t<Tuple>>::value>;

				template <std::size_t I>
				TC_DEBUGINLINE static constexpr decltype(auto) select(Tuple&& tpl) noexcept {
					// TODO static_assert(noexcept(tc::at_range_return(std::type_identity<tc::no_adl::return_reference>{}, std::declval<Tuple>(), tc::constant<I>{})));
					return tc::at_range_return(std::type_identity<tc::no_adl::return_reference>{}, tc_move_if_owned(tpl), tc::constant<I>{});
				}
			};
		}
		using no_adl::expanded;

		// We use ADL to workaround cyclic dependencies.
		namespace expanding_invoke_adl {
			template<bool bForceExpand>
			struct tag_t {};
			template<bool bForceExpand>
			constexpr tag_t<bForceExpand> tag;
		}

		// Not TC_DEFINE_ENUM to avoid dependency
		enum einvoke { einvokeINVOKE, einvokeAPPLY, einvokeFORCEAPPLY };
		enum { eoverloadCALL, eoverloadTRACK_LIFETIME, eoverloadEXPANDED, eoverloadNONE }; 

		// Attention! Any change has significant impact on compile times.
		template<einvoke einvokeKind, typename Func, typename... Args>
		consteval auto select_overload() noexcept {
			if constexpr(requires {
				requires einvokeKind == einvokeINVOKE; // inside requires to avoid instantiation of expression below if einvokeKind != einvokeINVOKE
				std::declval<Func>()(std::declval<tc::unwrap_temporary_t<Args>>()...);
			}) {
				using Result = decltype(std::declval<Func>()(std::declval<tc::unwrap_temporary_t<Args>>()...));
				// Note that `Result` can be a `tc::temporary<T, 0>` if it returns a reference to a default argument object (e.g. `tc::front`).
				if constexpr (std::is_rvalue_reference<Result>::value || tc::instance_ta<std::remove_reference_t<Result>, tc::temporary>) {
					return eoverloadTRACK_LIFETIME;
				} else {
					return eoverloadCALL;
				}
			} else {
				static_assert(einvokeKind == einvokeINVOKE || (tc::invoke_detail::expanded<einvokeKind == einvokeFORCEAPPLY, Args>::value && ...), "all arguments to tc_apply must be expandable");
				if constexpr(((einvokeKind != einvokeINVOKE) || ... || tc::invoke_detail::expanded<einvokeKind == einvokeFORCEAPPLY, Args>::value)) {
					return eoverloadEXPANDED;
				} else {
					return eoverloadNONE;
				}
			}
		}

		template <einvoke einvokeKind, typename Func, typename ... Args TC_REQUIRES_CWG2369_WORKAROUND( eoverloadCALL == select_overload<einvokeKind, Func, Args...>() )
		TC_DEBUGINLINE constexpr auto invoke(Func&& func, Args&&... args) return_invoke(
			tc_move_if_owned(func)(tc_unwrap_temporary(tc_move_if_owned(args))...)
		)

		template <einvoke einvokeKind, typename Func, typename ... Args TC_REQUIRES_CWG2369_WORKAROUND( eoverloadTRACK_LIFETIME == select_overload<einvokeKind, Func, Args...>() )
		TC_DEBUGINLINE constexpr auto invoke(Func&& func, Args&&... args) noexcept(noexcept(tc_move_if_owned(func)(tc_increment_lifetime(tc_move_if_owned(args))...)))
			// MSVC choked on `return_invoke(tc_decrement_lifetime(...))`
			-> tc::decrement_lifetime_t<decltype(tc_move_if_owned(func)(tc_increment_lifetime(tc_move_if_owned(args))...))> {
			return tc_move_if_owned(func)(tc_increment_lifetime(tc_move_if_owned(args))...);
		}

		template <einvoke einvokeKind, typename Func, typename ... Args TC_REQUIRES_CWG2369_WORKAROUND( eoverloadEXPANDED == select_overload<einvokeKind, Func, Args...>() )
		TC_DEBUGINLINE constexpr auto invoke(Func&& func, Args&&... args) return_invoke(
			/* ADL to resolve cyclic dependency */expanding_invoke_impl(expanding_invoke_adl::tag<einvokeKind == einvokeFORCEAPPLY>,
				tc::repeat_integer_sequence<std::index_sequence<expanded<einvokeKind == einvokeFORCEAPPLY, Args&&>::indices::size()...>, std::index_sequence_for<Args&&...>>{},
				tc::concat_index_sequence<typename expanded<einvokeKind == einvokeFORCEAPPLY, Args&&>::indices...>{},
				tc_move_if_owned(func), tc_move_if_owned(args)...
			)
		)

		namespace expanding_invoke_adl {
			template <bool bForceExpand, std::size_t ... ArgIdxs, std::size_t ... InnerIdxs, typename Func, typename ... Args>
			TC_DEBUGINLINE constexpr auto expanding_invoke_impl(tag_t<bForceExpand>, std::index_sequence<ArgIdxs...>, std::index_sequence<InnerIdxs...>, Func&& func, Args&&... args) return_invoke(
				tc::invoke_detail::invoke<einvokeINVOKE>(tc_move_if_owned(func),
					tc_prvalue_as_temporary(expanded<bForceExpand, tc::mp_pack_at<ArgIdxs, Args&&...>>::template select<InnerIdxs>(tc::select_nth<ArgIdxs>(tc_move_if_owned(args)...)))...
				)
			)
		}
	}

	#define tc_invoke_argument(r, data, i, expr) BOOST_PP_COMMA_IF(i) tc_prvalue_as_temporary(expr)
	#define tc_invoke_argument_list(...) BOOST_PP_SEQ_FOR_EACH_I(tc_invoke_argument, _, BOOST_PP_VARIADIC_TO_SEQ(__VA_ARGS__))

	// Calls a function, expanding tuple arguments into components (even recursively), if necessary.
	#define tc_invoke(func, ...) (tc::invoke_detail::invoke<tc::invoke_detail::einvokeINVOKE>(func, tc_invoke_argument_list(__VA_ARGS__)))
	#define tc_invoke_pack(func, ...) (tc::invoke_detail::invoke<tc::invoke_detail::einvokeINVOKE>(func, tc_invoke_argument_list(__VA_ARGS__) ... ))

	// Like tc_invoke, but expands all arguments at least once.
	#define tc_apply(func, ...) (tc::invoke_detail::invoke<tc::invoke_detail::einvokeAPPLY>(func, tc_invoke_argument_list(__VA_ARGS__)))
	#define tc_apply_pack(func, ...) (tc::invoke_detail::invoke<tc::invoke_detail::einvokeAPPLY>(func, tc_invoke_argument_list(__VA_ARGS__) ... ))

	// Like tc_apply, but also expandes dense_map_like types.
	#define tc_force_apply(func, ...) (tc::invoke_detail::invoke<tc::invoke_detail::einvokeFORCEAPPLY>(func, tc_invoke_argument_list(__VA_ARGS__)))
	#define tc_force_apply_pack(func, ...) (tc::invoke_detail::invoke<tc::invoke_detail::einvokeFORCEAPPLY>(func, tc_invoke_argument_list(__VA_ARGS__) ... ))

	//////////////////////////////////////////////////////////////////////////
	// concepts
	template <typename Func, typename... Args>
	using invoke_result_t = decltype(tc_invoke_pack(std::declval<Func>(), std::declval<tc::prvalue_as_temporary_t<Args>>()));

	template <typename Func, typename... Args>
	concept invocable = requires { typename invoke_result_t<Func, Args...>; };
	template <typename Func, typename... Args>
	concept nothrow_invocable = tc::invocable<Func, Args...> && noexcept(tc_invoke_pack(std::declval<Func>(), std::declval<tc::prvalue_as_temporary_t<Args>>()));
}
