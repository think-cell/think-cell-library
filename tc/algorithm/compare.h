// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/return_decltype.h"
#include "../base/chained.h"
#include "../base/enum.h"
#include "../base/functors.h"
#include "../base/inplace.h"
#include "../base/template_func.h"
#include "../base/empty_chain.h"
#include "../range/transform_adaptor.h"
#include "../range/range_return.h"
#include "../base/compare_fwd.h"
#include "find.h"
#include "../interval_types.h"
#include <boost/preprocessor/variadic/to_seq.hpp>
#include <concepts>

namespace tc {
	// we always use tc::compare to perform 3 way comparison and tc::compare tc::make std::strong_ordering/partial_ordering result to std::weak_ordering
	template<typename Cat>
	concept is_comparison_category = std::same_as<Cat, std::weak_ordering>;

	namespace no_adl {
		// class T derives from tc::equality_from_three_way if T has a user defined operator<=> and implements operator== with operator<=>
		template< typename T >
		struct TC_EMPTY_BASES equality_from_three_way {
			friend constexpr bool operator==(T const& lhs, T const& rhs) return_requires_MAYTHROW(
				lhs<=>rhs==0
			)
		};

		// Default primary comparison operators
		//   1. operator== requires that each base class and member has associated operator==
		//   2. operator<=>:
		//     1) with auto return type: requires that each base class and member has associated operator<=>
		//     2) with comparison category return type: requires that each base class and member has either associated operator<=>, or both operator== and operator<.
		// Our chained empty base classes are not comparable by default. If we want to define primary comparison operators as default for some class with empty base(s),
		// we need to wrap tc::comparable around the empty base chain to make the chain comparable.
		template< typename EmptyBase=void >
		struct TC_EMPTY_BASES comparable: std::conditional_t<std::is_void<EmptyBase>::value, tc::empty_chain<comparable<void>>, EmptyBase> {
			static_assert(std::is_empty<std::conditional_t<std::is_void<EmptyBase>::value, tc::empty_chain<comparable<void>>, EmptyBase>>::value);
			// tc::comparable offers primary operators only for itself, not for derived types. Therefore we cannot accidently compare 2 types derived from tc::comparable.
			template<typename T> requires std::same_as<T, comparable>
			friend constexpr bool operator==(T const&, T const&) noexcept { return true; }
			template<typename T> requires std::same_as<T, comparable>
			friend constexpr auto operator<=>(T const&, T const&) noexcept { return std::weak_ordering::equivalent; }
		};
	}
	using no_adl::equality_from_three_way;
	using no_adl::comparable;

	namespace inplace_adl {
		template<tc::is_comparison_category Cat>
		constexpr auto operator-(inplace<Cat> inplaceorder) noexcept {
			return inplaceorder.m_t = 0 <=> inplaceorder.m_t;
		}
	}

	namespace make_adl {
		template<std::same_as<std::weak_ordering> TTarget, std::same_as<std::partial_ordering> TSource>
		constexpr TTarget make_impl(adl_tag_t, std::type_identity<TTarget>, TSource const& order) noexcept {
			if(std::is_lt(order)) {
				return std::weak_ordering::less;
			} else if(std::is_eq(order)) {
				return std::weak_ordering::equivalent;
			} else if(std::is_gt(order)) {
				return std::weak_ordering::greater;
			} else {
				_ASSERTFALSE; // unordered is not supported
				return std::weak_ordering::less;
			}
		}
	}

	// clang workaround
	template<typename Lhs, typename Rhs>
	concept has_operator_three_way_compare = requires(Lhs const& lhs, Rhs const& rhs) { lhs<=>rhs; };

	template<typename Lhs, typename Rhs>
	constexpr std::weak_ordering compare(Lhs const& lhs, Rhs const& rhs) noexcept(noexcept(lhs<=>rhs)) requires has_operator_three_way_compare<Lhs, Rhs> && (!tc::comparable_pointers<Lhs, Rhs>) {
		// We tc::make std::partial_ordering/std::strong_ordering result to std::weak_ordering.
		// Comparisons that return std::partial_ordering:
		// 1. floating point comparison
		// 2. library types comparison may return std::partial_ordering if they contain floating point values. e.g. std::vector, std::pair, std::variant, std::tuple
		tc_return_cast(lhs<=>rhs);
	}

	// similar to Synthesized three-way comparison except with tc::less instead of operator<
	//   1. boost::multiprecision numbers don't support three-way comparison
	//   2. clang library iterators don't support three-way comparison
	//   3. pointers: std::compare_three_way doesn't support function pointer comparison and is not implemented in Xcode13/14
	template<typename Lhs, typename Rhs>
	constexpr std::weak_ordering compare(Lhs const& lhs, Rhs const& rhs) noexcept(noexcept(tc::less(lhs,rhs)) && noexcept(tc::less(rhs,lhs))) requires
		(!has_operator_three_way_compare<Lhs, Rhs> || tc::comparable_pointers<Lhs, Rhs>) &&
		requires {
			tc::less(lhs,rhs);
			tc::less(rhs,lhs);
		}
	{
		if(tc::less(lhs,rhs)) {
			return std::weak_ordering::less;
		} else if(tc::less(rhs, lhs)){
			return std::weak_ordering::greater;
		} else {
			return std::weak_ordering::equivalent;
		}
	}

	TC_DEFINE_FN(tc::compare, fn_compare)

	//////////////////////////////////////////////////////////////
	// macros for implementing compare on compound types

	#define tc_return_if_not_equal( compare ) \
		if ( auto const order_ = compare; std::is_neq(order_) ) return order_

	// auto&& triggers internal error for VS2017
	// decltype((lhs)) triggers internal error for VS2019 16.8.0 preview 3.0
	// Not using return_decltype_MAYTHROW because noexcept(noexcept(expr)) not needed and triggering ICE in MSVC 19.28.
	#define tc_internal_compare_expr(fcompare, lhs, rhs, expr) \
		(fcompare)( \
			([&](auto&& _) MAYTHROW -> decltype(auto) { return tc::lvalue_or_decay(VERIFYINITIALIZED(expr)); })(VERIFYINITIALIZED(lhs)), \
			([&](auto&& _) MAYTHROW -> decltype(auto) { return tc::lvalue_or_decay(VERIFYINITIALIZED(expr)); })(VERIFYINITIALIZED(rhs)) \
		)

	#define tc_compare_expr( expr ) tc_return_if_not_equal( tc_internal_compare_expr(tc::compare, lhs, rhs, expr) )
	#define tc_compare_expr_reverse( expr ) tc_return_if_not_equal( tc_internal_compare_expr(tc::compare, rhs, lhs, expr) )
	#define tc_compare_expr_reverse_if( cond, expr ) tc_return_if_not_equal( tc::negate_if(cond, tc_internal_compare_expr(tc::compare, lhs, rhs, expr)) )
	#define tc_compare_expr_times_sign( expr, sign ) tc_return_if_not_equal( tc_internal_compare_expr(tc::compare, lhs, rhs, expr)*(sign) )

	#define tc_compare_expr_lex( expr ) tc_return_if_not_equal( tc_internal_compare_expr(tc::lexicographical_compare_three_way, lhs, rhs, expr) )
	#define tc_compare_expr_lex_reverse( expr ) tc_return_if_not_equal( tc_internal_compare_expr(tc::lexicographical_compare_three_way, rhs, lhs, expr) )
	#define tc_compare_expr_lex_reverse_if( cond, expr ) tc_return_if_not_equal( tc::negate_if(cond, tc_internal_compare_expr(tc::lexicographical_compare_three_way, lhs, rhs, expr)) )
	#define tc_compare_expr_lex_times_sign( expr, sign ) tc_return_if_not_equal( tc_internal_compare_expr(tc::lexicographical_compare_three_way, lhs, rhs, expr)*(sign) )

	#define tc_compare_base( basetype ) \
		tc_compare_expr( tc::base_cast<basetype>(_) )

	#define tc_compare_mask( maskmember, maskvalue ) \
		tc_compare_expr( tc::make<bool>((_.m_set ## maskmember) & (maskmember ## maskvalue)) )

	#define tc_compare_aspect_if_var( tplbb,  expr ) \
		if (auto const tplbb = tc_internal_compare_expr(tc_fn(tc::make_tuple), lhs, rhs, tc::make<bool>(expr)); tplbb != tc::make_tuple(true,true)) { \
			if (tplbb == tc::make_tuple(false, true)) return std::weak_ordering::less; \
			else if (tplbb == tc::make_tuple(true, false)) return std::weak_ordering::greater; \
		} else \

	#define tc_compare_aspect_if( expr ) tc_compare_aspect_if_var(tc_unique_identifier, expr)

	#define tc_compare_aspect( maskmember, maskvalue, member ) \
		tc_compare_aspect_if((_.m_set ## maskmember) & (maskmember ## maskvalue)) tc_compare_expr( _.member )

	#define tc_compare_aspect_lex( maskmember, maskvalue, member ) \
		tc_compare_aspect_if((_.m_set ## maskmember) & (maskmember ## maskvalue)) tc_compare_expr_lex( _.member )

	#define tc_hash_aspect( maskmember, maskvalue, member ) \
		if((t.m_set ## maskmember) & (maskmember ## maskvalue)) { \
			tc::hash_append(h, t.member ); \
			tc::hash_append(h, true); \
		} else { \
			tc::hash_append(h, false); \
		}

	///////////////////////////////////////////////////////////
	// compare on specific types

	namespace lexicographical_compare_three_way_detail {
		inline auto constexpr fn_is_neq = tc_fn(std::is_neq);
	}

	template<typename Rng>
	[[nodiscard]] constexpr std::weak_ordering lexicographical_compare_three_way(Rng const& rng) noexcept {
		return tc::value_or(tc::find_first_if<tc::return_value_or_none>(rng, lexicographical_compare_three_way_detail::fn_is_neq), std::weak_ordering::equivalent);
	}

	namespace lexicographical_compare_three_way_detail {
		TC_DEFINE_ENUM(EPrefix, eprefix, (FORBID)(ALLOW)(EQUIVALENT))
		template< EPrefix eprefix, typename Lhs, typename Rhs, typename FnCompare >
		constexpr auto lexicographical_compare_three_way_impl( Lhs const& lhs, Rhs const& rhs, FnCompare fnCompare) noexcept ->
			decltype(fnCompare(*tc::begin(lhs), *tc::begin(rhs)))
		{
			auto itLhs=tc::begin( lhs );
			auto const itLhsEnd=tc::end( lhs );
			auto itRhs=tc::begin( rhs );
			auto const itRhsEnd=tc::end( rhs );

			for(;;) {
				if( itLhs==itLhsEnd ) {
					if constexpr(eprefixEQUIVALENT==eprefix) {
						return std::weak_ordering::equivalent; // if lhs is a prefix of rhs this is considered equivalent
					} else {
						if( itRhs==itRhsEnd ) {
							return std::weak_ordering::equivalent;
						} else {
							_ASSERTE(eprefixALLOW==eprefix);
							return std::weak_ordering::less; // lhs shorter than rhs, thus <
						}
					}
				}
				if( itRhs==itRhsEnd ) {
					_ASSERTE(eprefixFORBID!=eprefix);
					return std::weak_ordering::greater; // rhs shorter than lhs, thus >
				}
				tc_return_if_not_equal( fnCompare( *itLhs, *itRhs ) );
				++itLhs;
				++itRhs;
			}
		}
	}

	template< typename Lhs, typename Rhs, typename FnCompare = tc::fn_compare >
	[[nodiscard]] TC_DEBUGINLINE constexpr auto lexicographical_compare_three_way(Lhs const& lhs, Rhs const& rhs, FnCompare&& fnCompare = FnCompare()) noexcept {
		return lexicographical_compare_three_way_detail::lexicographical_compare_three_way_impl<lexicographical_compare_three_way_detail::eprefixALLOW>(lhs, rhs, tc_move_if_owned(fnCompare));
	}
	template< typename Lhs, typename Rhs, typename FnCompare = tc::fn_compare >
	[[nodiscard]] TC_DEBUGINLINE constexpr auto lexicographical_compare_three_way_noprefix(Lhs const& lhs, Rhs const& rhs, FnCompare&& fnCompare = FnCompare()) noexcept {
		return lexicographical_compare_three_way_detail::lexicographical_compare_three_way_impl<lexicographical_compare_three_way_detail::eprefixFORBID>(lhs, rhs, tc_move_if_owned(fnCompare));
	}
	template< typename Lhs, typename Rhs, typename FnCompare = tc::fn_compare >
	[[nodiscard]] TC_DEBUGINLINE constexpr auto lexicographical_compare_three_way_prefixequivalence(Lhs const& lhs, Rhs const& rhs, FnCompare&& fnCompare = FnCompare()) noexcept {
		return lexicographical_compare_three_way_detail::lexicographical_compare_three_way_impl<lexicographical_compare_three_way_detail::eprefixEQUIVALENT>(lhs, rhs, tc_move_if_owned(fnCompare));
	}

	TC_DEFINE_FN( tc::lexicographical_compare_three_way, fn_lexicographical_compare_three_way );
	TC_DEFINE_FN( tc::lexicographical_compare_three_way_noprefix, fn_lexicographical_compare_three_way_noprefix );
	TC_DEFINE_FN( tc::lexicographical_compare_three_way_prefixequivalence, fn_lexicographical_compare_three_way_prefixequivalence );
}

namespace tc {
	///////////////////////////////////
	// argument-wise transformation

	namespace no_adl {
		// cannot be implemented as a lambda because lambdas are not assignable
		template< typename Func, typename Transform>
		struct [[nodiscard]] projected_impl /*not final, containers may derive from predicates to benefit from EBCO*/
		{
			TC_NO_UNIQUE_ADDRESS tc::verify_functor_t<Func> m_func;
			TC_NO_UNIQUE_ADDRESS tc::verify_functor_t<Transform> m_transform;

			template <typename... Args>
			TC_DEBUGINLINE constexpr auto operator()(Args&&... args) const& return_decltype_allow_xvalue_slow_MAYTHROW(
				tc_invoke_pack(m_func, tc_invoke(m_transform, tc_move_if_owned(args)))
			)

			using is_transparent = void;
		};
	}

	template< typename Func, typename Transform >
	TC_DEBUGINLINE constexpr decltype(auto) projected(Func&& func, Transform&& transform) noexcept {
		if constexpr( std::same_as<tc::decay_t<Transform>, std::identity> ) {
			return tc_move_if_owned(func);
		} else {
			return no_adl::projected_impl<tc::decay_t<Func>, tc::decay_t<Transform>>{ tc_move_if_owned(func), tc_move_if_owned(transform) };
		}
	}

	////////////////////////////////
	// Provide adapter from 3-way compare to 2-way compare

	template< typename FCompare>
	TC_DEBUGINLINE constexpr auto less_from_three_way( FCompare&& fnCompare ) noexcept {
		return tc::chained(tc_fn(std::is_lt), tc_move_if_owned(fnCompare));
	}

	template< typename FCompare>
	TC_DEBUGINLINE constexpr auto greater_from_three_way( FCompare&& fnCompare ) noexcept {
		return tc::chained(tc_fn(std::is_gt), tc_move_if_owned(fnCompare));
	}

	template< typename FCompare>
	TC_DEBUGINLINE constexpr auto greaterequal_from_three_way( FCompare&& fnCompare ) noexcept {
		return tc::chained(tc_fn(std::is_gteq), tc_move_if_owned(fnCompare));
	}

	template< typename FCompare>
	TC_DEBUGINLINE constexpr auto equal_from_three_way( FCompare&& fnCompare ) noexcept {
		return tc::chained(tc_fn(std::is_eq), tc_move_if_owned(fnCompare));
	}

	namespace tuple_adl {
		template<typename... T, typename... U> requires requires { typename boost::mp11::mp_list<decltype(tc::compare(std::declval<T const&>(), std::declval<U const&>()))...>; }
		constexpr auto operator<=>(tc::tuple<T...> const& lhs, tc::tuple<U...> const& rhs) noexcept {
			STATICASSERTEQUAL(sizeof...(T), sizeof...(U));
			return tc::lexicographical_compare_three_way(
				tc::transform(std::index_sequence_for<T...>(), [&](auto const nconstIndex) noexcept -> std::weak_ordering {
					return tc::compare(tc::at<nconstIndex()>(lhs), tc::at<nconstIndex()>(rhs));
				})
			);
		}
	}

	namespace optional_adl {
		template<typename Lhs>
		[[nodiscard]] constexpr auto operator<=>(optional<Lhs> const& lhs, std::nullopt_t /*rhs*/) noexcept {
			return lhs ? std::weak_ordering::greater : std::weak_ordering::equivalent;
		}

		template<typename Lhs, typename Rhs TC_REQUIRES_CWG2369_WORKAROUND(!tc::optional_like<Rhs>)
		[[nodiscard]] constexpr auto operator<=>(optional<Lhs> const& lhs, Rhs const& rhs) return_decltype_MAYTHROW(
			lhs ? tc::compare(*lhs, rhs) : std::weak_ordering::less
		)

		template<typename Lhs, typename Rhs>
		[[nodiscard]] constexpr auto operator<=>(tc::optional<Lhs> const& lhs, tc::optional<Rhs> const& rhs) return_decltype_MAYTHROW(
			lhs && rhs ? tc::compare(*lhs, *rhs) : tc::compare(tc::make<bool>(lhs), tc::make<bool>(rhs))
		)

		// During overload resolution, we compete against:
		// namespace std {
		//     template<class T, std::three_way_comparable_with<T> U> requires (!__is_derived_from_optional<U>)
		//     constexpr std::compare_three_way_result_t<T, U> operator<=>(std::optional<T> const& opt, U const& value);
		// }
		// which is also viable but results in tc::optional<int>() != std::optional<int>().
		template<typename Lhs, typename Rhs>
		[[nodiscard]] constexpr auto operator<=>(tc::optional<Lhs> const& lhs, std::optional<Rhs> const& rhs) return_decltype_MAYTHROW(
			lhs <=> tc::optional<Rhs const&&>(rhs)
		)

		template<typename Lhs, typename Rhs>
		[[nodiscard]] constexpr auto operator<=>(std::optional<Lhs> const& lhs, tc::optional<Rhs> const& rhs) return_decltype_MAYTHROW(
			tc::optional<Lhs const&&>(lhs) <=> rhs
		)
	}

	namespace less_key_adl {
		TC_DEFINE_ADL_TAG_TYPE(less_key_tag)
	}

	namespace no_adl {
		template<typename Lhs, typename Rhs, typename Enable=void>
		struct has_adl_less_key_helper final: tc::constant<false> {};

		template<typename Lhs, typename Rhs>
		struct has_adl_less_key_helper<Lhs, Rhs, decltype(less_key_helper(std::declval<Lhs const&>(), std::declval<Rhs const&>()), void())> final: tc::constant<true>{};

		template<typename Lhs, typename Rhs, typename Enable=void>
		struct has_adl_tag_less_key_helper final: tc::constant<false> {};

		template<typename Lhs, typename Rhs>
		struct has_adl_tag_less_key_helper<Lhs, Rhs, decltype(less_key_helper(tc::less_key_adl::less_key_tag, std::declval<Lhs const&>(), std::declval<Rhs const&>()), void())> final: tc::constant<true>{};

		struct less_key final {
			template<typename Lhs, typename Rhs> requires (!has_adl_less_key_helper<Lhs, Rhs>::value) && (!has_adl_tag_less_key_helper<Lhs, Rhs>::value)
			constexpr bool operator()(Lhs const& lhs, Rhs const& rhs) const& noexcept {
				return tc::less(lhs, rhs);
			}

			template<typename Lhs, typename Rhs> requires has_adl_less_key_helper<Lhs, Rhs>::value
			constexpr bool operator()(Lhs const& lhs, Rhs const& rhs) const& noexcept {
				return less_key_helper(lhs, rhs);
			}

			template<typename Lhs, typename Rhs> requires has_adl_tag_less_key_helper<Lhs, Rhs>::value
			constexpr bool operator()(Lhs const& lhs, Rhs const& rhs) const& noexcept {
				return less_key_helper(tc::less_key_adl::less_key_tag, lhs, rhs);
			}

			using is_transparent = void;
		};
	}
	using no_adl::less_key;


	namespace no_adl {
		template<typename Comp>
		struct SNegateComp { // MSVC workaround: not a lambda for shorter symbol names
			Comp const m_comp;
			TC_DEBUGINLINE constexpr auto operator()(auto const& lhs, auto const& rhs) const& MAYTHROW {
				return tc::negate(tc_invoke(m_comp, lhs, rhs));
			}
		};
	}

	namespace compares_by_address_adl {
		struct TC_EMPTY_BASES compares_by_address {
		protected: // inlined tc::noncopyable
			constexpr compares_by_address() noexcept = default;
			compares_by_address(compares_by_address&&) noexcept = default;
			compares_by_address& operator=(compares_by_address&&) noexcept = default;
		};

		template<tc::derived_from<compares_by_address> Lhs, tc::derived_from<compares_by_address> Rhs> // require public unambiguous base
			requires (tc::derived_from<Lhs, Rhs> || tc::derived_from<Rhs, Lhs>)
		[[nodiscard]] constexpr bool operator==(Lhs const& lhs, Rhs const& rhs) noexcept {
			// If Lhs/Rhs were copyable
			// void f(Lhs& x) { assert(x == Lhs{x}); }
			// would compile and fail.
			static_assert(!std::is_copy_constructible<Lhs>::value);
			static_assert(!std::is_copy_constructible<Rhs>::value);
			return std::addressof(lhs) == std::addressof(rhs);
		}

		template<tc::derived_from<compares_by_address> Lhs, tc::derived_from<compares_by_address> Rhs>
			requires (tc::derived_from<Lhs, Rhs> || tc::derived_from<Rhs, Lhs>)
		[[nodiscard]] constexpr auto operator<=>(Lhs const& lhs, Rhs const& rhs) noexcept {
			// If Lhs were movable
			// void f(Lhs& x, Lhs& y) { bool bWasLess = x < y; swap(x, y); assert(bWasLess != (x < y)); }
			// would compile and fail.
			static_assert(!std::is_move_constructible<Lhs>::value);
			static_assert(!std::is_move_constructible<Rhs>::value);
			return tc::compare(std::addressof(lhs), std::addressof(rhs));
		}
	}
	using compares_by_address_adl::compares_by_address;
} // namespace tc

#define TC_EQUAL_MEMBER_IMPL(member) (lhs.member == rhs.member)
#define tc_equal_members(...) (TC_PP_DELIMIT_TRANSFORMED_SEQ(TC_EQUAL_MEMBER_IMPL, &&, BOOST_PP_VARIADIC_TO_SEQ(__VA_ARGS__)))
