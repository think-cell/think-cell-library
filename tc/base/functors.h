// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "assert_defs.h"
#include "invoke.h"
#include "string_template_param.h"
#include "make_fwd.h"

#include <boost/preprocessor/seq/for_each_i.hpp>
#include <boost/preprocessor/control/if.hpp>

#include <cmath>
#include <cstdlib>
#include <algorithm>

template<tc::str_param strName>
struct tc_memoized;

tc_disable_warnings_begin(((GCC)(-Wsfinae-incomplete))) // SFINAE on an incomplete function is intentional here; -Wsfinae-incomplete is safe to suppress as long as all uses go through tc_memoize.

namespace tc::memoize_adl {
	template<tc::str_param strName>
	struct reader final {
		friend consteval auto get(reader const&) noexcept;

		template<typename T>
		struct writer final {
			friend consteval auto get(reader const&) noexcept {
				return std::type_identity<T>();
			}

			using type = tc_memoized<strName>;
		};
		using type = tc_memoized<strName>;
	};
}

template<tc::str_param strName>
struct tc_memoized : decltype(get(tc::memoize_adl::reader<strName>()))::type {};

tc_disable_warnings_end

#ifdef _MSC_VER
#define tc_memoize(name, t) \
	[](auto __r) consteval noexcept { \
		if constexpr(requires { get(__r); }) { \
			return typename decltype(__r)::type(); \
		} else { \
			return typename decltype(__r)::template writer<decltype(t)>::type(); \
		} \
	}(tc::memoize_adl::reader<name>())
#else
namespace tc {
	template<tc::str_param strName>
	TC_CLANG_WORKAROUND_CONSTEVAL auto memoize_impl(auto t) noexcept {
		tc::memoize_adl::reader<strName> r;
		if constexpr(requires { get(r); }) {
			return typename decltype(r)::type();
		} else {
			return typename decltype(r)::template writer<decltype(t)>::type();
		}
	}
}

#define tc_memoize(name, t) \
	(tc::memoize_impl<name>(t))
#endif

////////////////////////////////
// functor equivalents for operators, free functions and member functions

#define TC_DEFINE_FN_IMPL( func, name ) \
	struct [[nodiscard]] name { \
		template< typename... Args > \
		TC_DEBUGINLINE constexpr auto operator()( Args&& ... args) /*no &*/ const \
			return_decltype_allow_xvalue_MAYTHROW( func(tc_move_if_owned(args)...) ) \
		using is_transparent=void; \
	};

// std::mem_fn (C++11 standard 20.8.2) knows the type it can apply its member function pointer to and
// dereferences via operator* until it reaches that something of that type. We cannot do that because
// we have no type. Merely checking for the presence of the member function name is dangerous because
// changes in otherwise unrelated types (the iterator and its pointee) would influence the lookup. 
// Instead we distinguish between shallow member access, implemented in dot_mem_fn, and deep 
// member access via operator->, with the small addition that if operator-> does not exist, we use the
// the dot operator, in the spirit of dereferencing as much as possible.

#define TC_DEFINE_MEM_FN_AUTO_BODY_( ... ) \
	template< typename O, typename... __A, std::enable_if_t<tc::has_operator_arrow<O>::value>* = nullptr > \
	TC_DEBUGINLINE constexpr auto operator()( O&& o, __A&& ... __a ) const \
		return_decltype_allow_xvalue_MAYTHROW( tc_move_if_owned(o)-> __VA_ARGS__ ( tc_move_if_owned(__a)... ) ) \
	template< typename O, typename... __A, std::enable_if_t<!tc::has_operator_arrow<O>::value>* = nullptr > \
	TC_DEBUGINLINE constexpr auto operator()( O&& o, __A&& ... __a ) const \
		return_decltype_allow_xvalue_MAYTHROW( tc_move_if_owned(o). __VA_ARGS__ ( tc_move_if_owned(__a)... ) )

#define TC_DEFINE_MEM_FN( func ) \
	struct [[nodiscard]] mem_fn_ ## func { \
		TC_DEFINE_MEM_FN_AUTO_BODY_( func ) \
	};

#define TC_DEFINE_FN_IMPL_0(func) \
	TC_DEFINE_FN_IMPL(func, BOOST_PP_CAT(fn_, func))

#define TC_DEFINE_FN_IMPL_1(func, name) \
	TC_DEFINE_FN_IMPL(TC_FWD(func), TC_FWD(name))

#define TC_DEFINE_FN( func, ... ) \
	BOOST_PP_CAT(TC_DEFINE_FN_IMPL_, TC_PP_VARIADIC_SIZE(__VA_ARGS__))(TC_FWD(func) __VA_OPT__(,) __VA_ARGS__)

#define TC_MEM_FN_TEMPLATE_DECLARATION(r, data, i, elem) BOOST_PP_COMMA_IF(i) elem T##i
#define TC_MEM_FN_TEMPLATE_INVOCATION(r, data, i, elem) BOOST_PP_COMMA_IF(i) T##i

// See comments above for TC_DEFINE_MEM_FN
#define TC_DEFINE_MEM_FN_TMPL( func, tmpl ) \
	template< BOOST_PP_SEQ_FOR_EACH_I( TC_MEM_FN_TEMPLATE_DECLARATION, _, tmpl ) > \
	struct [[nodiscard]] mem_fn_ ## func { \
		TC_DEFINE_MEM_FN_AUTO_BODY_( template func< BOOST_PP_SEQ_FOR_EACH_I( TC_MEM_FN_TEMPLATE_INVOCATION, _, tmpl ) > ) \
	};

#define TC_DEFINE_FN_TMPL_IMPL( func, tmpl, name ) \
	template< BOOST_PP_SEQ_FOR_EACH_I( TC_MEM_FN_TEMPLATE_DECLARATION, _, tmpl ) > \
	TC_DEFINE_FN( func< BOOST_PP_SEQ_FOR_EACH_I( TC_MEM_FN_TEMPLATE_INVOCATION, _, tmpl ) >, name )

#define TC_DEFINE_FN_TMPL_IMPL_0(func, tmpl) \
	TC_DEFINE_FN_TMPL_IMPL(TC_FWD(func), TC_FWD(tmpl), BOOST_PP_CAT(fn_, func))

#define TC_DEFINE_FN_TMPL_IMPL_1(func, tmpl, name) \
	TC_DEFINE_FN_TMPL_IMPL(TC_FWD(func), TC_FWD(tmpl), TC_FWD(name))

#define TC_DEFINE_FN_TMPL( func, tmpl, ... ) \
	BOOST_PP_CAT(TC_DEFINE_FN_TMPL_IMPL_, TC_PP_VARIADIC_SIZE(__VA_ARGS__))(TC_FWD(func), TC_FWD(tmpl) __VA_OPT__(,) __VA_ARGS__)

namespace tc {
	namespace no_adl {
		struct fn_customization {};
	}
	using no_adl::fn_customization;

	namespace fn_detail {
		TC_CLANG_WORKAROUND_CONSTEVAL auto make_fn(auto lambda) noexcept {
			return lambda;
		}
		TC_CLANG_WORKAROUND_CONSTEVAL auto make_fn(auto lambda) noexcept requires std::derived_from<decltype(lambda()), fn_customization> {
			return decltype(lambda()){};
		}
	}
}

#define tc_fn_raw(...) ::tc::fn_detail::make_fn([](auto&&... args) return_decltype_allow_xvalue_MAYTHROW(__VA_ARGS__(tc_move_if_owned(args)...)))

#define tc_mem_fn(...) tc_memoize("mf" #__VA_ARGS__, tc_mem_fn_raw(__VA_ARGS__))
#define tc_member(...) tc_memoize("m" #__VA_ARGS__, tc_member_raw(__VA_ARGS__))
#define tc_fn(...) tc_memoize("f" #__VA_ARGS__, tc_fn_raw(__VA_ARGS__))

namespace tc {
	TC_CLANG_WORKAROUND_CONSTEVAL bool is_chained_member_access_expression(char const* const strExpr) noexcept {
		// This is a heuristic with false positives (e.g. complex template parameters).
		auto nArrowCount = 0;
		for (auto it = strExpr; *it; ++it) {
			if ((')' == it[0] || ']' == it[0]) && ('\0' != it[1])) {
				// We access the result of a function call, which might be a prvalue.
				return true;
			} else if ('-' == it[0] && '>' == it[1]) {
				++nArrowCount;
				if (1 < nArrowCount) {
					// Chaining arrows is problematic, as an overloaded operator-> might create a temporary.
					// (Chaining dot is fine as it's not overloadable).
					return true;
				}
			}
		}
		return false;
	}

	namespace no_adl {
		template <typename Return, bool bIsChainedMemberAccessExpression, typename Obj>
		struct mem_fn_return_type {
			using type = Return;
		};
		template <typename Return, bool bIsChainedMemberAccessExpression, typename Obj>
		struct mem_fn_return_type<Return&&, bIsChainedMemberAccessExpression, Obj> {
			static_assert(!bIsChainedMemberAccessExpression, "tc_mem_fn/tc_member cannot contain chained member function calls that ultimately return an xvalue - write a lambda");
			using type = tc::rewrap_temporary_t<Return&&, Obj>;
		};
	}
	template <typename Return, bool bIsChainedMemberAccessExpression, typename Obj>
	using mem_fn_return_type_t = typename no_adl::mem_fn_return_type<Return, bIsChainedMemberAccessExpression, Obj>::type;

#define tc_mem_fn_impl(bIsChained, Obj, ...) noexcept(noexcept(__VA_ARGS__)) -> tc::mem_fn_return_type_t<decltype((__VA_ARGS__)), bIsChained, Obj> { \
	return __VA_ARGS__; \
}
}

#define tc_mem_fn_raw(...) ([](auto&& _, auto&&... args) tc_mem_fn_impl(tc::is_chained_member_access_expression(#__VA_ARGS__), decltype(_), \
	tc_unwrap_temporary(tc_move_if_owned(_))__VA_ARGS__(tc_move_if_owned(args)...) \
))

#define tc_member_raw(...) ([](auto&& _) tc_mem_fn_impl(tc::is_chained_member_access_expression(#__VA_ARGS__), decltype(_), \
	tc_unwrap_temporary(tc_move_if_owned(_))__VA_ARGS__ \
))

namespace tc {
	namespace no_adl {
		template <typename... F>
		struct [[nodiscard]] TC_EMPTY_BASES overload : std::remove_cvref_t<F>... {
			using std::remove_cvref_t<F>::operator()...;
			TC_DEBUGINLINE constexpr overload(F&&... f) noexcept : std::remove_cvref_t<F>(tc_move_if_owned(f))... {}
		};
	}
	using no_adl::overload;

	template <typename... F>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto make_overload(F&&... f) noexcept {
		return overload<F...>(tc_move_if_owned(f)...);
	}

	namespace no_adl {
		template<typename Fn>
		struct not_fn_t {
			TC_NO_UNIQUE_ADDRESS Fn m_fn; // public to allow NTTP

			not_fn_t() = default;

			TC_DEBUGINLINE constexpr explicit not_fn_t(Fn&& fn) noexcept(std::is_nothrow_move_constructible<Fn>::value) : m_fn(tc_move(fn)) {}
			TC_DEBUGINLINE constexpr explicit not_fn_t(Fn const& fn) noexcept(std::is_nothrow_copy_constructible<Fn>::value) : m_fn(fn) {}

		private:
			template<typename Self, typename ... Args>
				requires tc::makeable_from<bool, decltype(std::declval<Self>().m_fn(std::declval<Args>()...))>
			[[nodiscard]] TC_DEBUGINLINE static constexpr auto call(Self&& self, Args&&... args) noexcept(noexcept(!tc::make<bool>(tc_move_if_owned(self).m_fn(tc_move_if_owned(args)...)))) {
				auto const result = tc_move_if_owned(self).m_fn(tc_move_if_owned(args)...);
				if constexpr (requires { !tc::make<bool>(decltype(result)::value); }) {
					return tc::constant<!tc::make<bool>(decltype(result)::value)>{};
				} else {
					return !tc::make<bool>(result);
				}
			}
		public:
			// this could be TC_RVALUE_THIS_NAMED_OVERLOAD_MOVABLE_MUTABLE_REF(operator(), call), but MSVC doesn't like the operator() as macro argument
			template<typename ... Args>
			[[nodiscard]] TC_DEBUGINLINE constexpr auto operator()(Args&&... args) & return_decltype_MAYTHROW(call(*this, tc_move_if_owned(args)...))
			template<typename ... Args>
			[[nodiscard]] TC_DEBUGINLINE constexpr auto operator()(Args&&... args) && return_decltype_MAYTHROW(call(tc_move_always(*this), tc_move_if_owned(args)...))
			template<typename ... Args>
			[[nodiscard]] TC_DEBUGINLINE constexpr auto operator()(Args&&... args) const& return_decltype_MAYTHROW(call(*this, tc_move_if_owned(args)...))
			template<typename ... Args>
			[[nodiscard]] TC_DEBUGINLINE constexpr auto operator()(Args&&... args) const&& return_decltype_MAYTHROW(call(tc_move_always_even_const(*this), tc_move_if_owned(args)...))
		};
	}
	using no_adl::not_fn_t;

	template<typename Fn>
	constexpr auto enable_empty_msvc_workaround<tc::not_fn_t<Fn>> = tc::empty_type<Fn>;

	template<typename Fn>
	TC_DEBUGINLINE constexpr auto not_fn(Fn&& fn) return_ctor_MAYTHROW(
		not_fn_t<tc::decay_t<Fn>>, (tc_move_if_owned(fn))
	)
	template<typename Fn> requires tc::instance<tc::decay_t<Fn>, not_fn_t>
	TC_DEBUGINLINE constexpr auto not_fn(Fn&& fn) return_MAYTHROW(
		tc_move_if_owned(fn).m_fn
	)
}

TC_DEFINE_FN( operator delete, fn_operator_delete )

// Cannot use TC_DEFINE_FN_TMPL here, since casts are build in and the compiler
//(both clang and MSVC) does not accept passing a parameter pack to *_cast
#pragma push_macro("DEFINE_CAST_")
#define DEFINE_CAST_(name, constexpr_) \
	namespace no_adl { \
		template <typename To> \
		struct [[nodiscard]] fn_ ## name final { \
			template<typename From> \
			TC_DEBUGINLINE constexpr_ auto operator()(From&& from) const return_decltype_allow_xvalue_MAYTHROW( tc_rewrap_temporary(From, name<To>(tc_unwrap_temporary(tc_move_if_owned(from)))) ) \
		}; \
	} \
	using no_adl::fn_ ## name;

namespace tc {
	DEFINE_CAST_(static_cast, constexpr)
	DEFINE_CAST_(reinterpret_cast, /*constexpr*/)
	DEFINE_CAST_(const_cast, constexpr)
}

#pragma pop_macro("DEFINE_CAST_")

namespace tc {
	namespace no_adl {
		struct [[nodiscard]] fn_subscript final {
			template <typename Lhs, typename Rhs>
			TC_DEBUGINLINE constexpr auto operator()( Lhs&& lhs, Rhs&& rhs ) const&
				return_decltype_allow_xvalue_MAYTHROW( tc_rewrap_temporary(Lhs, tc_unwrap_temporary(tc_move_if_owned(lhs))[tc_unwrap_temporary(tc_move_if_owned(rhs))]) )
		};
	}
	using no_adl::fn_subscript;

#pragma push_macro("PREFIX_FN_")
#define PREFIX_FN_( name, op ) \
	namespace no_adl { \
		struct [[nodiscard]] fn_ ## name final { \
			template <typename T> \
			TC_DEBUGINLINE constexpr auto operator()(T&& t ) const \
				return_decltype_allow_xvalue_MAYTHROW( tc_rewrap_temporary(T, op tc_unwrap_temporary(tc_move_if_owned(t))) ) \
		}; \
	} \
	using no_adl::fn_ ## name;

	PREFIX_FN_( logical_not, ! )
	PREFIX_FN_( indirection, * )
	PREFIX_FN_( increment, ++ )
	PREFIX_FN_( decrement, -- )

#pragma pop_macro("PREFIX_FN_")

#pragma push_macro("INFIX_FN_")
#define INFIX_FN_( name, op ) \
	namespace no_adl { \
		struct [[nodiscard]] fn_ ## name final { \
			template <typename Lhs, typename Rhs> \
			TC_DEBUGINLINE constexpr auto operator()(Lhs&& lhs, Rhs&& rhs ) const& \
				return_decltype_allow_xvalue_MAYTHROW( tc_rewrap_temporary(TC_FWD(Lhs, Rhs), tc_unwrap_temporary(tc_move_if_owned(lhs)) op tc_unwrap_temporary(tc_move_if_owned(rhs))) ) \
		}; \
	} \
	using no_adl::fn_ ## name;

	INFIX_FN_( bit_or, | )
	INFIX_FN_( bit_and, & )
	INFIX_FN_( bit_xor, ^ )
	INFIX_FN_( plus, + )
	INFIX_FN_( minus, - )
	INFIX_FN_( mul, * )
	INFIX_FN_( logical_or, || )
	INFIX_FN_( logical_and, && )
	// tc::fn_div defined in round.h

#pragma pop_macro("INFIX_FN_")

#pragma push_macro("ASSIGN_FN_")
#define ASSIGN_FN_( name, op ) \
	namespace no_adl { \
		struct [[nodiscard]] fn_ ## name final { \
			template <typename Lhs, typename Rhs> \
			TC_DEBUGINLINE constexpr auto operator()(Lhs&& lhs, Rhs&& rhs ) const& \
				return_decltype_allow_xvalue_MAYTHROW( tc_rewrap_temporary(Lhs, tc_unwrap_temporary(tc_move_if_owned(lhs)) op tc_unwrap_temporary(tc_move_if_owned(rhs))) ) \
		}; \
	} \
	using no_adl::fn_ ## name;

	ASSIGN_FN_( assign_bit_or, |= )
	ASSIGN_FN_( assign_bit_and, &= )
	ASSIGN_FN_( assign_bit_xor, ^= )
	ASSIGN_FN_( assign_plus, += )
	ASSIGN_FN_( assign_minus, -= )
	ASSIGN_FN_( assign_mul, *= )
	// tc::fn_assign_div defined in round.h
	ASSIGN_FN_( assign, = )

#pragma pop_macro("ASSIGN_FN_")

#pragma push_macro("FN_LOGICAL_")
#define FN_LOGICAL_(name, op) \
	namespace no_adl { \
		struct [[nodiscard]] fn_assign_logical_ ## name { \
			template <typename Lhs, typename Rhs> \
			TC_DEBUGINLINE constexpr decltype(auto) operator()(Lhs&& lhs, Rhs&& rhs) const& noexcept(noexcept(tc_unwrap_temporary(lhs) = tc_unwrap_temporary(tc_move_if_owned(lhs)) op tc_unwrap_temporary(tc_move_if_owned(rhs)))) { \
				tc_unwrap_temporary(lhs) = tc_unwrap_temporary(tc_move_if_owned(lhs)) op tc_unwrap_temporary(tc_move_if_owned(rhs)); \
				return tc_move_if_owned(lhs); \
			} \
		}; \
	} \
	using no_adl::fn_assign_logical_ ## name;

	FN_LOGICAL_(or, ||)
	FN_LOGICAL_(and, &&)

#pragma pop_macro("FN_LOGICAL_")

	///////////////////////////////////
	// converse_relation

	namespace no_adl {
		template<typename Func>
		struct [[nodiscard]] TC_EMPTY_BASES converse_relation_impl /*not final, containers may derive from predicates to benefit from EBCO*/ {
			TC_NO_UNIQUE_ADDRESS Func m_func;

			TC_DEBUGINLINE constexpr auto operator()(auto const& lhs, auto const& rhs) const& return_MAYTHROW(
				m_func(rhs, lhs)
			)
		};
	}

	template<typename Func>
	TC_DEBUGINLINE constexpr decltype(auto) converse_relation(Func&& func) noexcept {
		if constexpr(tc::instance<std::remove_reference_t<Func>, no_adl::converse_relation_impl>) {
			return (tc_move_if_owned(func).m_func);
		} else {
			return no_adl::converse_relation_impl<tc::decay_t<Func>>(tc_move_if_owned(func));
		}
	}
}

#ifdef __GNUC__ // requires { requires } doesn't compile in fold expression with gcc 15.2
#define tc_conditional_noexcept(cond, exceptionTrue, ...) \
	[]() noexcept { \
		if constexpr (cond) { \
			return exceptionTrue; \
		} else { \
			return true __VA_OPT__(, __VA_ARGS__); \
		} \
	}()
#else
#define tc_conditional_noexcept(cond, exceptionTrue, ...) \
	requires { requires ((!(cond)) __VA_OPT__(&& (__VA_ARGS__))) || (__VA_OPT__((cond) &&) (exceptionTrue)); }
#endif

#define tc_ignore_noexcept(...) \
	(std::declval<decltype((__VA_ARGS__))>())
