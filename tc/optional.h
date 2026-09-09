// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "base/assert_defs.h"
#include "base/conditional.h"
#include "base/utility.h"
#include "base/as_lvalue.h"
#include "base/make_fwd.h"
#include "base/scope.h"
#include "range/meta.h"
#include "storage_for.h"
#include "algorithm/for_each.h"
#include <optional>

namespace tc {
	namespace ptr_adl {
		template<typename T>
		struct ptr;
	}
	using ptr_adl::ptr;

	namespace optional_detail {
		template<typename T, typename... Args>
		concept emplace_opt_with_assign_operator =
			tc::safely_assignable_from<T&, tc::mp_only<boost::mp11::mp_list<Args...>>> &&
			tc::nothrow_assignable_from<T&, tc::mp_only<boost::mp11::mp_list<Args...>>>;
	}

	// TODO implement fully functional tc::optional

	// In most std::optional implementations, the "holding a value" flag is false during con- and destruction.
	// For them it actually doesn't matter, because querying the status from inside is undefined according to 16.4.6.9 [reentrancy]
	// > Except where explicitly specified in this document, it is implementation-defined which functions in the C++ standard library may be recursively reentered.
	// We explicitly want optionals to be accessible during con- and destruction so we implement this custom type
	namespace optional_adl {
		template<typename T>
		struct optional {
			using value_type = T;
		private:
			bool m_bValue;
#ifdef TC_CHECKS
			// The constructor is allowed to be re-entrant, the destructor is not
			bool m_bInsideDtor = false;
#endif
			tc::storage_for_without_dtor<T> m_oValue;

		public:
			constexpr optional() noexcept : m_bValue(false) {}
			constexpr optional(std::nullopt_t) noexcept : m_bValue(false) {}

			constexpr optional(optional const& rhs) noexcept(noexcept(construct(*rhs.m_oValue))) requires requires { TC_IF_MSVC_WORKAROUND(this->)construct(*rhs.m_oValue); } // Compiler bug since VS17.4: https://developercommunity.visualstudio.com/t/regression-lambda-capture-nonmovable-b/10962703
			: m_bValue(rhs.m_bValue) {
				if (m_bValue) {
					construct(*rhs.m_oValue);
				} 
			}
			constexpr optional(optional&& rhs) noexcept(noexcept(construct(*tc_move(rhs).m_oValue))) requires requires { TC_IF_MSVC_WORKAROUND(this->)construct(*tc_move(rhs).m_oValue); } // Compiler bug since VS17.4: https://developercommunity.visualstudio.com/t/regression-lambda-capture-nonmovable-b/10962703
			: m_bValue(rhs.m_bValue) {
				if (m_bValue) {
					construct(*tc_move(rhs).m_oValue);
				} 
			}

			template <tc::optional_like U> requires tc::makeable_from<T, decltype(*std::declval<U>())>
			explicit(!tc::safely_convertible_to<decltype(*std::declval<U>()), T>)
			constexpr optional(U&& rhs) noexcept(noexcept(construct(*tc_move_if_owned(rhs))))
			: tc_member_init(m_bValue, tc::as_const(rhs)) {
				if (m_bValue) {
					construct(*tc_move_if_owned(rhs));
				}
			}

			template <typename... Args> requires tc::makeable_from<T, Args&&...>
			constexpr optional(std::in_place_t, Args&& ... args) noexcept(noexcept(construct(tc_move_if_owned(args)...)))
			: m_bValue(true) {
				construct(tc_move_if_owned(args)...);
			}

			TC_DEBUGINLINE constexpr ~optional() {
				*this = std::nullopt;
			}
	
			template <typename... Args> requires tc::makeable_from<T, Args&&...>
			constexpr T& emplace(Args&& ... args) & noexcept(noexcept(construct(tc_move_if_owned(args)...))) {
				if constexpr (tc::optional_detail::emplace_opt_with_assign_operator<T, Args&&...>) {
					if (tc::change(m_bValue, true)) {
						construct(tc_move_if_owned(args)...);
					} else {
						*m_oValue = (tc_move_if_owned(args), ...); // optimization: assignment instead of dtor + ctor pair
						// not return *m_oValue = ... because of https://developercommunity.visualstudio.com/t/decltypeauto-function-returning-compou/10751229
					}
				} else {
					*this = std::nullopt;
					VERIFYPRED(m_bValue, !_) = true;
					construct(tc_move_if_owned(args)...);
				}
				return *m_oValue;
			}
	
			constexpr optional& operator=(std::nullopt_t) & noexcept {
				if (tc::change(m_bValue, false)) { // allow querying the flag to prevent double-destruction
#ifdef TC_CHECKS
					_ASSERT(!m_bInsideDtor);
					tc_scoped_assign(m_bInsideDtor, true);
#endif
					m_oValue.destroy();
				}
				return *this;
			}

			constexpr optional& operator=(optional const& other) & noexcept(noexcept(construct(*other.m_oValue))) requires requires { construct(*other.m_oValue); } {
				if (other) {
					emplace(*other.m_oValue);
				} else {
					*this = std::nullopt;
				}
				return *this;
			}
			constexpr optional& operator=(optional&& other) & noexcept(noexcept(construct(*tc_move(other).m_oValue))) requires requires { construct(*tc_move(other).m_oValue); } {
				if (other) {
					emplace(*tc_move(other).m_oValue);
				} else {
					*this = std::nullopt;
				}
				return *this;
			}

			template <tc::optional_like U> requires tc::safely_convertible_to<decltype(*std::declval<U>()), T>
			constexpr optional& operator=(U&& other) & noexcept(noexcept(construct(*tc_move_if_owned(other)))) {
				if (tc::as_const(other)) {
					emplace(*tc_move_if_owned(other));
				} else {
					*this = std::nullopt;
				}
				return *this;
			}
	
			[[nodiscard]] TC_DEBUGINLINE constexpr bool has_value() const& noexcept {
				return m_bValue;
			}
			[[nodiscard]] TC_DEBUGINLINE constexpr explicit operator bool() const& noexcept {
				return has_value();
			}
	
			[[nodiscard]] constexpr T const* operator->() const& noexcept {
				_ASSERT(*this || m_bInsideDtor);
				return m_oValue.operator->();
			}
			[[nodiscard]] constexpr T* operator->() & noexcept {
				_ASSERT(*this || m_bInsideDtor);
				return m_oValue.operator->();
			}
			constexpr void operator->() const&& noexcept = TC_DELETE_WITH_REASON("operator-> cannot propagate value category. Fix this error by replacing \"optional_producer()->member\" with \"(*optional_producer()).member\".");
			[[nodiscard]] constexpr T const& operator*() const& noexcept {
				_ASSERT(*this || m_bInsideDtor);
				return *m_oValue;
			}
			[[nodiscard]] constexpr T const&& operator*() const&& noexcept {
				_ASSERT(*this || m_bInsideDtor);
				return tc_move_always_even_const(*m_oValue);
			}
			[[nodiscard]] constexpr T& operator*() & noexcept {
				_ASSERT(*this || m_bInsideDtor);
				return *m_oValue;
			}
			[[nodiscard]] constexpr T&& operator*() && noexcept {
				_ASSERT(*this || m_bInsideDtor);
				return *tc_move(m_oValue);
			}
	
		private:
			template <typename... Args> requires tc::makeable_from<T, Args&&...>
			constexpr void construct(Args&& ... args) & noexcept(noexcept(std::declval<storage_for<T>&>().construct(tc_move_if_owned(args)...))) {
				_ASSERT(m_bValue); // allow querying the flag to prevent double-construction
				_ASSERT(!m_bInsideDtor);
				if constexpr (noexcept(m_oValue.construct(tc_move_if_owned(args)...))) {
					m_oValue.construct(tc_move_if_owned(args)...);
				} else { // MSVC doesn't inline functions with try/catch
					try {	
						m_oValue.construct(tc_move_if_owned(args)...); // MAYTHROW
					} catch( ... ) {
						m_bValue = false;
						throw; // MSVC and gcc: throw in catch block of a noexcept function triggers warning even if try block never throws
					}
				}
			}
		};

		template<tc::empty_type TEmpty>
		struct optional<TEmpty> {
			constexpr optional() noexcept = default;
			TC_DEBUGINLINE constexpr optional(std::nullopt_t) noexcept {}

			template <tc::optional_like U> requires tc::makeable_from<TEmpty, decltype(*std::declval<U>())>
			TC_DEBUGINLINE explicit(!tc::safely_convertible_to<decltype(*std::declval<U>()), TEmpty>)
			constexpr optional(U&& rhs)
				noexcept(
					noexcept(tc::make<bool>(tc::as_const(rhs))) &&
					noexcept(construct(*tc_move_if_owned(rhs)))
				)
				: tc_member_init(m_bValue, tc::as_const(rhs))
			{
				if (m_bValue) {
					construct(*tc_move_if_owned(rhs));
				}
			}

			template <typename... Args> requires tc::makeable_from<TEmpty, Args&&...>
			TC_DEBUGINLINE constexpr optional(std::in_place_t, Args&& ... args) noexcept(noexcept(construct(tc_move_if_owned(args)...))) : m_bValue(true) {
				construct(tc_move_if_owned(args)...);
			}

			template <typename... Args> requires tc::makeable_from<TEmpty, Args&&...>
			TC_DEBUGINLINE constexpr TEmpty emplace(Args&& ... args) noexcept(noexcept(tc::make<TEmpty>(tc_move_if_owned(args)...))) {
				m_bValue = true;
				construct(tc_move_if_owned(args)...);
				return TEmpty();
			}
	
			TC_DEBUGINLINE constexpr optional& operator=(std::nullopt_t) & noexcept {
				m_bValue = false;
				return *this;
			}
			template <tc::optional_like U> requires tc::safely_convertible_to<decltype(*std::declval<U>()), TEmpty>
			TC_DEBUGINLINE constexpr optional& operator=(U&& other) & noexcept(noexcept(tc::make<TEmpty>(*tc_move_if_owned(other)))) {
				m_bValue = tc::make<bool>(tc::as_const(other));
				if (m_bValue) {
					construct(*tc_move_if_owned(other));
				}
				return *this;
			}
	
			TC_DEBUGINLINE constexpr bool has_value() const& noexcept {
				return m_bValue;
			}
			TC_DEBUGINLINE constexpr explicit operator bool() const& noexcept {
				return has_value();
			}
	
		private:
			struct pointer final {
				TEmpty m_t;
				TC_DEBUGINLINE constexpr TEmpty* operator->() && noexcept { return std::addressof(m_t); }
			};
		public:
			constexpr auto operator->() const& noexcept {
				_ASSERT(*this);
				return pointer();
			}
			constexpr TEmpty operator*() const& noexcept {
				_ASSERT(*this);
				return TEmpty();
			}

		private:
			bool m_bValue = false;

			template <typename... Args>
			constexpr void construct(Args&& ... args) & noexcept(noexcept(tc::make<TEmpty>(tc_move_if_owned(args)...))) {
				_ASSERT(m_bValue); // allow querying the flag to prevent double-construction
				if constexpr (std::is_trivially_constructible<TEmpty, Args&&...>::value) {
					// no side-effects that need to be executed
				} else if constexpr (noexcept(tc::make<TEmpty>(tc_move_if_owned(args)...))) {
					tc::discard(tc::make<TEmpty>(tc_move_if_owned(args)...));
				} else { // MSVC doesn't inline functions with try/catch
					try {	
						tc::discard(tc::make<TEmpty>(tc_move_if_owned(args)...)); // MAYTHROW
					} catch( ... ) {
						m_bValue = false;
						throw; // MSVC and gcc: throw in catch block of a noexcept function triggers warning even if try block never throws
					}
				}
			}
		};
	}

	namespace no_adl {
		template<typename U, typename TRef>
		concept compatible_optional_like_clang_workaround = tc::optional_like<U> && tc::safely_constructible_from<TRef, decltype(*std::declval<U>())>;

		// ptr<T&> references lvalue and behaves like a raw pointer to T except that it cannot be incremented or decremented
		// optional_ref<T&&> references to eXpiring value
		template<typename TRef, bool c_bPtr>
		struct optional_ref_base {
			static_assert(std::is_reference<TRef>::value);

			TC_DEBUGINLINE constexpr optional_ref_base() noexcept : m_pt(nullptr) {}
			TC_DEBUGINLINE constexpr optional_ref_base(std::nullopt_t) noexcept : optional_ref_base() {}

			template<typename U> requires tc::safely_constructible_from<TRef, U&&>
			constexpr optional_ref_base(std::in_place_t, U&& u) noexcept(noexcept(static_cast<TRef>(tc_move_if_owned(u))))
				: m_pt(std::addressof(tc::as_lvalue(static_cast<TRef>(tc_move_if_owned(u))))) // tc::safely_constructible_from makes sure no reference to temporary is created
			{}

			template<typename U> requires tc::safely_constructible_from<TRef, U&&>
			TC_DEBUGINLINE constexpr explicit(c_bPtr) optional_ref_base(U&& u) noexcept(noexcept(optional_ref_base(std::in_place, tc_move_if_owned(u))))
				: optional_ref_base(std::in_place, tc_move_if_owned(u))
			{}

			template<typename U TC_REQUIRES_CWG2369_WORKAROUND(compatible_optional_like_clang_workaround<U, TRef>)
			explicit(!tc::safely_convertible_to<decltype(*std::declval<U>()), TRef> || (c_bPtr && !tc::ptr_like<U>))
			constexpr optional_ref_base(U&& rhs) noexcept
				: m_pt(tc::as_const(rhs) ? std::addressof(tc::as_lvalue(static_cast<TRef>(*tc_move_if_owned(rhs)))): nullptr) // tc::safely_constructible_from makes sure no reference to temporary is created
			{}

			template<typename U> requires tc::safely_constructible_from<TRef, U&&>
			TC_DEBUGINLINE constexpr TRef& emplace(U&& u) & noexcept(noexcept(static_cast<TRef>(tc_move_if_owned(u)))) {
				// tc::safely_constructible_from makes sure no reference to temporary is created
				m_pt = std::addressof(tc::as_lvalue(static_cast<TRef>(tc_move_if_owned(u))));
				return *m_pt;
			}

			TC_DEBUGINLINE constexpr bool has_value() const& noexcept {
				return m_pt;
			}
			TC_DEBUGINLINE constexpr explicit operator bool() const& noexcept {
				return has_value();
			}

			constexpr TRef& operator*() const& noexcept {
				_ASSERTE(*this);
				return *m_pt;
			}

			constexpr TRef operator*() const&& noexcept {
				_ASSERTE(*this);
				return static_cast<TRef>(*m_pt);
			}

			constexpr auto operator->() const& noexcept {
				_ASSERTE(*this);
				return m_pt;
			}

			TC_DEBUGINLINE constexpr auto operator->() const&& noexcept {
				static_assert(std::is_lvalue_reference<TRef>::value);
				return operator->();
			}

		protected:
			std::remove_reference_t<TRef>* m_pt;
		};
	}

	namespace optional_adl {
		template<typename TRef> requires std::is_reference<TRef>::value
		struct optional<TRef> : tc::no_adl::optional_ref_base<TRef, /*c_bPtr*/false> {
			using optional::optional_ref_base::optional_ref_base;

			constexpr optional(optional const&) noexcept requires tc::safely_constructible_from<TRef, TRef&> = default;
			constexpr optional(optional&&) noexcept = default;

		private:
			// Use tc::ptr if you need optional references that support rebinding.
			optional& operator=(optional&&) /* no & */ noexcept = delete;
		};

		template<typename Lhs>
		[[nodiscard]] constexpr bool operator==(tc::optional<Lhs> const& lhs, std::nullopt_t /*rhs*/) noexcept {
			return !lhs;
		}

		template<typename Lhs, typename Rhs> requires (!tc::optional_like<Rhs>)
		[[nodiscard]] constexpr auto operator==(tc::optional<Lhs> const& lhs, Rhs const& rhs) return_decltype_MAYTHROW(
			lhs && *lhs == rhs
		)

		template<typename Lhs, typename Rhs>
		[[nodiscard]] constexpr auto operator==(tc::optional<Lhs> const& lhs, tc::optional<Rhs> const& rhs) return_decltype_MAYTHROW(
			lhs
				? rhs && *lhs == *rhs
				: !rhs
		)

		// During overload resolution, we compete against:
		// namespace std {
		//     template<typename T, typename U> requires (!__libstdcpp_is_optional<T>)
		//     constexpr bool operator==(T const&, std::optional<U> const&);
		// }
		// which is also viable but results in tc::optional<int>() != std::optional<int>().
		template<typename Lhs, typename Rhs>
		[[nodiscard]] constexpr auto operator==(tc::optional<Lhs> const& lhs, std::optional<Rhs> const& rhs) return_decltype_MAYTHROW(
			lhs == tc::optional<Rhs const&&>(rhs)
		)

		template<typename Lhs, typename Rhs>
		[[nodiscard]] constexpr auto operator==(std::optional<Lhs> const& lhs, tc::optional<Rhs> const& rhs) return_decltype_MAYTHROW(
			tc::optional<Lhs const&&>(lhs) == rhs
		)
	}

	namespace ptr_adl {
		template<typename T>
		struct ptr : no_adl::optional_ref_base<T&, /*c_bPtr*/true> {
			using element_type = T;
			static_assert( !std::is_reference<T>::value );
			using ptr::optional_ref_base::optional_ref_base;

			TC_DEBUGINLINE constexpr ptr& operator=(std::nullopt_t) & noexcept {
				this->m_pt = nullptr;
				return *this;
			}
			template<tc::ptr_like U> requires tc::safely_convertible_to<decltype(*std::declval<U>()), T&>
			constexpr ptr& operator=(U&& rhs) & noexcept {
				if(tc::as_const(rhs)) {
					this->emplace(static_cast<T&>(*tc_move_if_owned(rhs))); // tc::safely_convertible_to makes sure no reference to temporary is created
				} else {
					*this = std::nullopt;
				}
				return *this;
			}

			template<typename Lhs, tc::ptr_like Rhs> requires std::equality_comparable_with<
				Lhs*,
				TC_IF_MSVC_WORKAROUND_ELSE(
					decltype(std::addressof(*std::declval<Rhs&>())),
					typename std::pointer_traits<Rhs>::element_type*
				)
			>
			friend constexpr bool operator==(ptr<Lhs> const& lhs, Rhs const& rhs) noexcept;
		};

		template<typename Lhs, tc::ptr_like Rhs> requires std::equality_comparable_with<
			Lhs*,
			TC_IF_MSVC_WORKAROUND_ELSE(
				decltype(std::addressof(*std::declval<Rhs&>())),
				typename std::pointer_traits<Rhs>::element_type*
			)
		>
		[[nodiscard]] constexpr bool operator==(ptr<Lhs> const& lhs, Rhs const& rhs) noexcept {
			return lhs.m_pt == TC_IF_MSVC_WORKAROUND_ELSE(
				(rhs ? std::addressof(*rhs) : nullptr),
				tc::ptr<typename std::pointer_traits<Rhs>::element_type>(rhs).m_pt
			);
		}

		template<typename Lhs, tc::optional_instance Rhs>
		bool operator==(tc::ptr<Lhs> const&, Rhs const&) = TC_DELETE_WITH_REASON("Clarify semantics by converting both arguments to tc::ptr or tc::optional.");
	}

	template<template<typename...> typename Ptr, typename T> requires std::same_as<Ptr<T>, tc::ptr<T>>
	[[nodiscard]] TC_DEBUGINLINE constexpr tc::ptr<T> make(T& t) noexcept {
		return {std::in_place, t};
	}

	// This static_assert fails on MSVC, when the first occurrence of this static_assert in make_fwd.h is left out.
	static_assert(noexcept(tc::make<bool>(true)));

	template <typename T>
	using optional_reference_or_value = std::conditional_t<
		tc::empty_type<std::remove_cvref_t<T>>,
		tc::optional<std::remove_cvref_t<T>>,
		std::conditional_t<std::is_rvalue_reference<T&&>::value,
			std::optional<std::remove_cvref_t<T>>, // TODO: use tc::optional everywhere
			tc::optional<T>
		>
	>;

	template <typename T>
	[[nodiscard]] constexpr optional_reference_or_value<T> make_optional_reference_or_value(T&& ref) noexcept {
		return optional_reference_or_value<T>(std::in_place, tc_move_if_owned(ref));
	}

	template<tc::optional_like Optional, typename T>
	[[nodiscard]] constexpr decltype(auto) value_or( Optional&& optional, T&& t ) MAYTHROW {
		if constexpr( tc::instance_or_derived<std::remove_reference_t<T>, tc::make_lazy> ) {
			static_assert( !requires { typename tc::actual_common_reference_t<decltype(*std::declval<Optional>()), T&&>; } ); // Should value_or(std::optional<make_lazy<T>>(), make_lazy<T>()) return make_lazy<T>&& or T?
			return tc_conditional_prvalue_as_val(optional, *tc_move_if_owned(optional), tc_move_if_owned(t)());
		} else {
			return tc_conditional_prvalue_as_val(optional, *tc_move_if_owned(optional), tc_move_if_owned(t));
		}
	}

	template<typename T>
	[[nodiscard]] constexpr decltype(auto) value_or( std::nullopt_t, T&& t ) MAYTHROW {
		if constexpr( tc::instance_or_derived<std::remove_reference_t<T>, tc::make_lazy> ) {
			return tc_move_if_owned(t)();
		} else {
			return tc_move_if_owned(t);
		}
	}

	[[nodiscard]] constexpr decltype(auto) or_else(auto&& t, auto&& func) return_MAYTHROW(
		tc_conditional_prvalue_as_val(tc::make<bool>(tc::as_const(t)), tc_move_if_owned(t), tc_move_if_owned(func)())
	)

	template <typename Exception>
	decltype(auto) throw_if_not(auto&& t, auto&&... args) THROW(Exception) {
		if (tc::make<bool>(t)) {
			return tc_move_if_owned(t);
		} else {
			throw tc::make<Exception>(tc_move_if_owned(args)...);
		}
	}

	template<typename Exception>
	decltype(auto) throw_if(auto const& tThrow, auto&& t) THROW(Exception) {
		if( tThrow==t ) {
			throw Exception();
		} else {
			return tc_move_if_owned(t);
		}
	}

	//-------------------------------------------------------------------------------------------------------------------------
	// and_then

	namespace and_then_detail {
		template<typename T, typename TypeList, typename=void>
		struct and_then_result_impl /*not final*/ {};

		template<typename T>
		struct and_then_result_impl<T, boost::mp11::mp_list<>> /*not final*/: std::type_identity<tc::decay_t<T>> {};

		template<>
		struct and_then_result_impl<void, boost::mp11::mp_list<>> /*not final*/: std::type_identity<bool> {};

		template<typename Func>
		TC_DEBUGINLINE constexpr auto invoke(Func&& func, tc::unused) return_decltype_allow_xvalue_MAYTHROW(
			tc_move_if_owned(func)() // MAYTHROW
		)

		template<typename Func, tc::dereferencable T>
		TC_DEBUGINLINE constexpr auto invoke(Func&& func, T&& t) return_decltype_allow_xvalue_MAYTHROW(
			tc_invoke(tc_move_if_owned(func), *tc_move_if_owned(t)) // MAYTHROW
		)

		template<typename T, typename Func, typename ...FuncTail>
		struct and_then_result_impl<
			T,
			boost::mp11::mp_list<Func, FuncTail...>,
			decltype(tc::and_then_detail::invoke(std::declval<std::remove_reference_t<Func>>(), std::declval<T>()), void())
		> /*not final*/: and_then_result_impl<
			decltype(tc::and_then_detail::invoke(std::declval<std::remove_reference_t<Func>>(), std::declval<T>())),
			boost::mp11::mp_list<FuncTail...>
		> {};

		template<typename T, typename Func, typename... FuncTail>
		struct and_then_result final: and_then_result_impl<T, boost::mp11::mp_list<Func, FuncTail...>> {};
	}

	namespace and_then_adl {
		TC_DEFINE_ADL_TAG_TYPE(adl_tag);

		template <typename T> requires
			std::same_as<std::remove_cvref_t<T>, std::nullopt_t>
		constexpr void and_then_impl(adl_tag_t, T&&, auto&&...) noexcept {}

		template <typename T, typename Func> requires
			(!std::same_as<std::remove_cvref_t<T>, std::nullopt_t>) &&
			tc::makeable_from<bool, std::remove_reference_t<T> const&>
		TC_DEBUGINLINE constexpr auto and_then_impl(adl_tag_t, T&& t, Func func) noexcept(noexcept(tc::and_then_detail::invoke(tc_move(func), tc_move_if_owned(t))))
			-> typename tc::and_then_detail::and_then_result<T, Func>::type
		{
			if (tc::make<bool>(tc::as_const(t))) {
				if constexpr(std::is_void<decltype(tc::and_then_detail::invoke(tc_move(func), tc_move_if_owned(t)))>::value) {
					tc::and_then_detail::invoke(tc_move(func), tc_move_if_owned(t)); // MAYTHROW
					return true;
				} else {
					return tc::and_then_detail::invoke(tc_move(func), tc_move_if_owned(t)); // MAYTHROW
				}
			} else {
				return {};
			}
		}

		template<typename T, typename Func, typename ...FuncTail> requires
			(!std::same_as<std::remove_cvref_t<T>, std::nullopt_t>) &&
			tc::makeable_from<bool, std::remove_reference_t<T> const&>
		TC_DEBUGINLINE constexpr auto and_then_impl(adl_tag_t, T&& t, Func func, FuncTail&& ...funcTail) noexcept(noexcept(
			and_then_impl(adl_tag, tc::and_then_detail::invoke(tc_move(func), tc_move_if_owned(t)), tc_move_if_owned(funcTail)...)
		)) // noexcept operator cannot see and_then_impl itself without ADL
			-> typename tc::and_then_detail::and_then_result<T, Func, FuncTail...>::type
		{
			if (tc::make<bool>(tc::as_const(t))) {
				return and_then_impl( // MAYTHROW
					adl_tag,
					tc::and_then_detail::invoke(tc_move(func), tc_move_if_owned(t)), // MAYTHROW
					tc_move_if_owned(funcTail)...
				);
			} else {
				return {};
			}
		}
	}

	template<typename T, typename... Func>
	TC_DEBUGINLINE constexpr auto and_then(T&& t, Func&&... func) return_decltype_MAYTHROW(
		tc::and_then_adl::and_then_impl(tc::and_then_adl::adl_tag, tc_move_if_owned(t), tc_move_if_owned(func)...)
	)

	template<typename T, typename... Args>
	TC_DEBUGINLINE constexpr decltype(auto) optional_emplace(tc::optional<T>& o, Args&& ... args)
		noexcept(noexcept(o.emplace(tc_move_if_owned(args)...)))
		requires requires { o.emplace(tc_move_if_owned(args)...); }
	{
		return o.emplace(tc_move_if_owned(args)...);
	}

	//-------------------------------------------------------------------------------------------------------------------------
	// try_derived_cast

	template<typename To, typename From>
	[[nodiscard]] auto try_derived_cast(From&& from) noexcept {
		static_assert(std::same_as<std::remove_cvref_t<To>, To>);
		return tc::and_then(tc::is_type<To>(from), tc_lazy(tc::optional<decltype(tc::unchecked_derived_cast<To>(tc_move_if_owned(from)))>(
			tc::unchecked_derived_cast<To>(tc_move_if_owned(from))
		)));
	}

	//-------------------------------------------------------------------------------------------------------------------------
	// optional_transform

#pragma push_macro("OPTIONAL_TRANSFORM_BODY")
#define OPTIONAL_TRANSFORM_BODY(...) \
		noexcept(noexcept(tc::make_optional_reference_or_value(__VA_ARGS__))) \
		-> decltype(tc::make_optional_reference_or_value(__VA_ARGS__)) \
	{ \
		if (tc::as_const(ot)) { \
			return tc::make_optional_reference_or_value(__VA_ARGS__); \
		} else { \
			return std::nullopt; \
		} \
	}

	[[nodiscard]] TC_DEBUGINLINE constexpr auto optional_transform(tc::optional_like auto&& ot)
		OPTIONAL_TRANSFORM_BODY(*tc_move_if_owned(ot))

	template<tc::optional_like T> // MSVC bug: Using "tc::optional_like auto&& ot" instead will cause "syntax error: '('" in some cases.
	[[nodiscard]] TC_DEBUGINLINE constexpr auto optional_transform(T&& ot, auto&& func)
		OPTIONAL_TRANSFORM_BODY(tc_unwrap_temporary(tc_invoke(tc_move_if_owned(func), *tc_move_if_owned(ot))))

	[[nodiscard]] TC_DEBUGINLINE constexpr auto optional_transform(tc::optional_like auto&& ot, auto&& func1, auto&& func2)
		OPTIONAL_TRANSFORM_BODY(tc_unwrap_temporary(tc_invoke(tc_move_if_owned(func2), tc_invoke(tc_move_if_owned(func1), *tc_move_if_owned(ot)))))

	[[nodiscard]] TC_DEBUGINLINE constexpr auto optional_transform(tc::optional_like auto&& ot, auto&& func1, auto&& func2, auto&& func3)
		OPTIONAL_TRANSFORM_BODY(tc_unwrap_temporary(tc_invoke(tc_move_if_owned(func3), tc_invoke(tc_move_if_owned(func2), tc_invoke(tc_move_if_owned(func1), *tc_move_if_owned(ot))))))
#pragma pop_macro("OPTIONAL_TRANSFORM_BODY")

	[[nodiscard]] TC_DEBUGINLINE constexpr auto optional_transform(std::nullopt_t, auto const&...) noexcept {
		return std::nullopt;
	}
}

namespace tc {
	namespace begin_end_adl {
		template<tc::optional_instance Optional>
		constexpr auto* begin(begin_end_tag_t, Optional& ot) noexcept {
			return ot ? std::addressof(*ot) : nullptr;
		}
		template<tc::optional_instance Optional>
		constexpr auto* end(begin_end_tag_t, Optional& ot) noexcept {
			return ot ? std::addressof(*ot)+1 : nullptr;
		}
	}

	template<typename T>
	constexpr auto enable_borrowed_range<tc::optional<T&>> = true;

	namespace use_iter_move_on_xvalue_dereference_index_adl {
		template<tc::optional_instance Optional>
		consteval auto use_iter_move_on_xvalue_dereference_index_impl(adl_tag_t, Optional const&&) noexcept { return tc::constant<true>(); }
	}

	namespace range_output_t_adl {
		auto range_output_t_impl(adl_tag_t, std::nullopt_t) TC_UNEVALUATED -> boost::mp11::mp_list<>;
	}

	namespace no_adl {
		template<>
		struct constexpr_size_impl<std::nullopt_t> : tc::least_uint_constant<0> {};
	}

	namespace for_each_adl {
		template<typename Sink>
		auto constexpr for_each_impl(adl_tag_t, std::nullopt_t, Sink const&) noexcept {
			return tc::constant<tc::continue_>();
		}
	}
}
