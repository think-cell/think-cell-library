// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once 

#include "type_traits.h"
#include "noncopyable.h"
#include "tag_type.h"
#include "change.h"
#include "renew.h"

namespace tc {
	template<typename T>
	struct scope_exit_impl final {
		constexpr scope_exit_impl(T const& exitscope) noexcept
		:	m_exitscope(exitscope)
		{}

		constexpr ~scope_exit_impl() {
			m_exitscope();
		}

	private:
		T m_exitscope;
	};

	TC_DEFINE_TAG_TYPE(scoped_assign_tag)

	namespace no_adl {
		template< typename T >
		struct scoped_restorer : private tc::nonmovable {
			static_assert(!std::is_array<std::remove_reference_t<T>>::value);
			static_assert(
				std::is_lvalue_reference<T>::value,
				"There may be use cases for non-lvalue types here. "
				"But this assert has to stay at least until https://connect.microsoft.com/VisualStudio/Feedback/Details/2117239 is fixed"
			);
		protected:
			std::conditional_t< std::is_lvalue_reference<T>::value,
				T, // regular reference
				std::remove_reference_t<T> // proxy, store by value (and not as rvalue reference)
			> m_var;
			tc::decay_t<T> m_valSaved;
		public:
			constexpr scoped_restorer( T&& var ) noexcept
			:	m_var(tc_move_if_owned(var)),
				m_valSaved(VERIFYINITIALIZED(var)) {}
			constexpr scoped_restorer( T&& var, scoped_assign_tag_t ) noexcept
			:	m_var(tc_move_if_owned(var)),
				m_valSaved(tc_move_always(VERIFYINITIALIZED(var))) {}
			constexpr ~scoped_restorer() {
				m_var=tc_move(m_valSaved);
			}
			// can be used to access/change saved value
			template<typename T2>
			constexpr scoped_restorer& operator=( T2&& t ) & noexcept {
				m_valSaved=tc_move_if_owned(t);
				return *this;
			}
			constexpr operator tc::decay_t<T> const& () const& noexcept {
				return m_valSaved;
			}
		};

		template <typename T>
		scoped_restorer(T&&) -> scoped_restorer<T&&>;
	}
	using no_adl::scoped_restorer;

	TC_DEFINE_TAG_TYPE(scoped_change_tag)

	namespace no_adl {
		template< typename T >
		struct scoped_assigner
		: scoped_restorer<T> {
			template<typename... T2>
			constexpr explicit(0==sizeof...(T2)) scoped_assigner( T&& var, T2&&... val ) noexcept
			: scoped_restorer<T>( tc_move_if_owned(var), scoped_assign_tag )
			{
				tc::assign(this->m_var, tc_move_if_owned(val)...);
			}
			template<typename T2>
			constexpr scoped_assigner( scoped_change_tag_t, T&& var, T2&& val ) noexcept
			: scoped_assigner( tc_move_if_owned(var), tc_move_if_owned(val) )
			{
				_ASSERT(!(this->m_var == this->m_valSaved));
			}
			using scoped_restorer<T>::operator=;
		};

		template <typename T, typename T2>
		scoped_assigner(T&&, T2&&) -> scoped_assigner<T>;
		template <typename T, typename T2>
		scoped_assigner(scoped_change_tag_t, T&&, T2&&) -> scoped_assigner<T>;
	}
	using no_adl::scoped_assigner;

	namespace no_adl {
		template< typename T >
		struct scoped_assigner_better
		:	scoped_restorer<T> {
			template<typename Val, typename Better>
			constexpr explicit scoped_assigner_better( T& var, Val&& val, Better better ) noexcept
			:	scoped_restorer<T>( var )
			{
				tc::assign_better(tc_move(better), var, tc_move_if_owned(val));
			}
		};

		template <typename T, typename Val, typename Better>
		scoped_assigner_better(T&, Val&&, Better) -> scoped_assigner_better<T&>;
	}
	using no_adl::scoped_assigner_better;

	namespace no_adl {
		template <typename T>
		struct scoped_set_flags : tc::nonmovable {
			scoped_set_flags(T& t, auto&& tSet) noexcept
				: m_t(t)
				, m_tSet(tc_move_if_owned(tSet))
				TC_IF_CHECKS(, m_tSetRequested(m_tSet))
			{
				m_tSet &= ~t;
				t |= m_tSet;
			}
			~scoped_set_flags() {
				_ASSERTE(!(m_tSetRequested & ~m_t)); // tc::is_subset(m_tSetRequested, m_t) without dependency
				m_t &= ~m_tSet;
			}

		private:
			T& m_t;
			tc::decay_t<T> m_tSet;
			TC_IF_CHECKS(tc::decay_t<T> m_tSetRequested);
		};

		template <typename T>
		struct scoped_reset_flags : tc::nonmovable {
			scoped_reset_flags(T& t, auto&& tReset) noexcept
				: m_t(t)
				, m_tReset(tc_move_if_owned(tReset))
				TC_IF_CHECKS(, m_tResetRequested(m_tReset))
			{
				m_tReset &= t;
				t &= ~m_tReset;
			}
			~scoped_reset_flags() {
				_ASSERTE(!(m_tResetRequested & m_t)); // tc::is_subset(m_tResetRequested, ~m_t) without dependency
				m_t |= m_tReset;
			}
		private:
			T& m_t;
			tc::decay_t<T> m_tReset;
			TC_IF_CHECKS(tc::decay_t<T> m_tResetRequested);
		};
	}
	using no_adl::scoped_set_flags, no_adl::scoped_reset_flags;
}

// Note about brackets:
// * in the decltype, var is parenthesized to add a reference.
// * in the constructor, var and __VA_ARGS__ is not parenthesized to disallow use of the comma operator.
// * we use braces to create the object to prevent a function declaration.
//
// We do not have a semicolon in the declaration to force the caller to add one.
#define tc_restore_after_scope(var)     tc::scoped_restorer< decltype((var)) > tc_unique_identifier{var}
#define tc_scoped_assign(var, ...)      tc::scoped_assigner< decltype((var)) > tc_unique_identifier{var, __VA_ARGS__}
#define tc_scoped_change(var, ...)	    tc::scoped_assigner< decltype((var)) > tc_unique_identifier{tc::scoped_change_tag, var, __VA_ARGS__}
#define tc_scoped_assign_max(var, ...)  tc::scoped_assigner_better< decltype((var)) > tc_unique_identifier{var, __VA_ARGS__,tc::fn_greater()}
#define tc_scoped_set_flags(var, ...)   tc::scoped_set_flags tc_unique_identifier{var, __VA_ARGS__}
#define tc_scoped_reset_flags(var, ...) tc::scoped_reset_flags tc_unique_identifier{var, __VA_ARGS__}

// tc_scope_exit must not throw in order to avoid double throws. If exceptions are needed, implement scope_success/scope_failure.
#define tc_scope_exit [[maybe_unused]] tc::scope_exit_impl tc_unique_identifier = [&]() noexcept -> void

// the empty namespace ensures the macro is only used at file scope
#define tc_file_scope_exit \
	namespace {} \
	[[maybe_unused]] static constinit tc::scope_exit_impl tc_unique_identifier = []() noexcept -> void

#define tc_scoped_base(identifier, mem, expr, ...) \
	auto& identifier = (expr); \
	identifier.mem(__VA_ARGS__); \
	tc_scope_exit { identifier.un ## mem(); }

#define tc_scoped(mem, ...) tc_scoped_base(tc_unique_identifier, mem, __VA_ARGS__)
