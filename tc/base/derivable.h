// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "make_fwd.h"
#include "construction_restrictiveness.h"

//-----------------------------------------------------------------------------------------------------------------------------

namespace tc {
	/////////////////////////////////////////////
	// derivable_t

	namespace no_adl {
		template<typename T>
		struct derivable_wrapper {
			static_assert(std::same_as< std::remove_cvref_t<T>, T >);
			static_assert( !std::is_class<T>::value );

			derivable_wrapper() noexcept
			{}

			template<typename A1> requires (tc::econstructionIMPLICIT==tc::construction_restrictiveness<T, A1&&>())
			derivable_wrapper(A1&& a1) noexcept
				: m_t(tc_move_if_owned(a1))
			{}

			template<typename A1> requires (tc::econstructionEXPLICIT==tc::construction_restrictiveness<T, A1&&>())
			explicit derivable_wrapper(A1&& a1) noexcept
				: tc_member_init( m_t, tc_move_if_owned(a1) )
			{}

			operator T const&() const& noexcept {
				return m_t;
			}

			operator T&() & noexcept {
				return m_t;
			}

			operator T const&&() const&& noexcept {
				return static_cast<T const&&>(m_t);
			}

			operator T&&() && noexcept {
				return static_cast<T&&>(m_t);
			}

		private:
			T m_t;
		};

		template<>
		struct derivable_wrapper<void> {};
	}
	template<typename T>
	using derivable_t = std::conditional_t<std::is_class<T>::value, T, tc::no_adl::derivable_wrapper<T>>;

	#pragma push_macro("BASE_CAST_IMPL")
	#define BASE_CAST_IMPL(cvref) \
	template<typename Dst> requires (!std::is_class<Dst>::value) \
	[[nodiscard]] constexpr Dst cvref base_cast(std::type_identity_t<tc::derivable_t<Dst>> cvref t) noexcept { \
		static_assert(std::same_as<std::remove_cvref_t<Dst>, Dst>); \
		return static_cast<Dst cvref>(t); \
	}
	BASE_CAST_IMPL(&)
	BASE_CAST_IMPL(&&)
	BASE_CAST_IMPL(const&)
	BASE_CAST_IMPL(const&&)
	BASE_CAST_IMPL(volatile&)
	BASE_CAST_IMPL(volatile&&)
	BASE_CAST_IMPL(const volatile&)
	BASE_CAST_IMPL(const volatile&&)
	#pragma pop_macro("BASE_CAST_IMPL")	

	#pragma push_macro("BASE_CAST_IMPL")
	#define BASE_CAST_IMPL(cvref) \
	template<typename Dst> requires (!std::is_class<Dst>::value) \
	[[nodiscard]] constexpr Dst cvref base_cast(std::type_identity_t<tc::derivable_t<Dst>> cvref p) noexcept { \
		static_assert(std::same_as<std::remove_cvref_t<Dst>, Dst>); \
		return std::addressof(tc::base_cast<Dst>(*p)); \
	}
	BASE_CAST_IMPL(*)
	BASE_CAST_IMPL(const*)
	BASE_CAST_IMPL(volatile*)
	BASE_CAST_IMPL(const volatile*)
	#pragma pop_macro("BASE_CAST_IMPL")
}
