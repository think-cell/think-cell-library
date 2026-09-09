// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "casts.h"
#include "noncopyable.h"
#include <bit>

//-----------------------------------------------------------------------------------------------------------------------------

namespace tc {

	/////////////////////////////////////////////
	// bit_cast

	namespace no_adl {
		struct any_ptr_ref final: tc::nonmovable {
		private:
			void const* m_pv;
		public:
			explicit any_ptr_ref(void const* pv) noexcept: m_pv(pv) {}

			template<typename T> requires std::same_as<std::remove_cvref_t<T>, T> && std::is_trivially_copyable<T>::value
			operator T() && noexcept {
				T t;
				std::memcpy(std::addressof(t), m_pv, sizeof(t));
				return t;
			}
		};
	}

	namespace any_ptr_adl {
		struct any_ptr final {
		private:
			void const* m_pv;
		public:
			any_ptr( void const* pv ) noexcept
			:	m_pv(pv)
			{}

			explicit operator bool() const& noexcept {
				return m_pv;
			}

			auto operator*() const& noexcept {
				return tc::no_adl::any_ptr_ref(m_pv);
			}

			template<typename T> requires std::is_pointer<T>::value || std::is_member_pointer<T>::value
			operator T() const& noexcept {
				T t = nullptr;
				// MSVC checks that multiple inheritance is not used and optimizes function member pointers for such structs to just pointer
				// clang doesn't have this optimisation, so it's always pointer + adjuster
				#ifdef _MSC_VER
					STATICASSERTEQUAL(sizeof(T), sizeof(void*));
				#endif
				std::memcpy( std::addressof(t), std::addressof(m_pv), sizeof(void*) ); // bit_cast to allow cast to member function pointers
				return t;
			}
		};
	}
	using any_ptr_adl::any_ptr;

	// no danger of aliasing
	template<typename Dst, typename Src>
	[[nodiscard]] TC_DEBUGINLINE constexpr Dst bit_cast(Src const& src) noexcept {
		static_assert( !std::is_pointer<Src>::value || !std::is_pointer<Dst>::value );
		static_assert(std::same_as<std::remove_cvref_t<Dst>, Dst >);
		STATICASSERTEQUAL(sizeof(Dst), sizeof(Src), "bit_cast source and destination must be same size");
		static_assert(std::is_trivially_copyable<Dst>::value && std::is_trivially_copyable<Src>::value);
		return std::bit_cast<Dst>(src);
	}

	inline tc::any_ptr ByteOffset( void const* pv, std::ptrdiff_t cbOffset ) noexcept {
		return tc::void_cast<unsigned char>( pv ) + cbOffset;
	}
}
