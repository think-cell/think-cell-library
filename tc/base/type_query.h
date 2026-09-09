// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "casts.h"

namespace tc {
	namespace type_query_detail {
		namespace no_adl {
			struct SType final {
				char dummy; // anything non-empty, so the compiler has to reserve space for it
			};
		}
		template<typename T>
		no_adl::SType c_SType; // mutable, so it must be distinct

		using type = no_adl::SType const*;

		template<typename T>
		type constexpr c_type = &c_SType<T>;
	}

	namespace type_query_base_adl {
		struct type_query_base {
			[[nodiscard]] virtual bool IsType(tc::type_query_detail::type type2) const& noexcept { return false; }
			[[nodiscard]] virtual bool IsMostDerivedType(tc::type_query_detail::type type2) const& noexcept = 0;

			template<tc::derived_from<type_query_base> T> requires std::same_as<T, typename T::most_derived_t>
			friend bool is_type_impl(std::type_identity<T>, type_query_base const& self) noexcept {
				if constexpr (std::is_final<T>::value) {
					// In clang 17.0.1, we would prefer dynamic_cast here because it generates optimal code (comparing vtable ptr).
					return VERIFYDEBUGEQUAL(self.IsMostDerivedType(tc::type_query_detail::c_type<T>), self.template internal_is_type<T>());
				} else {
					return self.template internal_is_type<T>();
				}
			}

			friend decltype(auto) debug_output_impl(type_query_base const& self) noexcept {
				return typeid(self).name();
			}

		private:
			template<typename T>
			bool internal_is_type() const& noexcept {
				return VERIFYDEBUGEQUAL(IsType(tc::type_query_detail::c_type<T>), tc::make<bool>(dynamic_cast<T const*>(this)));
			}
		};
	}
	using type_query_base_adl::type_query_base;
}

#define TC_ENABLE_TYPE_QUERY(Derived, Base) \
	using most_derived_t = Derived; \
	\
	[[nodiscard]] bool IsType(tc::type_query_detail::type const type2) const& noexcept override { \
		static_assert(tc::derived_from<Derived, std::remove_pointer_t<decltype(this)>>); \
		static_assert(tc::derived_from<std::remove_pointer_t<decltype(this)>, Base>); \
		static_assert(tc::derived_from<Base, tc::type_query_base>); \
		return tc::type_query_detail::c_type<Derived> == type2 || Base::IsType( type2 ); \
	} \
	[[nodiscard]] bool IsMostDerivedType(tc::type_query_detail::type const type2) const& noexcept override { \
		return tc::type_query_detail::c_type<Derived> == type2; \
	}
