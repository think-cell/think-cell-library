// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "assert_defs.h"
#include "rvalue_property.h"
#include "make.h"
#include "this_type.h"
#include "../serialize/serialize.h"
#include <type_traits>
namespace tc {
	template<typename HashAlgorithm, typename... T>
	constexpr void hash_append(HashAlgorithm& h, T const&... t) noexcept;

	namespace strong_typedef_adl {
		template<typename T, typename Tag, bool c_bConvertible>
		struct strong_typedef;

		template<tc::decayed T, typename Tag, bool c_bConvertible>
		struct strong_typedef<T, Tag, c_bConvertible>: tc::equality_from_three_way<strong_typedef<T, Tag, c_bConvertible>> {
		// private: if private, strong_typedef is not structural and thus cannot be used as a non-type template parameter
			T m_t;
		public:
			constexpr strong_typedef() = default;

			template<typename... Args> requires tc::makeable_from<T, Args&&...>
			explicit(1==sizeof...(Args)) constexpr strong_typedef(Args&&... args) noexcept(noexcept(tc::make<T>(tc_move_if_owned(args)...)))
				: tc_member_init(m_t, tc_move_if_owned(args)...) {}

			friend void serialize_impl(auto sink, strong_typedef const& _) MAYTHROW {
				tc::serialize(sink, _.m_t);
			}

		private:
			TC_DEFINE_THIS_TYPE;
			template<typename Self>
			static constexpr auto underlying_(Self&& self) return_decltype_allow_xvalue_noexcept(tc_move_if_owned(self).m_t)
		public:
			TC_RVALUE_THIS_OVERLOAD_MOVABLE_MUTABLE_REF(underlying)

			constexpr explicit(!c_bConvertible) operator T const& () const& noexcept { return m_t; }
			constexpr explicit(!c_bConvertible) operator T && () && noexcept { return tc_move_always(*this).m_t; }
			constexpr explicit(!c_bConvertible) operator T const&& () const&& noexcept { return tc_move_always_even_const(*this).m_t; }

#ifdef TC_PRIVATE
			void DoSave(CSaveHandler& savehandler) const& MAYTHROW;
#endif

			friend constexpr void hash_append_impl(auto& h, strong_typedef const& st) noexcept {
				tc::hash_append(h, st.m_t);
			}
		};

		template<typename TRef, typename Tag, bool c_bConvertible> requires TC_IF_MSVC_WORKAROUND_ELSE(std::is_reference_v<TRef>, std::is_reference<TRef>::value)
		struct strong_typedef<TRef, Tag, c_bConvertible> : tc::equality_from_three_way<strong_typedef<TRef, Tag, c_bConvertible>> {
			constexpr strong_typedef() = default;

			template<typename U> requires tc::safely_constructible_from<TRef, U&&>
			explicit constexpr strong_typedef(U&& u) noexcept(noexcept(static_cast<TRef>(tc_move_if_owned(u))))
				: m_pt(std::addressof(tc::as_lvalue(static_cast<TRef>(tc_move_if_owned(u)))))
			{}

			constexpr TRef& underlying() const& noexcept { return *m_pt; }
			constexpr TRef underlying() const&& noexcept { return static_cast<TRef>(*m_pt); }

			constexpr explicit(!c_bConvertible) operator TRef& () const& noexcept { return *m_pt; }
			constexpr explicit(!c_bConvertible) operator TRef() const&& noexcept { return static_cast<TRef>(*m_pt); }
		private:
			std::remove_reference_t<TRef>* m_pt;
		};

		template<tc::instance_tta<strong_typedef> T>
		constexpr decltype(auto) operator<=>(T const& lhs, T const& rhs) noexcept requires
			requires { tc::compare(lhs.underlying(), rhs.underlying()); }
		{
			return tc::compare(lhs.underlying(), rhs.underlying());
		}
	}
	using strong_typedef_adl::strong_typedef;

	template<typename T, typename Tag, bool c_bConvertible>
	constexpr auto all_values_interval<strong_typedef<T, Tag, c_bConvertible>> = tc::interval<strong_typedef<T, Tag, c_bConvertible>>(
		all_values_interval<T>[tc::lo],
		all_values_interval<T>[tc::hi]
	);
}

// Using decltype([]{}) for the tag caused linker errors.
// Including the name string in the type makes a big difference when debugging.
#define tc_strong_typedef(Name, ...) using Name = tc::strong_typedef<__VA_ARGS__, struct Name##Tag, /*c_bConvertible*/false>
#define tc_convertible_strong_typedef(Name, ...) using Name = tc::strong_typedef<__VA_ARGS__, struct Name##Tag, /*c_bConvertible*/true>
