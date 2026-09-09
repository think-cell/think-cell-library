// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../base/make.h"
#include "../base/integer.h"
#include "../base/type_traits.h"
#include "../base/generic_macros.h"
#include "../base/tag_type.h"
#include "../base/renew.h"
#include "../container/container_traits.h"
#include "../range/meta.h"
#include "for_each.h"

#include <limits>

namespace tc {
	////////////////////////////////
	// tc::size_proxy in ADL barrier
	namespace size_proxy_adl {
		template< typename T >
		struct size_proxy final {
			static_assert(tc::actual_integer<T> && tc::decayed<T>);
		private:
			constexpr void AssertInvariant() const& noexcept {
				// npos should only be represented by a signed number. Otherwise casts to (larger) unsigned types may not preserve npos as static_cast<T>(-1)
				if constexpr( tc::is_signed<T>::value ) {
					_ASSERTE( -1 <= m_t );
				} else if constexpr( 1 < sizeof(T) ) { // unsigned char(0xFF) is legitimate size and not npos
					_ASSERTE( m_t < static_cast<T>(-1) );
				}
			}
		public:
			T m_t;
			constexpr size_proxy() noexcept : m_t() {
				AssertInvariant();
			}

			constexpr explicit size_proxy(tc::actual_integer auto const n) noexcept
				: tc_member_init(m_t, n)
			{
				AssertInvariant();
			}

			template<typename S>
			constexpr explicit size_proxy(size_proxy<S> const& other) noexcept
				: size_proxy(other.m_t)
			{}

			template< typename S >
			size_proxy& operator=(S&& s) & noexcept {
				tc::assign(m_t,tc_move_if_owned(s));
				AssertInvariant();
				return *this;
			}

#pragma push_macro("CONVERT")
#define CONVERT( S ) \
			constexpr operator S() const& noexcept { \
				_ASSERTE(  /*good idea to require signed?*/ tc::is_signed<S>::value && static_cast<T>(-1)==m_t || tc::as_unsigned(m_t)<=tc::as_unsigned(std::numeric_limits<S>::max()) ); \
				return static_cast<S>(m_t); \
			}
			
			CONVERT(signed char)
			CONVERT(unsigned char)
			CONVERT(short)
			CONVERT(unsigned short)
			CONVERT(int)
			CONVERT(unsigned int)
			CONVERT(long)
			CONVERT(unsigned long)
			CONVERT(long long)
			CONVERT(unsigned long long)
#pragma pop_macro("CONVERT")
			operator double() const& noexcept {
				_ASSERT(0 <= m_t || static_cast<T>(-1) == m_t);
				tc_return_cast(m_t);
			}

			template< typename U >
			operator size_proxy<U>() const& noexcept {
				return size_proxy<U>(tc::implicit_cast<U>(*this));
			}

			TC_DEBUGINLINE constexpr size_proxy& operator++() & noexcept {
				++m_t;
				return *this;
			}
			TC_DEBUGINLINE constexpr size_proxy operator++(int) & noexcept {
				auto result = *this;
				++m_t;
				return result;
			}

			TC_DEBUGINLINE constexpr size_proxy& operator--() & noexcept {
				--m_t;
				return *this;
			}
			TC_DEBUGINLINE constexpr size_proxy operator--(int) & noexcept {
				auto result = *this;
				--m_t;
				return result;
			}

#pragma push_macro("COMPARISON_OPERATOR")
#define COMPARISON_OPERATOR( return_type, op ) \
			template< tc::actual_integer S > \
			friend constexpr return_type operator op( size_proxy const& lhs, S const& rhs ) noexcept { \
				return tc::prepare_argument< T,S >(lhs.m_t) op tc::prepare_argument< T,S >(rhs); \
			} \
			template< tc::actual_integer auto s > \
			friend constexpr return_type operator op( size_proxy const& lhs, tc::constant<s>) noexcept { \
				return lhs op s; \
			} \
			template< typename S > \
			TC_DEBUGINLINE friend constexpr return_type operator op( size_proxy const& lhs, size_proxy<S> const& rhs ) noexcept { \
				return lhs op rhs.m_t; \
			}

			COMPARISON_OPERATOR(bool, ==) // Xcode13 doesn't compile with auto even though static_assert says the return type is bool
			COMPARISON_OPERATOR(auto, <=>)
#pragma pop_macro("COMPARISON_OPERATOR")
		};

#pragma push_macro("operator_size_proxy")
#define operator_size_proxy( op ) \
		template< \
			typename Lhs, tc::actual_integer Rhs \
		> TC_DEBUGINLINE constexpr auto operator op( size_proxy<Lhs> const& lhs, Rhs const& rhs ) \
		return_decltype_MAYTHROW( \
			make_size_proxy( lhs.m_t op rhs ) \
		) \
		template< \
			tc::actual_arithmetic Lhs, typename Rhs \
		> constexpr auto operator op( Lhs const& lhs, size_proxy<Rhs> const& rhs ) \
		return_decltype_MAYTHROW( \
			tc::make<Lhs>(lhs op rhs.m_t) \
		) \
		template< \
			typename Lhs, typename Rhs, \
			std::enable_if_t<!tc::actual_arithmetic<Lhs>>* = nullptr \
		> TC_DEBUGINLINE constexpr auto operator op( Lhs const& lhs, size_proxy<Rhs> const& rhs ) \
		return_decltype_MAYTHROW( \
			lhs op rhs.m_t \
		) \
		template< typename Lhs, typename Rhs > TC_DEBUGINLINE constexpr auto operator op( size_proxy<Lhs> const& lhs, size_proxy<Rhs> const& rhs ) \
		return_decltype_MAYTHROW( \
			make_size_proxy( lhs.m_t op rhs.m_t ) \
		)
		
		operator_size_proxy(+)
		operator_size_proxy(-)
		operator_size_proxy(*)
		operator_size_proxy(/ )
		operator_size_proxy(%)
#pragma pop_macro("operator_size_proxy")

		template<tc::actual_integer Lhs, typename Rhs>
		TC_DEBUGINLINE constexpr auto operator<<(Lhs const& lhs, size_proxy<Rhs> const& rhs) return_decltype_MAYTHROW(
			lhs << rhs.m_t
		)
		template<tc::actual_integer Lhs, typename Rhs>
		TC_DEBUGINLINE constexpr auto operator>>(Lhs const& lhs, size_proxy<Rhs> const& rhs) return_decltype_MAYTHROW(
			lhs >> rhs.m_t
		)
		
#pragma push_macro("assign_operator_size_proxy")
#define assign_operator_size_proxy( assign_op, op ) \
		template< typename Lhs, typename Rhs> \
		TC_DEBUGINLINE constexpr Lhs& operator assign_op ( Lhs& lhs, size_proxy<Rhs> const& rhs ) noexcept { \
			if constexpr( std::integral<Lhs> ) { \
				lhs=tc:: op (tc::as_const(lhs),rhs.m_t); \
			} else { \
				lhs assign_op rhs.m_t; \
			} \
			return lhs; \
		}

		assign_operator_size_proxy(+=,add)
		assign_operator_size_proxy(-=,sub)
#pragma pop_macro("assign_operator_size_proxy")

		template< tc::actual_integer Lhs, typename Rhs >
		Lhs& operator%=( Lhs& lhs, size_proxy<Rhs> const& rhs ) noexcept {
			lhs%=rhs.m_t;
			return lhs;
		}
	}

	template< typename T >
	[[nodiscard]] TC_DEBUGINLINE constexpr auto unmake_size_proxy(T t) noexcept {
		if constexpr( tc::instance<T, size_proxy> ) {
			return t.m_t;
		} else {
			static_assert( tc::actual_integer<T> );
			return t;
		}
	}

	namespace no_adl {
		template<typename T0, typename T1>
		using size_proxy_common_type = tc::size_proxy<tc::common_type_t<T0, T1>>;

		template<tc::actual_integer T0, tc::actual_integer T1, template<typename> typename T0Qual, template<typename> typename T1Qual>
		struct common_reference_impl<tc::size_proxy<T0>, tc::size_proxy<T1>, T0Qual, T1Qual> : boost::mp11::mp_defer<size_proxy_common_type, T0, T1> {};

		template<tc::actual_integer T0, tc::actual_integer T1, template<typename> typename T0Qual, template<typename> typename T1Qual>
		struct common_reference_impl<tc::size_proxy<T0>, T1, T0Qual, T1Qual> {
			using type = T1;
		};
	}

	////////////////////////////////
	// tc::size

	TC_DEFINE_FN(tc::size_raw, fn_size_raw)

	template<typename Rng>
	concept has_nothrow_size = noexcept(tc::size(std::declval<Rng>()));

	////////////////////////////////
	// tc::size_linear
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF( size_linear, const&)

	template<typename Rng>
	[[nodiscard]] constexpr auto size_linear_raw(Rng const& rng) noexcept {
		if constexpr( tc::has_size<Rng const> ) {
			return tc::size_raw(rng);
		} else if constexpr( tc::has_mem_fn_size_linear<Rng> ) {
			return rng.size_linear();
		} else if constexpr( tc::range_with_iterators<Rng const> ) {
			return tc::as_unsigned(std::ranges::distance(tc::begin(rng), tc::end(rng)));
		} else {
			std::size_t sz=0;
			tc::for_each(rng, [&sz](auto&&...) noexcept {++sz;});
			return sz;
		}
	}

	template<typename T>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto size_linear(T&& t) return_decltype_MAYTHROW(
		make_size_proxy(tc::size_linear_raw(tc_move_if_owned(t)))
	)

	TC_DEFINE_FN(tc::size_linear_raw, fn_size_linear_raw);

	////////////////////////////////
	// tc::compute_range_adaptor_size
	template <auto Fn, typename ... Rng>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto compute_range_adaptor_size(Rng&&... rng) noexcept(noexcept(Fn(tc::size_raw(tc_move_if_owned(rng))...))) {
		if constexpr ((tc::has_constexpr_size<Rng> && ...)) {
			tc::actual_unsigned_integer auto constexpr value = Fn(tc::constexpr_size<Rng>()...);
			return tc::least_uint_constant<value>{};
		} else {
			tc::actual_unsigned_integer auto const value = Fn(tc::size_raw(tc_move_if_owned(rng))...);
			return value;
		}
	}
}

