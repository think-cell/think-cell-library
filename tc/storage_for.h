// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "base/assert_defs.h"
#include "base/noncopyable.h"
#include "base/type_traits.h"
#include "base/casts.h"
#include "base/static_polymorphism.h"
#include "base/renew.h"

#include <type_traits>

tc_disable_warnings_begin(((MSVC)(4297))) // 'function' : function assumed not to throw an exception but does.

namespace tc {
	namespace no_adl {
		struct uninitalized_storage_dummy final {
			constexpr uninitalized_storage_dummy() noexcept = delete; // non-trival to avoid zero-initialization
		};

		// clang does not correctly support contrained special member functions before version 15.
		template<typename T, bool = std::is_trivially_destructible<T>::value>
		struct storage_for_select_dtor_base;

		template<typename T>
		struct storage_for_select_dtor_base<T, false> {
			TC_DEBUGINLINE constexpr storage_for_select_dtor_base() noexcept {}
			TC_DEBUGINLINE constexpr ~storage_for_select_dtor_base() {}

			union {
				uninitalized_storage_dummy m_dummy;
				unsigned char m_bytes[sizeof(T)]; // for constinit of dead pattern
				T m_buffer;
			};
		};

		template<typename T>
		struct storage_for_select_dtor_base<T, /*is_trivially_destructible*/true> {
			TC_DEBUGINLINE constexpr storage_for_select_dtor_base() noexcept {}
			constexpr ~storage_for_select_dtor_base() = default;

			union {
				uninitalized_storage_dummy m_dummy;
				unsigned char m_bytes[sizeof(T)]; // for constinit of dead pattern
				T m_buffer;
			};
		};

		template< typename Derived, typename T >
		struct [[nodiscard]] storage_for_base : protected storage_for_select_dtor_base<std::remove_const_t<T>> {
			static_assert( !std::is_trivially_constructible<storage_for_select_dtor_base<std::remove_const_t<T>>>::value );
			STATICASSERTEQUAL(
				std::is_trivially_destructible<storage_for_select_dtor_base<std::remove_const_t<T>>>::value,
				std::is_trivially_destructible<T>::value
			);
			TC_DEFINE_THIS_TYPE;
			static_assert(std::is_object<T>::value && !std::is_volatile<T>::value, "only const allowed as qualification" );

			// Avoiding tc::nonmovable because it affects layout on clang, if T is derived from tc::nonmovable as well.
			storage_for_base& operator=(storage_for_base&&) noexcept = delete;

		public:
			[[nodiscard]] TC_DEBUGINLINE static Derived& from_content(T& t) noexcept requires (!std::is_const<T>::value) {
				STATICASSERTEQUAL( sizeof(storage_for_base), sizeof(T) );
				return tc::derived_cast<Derived>(*reinterpret_cast<storage_for_base*>(std::addressof(t)));
			}
			[[nodiscard]] TC_DEBUGINLINE static Derived const& from_content(T const& t) noexcept {
				STATICASSERTEQUAL( sizeof(storage_for_base), sizeof(T) );
				return tc::derived_cast<Derived>(*reinterpret_cast<storage_for_base const*>(std::addressof(t)));
			}
			[[nodiscard]] TC_DEBUGINLINE constexpr std::remove_const_t<T>* uninitialized_addressof() & noexcept {
				return std::addressof(this->m_buffer);
			}
			[[nodiscard]] TC_DEBUGINLINE constexpr T const* uninitialized_addressof() const& noexcept {
				return std::addressof(this->m_buffer);
			}
			TC_DEBUGINLINE void construct() & noexcept(std::is_nothrow_default_constructible<T>::value) {
				// This check is not strict enough. The following struct is !std::is_trivially_default_constructible,
				// but construct_default does not initialize n to 0, while construct_value does:
				//	struct Foo {
				//		tc::string<char> s; // has user-defined default ctor
				//		int n; // has no user-defined default ctor
				//	};
				static_assert(!std::is_trivially_default_constructible<T>::value, "You must decide between construct_default and construct_value!");
				construct_default();
			}

			TC_DEBUGINLINE void construct_default() & noexcept(std::is_nothrow_default_constructible<T>::value) {
				::new (static_cast<void*>(&this->m_buffer)) T; // :: ensures that non-class scope operator new is used, cast to void* ensures that built-in placement new is used  (18.6.1.3)
			}
			template<typename... Args> requires (0 < sizeof...(Args))
			TC_DEBUGINLINE void construct_default(Args&&... args) & noexcept(noexcept(tc::make<T>(std::declval<Args>()...))) {
				::new (static_cast<void*>(&this->m_buffer)) T(tc::make<T>(tc_move_if_owned(args)...)); // :: ensures that non-class scope operator new is used, cast to void* ensures that built-in placement new is used  (18.6.1.3)
			}

			template<typename... Args> // construct_value with non-empty argument list is useful in generic code
			TC_DEBUGINLINE constexpr void construct_value(Args&& ... args) & return_void_MAYTHROW(
				tc::construct_value(this->m_buffer, tc_move_if_owned(args)...)
			)
			template<typename First, typename... Args>
			TC_DEBUGINLINE constexpr void construct(First&& first, Args&& ... args) & return_void_MAYTHROW(
				tc::construct(this->m_buffer, tc_move_if_owned(first), tc_move_if_owned(args)...)
			)
			[[nodiscard]] TC_DEBUGINLINE constexpr T const* operator->() const& noexcept {
				return std::addressof(dereference());
			}
			[[nodiscard]] TC_DEBUGINLINE constexpr T* operator->() & noexcept {
				return std::addressof(tc::as_mutable(dereference()));
			}
			[[nodiscard]] TC_DEBUGINLINE constexpr T const& operator*() const& noexcept {
				return dereference();
			}
			[[nodiscard]] TC_DEBUGINLINE constexpr T& operator*() & noexcept {
				return tc::as_mutable(dereference());
			}
			[[nodiscard]] TC_DEBUGINLINE constexpr T&& operator*() && noexcept {
				return tc_move_always(tc::as_mutable(dereference()));
			}
			TC_DEBUGINLINE constexpr void destroy() & noexcept {
				tc::destroy_static(tc::as_mutable(this->m_buffer));
			}
		protected:
			TC_STATIC_VIRTUAL_WITH_DEFAULT_IMPL_MOD(TC_DEBUGINLINE constexpr, dereference)() const& -> T const& {
				STATICASSERTEQUAL( sizeof(storage_for_base), sizeof(T) ); // no extra members, important for arrays
				return this->m_buffer;
			}
		};

		template< typename Derived, typename T >
		struct [[nodiscard]] storage_for_base<Derived, T&> : tc::nonmovable {
		protected:
			static_assert(!std::is_reference<T>::value);
			TC_DEFINE_THIS_TYPE;
			TC_IF_DEBUG(union {) T* m_buffer; TC_IF_DEBUG(unsigned char m_bytes[sizeof(T*)]; };)

			TC_STATIC_VIRTUAL_WITH_DEFAULT_IMPL_MOD(TC_DEBUGINLINE constexpr, dereference)() const& noexcept -> T& {
				return *m_buffer;
			}
		public:
			TC_DEBUGINLINE constexpr void construct(T& t) & noexcept {
				m_buffer = std::addressof(t);
			}

			// reference semantics == no deep constness
			TC_DEBUGINLINE constexpr T* operator->() const& noexcept {
				return std::addressof(dereference());
			}
			TC_DEBUGINLINE constexpr T& operator*() const& noexcept {
				return dereference();
			}
			constexpr void destroy() & noexcept {
#if defined(TC_DEBUG) && defined(TC_PRIVATE)
				if !consteval { tc::fill_with_dead_pattern(this->m_buffer); }
#endif
			}
		};

		template< typename Derived, typename T >
		struct [[nodiscard]] storage_for_base<Derived, T&&> : tc::nonmovable {
		protected:
			static_assert(!std::is_reference<T>::value);
			TC_DEFINE_THIS_TYPE;
			TC_IF_DEBUG(union {) T* m_buffer; TC_IF_DEBUG(unsigned char m_bytes[sizeof(T*)]; };)

			TC_STATIC_VIRTUAL_WITH_DEFAULT_IMPL_MOD(TC_DEBUGINLINE constexpr, dereference)() const& noexcept -> T&& {
				return static_cast<T&&>(*m_buffer);
			}
		public:
			constexpr void construct(T&& t) & noexcept {
				m_buffer = std::addressof(t);
			}

			TC_DEBUGINLINE constexpr T&& operator*() && noexcept {
				return dereference();
			}
			constexpr void destroy() & noexcept {
#if defined(TC_DEBUG) && defined(TC_PRIVATE)
				if !consteval { tc::fill_with_dead_pattern(this->m_buffer); }
#endif
			}
		};

		template< typename Derived, typename T >
		struct [[nodiscard]] storage_for_checked_access_base : storage_for_base<Derived, T> {
			TC_DEFINE_THIS_TYPE;
			using Base = typename storage_for_checked_access_base::storage_for_base;
			
#if defined(TC_DEBUG) && defined(TC_PRIVATE)
			constexpr void construct() & noexcept(noexcept(Base::construct())) {
				if consteval {
					Base::construct();
				} else {
					tc::remove_dead_pattern(this->m_buffer);
					try {
						Base::construct();
					} catch (...) {
						tc::fill_with_dead_pattern(this->m_buffer);
						throw;
					}
				}
			}
			constexpr void construct_default() & noexcept(noexcept(Base::construct_default())) {
				if consteval {
					Base::construct_default();
				} else {
					tc::remove_dead_pattern(this->m_buffer);
					try {
						Base::construct_default();
					}	catch (...) {
						tc::fill_with_dead_pattern(this->m_buffer);
						throw;
					}
				}
			}
			template<typename... Args> // construct_value with non-empty argument list is useful in generic code
			constexpr void construct_value(Args&& ... args) & noexcept(noexcept(std::declval<Base&>().construct_value(tc_move_if_owned(args)...))) {
				if consteval {
					Base::construct_value(tc_move_if_owned(args)...);
				} else {
					tc::remove_dead_pattern(this->m_buffer);
					try {
						Base::construct_value(tc_move_if_owned(args)...);
					} catch (...) {
						tc::fill_with_dead_pattern(this->m_buffer);
						throw;
					}
				}
			}
			template<typename First, typename... Args>
			constexpr void construct(First&& first, Args&& ... args) & noexcept(noexcept(Base::construct(tc_move_if_owned(first), tc_move_if_owned(args)...))) {
				if (std::is_constant_evaluated()) {
					Base::construct(tc_move_if_owned(first), tc_move_if_owned(args)...);
				} else {
					tc::remove_dead_pattern(this->m_buffer);
					try {
						Base::construct(tc_move_if_owned(first), tc_move_if_owned(args)...);
					} catch (...) {
						tc::fill_with_dead_pattern(this->m_buffer);
						throw;
					}
				}
			}
			constexpr void destroy() & noexcept {
				_ASSERTDEBUG(std::is_constant_evaluated() || !tc::has_dead_pattern(this->m_buffer));
				Base::destroy();
				// tc::fill_with_dead_pattern implied by Base::dtor
			}

		private:
			TC_STATIC_OVERRIDE_MOD(constexpr, dereference)() const& noexcept -> decltype(auto) {
				_ASSERTDEBUG(std::is_constant_evaluated() || !tc::has_dead_pattern(this->m_buffer));
				return Base::TC_STATIC_VIRTUAL_METHOD_NAME(dereference)();
			}
#endif
		};

		template< typename T >
		struct [[nodiscard]] storage_for : storage_for_checked_access_base<storage_for<T>, T> {
#if defined(TC_DEBUG) && defined(TC_PRIVATE)
			constexpr storage_for() noexcept {
				// Note that we cannot use `if (!std::is_constant_evaluated())` to avoid the initialization:
				// A `constexpr` constructor may be used to do constant initialization which means `std::is_constant_evaluated()` is `true` in the constructor and `false` in the destructor.
				// Therefore, we need to make sure that the buffer is initialized with the dead pattern at both compile-time and runtime.
				this->m_bytes[0] = 0; // activate union member
				tc::fill_with_dead_pattern(this->m_bytes);
			}
			constexpr ~storage_for() {
				if !consteval {
					tc::assert_dead_pattern(this->m_buffer);
				}
			}
#endif
		};

		template< typename T >
		struct [[nodiscard]] storage_for_without_dtor : storage_for_base<storage_for_without_dtor<T>, T>{
		};

		template< typename T >
		// TODO: inline into derived class
		struct [[nodiscard]] storage_for_dtor_at_end_of_scope : storage_for<T> {
			constexpr ~storage_for_dtor_at_end_of_scope() { this->destroy(); }
		};

		template<typename T>
		struct members_alive_before_ctor : storage_for_base<members_alive_before_ctor<T>, T> {
			using base_ = typename members_alive_before_ctor::storage_for_base;
#if defined(TC_DEBUG) && defined(TC_PRIVATE)
			members_alive_before_ctor() noexcept {
				tc::fill_with_dead_pattern(*this); // no members must be alive yet
			}
#endif

			~members_alive_before_ctor() {
				this->destroy();
			}

			// Hide ctor variants from storage_for_base that may zero-initialize which would kill lifetime_begins_before_ctor member
			void construct(auto&&...) = delete;
			void construct_value(auto&&...) = delete;
		};

		template<typename T>
		struct lifetime_begins_before_ctor final : storage_for_checked_access_base<lifetime_begins_before_ctor<T>, T> {
#if defined(TC_DEBUG) && defined(TC_PRIVATE)
			lifetime_begins_before_ctor() noexcept {
				_ASSERTDEBUG( !tc::has_dead_pattern(this->m_buffer) );
			}
#endif
			~lifetime_begins_before_ctor() {
				this->destroy();
			}
		};

		template< typename T >
		struct scoped_constructor;

		template< typename T >
		struct scoped_constructor<storage_for<T>&> final : private tc::nonmovable {
			template<typename... Args>
			explicit(0==sizeof...(Args)) scoped_constructor( storage_for<T>& ot, Args&&... args ) MAYTHROW
			:	m_ot(ot)
			{
				m_ot.construct(tc_move_if_owned(args)...); // MAYTHROW
			}
			~scoped_constructor() {
				m_ot.destroy();
			}
		private:
			storage_for<T>& m_ot;
		};
	}
	using no_adl::storage_for_without_dtor;
	using no_adl::storage_for;
	using no_adl::storage_for_dtor_at_end_of_scope;
	using no_adl::members_alive_before_ctor;
	using no_adl::lifetime_begins_before_ctor;
	using no_adl::scoped_constructor;
}

tc_disable_warnings_end

#define scoped_construct(var, ...) tc::scoped_constructor< decltype((var)) > tc_unique_identifier((var) __VA_OPT__(,) __VA_ARGS__ );
