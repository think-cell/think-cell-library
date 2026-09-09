// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

// #include "index_iterator.h"
#include "storage_for.h"
#include "base/renew.h"
#include "base/tag_type.h"
#include "algorithm/filter_inplace.h"
#include "algorithm/append.h"

#include <boost/preprocessor/enum.hpp>
#include <boost/container/container_fwd.hpp>
#include <algorithm>

tc_disable_warnings_begin(((MSVC)(4297))) // 'function' : function assumed not to throw an exception but does.

namespace tc {
	TC_DEFINE_TAG_TYPE(constexpr_tag)

	namespace no_adl {
		template<typename T, std::size_t N> 
		struct inplace_vector_base {
			using size_type = std::conditional_t<
				sizeof(tc::uint_value_least_t<N>) < alignof(T) &&
				sizeof(tc::uint_value_least_t<N>) * CHAR_BIT < 32,
				tc::uint_least_t<tc::min(tc::make<int>(alignof(T) * CHAR_BIT), 32)>,
				tc::uint_value_least_t<N>
			>; // independent of bit-width on Windows for shared heap
		protected:
			size_type m_iEnd = 0;
		public:
			// query state
			[[nodiscard]] constexpr bool full() const& noexcept {
				return N == m_iEnd;
			}
			[[nodiscard]] constexpr size_type size() const& noexcept {
				return m_iEnd;
			}
			[[nodiscard]] static constexpr size_type max_size() noexcept {
				return N;
			}
			[[nodiscard]] static constexpr size_type capacity() noexcept {
				return N;
			}
		};

		// Inside element dtors, the element is already removed from the container.
		// Inside element ctors, the element is already in the container.
		template<typename T, std::size_t N>
		struct inplace_vector_base_nontrivial : inplace_vector_base<T, N> {
			using base = inplace_vector_base<T, N>;
			using typename base::size_type;
		private:
			static_assert(!std::is_trivially_destructible<T>::value || !std::is_trivially_default_constructible<T>::value);
		protected:
			std::conditional_t<std::is_trivially_destructible<T>::value, tc::storage_for_without_dtor<T>, tc::storage_for<T>> m_aot[N];
			constexpr T const& dereference(std::size_t n) const& noexcept { return *m_aot[n]; }
			constexpr T& dereference(std::size_t n) & noexcept { return tc::as_mutable(tc::as_const(*this).dereference(n)); }
		public:
			constexpr T& unchecked_emplace_back(auto&&... args) & noexcept(noexcept(m_aot[this->m_iEnd - 1].construct_value(tc_move_if_owned(args)...))) {
				_ASSERTDEBUG(!this->full());
				auto& ot=m_aot[this->m_iEnd];
				++this->m_iEnd;
				// Inside element ctors, the element is already in the container.
				try {
					ot.construct_value(tc_move_if_owned(args)...); // MAYTHROW
					return *ot;
				} catch (...) {
					--this->m_iEnd;
					throw;
				}
			}
		protected:
			[[nodiscard]] constexpr T* data() & noexcept {
				return m_aot[0].uninitialized_addressof();
			}
			[[nodiscard]] constexpr T const* data() const& noexcept {
				return m_aot[0].uninitialized_addressof();
			}
		};

		// Inside element ctors, the element is already in the container.
		template<typename T, std::size_t N>
		struct inplace_vector_base_trivial : inplace_vector_base<T, N> {
			using base = inplace_vector_base<T, N>;
			using typename base::size_type;
		private:
			static_assert(std::is_trivially_destructible<T>::value && std::is_trivially_default_constructible<T>::value);
			struct SValueInitIfConstexpr final {
				// Leave array uninitialized at runtime
				SValueInitIfConstexpr() noexcept {}
				// All slots in constexpr inplace_vector must be initialized (for clang and if materialized as a static variable). 
				consteval SValueInitIfConstexpr(constexpr_tag_t) : m_at{} {} // Value init implies zero init because of is_trivially_default_constructible.
				T m_at[N];
			} m_a;
		protected:
			constexpr T const& dereference(std::size_t n) const& noexcept { return m_a.m_at[n]; }
			constexpr T& dereference(std::size_t n) & noexcept { return m_a.m_at[n]; }
		public:
			constexpr inplace_vector_base_trivial() noexcept
				: m_a([]() noexcept -> SValueInitIfConstexpr {
					if consteval {
						return {constexpr_tag};
					} else {
						return {};
					}
				}())
			{}

			constexpr T& unchecked_emplace_back(auto&&... args) & noexcept(noexcept(tc::construct_value(std::declval<T&>(), tc_move_if_owned(args)...))) {
				_ASSERTDEBUG(!this->full());
				T& t = m_a.m_at[this->m_iEnd];
				// Inside element ctors, the element is already in the container.
				++this->m_iEnd;
				if constexpr(noexcept(tc::construct_value(t, tc_move_if_owned(args)...))) { // Avoid try-catch to not inhibit inlining on MSVC
					tc::construct_value(t, tc_move_if_owned(args)...);
				} else {
					try {
						tc::construct_value(t, tc_move_if_owned(args)...); // MAYTHROW
					} catch (...) {
						--this->m_iEnd;
						throw;
					}
				}
				return t;
			}
		protected:
			[[nodiscard]] constexpr T* data() & noexcept {
				return std::addressof(m_a.m_at[0]);
			}
			[[nodiscard]] constexpr T const* data() const& noexcept {
				return std::addressof(m_a.m_at[0]);
			}
		};

		template<typename T, std::size_t N>
		struct inplace_vector_base_nontrivial_dtor : inplace_vector_base_nontrivial<T, N> {
			constexpr inplace_vector_base_nontrivial_dtor() = default;
			using inplace_vector_base_nontrivial<T, N>::inplace_vector_base_nontrivial;

			constexpr ~inplace_vector_base_nontrivial_dtor() {
				shrink(0);
			}

			constexpr void pop_back() & noexcept {
				_ASSERTE( 0 < this->m_iEnd );
				--this->m_iEnd;
				// Inside element dtors, the element is already removed from the container.
				this->m_aot[this->m_iEnd].destroy();
			}

		protected:
			constexpr void shrink(std::size_t n) noexcept {
				_ASSERTE( n <= this->size() );
				while (n < this->size()) {
					pop_back();
				}
			}
		};

		template<typename T, std::size_t N>
		using inplace_vector_base_trivial_dtor_base = std::conditional_t<
			std::is_trivially_default_constructible<T>::value,
			tc::no_adl::inplace_vector_base_trivial<T, N>,
			tc::no_adl::inplace_vector_base_nontrivial<T, N>
		>;

		template<typename T, std::size_t N>
		struct inplace_vector_base_trivial_dtor : inplace_vector_base_trivial_dtor_base<T, N> {
			constexpr inplace_vector_base_trivial_dtor() = default;
			using inplace_vector_base_trivial_dtor_base<T, N>::inplace_vector_base_trivial_dtor_base;

			constexpr void pop_back() & noexcept {
				_ASSERTE( 0 < this->m_iEnd );
				--this->m_iEnd;
			}

		protected:
			constexpr void shrink(std::size_t n) & noexcept {
				_ASSERTE( n <= this->size() );
				this->m_iEnd = static_cast<decltype(this->m_iEnd)>(n);
			}
		};
	} // no_adl

	namespace inplace_vector_adl {
		template<typename T, std::size_t N>
		using inplace_vector_base_t = std::conditional_t<
			std::is_trivially_destructible<T>::value,
			tc::no_adl::inplace_vector_base_trivial_dtor<T, N>,
			tc::no_adl::inplace_vector_base_nontrivial_dtor<T, N>
		>;

		template< typename T, std::size_t N >
		struct [[nodiscard]] inplace_vector
			: inplace_vector_base_t<T, N>
			, tc::iota_range_adaptor<inplace_vector<T, N>, std::size_t>
		{
		private:
			TC_DEFINE_THIS_TYPE;
		public:
			using base = inplace_vector_base_t<T, N>;
			using typename this_type::index_range_adaptor::tc_index;

			using difference_type = std::make_signed_t<std::size_t>;
			using reference = T&;
			using value_type = T;

			STATICASSERTEQUAL( std::is_trivially_destructible<base>::value, std::is_trivially_destructible<T>::value );

			constexpr inplace_vector() noexcept {}

			template <typename... Args> requires
				(0 == sizeof...(Args)) ||
				(tc::econstructionEXPLICIT<=tc::elementwise_construction_restrictiveness<T, Args...>::value)
			constexpr explicit(tc::econstructionEXPLICIT==tc::elementwise_construction_restrictiveness<T, Args...>::value) inplace_vector(tc::aggregate_tag_t, Args&& ... args) noexcept((... && tc::nothrow_constructible_from<T, Args&&>)) {
				static_assert(sizeof...(Args)<=N, "vector initializer list contains too many elements");
				(this->unchecked_emplace_back(tc_move_if_owned(args)), ...);
			}

			constexpr inplace_vector(inplace_vector const& vec) noexcept(std::is_nothrow_copy_constructible<T>::value) {
				tc::append(*this, vec);
			}

			constexpr inplace_vector(inplace_vector&& vec) noexcept(std::is_nothrow_move_constructible<T>::value)
				requires (!std::is_trivially_copy_constructible<T>::value || !std::is_trivially_move_constructible<T>::value) // In case copy and move are trivial, prefer copy constructor which will use memcpy.
			{
				tc::append(*this, tc::transform(vec, tc_fn(tc_move_always)));
			}

			constexpr inplace_vector& operator=(inplace_vector const& vec) & noexcept(std::is_nothrow_copy_assignable<T>::value) {
				if( std::addressof(vec)!=this ) {
					assign(vec);
				}
				return *this;
			}

			constexpr inplace_vector& operator=(inplace_vector&& vec) & noexcept(std::is_nothrow_move_assignable<T>::value)
				requires (!std::is_trivially_copy_assignable<T>::value || !std::is_trivially_move_assignable<T>::value) // In case copy and move are trivial, prefer copy assignment which will use memcpy.
			{
				_ASSERTE( std::addressof(vec)!=this ); // self assignment from rvalues should not happen, rvalues must be expiring
				NOEXCEPT( assign( tc::transform(vec, tc_fn(tc_move_always)) ) );
				return *this;
			}
		private:
			TC_STATIC_FINAL_MOD(constexpr static, begin_index)() noexcept -> tc_index { return 0; }
			TC_STATIC_FINAL_MOD(constexpr, end_index)() const& noexcept -> tc_index { return this->m_iEnd; }
			TC_STATIC_FINAL_MOD(constexpr, dereference_index)(tc_index idx) & noexcept -> T& { return this->dereference(*idx); }
			TC_STATIC_FINAL_MOD(constexpr, dereference_index)(tc_index idx) const& noexcept -> T const& { return this->dereference(*idx); }
			TC_STATIC_FINAL_MOD(constexpr, dereference_index)(tc_index idx) && noexcept -> T&& { return tc_move_always(this->dereference(*idx)); }
			TC_STATIC_FINAL_MOD(constexpr, dereference_index)(tc_index idx) const&& noexcept -> T const&& { return tc_move_always_even_const(this->dereference(*idx)); }
			TC_STATIC_FINAL_MOD(constexpr, index_to_address)(tc_index const& idx) & noexcept ->  T* { return this->data() + *idx; }
			TC_STATIC_FINAL_MOD(constexpr, index_to_address)(tc_index const& idx) const& noexcept ->  const T* { return this->data() + *idx; }
		public:
			constexpr T& emplace_back(auto&&... args) & return_MAYTHROW(
				_ASSERTE(!this->full()),
				this->unchecked_emplace_back(tc_move_if_owned(args)...)
			)

			constexpr void clear() & noexcept {
				this->shrink(0);
			}

			template<typename Rng>
			constexpr void assign(Rng&& rng) & noexcept {
				clear();
				tc::append( *this, tc_move_if_owned(rng) );
			}

			constexpr void resize(std::size_t const n, boost::container::default_init_t) & noexcept {
				if (this->size() < n) {
					_ASSERT(n <= N);
					static_assert(std::is_trivially_default_constructible<T>::value);
					this->m_iEnd = static_cast<decltype(this->m_iEnd)>(n);
				} else {
					this->shrink(n);
				}
			}

			constexpr void resize(std::size_t const n) & noexcept(noexcept(this->emplace_back())) {
				if (this->size() < n) {
					do {
						this->emplace_back();
					} while (n != this->size());
				} else {
					this->shrink(n);
				}
			}

			template<typename It>
			constexpr void take_inplace( It const& it ) & noexcept {
				this->shrink(*it.get_index());
			}

			template<typename Rng> requires tc::has_size<Rng const&>
			friend constexpr void append_reserve_impl(inplace_vector& self, Rng const& rng) noexcept {
				_ASSERTE(tc::size_raw(rng) <= N - self.m_iEnd);
			}

			template<typename U> requires requires { tc::make<T>(std::declval<U>()); }
			friend constexpr void append_single_impl(inplace_vector& self, U&& u, tc::constant<true> /*bReserved*/) return_void_MAYTHROW(
				self.unchecked_emplace_back(tc_move_if_owned(u))
			)

			template<tc::range_of<T> Rng> requires (!tc::prefers_for_each<Rng> && tc::has_size<Rng>)
			friend constexpr void append_impl(inplace_vector& self, Rng&& rng, tc::constant<true> /*bReserved*/) noexcept(tc::nothrow_range_of<Rng, T>) {
				tc_auto_cref(n, tc::size_raw(rng));
				if consteval {
					auto it = tc::begin(rng);
					for (std::size_t i = 0; i < n; ++i) {
						self.unchecked_emplace_back(*it);
						++it;
					}
				} else {
					_ASSERTDEBUG(n <= N - self.m_iEnd);
tc_disable_warnings_begin(((MSVC)(4267))) // Related to https://github.com/microsoft/STL/issues/3663
					std::uninitialized_copy_n(tc::begin(rng), n, /*d_first*/self.data() + self.m_iEnd);
tc_disable_warnings_end
					self.m_iEnd += static_cast<decltype(self.m_iEnd)>(n); // bounds checked above
				}
			}
		};
	} // inplace_vector_adl
	using inplace_vector_adl::inplace_vector;

	template<std::size_t N, typename Rng>
	constexpr auto make_inplace_vector(Rng&& rng) return_MAYTHROW(
		tc::make<tc::inplace_vector<tc::range_value_t<Rng>, N>>(tc_move_if_owned(rng))
	)

	template<std::size_t N, typename... Rng>
	constexpr auto make_inplace_vector(Rng&&... rng) return_MAYTHROW(
		tc::make_inplace_vector<N>(tc::concat(tc_move_if_owned(rng)...))
	)

	template<typename Char>
	using codepoint = tc::inplace_vector<Char, tc::char_limits<Char>::c_nMaxCodeUnitsPerCodePoint>;
}

tc_disable_warnings_end
