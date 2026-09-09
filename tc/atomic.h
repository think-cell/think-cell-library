// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once
#include "base/assert_defs.h"
#include "base/tag_type.h"
#include "base/type_traits_fwd.h"
#include <atomic>

namespace tc {
	namespace atomic_no_default_order_adl {
		TC_DEFINE_TAG_TYPE_STRUCT(no_default_order, , final)
		constexpr bool operator==(no_default_order_t, std::memory_order) noexcept { return false; }
	}

	namespace no_adl {
		template<typename T, auto c_orderDefault = tc::atomic_no_default_order_adl::no_default_order_t{}>
		struct [[nodiscard]] atomic {
		private:
			static bool constexpr c_bHasDefaultOrder = !std::same_as<decltype(c_orderDefault), tc::atomic_no_default_order_adl::no_default_order_t>;
			static_assert(std::is_trivially_copyable<T>::value);
			static_assert(std::is_copy_constructible<T>::value);
			static_assert(std::is_move_constructible<T>::value);
			static_assert(std::is_copy_assignable<T>::value);
			static_assert(std::is_move_assignable<T>::value);
			static_assert(std::same_as<T, std::remove_cv_t<T>>);
			static_assert(!c_bHasDefaultOrder || std::memory_order_relaxed == c_orderDefault
#ifndef TC_PRIVATE
				|| std::memory_order_seq_cst == c_orderDefault
#endif
			);
		public:
			alignas(std::atomic_ref<T>::required_alignment) T m_value;
		private:
			[[nodiscard]] TC_DEBUGINLINE auto ref() /*no &*/ noexcept { return std::atomic_ref<T>(m_value); }
			[[nodiscard]] TC_DEBUGINLINE auto ref() const/*no &*/ noexcept {
#ifdef __clang__
				// clang doesn't support cv qualified std::atomic_ref yet: P3323R1 https://github.com/llvm/llvm-project/pull/121414
				return std::atomic_ref<T>(const_cast<T&>(m_value));
#else
				return std::atomic_ref<T const>(m_value);
#endif
			}

		public:
			using value_type = T;

			constexpr atomic() noexcept(tc::nothrow_constructible_from<T>) : m_value{} {}
			constexpr atomic(T desired) noexcept(tc::nothrow_constructible_from<T, T&&>) : m_value(tc_move(desired)) {}

			atomic& operator=(atomic&&) noexcept = delete;

			[[nodiscard]] bool is_lock_free() const& noexcept { return ref().is_lock_free(); }
			static constexpr bool is_always_lock_free = std::atomic_ref<T>::is_always_lock_free;

			void store(T desired, std::memory_order order) & noexcept {
				_ASSERTE(std::memory_order_acquire != order);
				_ASSERTE(std::memory_order_consume != order);
				_ASSERTE(std::memory_order_acq_rel != order);
				ref().store(tc_move(desired), order);
			}

			TC_DEBUGINLINE void store(T desired) & noexcept requires c_bHasDefaultOrder {
				store(tc_move(desired), c_orderDefault);
			}

			void operator=(T desired) & noexcept requires c_bHasDefaultOrder {
				store(tc_move(desired), c_orderDefault);
			}

			[[nodiscard]] T load(std::memory_order order) const& noexcept {
				_ASSERTE(std::memory_order_release != order);
				_ASSERTE(std::memory_order_acq_rel != order);
				return ref().load(order);
			}

			[[nodiscard]] TC_DEBUGINLINE T load() const& noexcept requires c_bHasDefaultOrder {
				return load(c_orderDefault);
			}

			operator T() const& noexcept requires c_bHasDefaultOrder { return load(c_orderDefault); }

			[[nodiscard]] T exchange(T desired, std::memory_order order) & noexcept {
				return ref().exchange(tc_move(desired), order);
			}

			[[nodiscard]] TC_DEBUGINLINE T exchange(T desired) & noexcept requires c_bHasDefaultOrder {
				return exchange(tc_move(desired), c_orderDefault);
			}

			[[nodiscard]] bool compare_exchange_weak(T& expected, T desired, std::memory_order success) & noexcept {
				return ref().compare_exchange_weak(expected, tc_move(desired), success);
			}

			[[nodiscard]] TC_DEBUGINLINE bool compare_exchange_weak(T& expected, T desired) & noexcept requires c_bHasDefaultOrder {
				return compare_exchange_weak(expected, tc_move(desired), c_orderDefault);
			}

			[[nodiscard]] bool compare_exchange_weak(T& expected, T desired, std::memory_order success, std::memory_order failure) & noexcept {
				_ASSERTE(std::memory_order_release != failure);
				_ASSERTE(std::memory_order_acq_rel != failure);
				return ref().compare_exchange_weak(expected, tc_move(desired), success, failure);
			}

			bool compare_exchange_strong(T& expected, T desired, std::memory_order success) & noexcept {
				return ref().compare_exchange_strong(expected, tc_move(desired), success);
			}

			TC_DEBUGINLINE bool compare_exchange_strong(T& expected, T desired) & noexcept requires c_bHasDefaultOrder {
				return compare_exchange_strong(expected, tc_move(desired), c_orderDefault);
			}

			bool compare_exchange_strong(T& expected, T desired, std::memory_order success, std::memory_order failure) & noexcept {
				_ASSERTE(std::memory_order_release != failure);
				_ASSERTE(std::memory_order_acq_rel != failure);
				return ref().compare_exchange_strong(expected, tc_move(desired), success, failure);
			}

			void wait(T old, std::memory_order order) const& noexcept {
				_ASSERTANYOF(order, (std::memory_order_relaxed)(std::memory_order_consume)(std::memory_order_acquire)(std::memory_order_seq_cst));
				ref().wait(tc_move(old), order);
			}

			TC_DEBUGINLINE void wait(T old) const& noexcept requires c_bHasDefaultOrder {
				wait(tc_move(old), c_orderDefault);
			}

			void notify_one() & noexcept { ref().notify_one(); }
			void notify_all() & noexcept { ref().notify_all(); }

			T fetch_add(T arg, std::memory_order order) & noexcept requires tc::actual_arithmetic<T>
			{
				return ref().fetch_add(arg, order);
			}

			T fetch_add(std::ptrdiff_t arg, std::memory_order order) & noexcept requires std::is_pointer<T>::value
			{
				return ref().fetch_add(arg, order);
			}

			TC_DEBUGINLINE T fetch_add(auto arg) & noexcept requires
				c_bHasDefaultOrder &&
				requires { fetch_add(tc_move(arg), c_orderDefault); }
			{
				return fetch_add(tc_move(arg), c_orderDefault);
			}

			T operator+=(T arg) & noexcept requires c_bHasDefaultOrder && tc::actual_arithmetic<T> {
				return fetch_add(arg) + arg;
			}

			T operator+=(std::ptrdiff_t arg) & noexcept requires c_bHasDefaultOrder && std::is_pointer<T>::value {
				return fetch_add(arg) + arg;
			}

			T fetch_sub(T arg, std::memory_order order) & noexcept requires tc::actual_arithmetic<T>
			{
				return ref().fetch_sub(arg, order);
			}

			T fetch_sub(std::ptrdiff_t arg, std::memory_order order) & noexcept requires std::is_pointer<T>::value
			{
				return ref().fetch_sub(arg, order);
			}

			TC_DEBUGINLINE T fetch_sub(auto arg) & noexcept requires
				c_bHasDefaultOrder &&
				requires { fetch_sub(tc_move(arg), c_orderDefault); }
			{
				return fetch_sub(tc_move(arg), c_orderDefault);
			}

			T operator-=(T arg) & noexcept requires c_bHasDefaultOrder && tc::actual_arithmetic<T> {
				return fetch_sub(arg) - arg;
			}

			T operator-=(std::ptrdiff_t arg) & noexcept requires c_bHasDefaultOrder && std::is_pointer<T>::value {
				return fetch_sub(arg) - arg;
			}

			T fetch_and(T arg, std::memory_order order) & noexcept requires tc::actual_integer<T>
			{
				return ref().fetch_and(arg, order);
			}

			TC_DEBUGINLINE T fetch_and(T arg) & noexcept requires
				c_bHasDefaultOrder &&
				requires { fetch_and(tc_move(arg), c_orderDefault); }
			{
				return fetch_and(tc_move(arg), c_orderDefault);
			}

			T fetch_or(T arg, std::memory_order order) & noexcept requires tc::actual_integer<T>
			{
				return ref().fetch_or(arg, order);
			}

			TC_DEBUGINLINE T fetch_or(T arg) & noexcept requires
				c_bHasDefaultOrder &&
				requires { fetch_or(tc_move(arg), c_orderDefault); }
			{
				return fetch_or(tc_move(arg), c_orderDefault);
			}

			T fetch_xor(T arg, std::memory_order order) & noexcept requires tc::actual_integer<T>
			{
				return ref().fetch_xor(arg, order);
			}

			TC_DEBUGINLINE T fetch_xor(T arg) & noexcept requires
				c_bHasDefaultOrder &&
				requires { fetch_xor(tc_move(arg), c_orderDefault); }
			{
				return fetch_xor(tc_move(arg), c_orderDefault);
			}

			T operator++() & noexcept requires c_bHasDefaultOrder && (tc::actual_integer<T> || std::is_pointer<T>::value) {
				return fetch_add(1, c_orderDefault) + 1;
			}

			TC_DEBUGINLINE T operator++(int) & noexcept requires c_bHasDefaultOrder && (tc::actual_integer<T> || std::is_pointer<T>::value) {
				return fetch_add(1, c_orderDefault);
			}

			T operator--() & noexcept requires c_bHasDefaultOrder && (tc::actual_integer<T> || std::is_pointer<T>::value) {
				return fetch_sub(1, c_orderDefault) - 1;
			}

			TC_DEBUGINLINE T operator--(int) & noexcept requires c_bHasDefaultOrder && (tc::actual_integer<T> || std::is_pointer<T>::value) {
				return fetch_sub(1, c_orderDefault);
			}
		};
	}
	using no_adl::atomic;
}
