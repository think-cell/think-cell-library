// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/return_decltype.h"
#include "../base/make.h"
#include "../base/as_lvalue.h"
#include "../base/empty_chain.h"
#include "meta.h"

namespace tc {
	namespace iterator_facade_detail {
		namespace no_adl {
			template<typename T>
			struct value_wrapper final {
				template<typename It>
				TC_DEBUGINLINE constexpr value_wrapper(It const& it) noexcept(tc::nothrow_dereferenceable<It const&>)
					: m_value(*it)
				{}

				// This must return a non-const pointer, so that it can be moved from.
				TC_DEBUGINLINE constexpr T* operator->() noexcept { return std::addressof(m_value); }

			private:
				T m_value;
			};
		}
		using no_adl::value_wrapper;

		template<typename It>
		using reference = decltype(*std::declval<It&>()); // always use non-const lvalue

		namespace no_adl {
			template<typename It>
			struct value_type {
				using type = tc::make_range_value_type<reference<It>>;
			};
			template<typename It> requires requires { typename It::value_type; }
			struct value_type<It> {
				using type = typename It::value_type;
				static_assert(
					requires {
						requires std::same_as<type, tc::no_range_value_type>
							// Do not complain about value_type definition in Base which may not be a tc iterator.
							|| std::same_as<type, typename It::iterator_facade/*::Base*/::value_type> && std::same_as<type, tc::make_range_value_type<reference<It>>>;
					},
					"TODO: why do you want to do something other than disabling the value type?"
				);
			};
		}
		template<typename It>
		using value_type = typename no_adl::value_type<It>::type;

		namespace no_adl {
			template<typename It>
			struct difference_type {
				using type = std::ptrdiff_t;
			};
			template<typename It> requires requires { typename It::difference_type; }
			struct difference_type<It> {
				using type = typename It::difference_type;
			};
			template<typename It> requires requires(It const& it) { it.distance_to(it); } && (!requires { typename It::difference_type; })
			struct difference_type<It> {
				using type = decltype(std::declval<It const&>().distance_to(std::declval<It const&>()));
			};
		}
		template<typename It>
		using difference_type = typename no_adl::difference_type<std::remove_cvref_t<It>>::type;

		template<typename It>
		consteval auto compute_iterator_concept() TC_UNEVALUATED {
			if constexpr (tc::is_stashing_element<It>::value || !std::copyable<It>) {
				// Stashing iterators cannot be forward or higher: https://eel.is/c++draft/iterator.concept.forward#3
				// If it is copyable, we assume it is forward.
				return std::input_iterator_tag{};
			} else if constexpr (requires(It const& it) { it.to_address(); }) {
				return std::contiguous_iterator_tag{};
			} else if constexpr (requires(It& it, difference_type<It> n) { it.advance(n); }) {
				return std::random_access_iterator_tag{};
			} else if constexpr (requires(It& it) { it.advance(tc::constant<-1>{}); }) {
				return std::bidirectional_iterator_tag{};
			} else {
				return std::forward_iterator_tag{};
			}
		}
		template<typename It>
		using iterator_concept = decltype(compute_iterator_concept<It>());
	}

	namespace iterator_facade_adl {
		// This base class implements several iterator operators in terms of other operators.
		// It implements operators based on the interface implemented by the derived class, and then deduces an iterator tag based on those.
		// This allows you to make the iterator as powerful as possible without necessarily constraining it to the standard concepts.
		//
		// To model `std::input_iterator`, implement:
		// - move constructor/assignment
		// - `using difference_type = ...` (optional, defaults to `std::ptrdiff_t`)
		// - `reference operator*() const&`
		// - `void advance(tc::constant<1>) &`
		// - `bool operator==(Sentinel const&) const& noexcept`
		// To model `std::forward_iterator`, also implement:
		// - default constructor
		// - copy constructor/assignment
		// - `bool operator==(Derived const&) const& noexcept`
		// To model `std::bidirectional_iterator`, also implement:
		// - `void advance(tc::constant<-1>) &`
		//
		// To model `std::random_access_iterator`, implement:
		// - default constructor
		// - copy constructor/assignment
		// - `reference operator*() const&`
		// - `void advance(difference_type n) &`
		// - `difference_type distance_to(Derived const&) const& noexcept`
		// - `difference_type distance_to(Sentinel const&) const& noexcept`
		//
		// To model `std::contiguous_iterator`, implement:
		// - default constructor
		// - copy constructor/assignment
		// - `pointer to_address() const&`
		// - `void advance(difference_type n) &`
		// - `difference_type distance_to(Derived const&) const& noexcept`
		// - `difference_type distance_to(Sentinel const&) const& noexcept`
		//
		// In all cases, the `std::iter_value_t` is `tc::decay_t<reference>`. If that involves slicing, it is set to the marker type `tc::no_range_value_type` to indicate so.
		// If the value type would be an incomplete type (i.e. a forward declaration), the detection of slicing doesn't work (it causes a compiler error).
		// In that case, you have to manually disable the value type with a `using value_type = tc::no_range_value_type` alias.
		//
		// We provide an optional base class to allow adapting another iterator using inheritance:
		// If `Derived` inherits from an iterator which in turn inherits from another `iterator_facade`, the operators are ambiguous.
		template<typename Derived, typename Base = tc::empty_chain<Derived>>
		struct TC_EMPTY_BASES iterator_facade : Base {
		protected:
			template<typename... Args>
			explicit(0==sizeof...(Args)) constexpr iterator_facade(tc::aggregate_tag_t, Args&&... args) : Base(tc_move_if_owned(args)...) {}

		public:
			iterator_facade() = default;

			template<typename It = Derived>
			TC_DEBUGINLINE constexpr auto operator*() const& return_decltype_MAYTHROW(
				*tc::derived_cast<It>(*this).to_address()
			)

			template<typename It = Derived>
			TC_DEBUGINLINE constexpr auto operator->() const& noexcept(tc::nothrow_dereferenceable<It const&>) {
				auto& self = tc::derived_cast<It>(*this);

				using reference = tc::iterator_facade_detail::reference<It>;
				if constexpr (std::is_reference<reference>::value) {
					// There are no rvalue pointers; return a pointer even if operator* returns an rvalue reference.
					// std::addressof will not accept an rvalue reference argument
					return std::addressof(tc::as_lvalue(*self));
				} else {
					// If operator* returns a const or volatile object by value, it's not clear whether we should keep that qualifier
					static_assert(std::same_as<reference, std::remove_cv_t<reference>>, "Iterator dereferencing should not result in a const or volatile value type");

					// If operator* returns a value type (e.g. for transform_adaptor iterators) then operator-> returns a proxy instead of a pointer
					return iterator_facade_detail::value_wrapper<reference>(self);
				}
			}

			template<typename It = Derived> requires std::copy_constructible<It> && (!tc::is_stashing_element<It>::value) && requires(It& it, iterator_facade_detail::difference_type<It> n) { it.advance(n); }
			constexpr auto operator[](iterator_facade_detail::difference_type<It> const n) const& noexcept(std::is_nothrow_copy_constructible<It>::value && noexcept(*std::declval<It&&>(), std::declval<It&>().advance(0)))
				-> decltype(*std::declval<It&&>())
			{
				auto it = tc::derived_cast<It>(*this);
				it.advance(n);
				return *tc_move_always(it);
			}
			template<typename It = Derived> requires requires(It& it, iterator_facade_detail::difference_type<It> n) { it.advance(n); }
			constexpr auto operator[](iterator_facade_detail::difference_type<It> const n) && noexcept(noexcept(*std::declval<It&&>(), std::declval<It&>().advance(0)))
				-> decltype(*std::declval<It&&>())
			{
				auto& self = tc::derived_cast<It>(*this);
				self.advance(n);
				return *tc_move_always(self);
			}

			template<typename It = Derived>
			constexpr It& operator++() & noexcept(noexcept(std::declval<It&>().advance(tc::constant<1>{}))) {
				auto& self = tc::derived_cast<It>(*this);
				self.advance(tc::constant<1>{});
				return self;
			}
			template<typename It = Derived>
			constexpr It&& operator++() && noexcept(noexcept(std::declval<It&>().advance(tc::constant<1>{}))) {
				auto& self = tc::derived_cast<It>(*this);
				self.advance(tc::constant<1>{});
				return tc_move_always(self);
			}

			template<typename It = Derived>
			TC_DEBUGINLINE constexpr void operator++(int) & noexcept(tc::nothrow_incrementable<It&>) {
				++*this;
			}
			template<typename It = Derived> requires std::copy_constructible<It>
			constexpr It operator++(int) & noexcept(std::is_nothrow_copy_constructible<It>::value && tc::nothrow_incrementable<It&>) {
				auto result = tc::derived_cast<It>(*this);
				++*this;
				return result;
			}
			// no rvalue post-increment; it doesn't make sense

			template<typename It = Derived> requires requires(It& it) { it.advance(tc::constant<-1>{}); }
			constexpr It& operator--() & noexcept(noexcept(std::declval<It&>().advance(tc::constant<-1>{}))) {
				auto& self = tc::derived_cast<It>(*this);
				self.advance(tc::constant<-1>{});
				return self;
			}
			template<typename It = Derived> requires requires(It& it) { it.advance(tc::constant<-1>{}); }
			constexpr It&& operator--() && noexcept(noexcept(std::declval<It&>().advance(tc::constant<-1>{}))) {
				auto& self = tc::derived_cast<It>(*this);
				self.advance(tc::constant<-1>{});
				return tc_move_always(self);
			}

			template<typename It = Derived> requires requires(It& it) { it.advance(tc::constant<-1>{}); }
			constexpr It operator--(int) & noexcept(std::is_nothrow_copy_constructible<It>::value && noexcept(--std::declval<It&>())) {
				auto result = tc::derived_cast<It>(*this);
				--*this;
				return result;
			}
			// no rvalue post-decrement; it doesn't make sense

			template<typename It = Derived> requires requires(It& it, iterator_facade_detail::difference_type<It> n) { it.advance(n); }
			constexpr It& operator+=(iterator_facade_detail::difference_type<It> const n) & noexcept(noexcept(std::declval<It&>().advance(0))) {
				auto& self = tc::derived_cast<It>(*this);
				self.advance(n);
				return self;
			}
			template<typename It = Derived> requires requires(It& it, iterator_facade_detail::difference_type<It> n) { it.advance(n); }
			constexpr It& operator-=(iterator_facade_detail::difference_type<It> const n) & noexcept(noexcept(std::declval<It&>().advance(0))) {
				auto& self = tc::derived_cast<It>(*this);
				self.advance(-n);
				return self;
			}

			template<typename It TC_REQUIRES_CWG2369_WORKAROUND(std::same_as<std::remove_cvref_t<It>, Derived> && requires(std::remove_cvref_t<It>& it, iterator_facade_detail::difference_type<It> n) { it.advance(n); })
			friend constexpr Derived operator+(It&& it, iterator_facade_detail::difference_type<It> const n) noexcept(noexcept(std::remove_cvref_t<It>(tc_move_if_owned(it)), std::declval<std::remove_cvref_t<It>&>().advance(0))) {
				auto result = tc_move_if_owned(it);
				result.advance(n);
				return result;
			}
			template<typename It TC_REQUIRES_CWG2369_WORKAROUND(std::same_as<std::remove_cvref_t<It>, Derived> && requires(std::remove_cvref_t<It>& it, iterator_facade_detail::difference_type<It> n) { it.advance(n); })
			friend constexpr Derived operator+(iterator_facade_detail::difference_type<It> const n, It&& it) noexcept(noexcept(std::remove_cvref_t<It>(tc_move_if_owned(it)), std::declval<std::remove_cvref_t<It>&>().advance(0))) { auto result = tc_move_if_owned(it);
				result.advance(n);
				return result;
			}

			template<typename It TC_REQUIRES_CWG2369_WORKAROUND(std::same_as<std::remove_cvref_t<It>, Derived> && requires(std::remove_cvref_t<It>& it, iterator_facade_detail::difference_type<It> n) { it.advance(n); })
			friend constexpr Derived operator-(It&& it, iterator_facade_detail::difference_type<It> const n) noexcept(noexcept(std::remove_cvref_t<It>(tc_move_if_owned(it)), std::declval<std::remove_cvref_t<It>&>().advance(0))) {
				auto result = tc_move_if_owned(it);
				result.advance(-n);
				return result;
			}
			template<typename It TC_REQUIRES_CWG2369_WORKAROUND(std::same_as<std::remove_cvref_t<It>, Derived> && requires(It& it, iterator_facade_detail::difference_type<It> n) { it.advance(n); })
			friend constexpr Derived operator-(iterator_facade_detail::difference_type<It> const n, It&& it) noexcept(noexcept(std::remove_cvref_t<It>(tc_move_if_owned(it)), std::declval<std::remove_cvref_t<It>&>().advance(0))) {
				auto result = tc_move_if_owned(it);
				result.advance(-n);
				return result;
			}
		};

		template<tc::instance_or_derived<iterator_facade> It, tc::instance_or_derived<iterator_facade> Sentinel> requires requires(It const& it, Sentinel const& sentinel) { it.distance_to(sentinel); }
		TC_DEBUGINLINE constexpr iterator_facade_detail::difference_type<It> operator-(Sentinel const& sentinel, It const& it) return_MAYTHROW(
			it.distance_to(sentinel)
		)
		template<tc::instance_or_derived<iterator_facade> It, typename Sentinel> requires (!tc::instance_or_derived<Sentinel, iterator_facade>) && requires(It const& it, Sentinel const& sentinel) { it.distance_to(sentinel); }
		TC_DEBUGINLINE constexpr iterator_facade_detail::difference_type<It> operator-(Sentinel const& sentinel, It const& it) return_MAYTHROW(
			it.distance_to(sentinel)
		)
		template<tc::instance_or_derived<iterator_facade> It, typename Sentinel> requires (!tc::instance_or_derived<Sentinel, iterator_facade>) && requires(It const& it, Sentinel const& sentinel) { it.distance_to(sentinel); }
		TC_DEBUGINLINE constexpr iterator_facade_detail::difference_type<It> operator-(It const& it, Sentinel const& sentinel) return_MAYTHROW(
			-it.distance_to(sentinel)
		)

		template<tc::instance_or_derived<iterator_facade> It, typename Sentinel> requires requires(It const& it, Sentinel const& sentinel) { it.distance_to(sentinel); }
		TC_DEBUGINLINE constexpr bool operator==(It const& it, Sentinel const& sentinel) return_MAYTHROW(
			0 == it.distance_to(sentinel)
		)

		template<tc::instance_or_derived<iterator_facade> It> requires requires(It const& it) { it.distance_to(it); }
		TC_DEBUGINLINE constexpr std::weak_ordering operator<=>(It const& lhs, It const& rhs) return_MAYTHROW(
			0 <=> lhs.distance_to(rhs)
		)
	}
	using iterator_facade_adl::iterator_facade;
}

template<tc::instance_or_derived<tc::iterator_facade> It>
struct std::iterator_traits<It> {
	using iterator_concept = tc::iterator_facade_detail::iterator_concept<It>;
	// This is a lie: The C++17 iterator concept requirements are more strict than the C++20 ones.
	// We must not claim to model them if e.g. the reference is not actually a reference.
	// However, if we don't, then they don't work with any C++17 code, but if we lie, it works with most.
	using iterator_category = iterator_concept;

	using value_type = tc::iterator_facade_detail::value_type<It>;
	using reference = tc::iterator_facade_detail::reference<It>;
	using pointer = std::conditional_t<
		std::is_reference<reference>::value, std::remove_reference_t<reference>*, tc::iterator_facade_detail::value_wrapper<reference>
	>;

	using difference_type = tc::iterator_facade_detail::difference_type<It>;
};

template<tc::instance_or_derived<tc::iterator_facade> It> requires requires(It const& it) { it.to_address(); }
struct std::pointer_traits<It> {
	using pointer = It;

	// Note that it is *not* the value_type! We want to preserve a const, while the value type strips it.
	using element_type = std::remove_reference_t<tc::iterator_facade_detail::reference<It>>;

	using difference_type = tc::iterator_facade_detail::difference_type<It>;

	// Note that we cannot provide rebind or pointer_to, but don't need that for our use cases either.

	TC_DEBUGINLINE static constexpr element_type* to_address(It const& it) return_MAYTHROW(it.to_address())
};
