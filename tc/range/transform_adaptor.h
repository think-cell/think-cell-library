// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../base/move.h"

#include "range_adaptor.h"
#include "subrange.h"
#include "meta.h"
#include "../algorithm/element.h"

#include "transform.h"

namespace tc {
	namespace transform_detail {
		namespace no_adl {
			template<typename Func, typename Sink>
			struct transform_sink /*final*/ {
				static_assert(tc::decayed<Sink>);
				using guaranteed_break_or_continue = guaranteed_break_or_continue_t<Sink>;
				Func const& m_func;
				TC_NO_UNIQUE_ADDRESS Sink m_sink;

				template<typename T>
				TC_DEBUGINLINE constexpr auto operator()(T&& t) const& return_decltype_MAYTHROW(
					tc_invoke(m_sink, tc_invoke(m_func, tc_move_if_owned(t)))
				)
			};
		}
		using no_adl::transform_sink;

		TC_DEFINE_ENUM(transform_power, transform_,
			(generator)
			(index_range)
			(borrowed_range)
		)

		template<typename Func, typename Rng>
		consteval auto compute_transform_power() noexcept {
			if constexpr (!requires {
				tc_invoke(std::declval<Func const&>(), std::declval<std::iter_reference_t<tc::iterator_t<Rng>>>());
			}) {
				return transform_generator;
			} else if constexpr (tc::empty_type<Func> && tc::borrowed_range<Rng>) {
				// We only use `tc::transform_iterator` when the function is empty; otherwise, it's better to store an index.
				return transform_borrowed_range;
			} else {
				return transform_index_range;
			}
		}

		template<typename Func, typename It>
		consteval auto transform_is_stashing() noexcept {
			if constexpr (!tc::is_stashing_element<It>::value) {
				return false; // base rng isn't stashing
			} else {
				// We assume we're stashing if the invoke result changes based on the value category of the iterator.
				// This breaks in two cases:
				// 1. The function unconditionally turns rvalues into lvalues or lvalues into rvalues; we incorrectly assume it's not stashing.
				// 2. The function can only be called with one value category; this is a hard error.
				return !std::same_as<
					tc::invoke_result_t<Func const&, decltype(*std::declval<It&>())>,
					tc::invoke_result_t<Func const&, decltype(*std::declval<It&&>())>
				>;
			}
		}
	}

	namespace transform_adaptor_adl {
		template<typename Func, typename Rng, transform_detail::transform_power = transform_detail::compute_transform_power<Func, Rng>()>
		struct transform_adaptor;

		template<typename Func, typename Rng>
		struct [[nodiscard]] transform_adaptor<Func, Rng, transform_detail::transform_generator> : tc::generator_range_adaptor<Rng> {
		protected:
			static_assert(tc::decayed<Func>);
			TC_NO_UNIQUE_ADDRESS Func m_func;

		public:
			constexpr transform_adaptor() = default;
			template< typename RngOther, typename FuncOther >
			TC_DEBUGINLINE constexpr transform_adaptor( RngOther&& rng, FuncOther&& func ) noexcept
				: transform_adaptor::generator_range_adaptor(aggregate_tag, tc_move_if_owned(rng))
				, m_func(tc_move_if_owned(func))
			{}

			TC_DEBUGINLINE constexpr auto size() const& return_specifier_MAYTHROW(
				requires tc::has_size<Rng>,
				tc::compute_range_adaptor_size<std::identity{}>(this->base_range())
			)

			template<typename Sink>
			TC_DEBUGINLINE constexpr auto adapted_sink(Sink&& sink, bool /*bReverse*/) const& noexcept {
				return transform_detail::transform_sink<Func, tc::decay_t<Sink>>{m_func, tc_move_if_owned(sink)};
			}

			template<typename Self, std::enable_if_t<tc::reference_derived_from<Self, transform_adaptor>>* = nullptr> // use terse syntax when Xcode supports https://cplusplus.github.io/CWG/issues/2369.html
			friend auto range_output_t_impl(Self&&) TC_UNEVALUATED -> boost::mp11::mp_unique<tc::mp_transform<boost::mp11::mp_bind_front<tc::transform_output_t, Func>::template fn, tc::range_output_t<decltype(std::declval<Self>().base_range())>>> {}

			template<tc::reference_derived_from<transform_adaptor> Self, auto n>
				requires tc::tuple_range<Rng>
					&& requires(Self&& self) {
						// The function must be callable with all output values of the base range.
						range_output_t_impl(tc_unwrap_temporary(tc_move_if_owned(self)));
					}
			friend constexpr decltype(auto) at_impl(std::type_identity<tc::return_reference>, Self&& self, tc::constant<n>) noexcept {
				return tc_invoke(
					tc::as_const(tc_const_forward(tc_unwrap_temporary(self)).m_func),
					tc::at(tc_rewrap_temporary(Self, tc_unwrap_temporary(tc_move_if_owned(self)).base_range()), tc::constant<n>())
				);
			}
		};
	}
	using transform_adaptor_adl::transform_adaptor;
}

template <typename Func, typename Rng>
struct tc_transform_index_range_adaptor_params final : tc_index_range_adaptor_params<
	/*Derived*/tc::transform_adaptor<Func, Rng, tc::transform_detail::transform_index_range>,
	Rng,
	/*Flags*/tc::index_range_adaptor_flags::inherit_begin_end | tc::index_range_adaptor_flags::inherit_traversal
> {
	using Base = tc::transform_adaptor<Func, Rng, tc::transform_detail::transform_generator>;
};

namespace tc::transform_adaptor_adl {
	template<typename Func, typename Rng>
	struct [[nodiscard]] transform_adaptor<Func, Rng, transform_detail::transform_index_range>
		: tc::no_adl::index_range_adaptor<
			tc_transform_index_range_adaptor_params<Func, Rng>
		>
	{
	private:
		using base_ = typename transform_adaptor::index_range_adaptor;
		TC_DEFINE_THIS_TYPE;
	public:
		using typename base_::tc_index;

		static consteval bool c_bHasStashingIndex() noexcept {
			return transform_detail::transform_is_stashing<Func, tc::iterator_t<Rng>>();
		}
		static consteval bool c_bHasStashingIndexUntransform() noexcept {
			return tc::has_stashing_index<std::remove_reference_t<Rng>>::value;
		}

		friend TC_CONSTEVAL auto prefers_for_each_impl(transform_adaptor const&) noexcept {
			return tc::constant<tc::prefers_for_each<std::remove_reference_t<Rng>>>{};
		}

		using base_::base_;

		TC_STATIC_FINAL_MOD_FORWARD(
			TC_FWD(template<typename Self, typename Index> constexpr),
			dereference_index
		)(TC_EXPLICIT_THIS Self&& self, Index&& idx) return_decltype_allow_xvalue_slow_MAYTHROW(
			tc_invoke(
				// "always" call operator() const, which is assumed to be thread-safe
				tc::as_const(tc_move_if_owned(self).m_func),
				tc::dereference_index(tc_move_if_owned(self).base_range(), tc_move_if_owned(idx))
			)
		)

		TC_DEBUGINLINE static constexpr decltype(auto) border_base_index(auto&& idx) noexcept {
			return tc_move_if_owned(idx);
		}

		TC_DEBUGINLINE static constexpr decltype(auto) element_base_index(auto&& idx) noexcept {
			return tc_move_if_owned(idx);
		}

		TC_DEBUGINLINE constexpr decltype(auto) dereference_untransform(auto&& idx) const& MAYTHROW {
			return tc::dereference_index(this->base_range(), tc_move_if_owned(idx));
		}
	};

	// Note that transform_iterator itself does not assume that the function is empty; we need it with a non-empty function for NSArray.
	template<typename Func, typename It>
	struct transform_iterator : tc::iterator_facade<transform_iterator<Func, It>> {
	private:
		It m_it;
		TC_NO_UNIQUE_ADDRESS Func m_func;

	public:
		using difference_type = std::iter_difference_t<It>;
		static consteval bool c_bHasStashingElement() {
			return transform_detail::transform_is_stashing<Func, It>();
		}

		constexpr transform_iterator() = default;
		TC_DEBUGINLINE constexpr explicit transform_iterator(It it) noexcept(std::is_nothrow_move_constructible<It>::value)
		: m_it(tc_move(it)) {}
		TC_DEBUGINLINE constexpr explicit transform_iterator(It it, Func func) noexcept(std::is_nothrow_move_constructible<It>::value && std::is_nothrow_move_constructible<Func>::value)
		: m_it(tc_move(it)), m_func(tc_move(func)) {}

		constexpr auto operator*() const& return_decltype_allow_xvalue_slow_MAYTHROW(
			tc_invoke(m_func, *m_it)
		)
		constexpr auto operator*() && return_decltype_allow_xvalue_slow_MAYTHROW(
			tc_invoke(tc_move(m_func), *TC_IF_MSVC_WORKAROUND_ELSE(std::forward<It>, tc_move)(m_it))
		)
		constexpr auto operator*() const&& return_decltype_allow_xvalue_slow_MAYTHROW(
			tc_invoke(tc_move_always_even_const(m_func), *tc_move_always_even_const(m_it))
		)

		TC_DEBUGINLINE constexpr void advance(tc::constant<1>) & return_void_MAYTHROW(
			++m_it
		)
		TC_DEBUGINLINE constexpr void advance(tc::constant<-1>) & return_void_specifier_MAYTHROW(
			requires requires (It& it) { --it; },
			--m_it
		)
		TC_DEBUGINLINE constexpr void advance(std::iter_difference_t<It> n) & return_void_specifier_MAYTHROW(
			requires requires(It& it) { it += n; },
			m_it += n
		)

		TC_DEBUGINLINE constexpr std::iter_difference_t<It> distance_to(transform_iterator const& other) const& return_specifier_MAYTHROW(
			requires requires(It const& it) { it - it; },
			other.m_it - m_it
		)
		template<typename Sentinel> requires (!std::same_as<Sentinel, transform_iterator>) && std::sized_sentinel_for<Sentinel, It>
		TC_DEBUGINLINE constexpr std::iter_difference_t<It> distance_to(Sentinel const& other) const& return_MAYTHROW(
			other - m_it
		)

		TC_DEBUGINLINE TC_IF_MSVC_WORKAROUND(friend) constexpr bool operator==(TC_IF_MSVC_WORKAROUND(transform_iterator const& self,) transform_iterator const& other) TC_IF_MSVC_WORKAROUND_ELSE(,const&) noexcept {
			return TC_IF_MSVC_WORKAROUND(self.)m_it == other.m_it;
		}
		template<typename Sentinel> requires (!std::same_as<Sentinel, transform_iterator>) && std::sentinel_for<Sentinel, It>
		TC_DEBUGINLINE TC_IF_MSVC_WORKAROUND(friend) constexpr bool operator==(TC_IF_MSVC_WORKAROUND(transform_iterator const& self,) Sentinel const& s) TC_IF_MSVC_WORKAROUND_ELSE(, const&) noexcept {
			return TC_IF_MSVC_WORKAROUND(self.)m_it == s;
		}

		TC_DEBUGINLINE constexpr explicit operator bool() const& noexcept(noexcept(tc::make<bool>(std::declval<It>()))) requires requires(It it) { tc::make<bool>(m_it); } { return tc::make<bool>(m_it); }

		TC_DEBUGINLINE constexpr auto const& element_base() const& noexcept { return m_it; }
		TC_DEBUGINLINE constexpr auto&& element_base() && noexcept { return tc_move(m_it); }

		TC_DEBUGINLINE constexpr auto const& border_base() const& noexcept { return m_it; }
		TC_DEBUGINLINE constexpr auto&& border_base() && noexcept { return tc_move(m_it); }
	};
}

template <typename Func, typename Rng_>
struct tc_transform_dense_map_view_adaptor_params final {
	using Rng = Rng_;
	using Derived = tc::transform_adaptor<Func, Rng, tc::transform_detail::transform_borrowed_range>;
};

namespace tc {
	namespace transform_adaptor_adl {
		template<typename Func, typename Rng>
		struct [[nodiscard]] transform_adaptor<Func, Rng, transform_detail::transform_borrowed_range>
			: tc::transform_adaptor<Func, Rng, transform_detail::transform_generator>
			, tc::no_adl::dense_map_view_adaptor<tc_transform_dense_map_view_adaptor_params<Func, Rng>>
		{
			static_assert(std::same_as<std::iter_reference_t<tc::iterator_t<Rng>>, std::iter_reference_t<tc::iterator_t<Rng const>>>, "borrowed range with deep const?!");

			using transform_adaptor<Func, Rng, transform_detail::transform_generator>::transform_adaptor;

			friend TC_CONSTEVAL auto prefers_for_each_impl(transform_adaptor const&) noexcept {
				return tc::constant<tc::prefers_for_each<std::remove_reference_t<Rng>>>{};
			}

			TC_DEBUGINLINE constexpr auto begin() const& return_ctor_MAYTHROW(
				TC_FWD(transform_iterator<Func, tc::iterator_t<Rng>>), (tc::begin(this->base_range()))
			)

			template<TC_ENABLE_SFINAE> requires (!tc::common_range<Rng>)
			TC_DEBUGINLINE constexpr auto end() const& return_decltype_MAYTHROW(
				tc::end(this->base_range())
			)
			template<TC_ENABLE_SFINAE> requires tc::common_range<Rng>
			TC_DEBUGINLINE constexpr auto end() const& return_ctor_MAYTHROW(
				TC_FWD(transform_iterator<Func, tc::iterator_t<Rng>>), (tc::end(this->base_range()))
			)

			static consteval bool c_bHasStashingIndexUntransform() noexcept {
				return tc::has_stashing_index<std::remove_reference_t<Rng>>::value;
			}
			TC_DEBUGINLINE constexpr auto dereference_untransform(transform_iterator<Func, tc::iterator_t<Rng>> const& idx) const& return_decltype_allow_xvalue_MAYTHROW(
				*idx.element_base()
			)
		};
	}
	using transform_adaptor_adl::transform_iterator;

	template<typename Func, typename Rng, transform_detail::transform_power Power>
	constexpr auto enable_empty_msvc_workaround<tc::transform_adaptor<Func, Rng, Power>> = tc::empty_type<Func> && tc::empty_type<tc::reference_or_value<Rng>>;

	template<typename Func, typename Rng>
	constexpr auto enable_stable_index_on_move<tc::transform_adaptor<Func, Rng, transform_detail::transform_index_range>> = tc::stable_index_on_move<Rng>;
	template<typename Func, typename Rng>
	constexpr auto enable_borrowed_range<tc::transform_adaptor<Func, Rng, transform_detail::transform_borrowed_range>> = true;

	template<typename Rng, typename Func>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto transform(Rng&& rng, Func&& func)
		return_ctor_noexcept(TC_FWD(transform_adaptor<tc::decay_t<Func>, Rng >), (tc_move_if_owned(rng), tc_move_if_owned(func)))

	// A range like `tc::concat` produces different types for generators, but only the common reference when used as an iterator.
	// Use `tc::transform_generator_only` if the transformation function does not work with the common reference.
	template<typename Rng, typename Func>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto transform_generator_only(Rng&& rng, Func&& func)
		return_ctor_noexcept(TC_FWD(transform_adaptor<tc::decay_t<Func>, Rng, transform_detail::transform_generator >), (tc_move_if_owned(rng), tc_move_if_owned(func)))

	[[nodiscard]] TC_DEBUGINLINE constexpr auto zip_with_transform(auto&& rng, auto&& func) noexcept {
		return tc::transform(tc_move_if_owned(rng), [func=tc::decay_copy(tc_move_if_owned(func))](auto&& t) noexcept {
			return tc::tuple<tc::store_temporary_t<decltype(t)>, decltype(tc_invoke(func, tc_const_forward(t)))>{tc_move_if_owned(t), tc_invoke(func, tc_const_forward(t))};
		});
	}
}

