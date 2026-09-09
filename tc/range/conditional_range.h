// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../base/type_list.h"
#include "../base/invoke_with_constant.h"

#include "../algorithm/size.h"
#include "../variant.h"
#include "../interval.h"

#include "range_adaptor.h"
#include "index_range.h"
#include "meta.h"
#include "subrange.h"

#include <boost/preprocessor/punctuation/comma_if.hpp>

namespace tc {
	namespace no_adl {
		template <typename Sink>
		struct select_range_visitor { // MSVC workaround: not a lambda for shorter symbol names
			TC_NO_UNIQUE_ADDRESS Sink m_sink;

			template<typename Rng>
			constexpr auto operator()(Rng&& rng) const& return_MAYTHROW(
				tc::for_each(*tc_move_if_owned(rng), m_sink)
			)
		};

		struct fn_select_range_begin {
			TC_DEBUGINLINE constexpr auto operator()(auto& refrng) const& return_MAYTHROW( tc::begin(*refrng) )
		};

		struct fn_select_range_end {
			TC_DEBUGINLINE constexpr auto operator()(auto& refrng) const& return_MAYTHROW( tc::end(*refrng) )
		};
	}

	namespace select_range_detail {
		inline constexpr auto fn_baserng_empty = [](auto const& baserng) noexcept {
			return tc::empty(*baserng);
		};
	}

	namespace select_range_adaptor_adl {
		template <bool HasIterator, typename... Rng>
		struct select_range_adaptor;

		template <typename... Rng>
		struct select_range_adaptor<false, Rng...> /* TODO : tc::enable_structured_bindings */ {
			static_assert( (!std::is_rvalue_reference<Rng>::value && ...) );
			friend select_range_adaptor<true, Rng...>;

		private:
			std::variant<tc::reference_or_value<Rng, /*bBestAccess*/true>...> m_ubaserng;

		public:
			template<typename... FuncRng>
			constexpr select_range_adaptor(aggregate_tag_t, int n, FuncRng&&... funcrng) MAYTHROW
				: m_ubaserng(tc::invoke_with_constant<std::index_sequence_for<FuncRng...>>(
					[&](auto const nconstIndex) MAYTHROW {
						STATICASSERTEQUAL(sizeof...(Rng), sizeof...(FuncRng));
						return decltype(m_ubaserng)(
							std::in_place_index<nconstIndex()>, tc::aggregate_tag, tc::select_nth<nconstIndex()>(tc_move_if_owned(funcrng)...)()
						);
					},
					n
				))
			{}

		private:
			TC_CLANG_WORKAROUND_CONSTEVAL static auto same_constexpr_size() noexcept requires (... && tc::has_constexpr_size<Rng>){
#if 0
				// Ideally, but doesn't compile under MSVC - bogus read of uninitialized symbol in constexpr context.
				return tc::all_same_element<tc::return_value_or_none>(tc::make_tuple(tc::constexpr_size<Rng>()...));
#endif

				std::optional<std::size_t> result;
				auto const all_same = ((result ? *result == tc::constexpr_size<Rng>() : (result = tc::constexpr_size<Rng>(), true)) && ...);
				return all_same ? result : std::nullopt;
			}

			constexpr auto runtime_size() const& return_specifier_MAYTHROW(
				requires (... && tc::has_size<Rng>),
				tc::fn_visit(tc::projected(tc::fn_size_raw(), fn_indirection()))(m_ubaserng)
			)
		public:
			constexpr auto size() const& noexcept(noexcept(runtime_size())) requires (... && tc::has_size<Rng>) {
				if constexpr (( ... && tc::has_constexpr_size<Rng>)) {
					static auto constexpr same_size = same_constexpr_size();
					if constexpr (same_size) {
						return tc::least_uint_constant<*same_size>{};
					} else {
						return runtime_size();
					}
				} else {
					return runtime_size();
				}
			}

			constexpr bool empty() const& noexcept {
				return tc::fn_visit(select_range_detail::fn_baserng_empty)(m_ubaserng);
			}

			template<typename Self, std::enable_if_t<tc::reference_derived_from<Self, select_range_adaptor>>* = nullptr> // use terse syntax when Xcode supports https://cplusplus.github.io/CWG/issues/2369.html
			friend auto range_output_t_impl(Self&&) TC_UNEVALUATED -> boost::mp11::mp_unique<boost::mp11::mp_append<
				tc::range_output_t<decltype(*std::declval<tc::apply_cvref_t<tc::reference_or_value<Rng, /*bBestAccess*/true>, Self>>())>...
			>> {}

			template<typename Self, typename Sink> requires tc::reference_derived_from<Self, select_range_adaptor>
			friend constexpr auto for_each_impl(Self&& self, Sink&& sink) return_MAYTHROW(
				tc::fn_visit(no_adl::select_range_visitor<tc::decay_t<Sink>>{tc_move_if_owned(sink)})(tc_move_if_owned_msvc_workaround(Self&&, self).m_ubaserng)
			)

			template<typename Self, typename Sink> requires tc::reference_derived_from<Self, select_range_adaptor>
			friend constexpr auto for_each_reverse_impl(Self&& self, Sink&& sink) MAYTHROW {
				return tc::fn_visit([&](auto&& rng) MAYTHROW {
					return tc::for_each(tc::reverse(*tc_move_if_owned(rng)), sink);
				})(tc_move_if_owned_msvc_workaround(Self&&, self).m_ubaserng);
			}
		};

		template <typename ... Rng>
		using select_range_adaptor_index = boost::mp11::mp_apply<std::variant, boost::mp11::mp_unique<boost::mp11::mp_list<tc::index_t<Rng>...>>>;
	}

	namespace select_range_detail {
		template<typename BaseRng>
		TC_DEBUGINLINE constexpr decltype(auto) active_idx(auto&& idx) return_MAYTHROW(
			tc::get<tc::index_t<decltype(std::declval<BaseRng>().best_access())>>(tc_move_if_owned(idx))
		)
	}

	namespace select_range_no_adl {
		// MSVC workaround: not a lambda for shorter symbol names
		template<typename Index>
		struct fn_begin_index {
			constexpr Index operator()(auto&& baserng) const& return_MAYTHROW(
				tc::begin_index(baserng.best_access())
			)
		};

		template<typename Index>
		struct fn_end_index {
			constexpr Index operator()(auto&& baserng) const& return_MAYTHROW(
				tc::end_index(baserng.best_access())
			)
		};

		template<typename Index>
		struct fn_at_end_index {
			Index const& idx;
			constexpr bool operator()(auto&& baserng) const& return_MAYTHROW(
				tc::at_end_index(*baserng, select_range_detail::active_idx<decltype(baserng)>(idx))
			)
		};

		template<typename Index>
		struct fn_dereference_index {
			Index&& idx;
			constexpr decltype(auto) operator()(auto&& baserng) const& return_MAYTHROW(
				tc::dereference_index(
					*tc_move_if_owned(baserng),
					select_range_detail::active_idx<decltype(baserng)>(tc_move_if_owned(idx))
				)
			)
		};

		template<typename Index>
		struct fn_increment_index {
			Index& idx;
			constexpr void operator()(auto&& baserng) const& return_void_MAYTHROW(
				tc::increment_index(*baserng, select_range_detail::active_idx<decltype(baserng)>(idx))
			)
		};

		template<typename Index>
		struct fn_decrement_index {
			Index& idx;
			constexpr void operator()(auto&& baserng) const& return_void_MAYTHROW(
				tc::decrement_index(*baserng, select_range_detail::active_idx<decltype(baserng)>(idx))
			)
		};

		template<typename Index, typename TDistance>
		struct fn_advance_index {
			Index& idx;
			TDistance d;
			constexpr void operator()(auto&& baserng) const& return_void_MAYTHROW(
				tc::advance_index(*baserng, select_range_detail::active_idx<decltype(baserng)>(idx), d)
			)
		};

		template<typename Index>
		struct fn_distance_to_index {
			Index const& idxLhs;
			Index const& idxRhs;
			constexpr auto operator()(auto&& baserng) const& return_MAYTHROW(
				tc::distance_to_index(*baserng, select_range_detail::active_idx<decltype(baserng)>(idxLhs), select_range_detail::active_idx<decltype(baserng)>(idxRhs))
			)
		};

		template<typename Index>
		struct fn_middle_point {
			Index& idxBegin;
			Index const& idxEnd;
			constexpr auto operator()(auto&& baserng) const& return_void_MAYTHROW(
				tc::middle_point(*baserng, select_range_detail::active_idx<decltype(baserng)>(idxBegin), select_range_detail::active_idx<decltype(baserng)>(idxEnd))
			)
		};
	}

	namespace select_range_adaptor_adl {
		template <typename... Rng>
		struct select_range_adaptor<true, Rng...>
			: select_range_adaptor<false, Rng...>
			, tc::range_iterator_from_index< select_range_adaptor<true, Rng...>, select_range_adaptor_index<Rng...>>
		{
		private:
			TC_DEFINE_THIS_TYPE;

		public:
			using typename this_type::range_iterator_from_index::tc_index;
			static consteval bool c_bHasStashingIndex() noexcept {
				return (... || tc::has_stashing_index<std::remove_reference_t<Rng>>::value);
			}
			friend auto prefers_for_each_impl(select_range_adaptor const&) TC_UNEVALUATED -> tc::constant<true>;

			using select_range_adaptor<false, Rng...>::select_range_adaptor;

		private:
			TC_STATIC_FINAL_MOD(constexpr, begin_index)() const& return_MAYTHROW(
				tc::fn_visit(select_range_no_adl::fn_begin_index<tc_index>{})(this->m_ubaserng)
			)

			TC_STATIC_FINAL_MOD(constexpr, end_index)() const& return_specifier_MAYTHROW(
				requires (... && tc::has_end_index<Rng>),
				tc::fn_visit(select_range_no_adl::fn_end_index<tc_index>{})(this->m_ubaserng)
			)

			TC_STATIC_FINAL_MOD(constexpr, at_end_index)(tc_index const& idx) const& return_MAYTHROW(
				tc::fn_visit(select_range_no_adl::fn_at_end_index{idx})(this->m_ubaserng)
			)

			TC_STATIC_FINAL_MOD_FORWARD(constexpr, dereference_index)(TC_EXPLICIT_THIS auto&& self, auto&& idx) return_specifier_MAYTHROW(
				-> decltype(auto),
				tc::fn_visit(select_range_no_adl::fn_dereference_index<decltype(idx)>{tc_move_if_owned(idx)})(tc_move_if_owned(self).m_ubaserng)
			)

			TC_STATIC_FINAL_MOD(constexpr, increment_index)(tc_index& idx) const& return_void_MAYTHROW(
				tc::fn_visit(select_range_no_adl::fn_increment_index{idx})(this->m_ubaserng)
			)

			TC_STATIC_FINAL_MOD(constexpr, decrement_index)(tc_index& idx) const& return_void_specifier_MAYTHROW(
				requires (... && tc::has_decrement_index<Rng>),
				tc::fn_visit(select_range_no_adl::fn_decrement_index{idx})(this->m_ubaserng)
			)

			TC_STATIC_FINAL_MOD(constexpr, advance_index)(tc_index& idx, tc::common_type_t<tc::distance_to_index_t<Rng>...> d) const& return_void_specifier_MAYTHROW(
				requires (... && tc::has_advance_index<Rng>),
				tc::fn_visit(select_range_no_adl::fn_advance_index{idx, tc_move(d)})(this->m_ubaserng)
			)

			TC_STATIC_FINAL_MOD(constexpr, distance_to_index)(tc_index const& idxLhs, tc_index const& idxRhs) const& return_specifier_MAYTHROW(
				requires (... && tc::has_distance_to_index<Rng>),
				tc::fn_visit(select_range_no_adl::fn_distance_to_index{idxLhs, idxRhs})(this->m_ubaserng)
			)

			TC_STATIC_FINAL_MOD(constexpr, middle_point)(tc_index& idxBegin, tc_index const& idxEnd) const& return_void_specifier_MAYTHROW(
				requires (... && tc::has_middle_point<Rng>),
				tc::fn_visit(select_range_no_adl::fn_middle_point{idxBegin, idxEnd})(this->m_ubaserng)
			)
		};

		// While we normally try to use `tc::slice_t` in the case of all ranges having the same iterator type,
		// we can't do that if we have rvalues that we need to aggregate.
		template <typename... Rng>
			requires (1 == boost::mp11::mp_size<boost::mp11::mp_unique<boost::mp11::mp_list<tc::iterator_t<Rng>...>>>::value)
		struct select_range_adaptor<true, Rng...>
			: select_range_adaptor<false, Rng...>
		{
		public:
			static consteval bool c_bHasStashingIndex() noexcept {
				return (... || tc::has_stashing_index<std::remove_reference_t<Rng>>::value);
			}

			using select_range_adaptor<false, Rng...>::select_range_adaptor;

			auto begin() & return_MAYTHROW(
				tc::fn_visit(no_adl::fn_select_range_begin{})(this->m_ubaserng)
			)
			auto begin() const& return_MAYTHROW(
				tc::fn_visit(no_adl::fn_select_range_begin{})(this->m_ubaserng)
			)

			auto end() & return_MAYTHROW(
				tc::fn_visit(no_adl::fn_select_range_end{})(this->m_ubaserng)
			)
			auto end() const& return_MAYTHROW(
				tc::fn_visit(no_adl::fn_select_range_end{})(this->m_ubaserng)
			)
		};
	}
	template <typename ... Rng>
	using select_range_adaptor = select_range_adaptor_adl::select_range_adaptor<tc::ranges_with_common_reference<Rng...>, Rng...>;

	template<typename... FuncRng> requires requires { typename tc::common_reference_t<decltype(std::declval<FuncRng>()())...>; }
	constexpr auto select_range(int n, FuncRng&&... funcrng) MAYTHROW -> tc::common_reference_t<decltype(std::declval<FuncRng>()())...> {
		static_assert(
			std::same_as<
				decltype(std::declval<
					int (&())[3]
				>()()),
				int (&)[3]
			>
		);

		return tc::invoke_with_constant<std::index_sequence_for<FuncRng...>>(
			[&](auto const nconstIndex) MAYTHROW -> tc::common_reference_t<decltype(std::declval<FuncRng>()())...> {
				return tc::select_nth<nconstIndex()>(tc_move_if_owned(funcrng)...)();
			},
			n
		);
	}
	template<typename... FuncRng>
	constexpr auto select_range(int n, FuncRng&&... funcrng) return_ctor_MAYTHROW(
		select_range_adaptor<tc::remove_rvalue_reference_t<decltype(std::declval<FuncRng>()())>...>,
		(aggregate_tag, n, tc_move_if_owned(funcrng)...)
	)

	template<typename... Rng>
	auto constexpr enable_stable_index_on_move<select_range_adaptor<Rng...>>
		= (... && tc::enable_stable_index_on_move<Rng>);

	template<typename FuncRngTrue, typename FuncRngFalse>
	constexpr auto conditional_range(tc::bool_context b, FuncRngTrue&& funcrngTrue, FuncRngFalse&& funcrngFalse) return_decltype_allow_xvalue_MAYTHROW(
		tc::select_range(b ? 0 : 1, tc_move_if_owned(funcrngTrue), tc_move_if_owned(funcrngFalse))
	)
	template<typename FuncRngTrue, typename FuncRngFalse>
	constexpr auto conditional_range(tc::constant<true>, FuncRngTrue funcrngTrue, FuncRngFalse&& /*funcrngFalse*/) return_decltype_allow_xvalue_MAYTHROW(
		funcrngTrue()
	)

	template<typename FuncRngTrue, typename FuncRngFalse>
	constexpr auto conditional_range(tc::constant<false>, FuncRngTrue&& /*funcrngTrue*/, FuncRngFalse funcrngFalse) return_decltype_allow_xvalue_MAYTHROW(
		funcrngFalse()
	)

	template<typename Bool, typename FuncRngTrue>
	constexpr auto conditional_range(Bool&& b, FuncRngTrue&& funcrngTrue) return_decltype_allow_xvalue_MAYTHROW(
		tc::conditional_range(tc_move_if_owned(b), tc_move_if_owned(funcrngTrue), tc::fn_make<tc::empty_range>())
	)
}

#include <boost/vmd/assert.hpp>

#define tc_conditional_range(b, rng0, /*optional rng1*/...) \
	tc::conditional_range(b, \
		tc_lazy(rng0) \
		__VA_OPT__(, tc_lazy(/*rng1*/__VA_ARGS__)) \
	)

namespace tc {
	template<typename Bool, typename Rng, typename Fn>
	constexpr decltype(auto) transform_range_if(Bool&& b, Rng&& rng, Fn fn) noexcept {
		return tc::conditional_range(tc_move_if_owned(b),
			/*funcrngTrue*/[&]() noexcept -> decltype(auto) { return fn(tc_move_if_owned(rng)); },
			/*funcrngFalse*/[&]() noexcept -> decltype(auto) { return tc_move_if_owned(rng); }
		);
	}

#if defined(__clang__) || defined(_MSC_VER) // gcc internal compiler error
	namespace switch_range_detail {
		template<typename Enum, typename FuncRng, std::size_t... I>
		constexpr auto switch_range_impl(Enum const& e, FuncRng&& funcRng, std::index_sequence<I...>) noexcept {
			return tc::select_range(
				tc::make<int>(tc::all_values<Enum>::index_of(e)),
				(I, [&]() noexcept -> decltype(auto) {
					return funcRng(tc::constant<tc_at_nodebug(tc::all_values<Enum>(), I)>());
				})...
			);
		}
	}

	template<typename Enum, typename... FuncRng>
	constexpr auto switch_range(Enum const& e, FuncRng&&... funcrng) noexcept {
		static_assert(requires { tc::all_values<Enum>(); });
		return switch_range_detail::switch_range_impl(
			e, tc::make_overload(tc_move_if_owned(funcrng)...),
			std::make_index_sequence<tc::constexpr_size<tc::all_values<Enum>>()>()
		);
	}
#endif

	namespace switch_n_range_detail {
		template<typename Int, typename FuncRng, Int... I>
		constexpr auto switch_n_range_impl(Int n, FuncRng&& funcrng, std::integer_sequence<Int, I...>) MAYTHROW {
			static_assert((... && tc::in_range<int>(I)));
			return tc::select_range(
				static_cast<int>(n),
				tc_lazy(tc_move_if_owned(funcrng)(tc::constant<I>()))...
			);
		}
	}

	template<typename Int, Int N>
	constexpr auto switch_n_range(std::integral_constant<Int, N>, Int n, auto&&... funcrng) MAYTHROW {
		return switch_n_range_detail::switch_n_range_impl(
			n,
			tc::make_overload(tc_move_if_owned(funcrng)...),
			std::make_integer_sequence<Int, N>()
		);
	}

	constexpr auto visit_range(auto&& v, auto&&... funcrng) MAYTHROW {
		return tc::switch_n_range(
			std::variant_size<std::remove_reference_t<decltype(v)>>(),
			v.index(),
			[&](auto const constn) noexcept -> decltype(auto) {
				return tc::make_overload(tc_move_if_owned(funcrng)...)(tc::get<constn>(tc_move_if_owned(v)));
			}
		);
	}
}
