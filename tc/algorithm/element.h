// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "empty.h"
#include "find.h"

// Write as macros to keep temporary iterators alive.
// By standard, the lifetime of a reference is limited to the lifetime of the iterator.
#define tc_front_nodebug(rng) (*tc::begin(rng))
#define tc_at_nodebug(rng, i) *(tc::begin(rng) + static_cast<decltype(tc::begin(rng) - tc::begin(rng))>(i))

namespace tc {
	namespace no_adl {
		// Lifetime of reference is bound to the iterator -> must keep iterator alive
		template<typename Element>
		struct element_stash_impl final : tc::storage_for_dtor_at_end_of_scope<Element> {
			static_assert(tc::is_stashing_element<Element>::value);
			static_assert(tc::decayed<Element>);
			using range_return_t = tc::return_element;
			using stash_t = element_stash_impl&;

			// Use operator, to enable RVO for the case that element stash is not needed.
			[[nodiscard]] friend constexpr decltype(auto) operator,(stash_t& self, Element&& elem) noexcept(noexcept(*tc_move_always(*self))) { // note that constexpr only works for trivially constructible/assignable/destructible type
				self.construct(tc_move(elem));
				return *tc_move_always(*self);
			}
		};
	}

//-------------------------------------------------------------------------------------------------------------------------
// at/front/back/only
	// tc::at defined in tuple.h

	template<typename RangeReturn = tc::return_reference, typename Rng, typename N> requires (!tc::need_element_stash<RangeReturn, Rng>)
	[[nodiscard]] constexpr decltype(auto) linear_at(Rng&& rng, N n) MAYTHROW {
		if constexpr (tc::has_at<RangeReturn, Rng, N>) {
			return tc::at<RangeReturn>(tc_move_if_owned(rng), n);
		} else {
			auto nRemaining = tc::make<std::size_t>(n); // n could be a tc::constant
			return tc::find_first_if<RangeReturn>(tc_move_if_owned(rng), [&nRemaining](tc::unused) {
				if (0 == nRemaining) {
					return true;
				} else {
					--nRemaining;
					return false;
				}
			});
		}
	}

	template<typename RangeReturn = tc::return_reference, typename Rng, typename N> requires (!tc::need_element_stash<RangeReturn, Rng>)
	[[nodiscard]] constexpr decltype(auto) reverse_at(Rng&& rng, N const n) MAYTHROW {
		static_assert(tc::range_with_iterators<Rng> && tc::common_range<Rng> && requires(tc::iterator_t<Rng>& it, std::iter_difference_t<tc::iterator_t<Rng>> n) {
			it -= n;
		}, "you want a tc::linear_reverse_at which doesn't exist yet");

		if (n < tc::size(rng)) {
			_ASSERT(0 <= n);
			auto it = tc::end(rng);
			it -= static_cast<std::iter_difference_t<decltype(it)>>(n + 1); // no bounds-check necessary
			return RangeReturn::pack_element(tc_move(it), tc_move_if_owned(rng));
		} else {
			return RangeReturn::pack_no_element(tc_move_if_owned(rng));
		}
	}

	template<typename RangeReturn = tc::return_reference, typename Rng> requires (!tc::need_element_stash<RangeReturn, Rng>)
	[[nodiscard]] constexpr decltype(auto) front(Rng&& rng) MAYTHROW {
		static_assert(!std::same_as<RangeReturn, tc::return_bool>, "Use tc::empty instead of tc::front<tc::return_bool>");

		if constexpr (tc::has_at<RangeReturn, Rng>) {
			return tc::at<RangeReturn>(tc_move_if_owned(rng), tc::constant<0>());
		} else {
			return tc::find_first_if<RangeReturn>(tc_move_if_owned(rng), tc::constexpr_function<true>());
		}
	}

	template<typename RangeReturn = tc::return_reference, typename Rng> requires (!tc::need_element_stash<RangeReturn, Rng>)
	[[nodiscard]] constexpr decltype(auto) linear_back(Rng&& rng) MAYTHROW {
		static_assert(!std::same_as<RangeReturn, tc::return_bool>, "Use tc::empty instead of tc::linear_back<tc::return_bool>");

		if constexpr (tc::has_constexpr_size<Rng> && tc::has_at<RangeReturn, Rng>) {
			return tc::at<RangeReturn>(tc_move_if_owned(rng), tc::constant<tc::constexpr_size<Rng>() - 1>());
		} else {
			return tc::find_last_if<RangeReturn>(tc_move_if_owned(rng), tc::constexpr_function<true>());
		}
	}

	template<typename RangeReturn = tc::return_reference, typename Rng> requires (!tc::need_element_stash<RangeReturn, Rng>)
	TC_DEBUGINLINE [[nodiscard]] constexpr decltype(auto) back(Rng&& rng) code_return_MAYTHROW(
		static_assert(
			requires {
				requires tc::has_constexpr_size<Rng> && tc::has_at<RangeReturn, Rng>
					|| tc::common_range<Rng> && requires(tc::iterator_t<Rng>& it) { --it; };
			},
			"Use tc::linear_back for non-common non-bidirectional ranges"
		);,
		tc::linear_back<RangeReturn>(tc_move_if_owned(rng))
	)

	namespace only_detail {
		template<typename RangeReturn, typename Rng>
		tc::element_return_type_t<RangeReturn, Rng> only_not_X(Rng&& rng, auto func) MAYTHROW {
			if constexpr(RangeReturn::requires_iterator) {
				auto const itEnd = tc::end(rng);
				auto const itBegin = tc::begin(rng);
				if(itEnd != itBegin && (itEnd == tc::next(itBegin) || tc::make<bool>(func()))) {
					return RangeReturn::pack_element(itBegin, tc_move_if_owned(rng));
				} else {
					return RangeReturn::pack_no_element(tc_move_if_owned(rng));
				}
			} else {
				std::optional<tc::element_return_type_t<RangeReturn, Rng>> ot;
				auto const boc = tc::for_each(tc_move_if_owned(rng), [&](auto&& t) noexcept(noexcept(tc::optional_emplace(ot, RangeReturn::template pack_element<Rng>(tc_move_if_owned(t))))) {
					if(!ot) {
						tc::optional_emplace(ot, RangeReturn::template pack_element<Rng>(tc_move_if_owned(t))); // MAYTHROW
						return tc::continue_;
					} else {
						return tc::break_;
					}
				});
				if(ot && (tc::continue_ == boc || tc::make<bool>(func()))) {
					return *tc_move(ot);
				} else {
					return RangeReturn::template pack_no_element<Rng>();
				}
			}
		}
	}

	template<typename RangeReturn = tc::return_reference, typename Rng> requires (!tc::need_element_stash<RangeReturn, Rng>)
	[[nodiscard]] constexpr decltype(auto) only(Rng&& rng) code_return_MAYTHROW(
		static_assert(tc::either_of<RangeReturn, tc::return_reference, tc::return_value, tc::return_element>, "decide between tc::only_not_0<...> and tc::only_not_N<...>");, // Exclude tc::return_XXX_or_YYY. TODO: make static_assert more generic
		tc::find_unique_if<RangeReturn>(tc_move_if_owned(rng), tc::constexpr_function<true>())
	)

	template<typename RangeReturn>
	[[nodiscard]] constexpr decltype(auto) only_not_0(auto&& rng) code_return_MAYTHROW(
		static_assert(!tc::either_of<RangeReturn, tc::return_reference, tc::return_value, tc::return_element>, "use tc::only<...> instead");, // TODO: make static_assert more generic
		only_detail::only_not_X<RangeReturn>(tc_move_if_owned(rng), tc::never_called<tc::constant<true>>())
	)

	template<typename RangeReturn>
	[[nodiscard]] constexpr decltype(auto) only_not_N(auto&& rng) code_return_MAYTHROW(
		static_assert(!tc::either_of<RangeReturn, tc::return_reference, tc::return_value, tc::return_element>, "use tc::only<...> instead");, // TODO: make static_assert more generic
		only_detail::only_not_X<RangeReturn>(tc_move_if_owned(rng), tc::constexpr_function<false>())
	)

#pragma push_macro("RETURN_REFERENCE_FROM_ELEMENT")
#define RETURN_REFERENCE_FROM_ELEMENT(name) \
	template<typename RangeReturn = tc::return_reference, typename Rng, typename Stash = tc::element_stash_default_t<RangeReturn, Rng>> \
	[[nodiscard]] constexpr decltype(auto) name(Rng&& rng, Stash&& stash = {}) return_MAYTHROW( \
		tc_stash_result(stash, tc::name, tc_move_if_owned(rng)) \
	) \
	/* We need a custom tc_fn(name<tc::return_reference>) implementation to prevent returning a dangling reference with stashing iterators. */ \
	namespace no_adl { \
		struct fn_##name##_return_reference : fn_customization { \
			template <typename Rng> \
			TC_DEBUGINLINE constexpr decltype(auto) operator()(Rng&& rng, tc::element_stash<tc::unwrap_temporary_t<Rng>> stash = {}) const& MAYTHROW { \
				if constexpr (tc::is_stashing_element<tc::iterator_t<tc::unwrap_temporary_t<Rng>>>::value) { \
					return tc_reference_as_temporary(tc::name(tc_unwrap_temporary(tc_move_if_owned(rng)), tc_move(stash))); \
				} else if constexpr (tc::borrowed_range<tc::unwrap_temporary_t<Rng>>) { \
					return tc::name(tc_unwrap_temporary(tc_move_if_owned(rng)), tc_move(stash)); \
				} else { \
					return tc_rewrap_temporary(Rng, tc::name(tc_unwrap_temporary(tc_move_if_owned(rng)), tc_move(stash))); \
				} \
			} \
		}; \
	} \
	template <std::same_as<tc::return_reference> = tc::return_reference> \
	auto name() TC_UNEVALUATED -> no_adl::fn_##name##_return_reference;

	RETURN_REFERENCE_FROM_ELEMENT(front)
	RETURN_REFERENCE_FROM_ELEMENT(back)
	RETURN_REFERENCE_FROM_ELEMENT(linear_back)
	RETURN_REFERENCE_FROM_ELEMENT(only)
#pragma pop_macro("RETURN_REFERENCE_FROM_ELEMENT")

#pragma push_macro("RETURN_REFERENCE_FROM_INDEXED_ELEMENT")
#define RETURN_REFERENCE_FROM_INDEXED_ELEMENT(name) \
	template<typename RangeReturn = tc::return_reference, typename Rng, typename N, typename Stash = tc::element_stash_default_t<RangeReturn, Rng>> \
	[[nodiscard]] constexpr decltype(auto) name(Rng&& rng, N const n, Stash&& stash = {}) return_MAYTHROW( \
		tc_stash_result(stash, tc::name, tc_move_if_owned(rng), n) \
	) \
	/* We need a custom tc_fn(name<tc::return_reference>) implementation to prevent returning a dangling reference with stashing iterators. */ \
	namespace no_adl { \
		struct fn_##name##_return_reference : fn_customization { \
			template <typename Rng, typename N> \
			TC_DEBUGINLINE constexpr decltype(auto) operator()(Rng&& rng, N const n, tc::element_stash<tc::unwrap_temporary_t<Rng>> stash = {}) const& MAYTHROW { \
				if constexpr (tc::is_stashing_element<tc::iterator_t<tc::unwrap_temporary_t<Rng>>>::value) { \
					return tc_reference_as_temporary(tc::name(tc_unwrap_temporary(tc_move_if_owned(rng)), n, tc_move(stash))); \
				} else if constexpr (tc::borrowed_range<Rng>) { \
					return tc::name(tc_unwrap_temporary(tc_move_if_owned(rng)), n, tc_move(stash)); \
				} else { \
					return tc_rewrap_temporary(Rng, tc::name(tc_unwrap_temporary(tc_move_if_owned(rng)), n, tc_move(stash))); \
				} \
			} \
		}; \
	} \
	template <std::same_as<tc::return_reference> = tc::return_reference> \
	auto name() TC_UNEVALUATED -> no_adl::fn_##name##_return_reference;

	RETURN_REFERENCE_FROM_INDEXED_ELEMENT(at)
	RETURN_REFERENCE_FROM_INDEXED_ELEMENT(linear_at)
	RETURN_REFERENCE_FROM_INDEXED_ELEMENT(reverse_at)
#pragma pop_macro("RETURN_REFERENCE_FROM_INDEXED_ELEMENT")

	bool if_nonempty_with_only(auto&& rng, auto func) MAYTHROW {
		auto bCalled = false;
		tc::for_each(tc_move_if_owned(rng), [&](auto&&... args) MAYTHROW {
			VERIFYPRED(bCalled, !_) = true; // only a single element is allowed

			TC_RETURNS_VOID(tc_invoke_pack(func, tc_move_if_owned(args))); // MAYTHROW

			return tc::constant<tc::continue_>();
		});
		return bCalled;
	}

	void with_only(auto&& rng, auto func) MAYTHROW {
		VERIFY(tc::if_nonempty_with_only(tc_move_if_owned(rng), tc_move(func))); // MAYTHROW
	}

	bool if_nonempty_with_front(auto&& rng, auto func) MAYTHROW {
		return tc::break_ == tc::for_each(tc_move_if_owned(rng), [&](auto&&... args) noexcept(noexcept(tc_invoke_pack(func, tc_move_if_owned(args)))) {
			TC_RETURNS_VOID(tc_invoke_pack(func, tc_move_if_owned(args))); // MAYTHROW
			return tc::constant<tc::break_>();
		});
	}

	void with_front(auto&& rng, auto func) MAYTHROW {
		VERIFY(tc::if_nonempty_with_front(tc_move_if_owned(rng), tc_move(func))); // MAYTHROW
	}

	template<typename RangeReturn, typename T, typename Rng>
	[[nodiscard]] std::pair<tc::element_return_type_t<RangeReturn, Rng>, T> front_and_size_bounded(Rng&& rng, T nMax) MAYTHROW {
		static_assert(!RangeReturn::requires_iterator, "implement iterator version if needed");
		tc::storage_for<tc::element_return_type_t<RangeReturn, Rng>> ot;
		T n=0;
		tc::for_each(tc_move_if_owned(rng), [&](auto&& t) MAYTHROW {
			if (0==n) {
				ot.construct(RangeReturn::template pack_element<Rng>(tc_move_if_owned(t)));
			}
			++n;
			return (nMax<=n) ? tc::break_ : tc::continue_;
		});
		if (0==n) {
			tc_return_cast(RangeReturn::template pack_no_element<Rng>(), tc_move(n));
		} else {
			tc_scope_exit { ot.destroy(); };
			tc_return_cast(*tc_move(ot), tc_move(n));
		}
	}

//-------------------------------------------------------------------------------------------------------------------------
// tuple_range support
	// concept tuple_range in invoke.h due to header dependencies

	namespace for_each_adl {
		namespace no_adl {
			template<typename Tuple, typename Sink>
			struct tuple_range_sink final {
				Tuple&& m_tpl;
				TC_NO_UNIQUE_ADDRESS Sink m_sink;

				template<typename N>
				TC_DEBUGINLINE constexpr auto operator()(N const n) const& return_decltype_MAYTHROW(
					tc_invoke(m_sink, tc::at(tc_move_if_owned(m_tpl), n))
				)
			};
		}

		template<typename Tuple, typename Sink TC_REQUIRES_CWG2369_WORKAROUND(tc::tuple_range<Tuple> && tc::prefers_for_each<Tuple>)
		TC_DEBUGINLINE constexpr auto for_each_impl(adl_tag_t, Tuple&& tpl, Sink&& sink) return_decltype_MAYTHROW(
			tc::for_each_detail::for_each_parameter_pack(
				tc::mp_integer_list<std::make_index_sequence<tc::constexpr_size<Tuple>()>>(),
				no_adl::tuple_range_sink<Tuple, tc::decay_t<Sink>>{tc_move_if_owned(tpl), tc_move_if_owned(sink)}
			)
		)
	}

	namespace range_output_t_adl {
		template<std::size_t... Idxs, typename Tuple>
		auto range_output_t_tuple_impl(std::index_sequence<Idxs...>, Tuple&& tpl) TC_UNEVALUATED
			-> boost::mp11::mp_unique<boost::mp11::mp_list<tc::remove_rvalue_reference_t<decltype(tc::at<Idxs>(tc_move_if_owned(tpl)))>...>>;

		template<typename Tuple TC_REQUIRES_CWG2369_WORKAROUND(tc::tuple_range<Tuple> && !tc::range_with_iterators<Tuple>)
		auto range_output_t_impl(adl_tag_t, Tuple&& tpl) TC_UNEVALUATED
			-> decltype(range_output_t_tuple_impl(std::make_index_sequence<tc::constexpr_size<Tuple>()>(), tc_move_if_owned(tpl)));
	}

//-------------------------------------------------------------------------------------------------------------------------
// structured bindings support
	namespace structured_bindings_adl {
		struct TC_EMPTY_BASES enable_structured_bindings {
			template<std::size_t n, tc::reference_derived_from<enable_structured_bindings> Self>
				requires tc::tuple_range<Self> && (!tc::dense_map_like<Self>)
			TC_DEBUGINLINE friend constexpr decltype(auto) get(Self&& self) noexcept {
				return tc::at<n>(tc_move_if_owned(self));
			}
		};
	}
	using structured_bindings_adl::enable_structured_bindings;

	namespace structured_bindings_detail {
		template <typename T, unsigned Lifetime>
		using tuple_element_temporary_impl = T; // keep cv qualifier
		template <typename T>
		using tuple_element_temporary_t = typename tc::temporary_trait_impl<T>::template apply<tuple_element_temporary_impl>;

		// We need to differentiate between tuple-like ranges that store references and those that aggregate.
		// * If they (directly or via a transform function) store references, std::tuple_element_t must be a reference.
		// * If they aggregate, std::tuple_element_t must strip the references but not the cv-qualifiers.
		// To detect that distinction, we require support for tc::temporary in the get overload:
		// In the aggregating case, the result should be a tc::temporary if the input is, but always a reference in the other case.
		template<std::size_t n, typename T>
		using tuple_element_t = tuple_element_temporary_t<decltype(tc::at<n>(std::declval<tc::temporary<T, 0>>()))>;
	}
}

namespace std {
	template<std::derived_from<tc::enable_structured_bindings> T>
		requires tc::tuple_range<T> && (!tc::dense_map_like<T>)
	struct tuple_size<T> : std::integral_constant<std::size_t, tc::constexpr_size<T>()> {};

	template<std::size_t n, std::derived_from<tc::enable_structured_bindings> T>
		requires tc::tuple_range<T> && (!tc::dense_map_like<T>)
	struct tuple_element<n, T> {
		using type = tc::structured_bindings_detail::tuple_element_t<n, T>;
	};
	template<std::size_t n, std::derived_from<tc::enable_structured_bindings> T>
		requires tc::tuple_range<T> && (!tc::dense_map_like<T>)
	struct tuple_element<n, T const> {
		using type = tc::structured_bindings_detail::tuple_element_t<n, T const>;
	};
}
