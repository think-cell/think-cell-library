// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "zip_range.h"
#include "../array.h"
#include "../algorithm/accumulate.h"
#include "../algorithm/round.h"

namespace tc {
	namespace cartesian_product_adaptor_adl {
		template<bool HasIterator, typename... Rng>
		struct cartesian_product_adaptor;
	}

	template<typename... Rng>
	using cartesian_product_adaptor = cartesian_product_adaptor_adl::cartesian_product_adaptor<(0 < sizeof...(Rng)) && (tc::range_with_iterators<Rng> && ...), Rng...>;

	namespace cartesian_product_adaptor_detail {
		template<bool bConstForward>
		TC_DEBUGINLINE constexpr static decltype(auto) forward(auto&& val) noexcept {
			if constexpr(bConstForward) {
				return tc_const_forward(val);
			} else {
				return tc_move_if_owned(val);
			}
		}

		// MSVC workaround: move out of cartesian_product_adaptor to shorten symbol names.
		namespace no_adl {
			template<typename TupleAdaptBaseRng, typename Sink, typename TuplePrefix>
			struct cartesian_product_sink;
		}

		template<typename TupleAdaptBaseRng, typename Sink, typename TuplePrefix TC_REQUIRES_CWG2369_WORKAROUND(tc::constexpr_size<TuplePrefix> == tc::constexpr_size<TupleAdaptBaseRng>)
		TC_DEBUGINLINE static constexpr auto for_each_impl(TupleAdaptBaseRng const&, Sink const& sink, TuplePrefix&& tplPrefix) return_decltype_MAYTHROW(
			tc::yield(sink, tc_move(tplPrefix)) // MAYTHROW
		)

		template<typename TupleAdaptBaseRng, typename Sink, typename TuplePrefix TC_REQUIRES_CWG2369_WORKAROUND(tc::constexpr_size<TuplePrefix> < tc::constexpr_size<TupleAdaptBaseRng>)
		TC_DEBUGINLINE static constexpr auto for_each_impl(TupleAdaptBaseRng&& tupleadaptbaserng, Sink const& sink, TuplePrefix&& tplPrefix) return_decltype_MAYTHROW(
			tc::for_each(
				tc::at<tc::constexpr_size<TuplePrefix>>(cartesian_product_adaptor_detail::forward</*bConstForward*/0 < tc::constexpr_size<TuplePrefix>>(tc_move_if_owned(tupleadaptbaserng))).base_range(),
				cartesian_product_adaptor_detail::no_adl::cartesian_product_sink<TupleAdaptBaseRng, Sink, TuplePrefix>{tupleadaptbaserng, sink, tplPrefix}
			) // recursive MAYTHROW
		)

		namespace no_adl {
			template<typename TupleAdaptBaseRng, typename Sink, typename TuplePrefix>
			struct cartesian_product_sink {
				using guaranteed_break_or_continue = std::conditional_t<
					std::same_as<tc::constant<tc::continue_>, tc::guaranteed_break_or_continue_t<Sink>>,
					tc::constant<tc::continue_>,
					tc::break_or_continue
				>;

				TupleAdaptBaseRng& m_tupleadaptbaserng;
				Sink const& m_sink;
				TuplePrefix& m_tplPrefix;

				template<typename T>
				TC_DEBUGINLINE constexpr auto operator()(T&& val) const& return_decltype_MAYTHROW(
					cartesian_product_adaptor_detail::for_each_impl( // recursive MAYTHROW
						tc::forward_like<TupleAdaptBaseRng>(m_tupleadaptbaserng),
						m_sink,
						tc::tuple_cat(
							/*cast to const rvalue*/tc_move_always_even_const(tc::as_const(m_tplPrefix)),
							tc::tie(
								cartesian_product_adaptor_detail::forward</*bConstForward*/tc::constexpr_size<TuplePrefix> + 1 < tc::constexpr_size<TupleAdaptBaseRng>>(
									tc_move_if_owned(val)
								)
							)
						)
					)
				)
			};

			template<typename Self, typename IndexSeq, typename... T>
			struct cartesian_product_adaptor_output_impl;

			template<bool bConstForward>
			struct forward_output {
				template<typename T>
				using fn = decltype(cartesian_product_adaptor_detail::forward<bConstForward>(std::declval<T>()));
			};

			template<typename Self, std::size_t... I, typename... Rng>
			struct cartesian_product_adaptor_output_impl<Self, std::index_sequence<I...>, Rng...> {
				using type = boost::mp11::mp_product<
					tc::tuple,
					boost::mp11::mp_transform_q<
						forward_output</*bConstForward*/I + 1 < sizeof...(I)>,
						tc::range_output_t<decltype(cartesian_product_adaptor_detail::forward</*bConstForward*/0 < I>(*std::declval<tc::apply_cvref_t<tc::reference_or_value<Rng>, Self>>()))>
					>...
				>;
			};
		}
	}

	namespace no_adl {
		struct fn_cartesian_product_size {
			TC_DEBUGINLINE constexpr auto operator()(auto const... n) const& noexcept {
				return tc::as_unsigned((... * n));
			}
		};

		struct fn_cartesian_product_adaptor_size {
			TC_DEBUGINLINE constexpr auto operator()(auto const&... rng) const& return_MAYTHROW(
				tc::compute_range_adaptor_size<fn_cartesian_product_size{}>(rng.base_range()...)
			)
		};
	}

	namespace cartesian_product_adaptor_adl {
		template<typename... Rng>
		struct [[nodiscard]] cartesian_product_adaptor</*HasIterator*/false, Rng...> {
		protected:
			tc::tuple<tc::range_adaptor_base_range<Rng>...> m_tupleadaptbaserng;

		public:
			constexpr cartesian_product_adaptor() = default;
			template<typename... Rhs>
			constexpr cartesian_product_adaptor(aggregate_tag_t, Rhs&&... rhs) noexcept
				: m_tupleadaptbaserng{{ {{aggregate_tag, tc_move_if_owned(rhs)}}... }}
			{}

			constexpr auto size() const& return_specifier_MAYTHROW(
				requires (... && tc::has_size<Rng>),
				tc_apply(no_adl::fn_cartesian_product_adaptor_size{}, m_tupleadaptbaserng)
			)

		private:
			template<typename Self, typename Sink, std::enable_if_t<tc::reference_derived_from<Self, cartesian_product_adaptor>>* = nullptr> // use terse syntax when Xcode supports https://cplusplus.github.io/CWG/issues/2369.html
			TC_DEBUGINLINE friend constexpr auto for_each_impl(Self&& self, Sink const sink) return_decltype_MAYTHROW(
				cartesian_product_adaptor_detail::for_each_impl(tc_move_if_owned(self).m_tupleadaptbaserng, sink, tc::tie()) // MAYTHROW
			)

			template<typename Self, std::enable_if_t<tc::reference_derived_from<Self, cartesian_product_adaptor>>* = nullptr> // use terse syntax when Xcode supports https://cplusplus.github.io/CWG/issues/2369.html
			friend auto range_output_t_impl(Self&&) TC_UNEVALUATED -> typename cartesian_product_adaptor_detail::no_adl::cartesian_product_adaptor_output_impl<
				Self, std::index_sequence_for<Rng...>, Rng...
			>::type {}
		};

		template <typename RangeReturn, TC_IF_CHECKS(typename CheckUnique,) typename CartesianProductAdaptor, tc::tuple_range Tuple> requires requires { typename std::remove_reference_t<CartesianProductAdaptor>::cartesian_product_adaptor; }
		[[nodiscard]] constexpr decltype(auto) find_first_or_unique_impl(std::type_identity<RangeReturn>, TC_IF_CHECKS(CheckUnique bCheckUnique,) CartesianProductAdaptor&& rngtpl, Tuple const& tpl) MAYTHROW {
			if constexpr( RangeReturn::requires_iterator ) {
				typename std::remove_reference_t<CartesianProductAdaptor>::tc_index idx;
				if (tc::continue_ == tc::for_each(
					tc::zip(std::remove_reference_t<CartesianProductAdaptor>::base_ranges(tc_move_if_owned(rngtpl)), tpl, idx),
					[&](auto&& baserng, auto const& t, auto& baseidx) MAYTHROW {
						if( auto it = tc::find_first_or_unique(std::type_identity<tc::return_element_or_null>(), TC_IF_CHECKS(bCheckUnique, ) tc_move_if_owned(baserng), t) ) { // MAYTHROW
							baseidx = tc::iterator_to_index<decltype(baserng)>(tc_move(it));
							return tc::continue_;
						} else {
							return tc::break_;
						}
					}
				) ) {
					return RangeReturn::pack_element(rngtpl.make_iterator(tc_move(idx)), tc_move_if_owned(rngtpl)); // MAYTHROW
				} else {
					return RangeReturn::pack_no_element(tc_move_if_owned(rngtpl));
				}
			} else if constexpr( std::same_as<RangeReturn, tc::return_bool> ) {
				return tc::all_of(
					tc::zip(std::remove_reference_t<CartesianProductAdaptor>::base_ranges(tc_move_if_owned(rngtpl)), tpl),
					[&](auto&& baserng, auto const& t) MAYTHROW {
						return tc::find_first_or_unique(std::type_identity<tc::return_bool>(), TC_IF_CHECKS(bCheckUnique, ) tc_move_if_owned(baserng), t); // MAYTHROW
					}
				);
			} else {
				tc::range_value_t<CartesianProductAdaptor> tplFound; // TODO Support non-default constructible and non-assignable types.
				if (tc::continue_ == tc::for_each(
					tc::zip(std::remove_reference_t<CartesianProductAdaptor>::base_ranges(tc_move_if_owned(rngtpl)), tpl, tplFound),
					[&](auto&& baserng, auto const& t, auto& tFound) MAYTHROW {
						if( auto ot = tc::find_first_or_unique(std::type_identity<tc::return_value_or_none>(), TC_IF_CHECKS(bCheckUnique, ) tc_move_if_owned(baserng), t) ) { // MAYTHROW
							tFound = *tc_move(ot);
							return tc::continue_;
						} else {
							return tc::break_;
						}
					}
				)) {
					return RangeReturn::template pack_element<CartesianProductAdaptor>(tc_move_if_owned(tplFound)); // MAYTHROW
				} else {
					return RangeReturn::template pack_no_element<CartesianProductAdaptor>();
				}
			}
		}
	}

	namespace cartesian_product_adaptor_detail {
		 // MSVC workaround: move lambdas out of cartesian_product_adaptor to shorten symbol names: (every range would appear twice otherwise)
		inline auto constexpr fn_base_begin_index = tc_mem_fn(.base_begin_index);
		inline auto constexpr fn_end_index = [](auto const nconst, auto const& adaptbaserng) MAYTHROW {
			if constexpr( 0 == nconst() ) {
				return adaptbaserng.base_end_index(); // MAYTHROW
			} else {
				return adaptbaserng.base_begin_index(); // MAYTHROW
			}
		};
		inline auto constexpr fn_increment_index = [](auto const nconst, auto const& adaptbaserng, auto& baseidx) MAYTHROW {
			tc::increment_index(adaptbaserng.base_range(), baseidx); // MAYTHROW
			if constexpr( 0 != nconst() ) {
				if( tc::at_end_index(adaptbaserng.base_range(), baseidx) ) { // MAYTHROW
					baseidx = adaptbaserng.base_begin_index(); // MAYTHROW
					return tc::continue_;
				} else {
					return tc::break_;
				}
			}
		};
		inline auto constexpr fn_decrement_index = [](auto const nconst, auto const& adaptbaserng, auto& baseidx) noexcept {
			if constexpr( 0 != nconst() ) {
				if( adaptbaserng.base_begin_index() == baseidx ) { // MAYTHROW
					baseidx = adaptbaserng.base_end_index(); // MAYTHROW
					tc::decrement_index(adaptbaserng.base_range(), baseidx); // MAYTHROW
					return tc::continue_;
				}
			}
			tc::decrement_index(adaptbaserng.base_range(), baseidx); // MAYTHROW
			return tc::break_;
		};

		template<typename DifferenceType>
		auto constexpr fn_distance_to_index = [](auto& nAccu, auto const nconst, auto const& adaptbaserng, auto const& baseidxLhs, auto const& baseidxRhs) MAYTHROW {
			if constexpr( 0 < nconst() ) {
				tc::assign_checked_mul(nAccu, tc::make<DifferenceType>(tc::size_raw(adaptbaserng.base_range()))); // MAYTHROW
			}
			tc::assign_checked_add(nAccu, tc::make<DifferenceType>(tc::distance_to_index(adaptbaserng.base_range(), baseidxLhs, baseidxRhs))); // MAYTHROW
		};

		namespace no_adl {
			template<typename DifferenceType>
			struct fn_advance_index {
				DifferenceType& m_d;
				constexpr auto operator()(auto const nconst, auto&& adaptbaserng, auto& baseidx) const& MAYTHROW {
					if constexpr( 0 == nconst() ) {
						tc::advance_index(adaptbaserng.base_range(), baseidx, m_d); // MAYTHROW
					} else {
						auto const nOldIdx = tc::distance_to_index(adaptbaserng.base_range(), adaptbaserng.base_begin_index(), baseidx);
						auto const div = tc::idivmod(nOldIdx + m_d, tc::size_raw(adaptbaserng.base_range()), tc::roundFLOOR);
						m_d = div.quot;
						tc::advance_index(adaptbaserng.base_range(), baseidx, div.rem - nOldIdx); // MAYTHROW
						return tc::continue_if(m_d != 0);
					}
				}
			};

			struct fn_middle_point {
				bool& m_bAdvanced;
				void operator()(auto const& adaptbaserng, auto& baseidx, auto const& baseidxEnd) const& MAYTHROW {
					if( m_bAdvanced ) {
						baseidx = adaptbaserng.base_begin_index(); // MAYTHROW
					} else if( baseidx != baseidxEnd ) {
						auto const baseidxBegin = baseidx;
						tc::middle_point(adaptbaserng.base_range(), baseidx, baseidxEnd); // MAYTHROW
						m_bAdvanced = baseidxBegin != baseidx;
					}
				}
			};
		}
	}

	namespace cartesian_product_adaptor_adl {
		template<typename Rng0, typename... Rng>
		struct [[nodiscard]] cartesian_product_adaptor</*HasIterator*/true, Rng0, Rng...>
			: product_index_range_adaptor<cartesian_product_adaptor, /*IndexTemplate*/tc::tuple, Rng0, Rng...> {
		private:
			TC_DEFINE_THIS_TYPE;
			using base_ = typename cartesian_product_adaptor::product_index_range_adaptor;
			using distance_to_index_t = std::ptrdiff_t; // Like .size(), which returns size_t.
		public:
			constexpr cartesian_product_adaptor() = default;
			using base_::base_;

			using typename base_::tc_index;

			friend auto prefers_for_each_impl(cartesian_product_adaptor const&) TC_UNEVALUATED -> tc::constant<true>;
		private:
			static consteval bool c_bCommonRange() noexcept { return tc::has_end_index<std::remove_reference_t<Rng0>>; }

			constexpr bool internal_at_end_index(tc_index const& idx) const& MAYTHROW {
				return tc::any_of(tc::zip(this->m_tupleadaptbaserng, idx), [](auto const& adaptbaserng, auto const& baseidx) MAYTHROW {
					return tc::at_end_index(adaptbaserng.base_range(), baseidx); // MAYTHROW
				});
			}

			TC_STATIC_FINAL_MOD(constexpr, begin_index)() const& MAYTHROW -> tc_index {
				auto idx = tc::tuple_transform(this->m_tupleadaptbaserng, cartesian_product_adaptor_detail::fn_base_begin_index); // MAYTHROW
				if constexpr( c_bCommonRange() ) {
					if( internal_at_end_index(idx) ) { // MAYTHROW
						tc::at<0>(idx) = tc::at<0>(this->m_tupleadaptbaserng).base_end_index(); // MAYTHROW
					}
				}
				return idx;
			}

			TC_STATIC_FINAL_MOD(constexpr, end_index)() const& MAYTHROW requires (c_bCommonRange()) {
				return tc::tuple_transform(tc::enumerate(this->m_tupleadaptbaserng), cartesian_product_adaptor_detail::fn_end_index);
			}

			TC_STATIC_FINAL_MOD(constexpr, at_end_index)(tc_index const& idx) const& MAYTHROW -> bool {
				if constexpr( c_bCommonRange() ) {
					return tc::at_end_index(tc::at<0>(this->m_tupleadaptbaserng).base_range(), tc::at<0>(idx)); // MAYTHROW
				} else {
					// TODO This is suboptimal.
					// We should represent end by setting the end iterator at the first common range or add a bool to the index, if no factor is a common range.
					// On may also argue that the index should always contain the bool because increment_index, decrement_index and advance_index usually know
					// whether the resulting index is at end.
					return internal_at_end_index(idx); // MAYTHROW
				}
			}

			TC_STATIC_FINAL_MOD(constexpr, increment_index)(tc_index& idx) const& MAYTHROW -> void {
				tc::for_each(tc::reverse(tc::enumerate(tc::zip(this->m_tupleadaptbaserng, idx))), cartesian_product_adaptor_detail::fn_increment_index);
			}

			TC_STATIC_FINAL_MOD(constexpr, decrement_index)(tc_index& idx) const& MAYTHROW -> void
				requires
					(tc::has_decrement_index<std::remove_reference_t<Rng0>> && ... && tc::has_decrement_index<std::remove_reference_t<Rng>>) &&
					(... && tc::has_end_index<std::remove_reference_t<Rng>>)
			{
				tc::for_each(tc::reverse(tc::enumerate(tc::zip(this->m_tupleadaptbaserng, idx))), cartesian_product_adaptor_detail::fn_decrement_index);
			}

			TC_STATIC_FINAL_MOD(constexpr, advance_index)(tc_index& idx, distance_to_index_t d) const& MAYTHROW -> void
				requires
					(tc::has_advance_index<std::remove_reference_t<Rng0>> && ... && tc::has_advance_index<std::remove_reference_t<Rng>>) &&
					(... && tc::has_distance_to_index<std::remove_reference_t<Rng>>) &&
					(... && tc::has_size<std::remove_reference_t<Rng>>)
			{
				if( d != 0 ) { // Not an optimization: must avoid division by zero when 0 == d and 0 == size(baserng) for any baserng.
					tc::for_each(
						tc::reverse(tc::enumerate(tc::zip(this->m_tupleadaptbaserng, idx))),
						cartesian_product_adaptor_detail::no_adl::fn_advance_index<distance_to_index_t>{d}
					);
				}
			}

			TC_STATIC_FINAL_MOD(constexpr, distance_to_index)(tc_index const& idxLhs, tc_index const& idxRhs) const& MAYTHROW -> distance_to_index_t
				requires
					(tc::has_distance_to_index<std::remove_reference_t<Rng0>> && ... && tc::has_distance_to_index<std::remove_reference_t<Rng>>) &&
					(... && tc::has_size<std::remove_reference_t<Rng>>)
			{
				return tc::accumulate(
					tc::enumerate(tc::zip(this->m_tupleadaptbaserng, idxLhs, idxRhs)),
					tc::make<distance_to_index_t>(0),
					cartesian_product_adaptor_detail::fn_distance_to_index<distance_to_index_t>
				);
			}

			TC_STATIC_FINAL_MOD(constexpr, middle_point)(tc_index& idx, tc_index const& idxEnd) const& MAYTHROW -> void
				requires
					(tc::has_middle_point<std::remove_reference_t<Rng0>> && ... && tc::has_middle_point<std::remove_reference_t<Rng>>)
			{
				bool bAdvanced = false;
				tc::for_each(
					tc::zip(this->m_tupleadaptbaserng, idx, idxEnd),
					cartesian_product_adaptor_detail::no_adl::fn_middle_point{bAdvanced}
				);
			}
		};
	}

	template<typename... Rng>
	constexpr auto enable_stable_index_on_move<cartesian_product_adaptor_adl::cartesian_product_adaptor</*HasIterator*/true, Rng...>>
		= (tc::stable_index_on_move<Rng> && ...);

	template<typename... Rng>
	constexpr decltype(auto) cartesian_product(Rng&&... rng) noexcept {
		if constexpr( 0 == sizeof...(Rng) ) {
			return tc::single(tc::tuple<>());
		} else {
			return tc::cartesian_product_adaptor<Rng...>(tc::aggregate_tag, tc_move_if_owned(rng)...);
		}
	}
}
