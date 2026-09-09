// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../base/modified.h"
#include "../algorithm/accumulate.h"
#include "../algorithm/element.h"
#include "../algorithm/empty.h"
#include "../algorithm/round.h"
#include "../algorithm/size.h"
#include "../algorithm/quantifier.h"
#include "range_adaptor.h"
#include "transform_adaptor.h"
#include "reverse_adaptor.h"

namespace tc {
	TC_DECLARE_TMPL_FUNC_WITH_CUSTOMIZATIONS(join)

	namespace join_adaptor_detail {
#pragma push_macro("JOIN_TRAIT")
#define JOIN_TRAIT(Concept) \
template<typename ... Rng> \
using Concept = tc::constant<(tc::Concept<Rng> && ...)>; \
template<typename RngRng> \
concept all_##Concept = boost::mp11::mp_apply<Concept, tc::range_output_t<RngRng>>::value

		JOIN_TRAIT(has_size);
		JOIN_TRAIT(tuple_range);
		JOIN_TRAIT(stable_index_on_move);
		JOIN_TRAIT(has_end_index);
		JOIN_TRAIT(has_decrement_index);
		JOIN_TRAIT(has_advance_index);
		JOIN_TRAIT(has_distance_to_index);
		JOIN_TRAIT(has_nothrow_size);

#pragma pop_macro("JOIN_TRAIT")

		template<typename RngRng>
		concept join_has_range_iterator = tc::range_with_iterators<RngRng>
			&& !tc::has_stashing_index<std::remove_reference_t<RngRng>>::value // RngRgn must not have "stashing" index/iterator: copying the composite index would invalidate the inner index/iterator.
			&& tc::borrowed_range<std::iter_reference_t<tc::iterator_t<RngRng>>>;

		template<typename ... Rng>
		using ranges_with_common_reference = std::conditional_t<tc::ranges_with_common_reference<Rng...>, tc::constant<true>, tc::constant<false>>; // GCC doesn't like if we pass the concept directly to tc::constant
		template<typename RngRng>
		concept join_has_tuple_iterator = tc::tuple_range<RngRng>
			&& boost::mp11::mp_apply<ranges_with_common_reference, tc::range_output_t<RngRng>>::value;

		TC_DEFINE_ENUM(join_power, join_,
			(generator)
			(tuple_iterator) // "concat"
			(range_iterator) // "join"
		)

		template <typename RngRng>
		consteval auto compute_join_power() noexcept {
			if constexpr (join_has_range_iterator<RngRng>) {
				return join_range_iterator;
			} else if constexpr (join_has_tuple_iterator<RngRng>) {
				return join_tuple_iterator;
			} else {
				return join_generator;
			}
		}

		template<typename Rng>
		using constexpr_size_t = decltype(tc::constexpr_size<Rng>);
		// This is a function to avoid MSVC hard errors when a range is not constexpr sized.
		template<typename RngRng>
		consteval auto common_output_constexpr_size() noexcept -> boost::mp11::mp_apply<tc::common_type_t, tc::mp_transform<constexpr_size_t, tc::range_output_t<RngRng>>> {
			return {};
		}

		template<typename TupleRng, std::size_t TotalSize>
		consteval auto get_tuple_index_mapping() noexcept { // MSVC workaround: not a lambda for shorter symbol names
			struct tuple_index final {
				std::size_t m_nRng;
				std::size_t m_nRngElement;
			};
			std::array<tuple_index, TotalSize> result;
			std::size_t nIdx = 0;
			tc::for_each(std::make_index_sequence<tc::constexpr_size<TupleRng>()>{}, [&]<std::size_t nRngIdx>(tc::constant<nRngIdx>) TC_CONSTEVAL noexcept {
				for(std::size_t i = 0; i != tc::constexpr_size<decltype(tc::at<nRngIdx>(std::declval<TupleRng>()))>(); ++i) {
					result[nIdx++] = {nRngIdx, i};
				}
			});
			return result;
		}

		template<typename TupleRng, std::size_t TotalSize>
		auto constexpr tuple_index_mapping = get_tuple_index_mapping<TupleRng, TotalSize>();

		namespace no_adl {
			template<typename JoinAdaptor, typename Index>
			struct fn_join_tuple_dereference_index {
				JoinAdaptor&& m_joinadaptor;
				Index&& m_idx;

				constexpr decltype(auto) operator()(auto const nconstIndex) return_MAYTHROW(
					tc::dereference_index(
						tc::at<TC_IF_GCC_ELSE(decltype(nconstIndex)::value, nconstIndex())>(tc_move_if_owned(m_joinadaptor).base_range()),
						tc::get<TC_IF_GCC_ELSE(decltype(nconstIndex)::value, nconstIndex())>(tc_move_if_owned(m_idx))
					)
				)
			};

			inline auto constexpr fn_sum = [](auto const... n) noexcept {
				return tc::as_unsigned((0 + ... + n));
			};
			template<auto N>
			auto constexpr fn_times_const = [](std::size_t const n) noexcept {
				return n * N;
			};
			inline auto constexpr fn_compute_join_tuple_size = [](auto const&... rng) MAYTHROW{
				return tc::compute_range_adaptor_size<fn_sum>(rng...);
			};
		}
		using no_adl::fn_join_tuple_dereference_index;
	}

	namespace join_adaptor_adl {
		template<typename Sink, bool bReverse>
		struct join_sink;

		template<typename Sink>
		struct join_sink<Sink, /*bReverse*/false> {
			static_assert(tc::decayed<Sink>);
			TC_NO_UNIQUE_ADDRESS Sink m_sink;

			template<typename Rng>
			TC_DEBUGINLINE constexpr auto operator()(Rng&& rng) const& return_decltype_MAYTHROW(
				tc::for_each(tc_move_if_owned(rng), m_sink)
			)

			template<typename SubRngRng, TC_ENABLE_SFINAE>
			constexpr auto chunk(SubRngRng&& rngrng) const& return_decltype_MAYTHROW(
				TC_SFINAE_VALUE(m_sink).chunk(tc::join(tc_move_if_owned(rngrng)))
			)
		};

		template<typename Sink>
		struct join_sink<Sink, /*bReverse*/true> {
			static_assert(tc::decayed<Sink>);
			TC_NO_UNIQUE_ADDRESS Sink m_sink;

			template<typename Rng>
			constexpr auto operator()(Rng&& rng) const& return_decltype_MAYTHROW(
				tc::for_each(tc::reverse(tc_move_if_owned(rng)), m_sink)
			)
		};

		template<typename RngRng, join_adaptor_detail::join_power = join_adaptor_detail::compute_join_power<RngRng>()>
		struct join_adaptor;

		template<typename RngRng>
		struct [[nodiscard]] join_adaptor<RngRng, join_adaptor_detail::join_generator> : tc::generator_range_adaptor<RngRng> {
			using tc::generator_range_adaptor<RngRng>::generator_range_adaptor;

			template<typename Sink, bool bReverse>
			TC_DEBUGINLINE static constexpr auto adapted_sink(Sink&& sink, tc::constant<bReverse>) noexcept {
				return join_sink<tc::decay_t<Sink>, bReverse>{tc_move_if_owned(sink)};
			}

			constexpr auto size() const& noexcept(tc::has_nothrow_size<RngRng> && join_adaptor_detail::all_has_nothrow_size<RngRng>)
				// All involved ranges need to be sized.
				requires tc::has_size<RngRng> && join_adaptor_detail::all_has_size<RngRng>
					// And either RngRng is constexpr-sized or all in RngRng have the same constexpr size, to make it O(1).
					&& (tc::has_constexpr_size<RngRng> || requires { decltype(join_adaptor_detail::common_output_constexpr_size<RngRng>())::value; })
			{
				if constexpr (tc::tuple_range<RngRng>) {
					return tc_force_apply(join_adaptor_detail::no_adl::fn_compute_join_tuple_size, this->base_range());
				} else if constexpr (requires { decltype(join_adaptor_detail::common_output_constexpr_size<RngRng>())::value; }) {
					return tc::compute_range_adaptor_size<join_adaptor_detail::no_adl::fn_times_const<decltype(join_adaptor_detail::common_output_constexpr_size<RngRng>())::value>>(this->base_range());
				} else {
					// The accumulate is O(1) as there are constexpr sized many elements in the base range.
					return tc::accumulate(tc::transform(this->base_range(), tc::fn_size_raw()), tc::make<std::size_t>(0), tc::fn_assign_plus());
				}
			}

			constexpr auto size_linear() const& MAYTHROW {
				return tc::accumulate(tc::transform(this->base_range(), tc::fn_size_linear_raw()), tc::make<std::size_t>(0), tc::fn_assign_plus());
			}

			template<typename Self, std::enable_if_t<tc::reference_derived_from<Self, join_adaptor>>* = nullptr> // use terse syntax when Xcode supports https://cplusplus.github.io/CWG/issues/2369.html
			friend auto range_output_t_impl(Self&&) TC_UNEVALUATED -> boost::mp11::mp_unique<boost::mp11::mp_flatten<tc::mp_transform<tc::range_output_t, tc::range_output_t<decltype(std::declval<Self>().base_range())>>>> {}
			
			template<typename RangeReturn, tc::reference_derived_from<join_adaptor> Self, auto n> requires tc::tuple_range<RngRng> && join_adaptor_detail::all_tuple_range<RngRng>
			friend constexpr decltype(auto) at_impl(std::type_identity<RangeReturn>, Self&& self, tc::constant<n>) noexcept {
				static_assert(0 <= n);
				if constexpr (n < decltype(tc_unwrap_temporary(self).size())::value) {
					auto constexpr mapping = join_adaptor_detail::tuple_index_mapping<RngRng, tc::constexpr_size<tc::remove_ref_temporary_t<Self>>()>;
					return tc::at<RangeReturn>(
						tc::at(tc_rewrap_temporary(Self, tc_unwrap_temporary(tc_move_if_owned(self)).base_range()), tc::constant<mapping[n].m_nRng>()),
						tc::constant<mapping[n].m_nRngElement>()
					);
				} else {
					return RangeReturn::pack_no_element(tc_unwrap_temporary(tc_move_if_owned(self)));
				}
			}
		};
	}
	using join_adaptor_adl::join_adaptor;

	namespace join_end_index_adl {
		struct join_end_index final {
			friend bool constexpr operator==(join_end_index const&, join_end_index const&) = default;
		};
	}

	namespace no_adl {
		struct fn_join_tuple_index final {
			template<typename ... Rng>
			auto operator()(Rng&&...) const& noexcept -> std::type_identity<std::variant<tc::index_t<Rng>..., join_end_index_adl::join_end_index>> {
				return {};
			}
		};
	}
}

template<typename RngRng>
struct tc_join_tuple_index_range_interface_params final : tc_index_range_interface_params<
	/*Derived*/tc::join_adaptor<RngRng, tc::join_adaptor_detail::join_tuple_iterator>,
	/*Index*/typename decltype(tc_force_apply(tc::no_adl::fn_join_tuple_index(), std::declval<RngRng>()))::type
> {};

namespace tc {
	namespace join_adaptor_adl {
		template<typename RngRng>
		struct [[nodiscard]] join_adaptor<RngRng, join_adaptor_detail::join_tuple_iterator>
			: join_adaptor<RngRng, join_adaptor_detail::join_generator>
			, tc::no_adl::range_iterator_from_index<tc_join_tuple_index_range_interface_params<RngRng>>
		{
			static_assert(1 < tc::constexpr_size<RngRng>());
		private:
			TC_DEFINE_THIS_TYPE;

			static auto constexpr c_nTupleSize = tc::constexpr_size<RngRng>;
			using index_seq = std::make_index_sequence<c_nTupleSize>;
			using index_seq_plus_one = std::make_index_sequence<c_nTupleSize + 1>;
			using distance_to_index_t = boost::mp11::mp_apply<tc::common_type_t, tc::mp_transform<tc::distance_to_index_t, tc::range_output_t<RngRng>>>;

		public:
			using typename this_type::range_iterator_from_index::tc_index;
			static consteval bool c_bHasStashingIndex() noexcept {
				return boost::mp11::mp_any_of<
					tc::range_output_t<RngRng>, tc::mp_chained<tc::has_stashing_index, std::remove_reference_t>::template fn
				>::value;
			}
			friend auto prefers_for_each_impl(join_adaptor const&) TC_UNEVALUATED -> tc::constant<true>;


			using join_adaptor<RngRng, join_adaptor_detail::join_power::generator>::join_adaptor;

		private:
			struct fn_assign_begin_if_non_empty {
				join_adaptor const& m_self;
				tc_index& m_idx;

				template<std::size_t n>
				constexpr auto operator()(tc::constant<n> nconstIndex) const& noexcept {
					decltype(auto) baserng = tc::at<nconstIndex()>(m_self.base_range_best_access());
					auto baseidx = tc::begin_index(baserng);
					if constexpr (requires { requires 0 < tc::constexpr_size<decltype(baserng)>(); }) {
						tc::emplace<n>(m_idx, tc_move(baseidx));
						return tc::constant<tc::break_>();
					} else if (tc::at_end_index(baserng, baseidx)) {
						return tc::continue_;
					} else {
						tc::emplace<n>(m_idx, tc_move(baseidx));
						return tc::break_;
					}
				}
			};

			template<int IndexFrom>
			constexpr void assign_next_begin_index(tc_index& idx) const& noexcept {
				if(tc::continue_ == tc::for_each(tc::make_integer_sequence<std::size_t, IndexFrom, c_nTupleSize>(), fn_assign_begin_if_non_empty{*this, idx})) {
					tc::emplace<c_nTupleSize>(idx);
				}
			}

			TC_STATIC_FINAL_MOD(constexpr, begin_index)() const& noexcept -> tc_index {
				tc_index idx;
				assign_next_begin_index<0>(idx);
				return idx;
			}

			TC_STATIC_FINAL_MOD(constexpr, end_index)() const& noexcept -> tc_index {
				return tc_index(std::in_place_index<c_nTupleSize>);
			}

			TC_STATIC_FINAL_MOD(constexpr, at_end_index)(tc_index const& idx) const& noexcept -> bool {
				return c_nTupleSize == idx.index();
			}

			TC_STATIC_FINAL_MOD_FORWARD(constexpr, dereference_index)(TC_EXPLICIT_THIS auto&& self, auto&& idx) return_specifier_MAYTHROW(
				-> decltype(auto),
				tc::invoke_with_constant<index_seq>(
					join_adaptor_detail::fn_join_tuple_dereference_index<decltype(self), decltype(idx)>{tc_move_if_owned(self), tc_move_if_owned(idx)},
					idx.index()
				)
			)

			TC_STATIC_FINAL_MOD(constexpr, increment_index)(tc_index& idx) const& noexcept -> void {
				_ASSERTE(!this->at_end_index(idx));

				tc::invoke_with_constant<index_seq>(
					[&](auto const nconstIndex) noexcept {
						decltype(auto) baserng = tc::at<nconstIndex()>(this->base_range_best_access());
						auto& baseidx = tc::get<nconstIndex()>(idx);
						tc::increment_index(baserng, baseidx);
						if(tc::at_end_index(baserng, baseidx)) {
							assign_next_begin_index<nconstIndex()+1>(idx);
						}
					},
					idx.index()
				);
			}

			template<auto Index>
			constexpr void assign_end_index(tc_index& idx) const& noexcept {
				static_assert(0 <= Index && Index < c_nTupleSize);
				tc::emplace<Index>(idx, tc::end_index(tc::at<Index>(this->base_range_best_access())));
			}

			TC_STATIC_FINAL_MOD(constexpr, decrement_index)(tc_index& idx) const& noexcept -> void
				requires join_adaptor_detail::all_has_decrement_index<RngRng>
					&& join_adaptor_detail::all_has_end_index<RngRng>
					&& tc::is_equality_comparable<tc_index>::value
			{
				auto const decrement = [&](auto const nconstIndex) noexcept {
					if constexpr(c_nTupleSize == nconstIndex()) {
						assign_end_index<nconstIndex() - 1>(idx);
						return tc::continue_;
					} else {
						auto& idxCurrent = tc::get<nconstIndex()>(idx);
						if constexpr(0 == nconstIndex()) {
							_ASSERTE(tc::begin_index(tc::front(this->base_range_best_access())) != idxCurrent);
						} else if(tc::begin_index(tc::at<nconstIndex()>(this->base_range_best_access())) == idxCurrent) {
							assign_end_index<nconstIndex() - 1>(idx);
							return tc::continue_;
						}
						// Remember early out above
						tc::decrement_index(tc::at<nconstIndex()>(this->base_range_best_access()), idxCurrent);
						return tc::break_;
					}
				};
				tc::invoke_with_constant<index_seq_plus_one>(
					[&](auto const nconstIndexStart) noexcept {
						tc::for_each(tc::make_reverse_integer_sequence<int, 0, nconstIndexStart() + 1>(), decrement);
					},
					idx.index()
				);
			}

			TC_STATIC_FINAL_MOD(constexpr, advance_index)(tc_index& idx, distance_to_index_t d) const& noexcept -> void
				requires join_adaptor_detail::all_has_distance_to_index<RngRng>
					&& join_adaptor_detail::all_has_end_index<RngRng>
					&& join_adaptor_detail::all_has_advance_index<RngRng>
			{
				if(d < 0) {
					auto const rewind = [&](auto const nconstIndex) noexcept {
						if constexpr(c_nTupleSize == nconstIndex()) {
							assign_end_index<nconstIndex() - 1>(idx);
							return tc::constant<tc::continue_>();
						} else {
							decltype(auto) baserng = tc::at<nconstIndex()>(this->base_range_best_access());
							auto& baseidx = tc::get<nconstIndex()>(idx);
							if constexpr(0 == nconstIndex()) {
								tc::advance_index(baserng, baseidx, d);
							} else {
								auto const dToBegin = tc::distance_to_index(baserng, baseidx, tc::begin_index(baserng));

								if(!(d < dToBegin)) {
									tc::advance_index(baserng, baseidx, d);
									return tc::break_;
								} else {
									d -= dToBegin;
									assign_end_index<nconstIndex() - 1>(idx);
									return tc::continue_;
								}
							}
						}
					};
					tc::invoke_with_constant<index_seq_plus_one>(
						[&](auto const nconstIndexStart) noexcept {
							tc::for_each(tc::make_reverse_integer_sequence<int, 0, nconstIndexStart() + 1>(), rewind);
						},
						idx.index()
					);
				} else {
					auto const advance = [&](auto const nconstIndex) noexcept {
						decltype(auto) baserng = tc::at<nconstIndex()>(this->base_range_best_access());
						auto& baseidx = tc::get<nconstIndex()>(idx);
						if constexpr(nconstIndex() == tc::as_unsigned(c_nTupleSize-1)) {
							tc::advance_index(baserng, baseidx, d);
							if(tc::at_end_index(baserng, baseidx)) {
								tc::emplace<c_nTupleSize>(idx);
							}
						} else {
							auto const dToEnd = tc::distance_to_index(baserng, baseidx, tc::end_index(baserng));
							if(d < dToEnd) {
								tc::advance_index(baserng, baseidx, d);
								return tc::break_;
							} else {
								d -= dToEnd;
								tc::emplace<nconstIndex() + 1>(idx, tc::begin_index(tc::at<nconstIndex() + 1>(this->base_range_best_access())));
								return tc::continue_;
							}
						}
					};
					tc::invoke_with_constant<index_seq_plus_one>(
						[&](auto const nconstIndexStart) noexcept {
							tc::for_each(tc::make_integer_sequence<std::size_t, nconstIndexStart(), c_nTupleSize>(), advance);
						},
						idx.index()
					);
				}
			}

			TC_STATIC_FINAL_MOD(constexpr, distance_to_index)(tc_index const& idxLhs, tc_index const& idxRhs) const& noexcept -> distance_to_index_t
				requires join_adaptor_detail::all_has_distance_to_index<RngRng>
					&& join_adaptor_detail::all_has_end_index<RngRng>
			{
				if(idxLhs.index() == idxRhs.index()) {
					return tc::invoke_with_constant<index_seq_plus_one>(
						[&](auto const nconstIndex) noexcept -> distance_to_index_t {
							if constexpr(nconstIndex() == c_nTupleSize) {
								return 0;
							} else {
								return tc::distance_to_index(tc::at<nconstIndex()>(this->base_range_best_access()), tc::get<nconstIndex()>(idxLhs), tc::get<nconstIndex()>(idxRhs));
							}
						},
						idxLhs.index()
					);
				} else {
					auto positive_distance = [&](tc_index const& lhs, tc_index const& rhs) noexcept -> distance_to_index_t {
						tc_return_cast(tc::accumulate(
							tc::transform(
								tc::iota(lhs.index() + 1, rhs.index()),
								[&](auto const nIndex) noexcept {
									return tc::invoke_with_constant<index_seq>(
										[&](auto const nconstIndex) noexcept { return tc::make<distance_to_index_t>(tc::size_raw(tc::at<nconstIndex()>(this->base_range_best_access()))); },
										nIndex
									);
								}
							),
							tc::invoke_with_constant<index_seq>(
								[&](auto const nconstIndex) noexcept -> distance_to_index_t {
									return tc::distance_to_index(tc::at<nconstIndex()>(this->base_range_best_access()), tc::get<nconstIndex()>(lhs), tc::end_index(tc::at<nconstIndex()>(this->base_range_best_access())));
								},
								lhs.index()
							) +
							tc::invoke_with_constant<index_seq_plus_one>(
								[&](auto const nconstIndex) noexcept -> distance_to_index_t {
									if constexpr(nconstIndex() == c_nTupleSize) {
										return 0;
									} else {
										return tc::distance_to_index(tc::at<nconstIndex()>(this->base_range_best_access()), tc::begin_index(tc::at<nconstIndex()>(this->base_range_best_access())), tc::get<nconstIndex()>(rhs));
									}
								},
								rhs.index()
							),
							tc::fn_assign_plus()
						));
					};

					if(idxLhs.index() < idxRhs.index()) {
						return positive_distance(idxLhs, idxRhs);
					} else {
						return -positive_distance(idxRhs, idxLhs);
					}
				}
			}
		};

		template<typename RngRng>
		struct [[nodiscard]] join_adaptor<RngRng, join_adaptor_detail::join_range_iterator>
			: join_adaptor<RngRng, join_adaptor_detail::join_generator>
			, tc::range_iterator_from_index<
				join_adaptor<RngRng>,
				tc::tuple<
					tc::index_t<std::remove_reference_t<RngRng>>,
					tc::index_t<std::remove_reference_t<std::iter_reference_t<tc::iterator_t<RngRng>>>>
				>
			>
		{
		private:
			TC_DEFINE_THIS_TYPE;
			using RngInner = std::remove_reference_t<std::iter_reference_t<tc::iterator_t<RngRng>>>;
		public:
			using typename this_type::range_iterator_from_index::tc_index;

			static consteval bool c_bHasStashingIndex() noexcept { return tc::has_stashing_index<RngInner>::value; }
			friend auto prefers_for_each_impl(join_adaptor const&) TC_UNEVALUATED -> tc::constant<true>;

		private:
			constexpr tc::index_t<RngInner> find_valid_index(tc::index_t<std::remove_reference_t<RngRng>>& idxFirst) const& noexcept {
				while (!tc::at_end_index(this->base_range(), idxFirst)) {
					decltype(auto) rngSecond = tc::dereference_index(this->base_range_best_access(), idxFirst);
					auto idxSecond = tc::begin_index(rngSecond);
tc_disable_warnings_begin(((MSVC)(4127))) // conditional expression is constant
					if(
						requires { requires 0 < tc::constexpr_size<RngInner>(); } ||
						!tc::at_end_index(rngSecond, idxSecond)
					) {
						return idxSecond;
					}
tc_disable_warnings_end
					tc::increment_index(this->base_range(), idxFirst);
				}
				return {};
			}
		public:
			using join_adaptor<RngRng, join_adaptor_detail::join_power::generator>::join_adaptor;

		private:
			TC_STATIC_FINAL_MOD(constexpr, begin_index)() const& noexcept -> tc_index {
				auto idxFirst = this->base_begin_index();
				auto idxSecond = requires { requires 0 < tc::constexpr_size<RngRng>() && 0 < tc::constexpr_size<RngInner>(); }
					? tc::begin_index(tc::dereference_index(this->base_range_best_access(), idxFirst))
					: find_valid_index(idxFirst);
				return { tc_move(idxFirst), tc_move(idxSecond) };
			}

			TC_STATIC_FINAL_MOD(constexpr, end_index)() const& noexcept -> tc_index requires tc::has_end_index<std::remove_reference_t<RngRng>> {
				return { this->base_end_index(), {} };
			}

			TC_STATIC_FINAL_MOD(constexpr, at_end_index)(tc_index const& idx) const& noexcept -> bool {
				return tc::at_end_index(this->base_range(), tc::at<0>(idx));
			}

			TC_STATIC_FINAL_MOD(constexpr, increment_index)(tc_index& idx) const& noexcept -> void {
				_ASSERTE(!tc::at_end_index(this->base_range(), tc::at<0>(idx)));
				tc_auto_cref(rngSecond, tc::dereference_index(this->base_range(), tc::at<0>(idx)));
				tc::increment_index(rngSecond, tc::at<1>(idx));
				if (tc::at_end_index(rngSecond, tc::at<1>(idx))) {
					tc::increment_index(this->base_range(), tc::at<0>(idx));
					tc::at<1>(idx) = find_valid_index(tc::at<0>(idx));
				}
			}

			TC_STATIC_FINAL_MOD(constexpr, decrement_index)(tc_index& idx) const& noexcept -> void
				requires tc::has_decrement_index<std::remove_reference_t<RngRng>>
					&& tc::has_end_index<RngInner>
					&& tc::has_decrement_index<RngInner>
			{
				auto const funcReverseFindValidIndex = [&]() noexcept {
					for (;;) {
						tc::decrement_index(this->base_range(), tc::at<0>(idx));
						decltype(auto) rngSecond = tc::dereference_index(this->base_range_best_access(), tc::at<0>(idx));
						tc::at<1>(idx) = tc::end_index(rngSecond);
						if (tc::begin_index(rngSecond) != tc::at<1>(idx)) {
							tc::decrement_index(rngSecond, tc::at<1>(idx));
							break;
						}
					}
				};
				if(tc::at_end_index(this->base_range(), tc::at<0>(idx))) {
					funcReverseFindValidIndex();
				} else {
					tc_auto_cref(rngSecond, tc::dereference_index(this->base_range(), tc::at<0>(idx)));
					if(tc::begin_index(rngSecond) == tc::at<1>(idx)) {
						funcReverseFindValidIndex();
					} else {
						tc::decrement_index(rngSecond, tc::at<1>(idx));
					}
				}
			}

			TC_STATIC_FINAL_MOD_FORWARD(
				TC_FWD(template<typename Self, typename Index> constexpr),
				dereference_index
			)(TC_EXPLICIT_THIS Self&& self, Index&& idx) return_decltype_allow_xvalue_MAYTHROW(
				tc::dereference_index(
					tc::dereference_index(tc_move_if_owned(self).base_range(), tc::at<0>(tc_move_if_owned(idx))),
					tc::at<1>(tc_move_if_owned(idx))
				)
			)

			constexpr auto distance_to_last_begin(tc_index const& idx) const& noexcept {
				if(tc::at_end_index(this->base_range(), tc::at<0>(idx))) {
					using InnerRng = tc::auto_cref_t<decltype(tc::dereference_index(this->base_range(), tc::at<0>(idx)))>;
					return tc::make<decltype(tc::distance_to_index(std::declval<InnerRng&>(), tc::begin_index(std::declval<InnerRng&>()), tc::at<1>(idx)))>(0);
				} else {
					tc_auto_cref(rngSecond, tc::dereference_index(this->base_range(), tc::at<0>(idx)));
					return tc::distance_to_index(rngSecond, tc::begin_index(rngSecond), tc::at<1>(idx));
				}
			}

			TC_STATIC_FINAL_MOD(constexpr, advance_index)(tc_index& idx, auto const d) const& MAYTHROW -> void
				requires tc::has_constexpr_size<RngInner>
					&& tc::has_advance_index<std::remove_reference_t<RngRng>>
					&& tc::has_advance_index<RngInner>
					&& tc::has_distance_to_index<RngInner>
			{
				if(0 == tc::constexpr_size<RngInner>()) {
					_ASSERTEQUAL(d, 0);
				} else {
					auto const div = tc::idivmod(distance_to_last_begin(idx) + d, tc::constexpr_size<RngInner>(), tc::roundFLOOR);
					tc::advance_index(this->base_range(), tc::at<0>(idx), div.quot);
					if(tc::at_end_index(this->base_range(), tc::at<0>(idx))) {
						tc::renew_value(tc::at<1>(idx));
						_ASSERTEQUAL(div.rem, 0);
					} else {
						decltype(auto) rngSecond = tc::dereference_index(this->base_range_best_access(), tc::at<0>(idx));
						tc::at<1>(idx) = tc::begin_index(rngSecond);
						tc::advance_index(rngSecond, tc::at<1>(idx), div.rem);
					}
				}
			}

			TC_STATIC_FINAL_MOD(constexpr, distance_to_index)(tc_index const& idxLhs, tc_index const& idxRhs) const& MAYTHROW
				requires tc::has_constexpr_size<RngInner>
					&& tc::has_distance_to_index<std::remove_reference_t<RngRng>>
					&& tc::has_distance_to_index<RngInner>
			{
				return tc::distance_to_index(this->base_range(), tc::at<0>(idxLhs), tc::at<0>(idxRhs))*tc::constexpr_size<RngInner>()
					+ (distance_to_last_begin(idxRhs) - distance_to_last_begin(idxLhs));
			}

		public:
			static constexpr auto element_base_index(tc_index const& idx) noexcept {
				return tc::at<0>(idx);
			}
		};
	}

	template<typename RngRng, tc::join_adaptor_detail::join_power join_>
	constexpr auto enable_empty_msvc_workaround<tc::join_adaptor<RngRng, join_>> = tc::empty_type<tc::generator_range_adaptor<RngRng>>;

	template<typename RngRng>
	auto constexpr enable_stable_index_on_move<join_adaptor<RngRng, join_adaptor_detail::join_tuple_iterator>> = join_adaptor_detail::all_stable_index_on_move<RngRng>;
	template<typename RngRng>
	auto constexpr enable_stable_index_on_move<join_adaptor<RngRng, join_adaptor_detail::join_range_iterator>>
		// When `RngRng` is borrowed, we can definitely provide stable indices, as moving the join_adaptor doesn't affect the validity at all.
		// If `RngRng` is merely `stable_index_on_move`, we do not have the guarantee:
		// Consider `join(inplace_vector(array<int>))`: `inplace_vector` has `stable_index_on_move` (the indices are integers, not pointers),
		// but moving the `join_adaptor` invalidates the inner index into the `array<int>`, as that's a pointer.
		//
		// Ideally, we'd have two traits: "stable index on move because we don't move elements" (e.g. `tc::vector`),
		// and "stable index on move because our indices don't care about moving elements" (e.g. `tc::inplace_vector`).
		// The first trait is the condition we'd need here.
		//
		// For now, we are just more conservative than necessary.
		= tc::borrowed_range<RngRng>;

	namespace join_default {
		template<typename RngRng>
		TC_DEBUGINLINE constexpr join_adaptor<RngRng> join_impl(RngRng&& rngrng) noexcept {
			return {aggregate_tag, tc_move_if_owned(rngrng)};
		}

		template<typename RngRng> requires (0 == tc::constexpr_size<RngRng>())
		TC_DEBUGINLINE constexpr tc::empty_range join_impl(RngRng&&) noexcept {
			return {};
		}

		template<typename RngRng> requires tc::tuple_range<RngRng> && (1 == tc::constexpr_size<RngRng>())
		TC_DEBUGINLINE constexpr decltype(auto) join_impl(RngRng&& rng) noexcept {
			return tc::at<0>(tc_move_if_owned(rng));
		}
	}

	TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(join)
}
