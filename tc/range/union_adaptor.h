// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../base/modified.h"
#include "../algorithm/compare.h"
#include "../algorithm/algorithm.h"
#include "range_adaptor.h"
#include "meta.h"

namespace tc {
	namespace union_adaptor_detail::no_adl {
		template<typename Sink, bool bDisjoint>
		struct union_adaptor_sink {
			TC_NO_UNIQUE_ADDRESS Sink const m_sink;

			constexpr auto operator()(interleave_2_detail::lhs_tag_t, auto&& lhs) const& MAYTHROW {
				return tc_invoke(m_sink, tc_move_if_owned(lhs));
			}
			constexpr auto operator()(interleave_2_detail::rhs_tag_t, auto&& rhs) const& MAYTHROW {
				return tc_invoke(m_sink, tc_move_if_owned(rhs));
			}
			constexpr auto operator()(interleave_2_detail::lhsrhs_tag_t, auto&& lhs, tc::unused) const& MAYTHROW {
				if constexpr(bDisjoint) {
					_ASSERTFALSE;
				}
				return tc_invoke(m_sink, tc_move_if_owned(lhs));
			}
		};
	}

	namespace union_adaptor_adl {

		template<
			typename Comp,
			typename Rng0,
			typename Rng1,
			bool bDisjoint = false,
			bool bHasIterator = tc::ranges_with_common_reference<Rng0, Rng1>
		>
		struct union_adaptor;

		template<typename Comp, typename Rng0, typename Rng1, bool bDisjoint>
		struct [[nodiscard]] union_adaptor<Comp, Rng0, Rng1, bDisjoint, false>
		{
			TC_NO_UNIQUE_ADDRESS tc::tuple<
				tc::range_adaptor_base_range< Rng0 >,
				tc::range_adaptor_base_range< Rng1 >
			> m_tupleadaptbaserng;

		protected:
			TC_NO_UNIQUE_ADDRESS Comp m_comp;

		public:
			template<typename Rhs0, typename Rhs1, typename Comp2>
			explicit constexpr union_adaptor(Rhs0&& rhs0, Rhs1&& rhs1, Comp2&& comp) noexcept
				: m_tupleadaptbaserng{{
					{{aggregate_tag, tc_move_if_owned(rhs0)}},
					{{aggregate_tag, tc_move_if_owned(rhs1)}}
				}},
				m_comp(tc_move_if_owned(comp))
			{}

		public:
			template<tc::reference_derived_from<union_adaptor> Self, typename Sink>
			friend constexpr auto for_each_impl(Self&& self, Sink&& sink) return_MAYTHROW(
				interleave_2_detail::internal_interleave_2(
					tc::at<0>(tc_move_if_owned(self).m_tupleadaptbaserng).base_range(),
					tc::at<1>(tc_move_if_owned(self).m_tupleadaptbaserng).base_range(),
					tc_move_if_owned(self).m_comp,
					union_adaptor_detail::no_adl::union_adaptor_sink<Sink, bDisjoint>{tc_move_if_owned(sink)}
				)
			)

			template<typename Self, std::enable_if_t<tc::reference_derived_from<Self, union_adaptor>>* = nullptr> // use terse syntax when Xcode supports https://cplusplus.github.io/CWG/issues/2369.html
			friend auto range_output_t_impl(Self&&) TC_UNEVALUATED -> boost::mp11::mp_unique<boost::mp11::mp_append<
				tc::range_output_t<decltype(tc::at<0>(std::declval<Self>().m_tupleadaptbaserng).base_range())>,
				tc::range_output_t<decltype(tc::at<1>(std::declval<Self>().m_tupleadaptbaserng).base_range())>
			>> {}

			template<tc::reference_derived_from<union_adaptor> Self, typename Sink>
			friend constexpr auto for_each_reverse_impl(Self&& self, Sink&& sink) return_MAYTHROW(
				interleave_2_detail::internal_interleave_2(
					tc::reverse(tc::at<0>(tc_move_if_owned(self).m_tupleadaptbaserng).base_range()),
					tc::reverse(tc::at<1>(tc_move_if_owned(self).m_tupleadaptbaserng).base_range()),
					tc::no_adl::SNegateComp<Comp>{tc_move_if_owned(self).m_comp},
					union_adaptor_detail::no_adl::union_adaptor_sink<Sink, bDisjoint>{tc_move_if_owned(sink)}
				)
			)
		};

		template<typename Index0, typename Index1>
		struct union_adaptor_index : tc::tuple<Index0, Index1> {
			// Inherit equality from tc::tuple
			std::weak_ordering m_order=std::weak_ordering::less; // dummy default value to make index default constructible
		};

		template<
			typename Comp,
			typename Rng0,
			typename Rng1,
			bool bDisjoint
		>
		struct [[nodiscard]] union_adaptor<Comp, Rng0, Rng1, bDisjoint, true> :
			union_adaptor<Comp, Rng0, Rng1, bDisjoint, false>,
			range_iterator_from_index<
				union_adaptor<Comp, Rng0, Rng1, bDisjoint, true>,
				union_adaptor_index<
					tc::index_t<std::remove_reference_t<
						Rng0
					>>,
					tc::index_t<std::remove_reference_t<
						Rng1
					>>
				>
			>
		{
		private:
			TC_DEFINE_THIS_TYPE;

		public:
			using typename this_type::range_iterator_from_index::tc_index;
			using union_adaptor<Comp, Rng0, Rng1, bDisjoint, false>::union_adaptor;

			static consteval bool c_bHasStashingIndex() noexcept {
				return tc::has_stashing_index<std::remove_reference_t<Rng0>>::value
					|| tc::has_stashing_index<std::remove_reference_t<Rng1>>::value;
			}
			friend auto prefers_for_each_impl(union_adaptor const&) TC_UNEVALUATED -> tc::constant<true>;

		private:
			constexpr void find_order(tc_index& idx) const& noexcept {
				if (base_at_end_index<0>(idx)) {
					idx.m_order = base_at_end_index<1>(idx) ? std::weak_ordering::less : std::weak_ordering::greater;
				} else if (base_at_end_index<1>(idx)) {
					idx.m_order = std::weak_ordering::less;
				} else {
					idx.m_order = this->m_comp(base_dereference_index<0>(*this, idx), base_dereference_index<1>(*this, idx));
					if constexpr(bDisjoint) {
						_ASSERT(std::is_neq(idx.m_order));
					}
				}
			}

			template<int N>
			constexpr void base_increment_index(tc_index& idx) const& noexcept {
				tc::increment_index(tc::at<N>(this->m_tupleadaptbaserng).base_range(), tc::at<N>(idx));
			}

			template<int N>
			constexpr void base_decrement_index(tc_index& idx) const& noexcept {
				tc::decrement_index(tc::at<N>(this->m_tupleadaptbaserng).base_range(), tc::at<N>(idx));
			}

			template<int N>
			constexpr bool base_at_end_index(tc_index const& idx) const& noexcept {
				return tc::at_end_index(tc::at<N>(this->m_tupleadaptbaserng).base_range(), tc::at<N>(idx));
			}

			template<int N>
			constexpr bool base_at_begin_index(tc_index const& idx) const& noexcept {
				return tc::at<N>(idx) == tc::at<N>(this->m_tupleadaptbaserng).base_begin_index();
			}

			template<int N, typename Self, typename Index>
			static constexpr auto base_dereference_index(Self&& self, Index&& idx) return_decltype_MAYTHROW(
				tc::dereference_index(tc::at<N>(tc_move_if_owned(self).m_tupleadaptbaserng).base_range(), tc::at<N>(tc_move_if_owned(idx)))
			)

			TC_STATIC_FINAL_MOD(constexpr, at_end_index)(tc_index const& idx) const& noexcept -> bool {
				return std::is_lt(idx.m_order) && base_at_end_index<0>(idx);
			}

			TC_STATIC_FINAL_MOD(constexpr, begin_index)() const& noexcept -> tc_index {
				tc_index idx{{tc::at<0>(this->m_tupleadaptbaserng).base_begin_index(), tc::at<1>(this->m_tupleadaptbaserng).base_begin_index()}};
				find_order(idx);
				return idx;
			}

			TC_STATIC_FINAL_MOD_FORWARD(
				TC_FWD(template<typename Self, typename Index> constexpr),
				dereference_index
			)(TC_EXPLICIT_THIS Self&& self, Index&& idx) noexcept(
				noexcept(base_dereference_index<0>(tc_move_if_owned(self), tc_move_if_owned(idx))) &&
				noexcept(base_dereference_index<1>(tc_move_if_owned(self), tc_move_if_owned(idx)))
			) -> decltype(auto) {
				return tc_conditional_prvalue_as_val(
					std::is_lteq(idx.m_order),
					base_dereference_index<0>(tc_move_if_owned(self), tc_move_if_owned(idx)),
					base_dereference_index<1>(tc_move_if_owned(self), tc_move_if_owned(idx))
				);
			}

			TC_STATIC_FINAL_MOD(constexpr, end_index)() const& noexcept -> tc_index
				requires tc::has_end_index<Rng0> && tc::has_end_index<Rng1>
			{
				tc_index idx{{tc::at<0>(this->m_tupleadaptbaserng).base_end_index(), tc::at<1>(this->m_tupleadaptbaserng).base_end_index()}, std::weak_ordering::less};
				return idx;
			}

			TC_STATIC_FINAL_MOD(constexpr, increment_index)(tc_index& idx) const& noexcept -> void {
				if(std::is_lteq(idx.m_order)) {
					base_increment_index<0>(idx);
				}
				if(std::is_gteq(idx.m_order)) {
					base_increment_index<1>(idx);
				}

				find_order(idx);
			}

			TC_STATIC_FINAL_MOD(constexpr, decrement_index)(tc_index& idx) const& noexcept -> void
				requires tc::has_decrement_index<Rng0> && tc::has_decrement_index<Rng1>
			{
				if (base_at_begin_index<0>(idx)) {
					_ASSERTE(!base_at_begin_index<1>(idx));
					base_decrement_index<1>(idx);
					idx.m_order = std::weak_ordering::greater;
				} else if (base_at_begin_index<1>(idx)) {
					_ASSERTE(!base_at_begin_index<0>(idx));
					base_decrement_index<0>(idx);
					idx.m_order = std::weak_ordering::less;
				} else {
					auto idxOriginal = idx;
					base_decrement_index<0>(idx);
					base_decrement_index<1>(idx);
					idx.m_order = tc::negate(this->m_comp(base_dereference_index<0>(*this, idx), base_dereference_index<1>(*this, idx)));
					if(std::is_lt(idx.m_order)) {
						tc::at<1>(idx) = tc::at<1>(tc_move(idxOriginal));
					} else if(std::is_gt(idx.m_order)) {
						tc::at<0>(idx) = tc::at<0>(tc_move(idxOriginal));
					} else {
						_ASSERTDEBUG(std::is_eq(idx.m_order));
						_ASSERT(!bDisjoint);
					}
				}
			}

			// partition_point would be a more efficient customization point
			TC_STATIC_FINAL_MOD(constexpr, middle_point)(tc_index& idx, tc_index const& idxEnd) const& noexcept -> void
				requires tc::has_middle_point<Rng0> && tc::has_middle_point<Rng1>
			{
				if (tc::at<0>(idx) == tc::at<0>(idxEnd)) {
					tc::middle_point(tc::at<1>(this->m_tupleadaptbaserng).base_range(), tc::at<1>(idx), tc::at<1>(idxEnd));
					idx.m_order = std::weak_ordering::greater;
				} else {
					auto idx0Begin = tc::at<0>(idx);
					tc::middle_point(tc::at<0>(this->m_tupleadaptbaserng).base_range(), tc::at<0>(idx), tc::at<0>(idxEnd));
					auto&& ref0 = base_dereference_index<0>(*this, idx);
					tc::at<1>(idx) = tc::iterator_to_index<Rng1>(
						tc::lower_bound(
							tc::make_iterator(tc::at<1>(tc::as_mutable(this->m_tupleadaptbaserng)).base_range(), tc::at<1>(idx)),
							tc::make_iterator(tc::at<1>(tc::as_mutable(this->m_tupleadaptbaserng)).base_range(), tc::at<1>(idxEnd)),
							ref0,
							tc::greater_from_three_way([&](auto const& _1, auto const& _2) noexcept { return this->m_comp(_2, _1); })
						)
					);

					if (base_at_end_index<1>(idx)) {
						idx.m_order = std::weak_ordering::less;
					} else {
						auto&& ref1 = base_dereference_index<1>(*this, idx);

						idx.m_order = this->m_comp(ref0, ref1);
						_ASSERT(std::is_lteq(idx.m_order));

						if (std::is_eq(idx.m_order)) {
							auto idx0 = tc::at<0>(idx);
							decltype(tc::size_linear_raw(tc::at<0>(this->m_tupleadaptbaserng).base_range())) n = 0;
							while (idx0Begin != idx0) {
								tc::decrement_index(tc::at<0>(this->m_tupleadaptbaserng).base_range(), idx0);

								if (std::is_neq(this->m_comp(tc::dereference_index(tc::at<0>(this->m_tupleadaptbaserng).base_range(), idx0), ref1))) {
									_ASSERT(!bDisjoint);
									break;
								}
								++n;
							}
							while (0<n) {
								base_increment_index<1>(idx);
								--n;

								if (base_at_end_index<1>(idx) || std::is_lt(this->m_comp(ref0, base_dereference_index<1>(*this, idx)))) {
									idx.m_order = std::weak_ordering::less;
									break;
								}
							}
						}
					}
				}
			}
		};
	}
	using union_adaptor_adl::union_adaptor;

	template<typename Comp, typename Rng0, typename Rng1, bool bDisjoint>
	constexpr auto enable_stable_index_on_move<tc::union_adaptor<Comp, Rng0, Rng1, bDisjoint, true>>
		= tc::stable_index_on_move<Rng0> && tc::stable_index_on_move<Rng1>;

	template<typename T> requires tc::instance_tttaa<std::remove_reference_t<tc::subrange_arg_t<T>>, tc::union_adaptor>
	[[nodiscard]] constexpr auto split_union(T&& rngsubunion) noexcept { // make_tuple is noexcept(false); the rest of this should only throw bad_alloc
		return tc::make_tuple(
			tc::slice(tc::at<0>(tc_move_if_owned(rngsubunion).base_range().m_tupleadaptbaserng).base_range(), tc::at<0>(rngsubunion.begin_index()), tc::at<0>(rngsubunion.end_index())),
			tc::slice(tc::at<1>(tc_move_if_owned(rngsubunion).base_range().m_tupleadaptbaserng).base_range(), tc::at<1>(rngsubunion.begin_index()), tc::at<1>(rngsubunion.end_index()))
		);
	}

	template<typename Rng0, typename Rng1, typename Comp = tc::fn_compare>
	[[nodiscard]] constexpr auto union_range(Rng0&& rng0, Rng1&& rng1, Comp&& comp = Comp()) return_ctor_noexcept(
		TC_FWD(union_adaptor< tc::decay_t<Comp>, Rng0, Rng1, /*bDisjoint*/false>),
		(tc_move_if_owned(rng0), tc_move_if_owned(rng1), tc_move_if_owned(comp))
	)

	template<typename Rng0, typename Rng1, typename Comp = tc::fn_compare>
	[[nodiscard]] constexpr auto disjoint_union_range(Rng0&& rng0, Rng1&& rng1, Comp&& comp = Comp()) return_ctor_noexcept(
		TC_FWD(union_adaptor< tc::decay_t<Comp>, Rng0, Rng1, /*bDisjoint*/true>),
		(tc_move_if_owned(rng0), tc_move_if_owned(rng1), tc_move_if_owned(comp))
	)
}
