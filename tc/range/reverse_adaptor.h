// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../base/modified.h"
#include "../algorithm/size.h"
#include "range_adaptor.h"
#include "meta.h"
#include "subrange.h"

namespace tc {
	namespace reverse_adaptor_detail {
		namespace for_each_reverse_default {
			template<typename Rng, typename Sink>
			constexpr auto for_each_reverse_impl(Rng&& rng, Sink const sink) noexcept(
				noexcept(tc::begin_index(rng)) &&
				noexcept(tc::decrement_index(rng, tc::as_lvalue(tc::end_index(rng)))) &&
				noexcept(tc::yield(sink, tc::dereference_index(rng, tc::end_index(rng))))
			)
				-> tc::common_type_t<decltype(tc::yield(sink, tc::dereference_index(std::declval<Rng&>(), tc::as_lvalue(tc::begin_index(std::declval<Rng&>()))))), tc::constant<tc::continue_>>
			{
				auto const idxBegin = tc::begin_index(rng);
				auto idxEnd = tc::end_index(rng);
				while( idxBegin != idxEnd ) {
					tc::decrement_index(rng, idxEnd);
					tc_return_if_break(tc::yield(sink, tc::dereference_index(rng, idxEnd)))
				}
				return tc::constant<tc::continue_>();
			}
		}

		TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(for_each_reverse)

		namespace for_each_reverse_adl {
			template<tc::tuple_range Tuple, typename Sink,
				typename ReverseIndexList = tc::mp_integer_list<tc::make_reverse_integer_sequence<std::size_t, 0, tc::constexpr_size<Tuple>()>>
				TC_REQUIRES_CWG2369_WORKAROUND(tc::prefers_for_each<Tuple>)
			TC_DEBUGINLINE constexpr auto for_each_reverse_impl(adl_tag_t, Tuple&& tuple, Sink&& sink) return_decltype_MAYTHROW(
				for_each_detail::for_each_parameter_pack(ReverseIndexList(), for_each_adl::no_adl::tuple_range_sink<Tuple, tc::decay_t<Sink>>{tc_move_if_owned(tuple), tc_move_if_owned(sink)})
			)

			template<typename Sink>
			TC_DEBUGINLINE constexpr auto for_each_reverse_impl(adl_tag_t, std::nullopt_t, Sink const&) noexcept {
				return tc::constant<tc::continue_>();
			}
		}
	}

	namespace reverse_adaptor_adl {
		template<typename Rng, bool HasIterators = tc::range_with_iterators<Rng>>
		struct reverse_adaptor;

		template<typename Rng>
		struct [[nodiscard]] reverse_adaptor<Rng, false> : tc::range_adaptor_base_range<Rng>, tc::range_output_from_base_range {
			using tc::range_adaptor_base_range<Rng>::range_adaptor_base_range;

			template<tc::reference_derived_from<reverse_adaptor> Self, typename Sink>
			TC_DEBUGINLINE friend constexpr auto for_each_impl(Self&& self, Sink&& sink) return_MAYTHROW(
				reverse_adaptor_detail::for_each_reverse(tc_move_if_owned(self).base_range(), tc_move_if_owned(sink))
			)

			template<tc::reference_derived_from<reverse_adaptor> Self, typename Sink>
			TC_DEBUGINLINE friend constexpr auto for_each_reverse_impl(Self&& self, Sink&& sink) return_MAYTHROW(
				tc::for_each(tc_move_if_owned(self).base_range(), tc_move_if_owned(sink))
			)

			constexpr auto size() const& return_specifier_MAYTHROW(
				requires tc::has_size<Rng>,
				tc::compute_range_adaptor_size<std::identity{}>(this->base_range())
			)
		};

		template<typename Rng>
		struct [[nodiscard]] reverse_adaptor<Rng, true>
			: reverse_adaptor<Rng, false>
			, tc::range_iterator_from_index<
				reverse_adaptor<Rng>,
				std::optional<
					tc::index_t<std::remove_reference_t<
						Rng
					>>
				>
			>
		{
		private:
			TC_DEFINE_THIS_TYPE;

			static_assert(tc::has_decrement_index<std::remove_reference_t<Rng>>, "Base range must have bidirectional traversal or it cannot be reversed");

		public:
			using typename reverse_adaptor::range_iterator_from_index::tc_index;
			using reverse_adaptor<Rng, false>::reverse_adaptor;
			static consteval bool c_bHasStashingIndex() noexcept { return tc::has_stashing_index<std::remove_reference_t<Rng>>::value; }
			friend auto prefers_for_each_impl(reverse_adaptor const&) TC_UNEVALUATED -> tc::constant<true>;

		private:
			TC_STATIC_FINAL_MOD(constexpr, begin_index)() const& noexcept(
				noexcept(this->base_begin_index()) &&
				noexcept(tc::decrement_index(this->base_range(), tc::as_lvalue(this->base_end_index())))
			) -> tc_index {
				auto idx = this->base_end_index();
				if( this->base_begin_index() == idx ) {
					return std::nullopt;
				} else {
					tc::decrement_index(this->base_range(),idx);
					return idx;
				}
			}

			TC_STATIC_FINAL_MOD(constexpr, end_index)() const& noexcept -> tc_index {
				return std::nullopt;
			}

			TC_STATIC_FINAL_MOD(constexpr, at_end_index)(tc_index const& idx) const& noexcept -> bool {
				return !tc::make<bool>(idx);
			}

			TC_STATIC_FINAL_MOD(constexpr, increment_index)(tc_index& idx) const& noexcept(
				noexcept(this->base_begin_index()) &&
				noexcept(tc::decrement_index(this->base_range(),*idx))
			) -> void {
				if (this->base_begin_index() == *idx) {
					idx = std::nullopt;
				} else {
					tc::decrement_index(this->base_range(),*idx);
				}
			}

			TC_STATIC_FINAL_MOD(constexpr, decrement_index)(tc_index& idx) const& noexcept(
				noexcept(tc::increment_index(this->base_range(),*idx)) &&
				noexcept(this->base_begin_index())
			) -> void {
				if (idx) {
					tc::increment_index(this->base_range(),*idx);
				} else {
					idx = this->base_begin_index();
				}
			}

			TC_STATIC_FINAL_MOD_FORWARD(
				TC_FWD(template<typename Self, typename Index> constexpr),
				dereference_index
			)(TC_EXPLICIT_THIS Self&& self, Index&& idx) return_decltype_allow_xvalue_MAYTHROW(
				tc::dereference_index(tc_move_if_owned(self).base_range(), *tc_move_if_owned(idx))
			)

			TC_STATIC_FINAL_MOD(constexpr, distance_to_index)(tc_index const& idxLhs, tc_index const& idxRhs) const& noexcept(
				noexcept(tc::distance_to_index(this->base_range(), idxRhs ? *idxRhs : this->base_begin_index(), idxLhs ? *idxLhs : this->base_begin_index()))
			)
				requires tc::has_distance_to_index<std::remove_reference_t<Rng>>
			{
				return tc_modified(
					tc::distance_to_index(this->base_range(), idxRhs ? *idxRhs : this->base_begin_index(), idxLhs ? *idxLhs : this->base_begin_index()),
					if(!idxRhs) ++_;
					if(!idxLhs) --_;
				);
			}

			TC_STATIC_FINAL_MOD(constexpr, advance_index)(tc_index& idx, tc::distance_to_index_t<Rng> d) const& noexcept(
				noexcept(tc::advance_index(this->base_range(), *idx, d)) &&
				noexcept(this->base_begin_index()) &&
				noexcept(tc::decrement_index(this->base_range(), *idx))
			) -> void
				requires
					tc::has_advance_index<std::remove_reference_t<Rng>> &&
					tc::has_decrement_index<std::remove_reference_t<Rng>> &&
					tc::is_equality_comparable<tc_index>::value
			{
				if (idx) {
					tc::advance_index(this->base_range(),*idx, -(d-1));
					if (this->base_begin_index() == *idx) {
						idx = std::nullopt;
					} else {
						tc::decrement_index(this->base_range(),*idx);
					}
				} else {
					if (0 != d) {
						_ASSERT(d < 0);
						idx = this->base_begin_index();
						tc::advance_index(this->base_range(),*idx, -(d+1));
					}
				}
			}
		public:
			constexpr auto border_base_index(tc_index const& idx) const& noexcept(
				noexcept(tc::increment_index(this->base_range(), *std::declval<tc_index&>())) &&
				noexcept(this->base_begin_index())
			) {
				return idx ? tc_modified(*idx, tc::increment_index(this->base_range(),_)) : this->base_begin_index();
			}

			constexpr auto element_base_index(tc_index const& idx) const& noexcept {
				_ASSERTE(!this->at_end_index(idx));
				return *idx;
			}
		private:
			TC_STATIC_FINAL_MOD(constexpr, middle_point)(tc_index & idx, tc_index const& idxEnd ) const& noexcept(
				noexcept(tc::middle_point(this->base_range(), tc::as_lvalue(border_base_index(idxEnd)), border_base_index(idx)))
			) -> void requires tc::has_middle_point<Rng> {
				auto idxBeginBase = border_base_index(idxEnd);
				tc::middle_point(this->base_range(), idxBeginBase, border_base_index(idx));
				idx = idxBeginBase;
			}
		public:
			template<typename It> requires (!std::is_lvalue_reference<Rng>::value)
			constexpr auto take_inplace(It&& it) & return_decltype_noexcept(
				tc::drop_inplace</* bAllowLinear */false>(this->base_range(), it.border_base())
			)

			template<typename It> requires (!std::is_lvalue_reference<Rng>::value)
			constexpr auto drop_inplace(It&& it) & return_decltype_noexcept(
				tc::take_inplace(this->base_range(), it.border_base())
			)
		};
	}
	using reverse_adaptor_adl::reverse_adaptor;

	template<typename Rng>
	constexpr auto reverse(Rng&& rng) return_ctor_noexcept(
		tc::reverse_adaptor< Rng >,
		(aggregate_tag, tc_move_if_owned(rng))
	)
	
	template<typename Rng>
	constexpr auto enable_stable_index_on_move<tc::reverse_adaptor<Rng, true>> = tc::stable_index_on_move<Rng>;

	namespace generator_range_adl {
		template<typename Self, typename Sink, typename std::remove_reference_t<Self>::is_generator_range_adaptor* = nullptr>
		constexpr auto for_each_reverse_impl(Self&& self, Sink&& sink) return_decltype_MAYTHROW(
			tc::for_each(
				tc::reverse(tc_move_if_owned(self).base_range()),
				tc_move_if_owned(self).adapted_sink(tc_move_if_owned(sink), /*bReverse*/tc::constant<true>())
			)
		)
	}
}
