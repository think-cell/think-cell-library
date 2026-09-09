// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/functors.h"
#include "../base/utility.h"
#include "../algorithm/quantifier.h"
#include "../algorithm/element.h"
#include "../algorithm/size.h"
#include "../algorithm/empty.h"
#include "filter_adaptor.h"
#include "range_adaptor.h"
#include "reverse_adaptor.h"
#include "iota_range.h"

namespace tc {
	namespace zip_detail {
		constexpr auto base_begin_or_end_index(auto& rng, tc::constant</*bReverse*/false>) noexcept(noexcept(rng.base_begin_index())) -> decltype(auto) {
			return rng.base_begin_index();
		}

		constexpr auto base_begin_or_end_index(auto& rng, tc::constant</*bReverse*/true>) noexcept(noexcept(rng.base_end_index())) -> decltype(auto) {
			return rng.base_end_index();
		}
	}

	namespace zip_detail::no_adl {

		template<
			typename Self, typename Sink, bool bReverse,
			typename PrefixSeq = std::make_index_sequence<Self::generator_index()>,
			typename SuffixSeq = std::make_index_sequence<Self::c_nZipAdaptorFactors() - Self::generator_index() - 1>
		>
		struct zip_adaptor_sink;

		template<typename Self, typename Sink, bool bReverse, std::size_t... nPrefix/*=0,...,generator_index()-1*/, std::size_t... nSuffix/*=0,...,sizeof...(Rng)-generator_index()-2*/>
		struct zip_adaptor_sink<Self, Sink, bReverse, std::index_sequence<nPrefix...>, std::index_sequence<nSuffix...>> {
			using guaranteed_break_or_continue = std::conditional_t<
				std::same_as<tc::constant<tc::continue_>, tc::guaranteed_break_or_continue_t<Sink>>,
				tc::constant<tc::continue_>,
				tc::break_or_continue
			>;

		private:
			Self& m_self;
			TC_NO_UNIQUE_ADDRESS Sink const m_sink;
			tc::tuple<decltype(tc::at<nPrefix>(std::declval<Self&>().m_tupleadaptbaserng).base_begin_index())...> m_tplidxPrefix;
			tc::tuple<decltype(tc::at<sizeof...(nPrefix) + 1 + nSuffix>(std::declval<Self&>().m_tupleadaptbaserng).base_begin_index())...> m_tplidxSuffix;

			template<std::size_t n>
			TC_DEBUGINLINE constexpr decltype(auto) PrefixBase() const& noexcept {
				return tc::at<n>(m_self.m_tupleadaptbaserng);
			}

			template<std::size_t n>
			TC_DEBUGINLINE constexpr decltype(auto) SuffixBase() const& noexcept {
				return tc::at<sizeof...(nPrefix) + 1 + n>(m_self.m_tupleadaptbaserng);
			}

		public:
			constexpr zip_adaptor_sink(Self& self, auto&& sink) noexcept
			(
				((... && noexcept(zip_detail::base_begin_or_end_index(PrefixBase<nPrefix>(), tc::constant<bReverse>())) )) &&
				((... && noexcept(zip_detail::base_begin_or_end_index(SuffixBase<nSuffix>(), tc::constant<bReverse>())) ))
			)
				: m_self(self)
				, m_sink(tc_move_if_owned(sink))
				, m_tplidxPrefix{{ {zip_detail::base_begin_or_end_index(PrefixBase<nPrefix>(), tc::constant<bReverse>())}... }} // MAYTHROW
				, m_tplidxSuffix{{ {zip_detail::base_begin_or_end_index(SuffixBase<nSuffix>(), tc::constant<bReverse>())}... }} // MAYTHROW
			{}

			constexpr auto operator()(auto&& u) & noexcept(
				noexcept(tc::yield(
					m_sink,
					tc::dereference_index(PrefixBase<nPrefix>().base_range(), tc::at<nPrefix>(m_tplidxPrefix))...,
					tc_move_if_owned(u),
					tc::dereference_index(SuffixBase<nSuffix>().base_range(), tc::at<nSuffix>(m_tplidxSuffix))...
				)) &&
				(... && tc_conditional_noexcept(bReverse, noexcept(tc::decrement_index(std::declval<zip_adaptor_sink const&>().template PrefixBase<nPrefix>().base_range(), tc::at<nPrefix>(std::declval<zip_adaptor_sink&>().m_tplidxPrefix))))) &&
				(... && tc_conditional_noexcept(bReverse, noexcept(tc::decrement_index(std::declval<zip_adaptor_sink const&>().template SuffixBase<nSuffix>().base_range(), tc::at<nSuffix>(std::declval<zip_adaptor_sink&>().m_tplidxSuffix))))) &&
				(... && tc_conditional_noexcept(!bReverse, noexcept(tc::increment_index(std::declval<zip_adaptor_sink const&>().template PrefixBase<nPrefix>().base_range(), tc::at<nPrefix>(std::declval<zip_adaptor_sink&>().m_tplidxPrefix))))) &&
				(... && tc_conditional_noexcept(!bReverse, noexcept(tc::increment_index(std::declval<zip_adaptor_sink const&>().template SuffixBase<nSuffix>().base_range(), tc::at<nSuffix>(std::declval<zip_adaptor_sink&>().m_tplidxSuffix)))))
			) {
				if constexpr(bReverse) {
					(tc::decrement_index(PrefixBase<nPrefix>().base_range(), tc::at<nPrefix>(m_tplidxPrefix)), ...); // MAYTHROW
					(tc::decrement_index(SuffixBase<nSuffix>().base_range(), tc::at<nSuffix>(m_tplidxSuffix)), ...); // MAYTHROW
				}
				auto const boc = tc::yield(
					m_sink,
					tc::dereference_index(PrefixBase<nPrefix>().base_range(), tc::at<nPrefix>(m_tplidxPrefix))...,  // MAYTHROW
					tc_move_if_owned(u),
					tc::dereference_index(SuffixBase<nSuffix>().base_range(), tc::at<nSuffix>(m_tplidxSuffix))...  // MAYTHROW
				); // MAYTHROW
				if constexpr(!bReverse) {
					if( tc::continue_ == boc ) {
						(tc::increment_index(PrefixBase<nPrefix>().base_range(), tc::at<nPrefix>(m_tplidxPrefix)), ...); // MAYTHROW
						(tc::increment_index(SuffixBase<nSuffix>().base_range(), tc::at<nSuffix>(m_tplidxSuffix)), ...); // MAYTHROW
					}
				}
				return boc;
			}
#ifdef TC_CHECKS
			constexpr bool SameLength() const& noexcept(
				(... && tc_conditional_noexcept(bReverse, noexcept(tc::begin_index(std::declval<zip_adaptor_sink const&>().template PrefixBase<nPrefix>().base_range()) == tc::at<nPrefix>(std::declval<zip_adaptor_sink const&>().m_tplidxPrefix)))) &&
				(... && tc_conditional_noexcept(bReverse, noexcept(tc::begin_index(std::declval<zip_adaptor_sink const&>().template SuffixBase<nSuffix>().base_range()) == tc::at<nSuffix>(std::declval<zip_adaptor_sink const&>().m_tplidxSuffix)))) &&
				(... && tc_conditional_noexcept(!bReverse, noexcept(tc::at_end_index(std::declval<zip_adaptor_sink const&>().template PrefixBase<nPrefix>().base_range(), tc::at<nPrefix>(std::declval<zip_adaptor_sink const&>().m_tplidxPrefix))))) &&
				(... && tc_conditional_noexcept(!bReverse, noexcept(tc::at_end_index(std::declval<zip_adaptor_sink const&>().template SuffixBase<nSuffix>().base_range(), tc::at<nSuffix>(std::declval<zip_adaptor_sink const&>().m_tplidxSuffix)))))
			) {
				if constexpr(bReverse) {
					return ((tc::begin_index(PrefixBase<nPrefix>().base_range()) == tc::at<nPrefix>(m_tplidxPrefix)) && ...) // MAYTHROW
						&& ((tc::begin_index(SuffixBase<nSuffix>().base_range()) == tc::at<nSuffix>(m_tplidxSuffix)) && ...); // MAYTHROW
				} else {
					return (tc::at_end_index(PrefixBase<nPrefix>().base_range(), tc::at<nPrefix>(m_tplidxPrefix)) && ...) // MAYTHROW
						&& (tc::at_end_index(SuffixBase<nSuffix>().base_range(), tc::at<nSuffix>(m_tplidxSuffix)) && ...); // MAYTHROW
				}
			}
#endif
		};
	}

	namespace zip_detail {
		 // MSVC workaround: move lambdas out of zip_adaptor to shorten symbol names
		inline auto constexpr fn_base_begin_index = tc_mem_fn(.base_begin_index);
		inline auto constexpr fn_base_end_index = tc_mem_fn(.base_end_index);

		inline auto constexpr fn_increment_index = [](auto&& adaptbaserng, auto& baseidx) noexcept {
			tc::increment_index(adaptbaserng.base_range(), baseidx);
		};

		inline auto constexpr fn_decrement_index = [](auto&& adaptbaserng, auto& baseidx) noexcept {
			tc::decrement_index(adaptbaserng.base_range(), baseidx);
		};

		template<std::size_t n>
		auto constexpr fn_at_base_range = tc::chained(tc_fn_raw(tc::at<n>), tc_mem_fn(.base_range));

		template<bool c_bNothrow>
		inline auto constexpr fn_has_size = [](auto const& rng) noexcept {
			return tc::constant<c_bNothrow ? tc::has_nothrow_size<decltype(rng.base_range())> : tc::has_size<decltype(rng.base_range())>>{};
		};

		template<typename T>
		auto constexpr fn_size_raw = [](auto const& rng) return_MAYTHROW(
			tc::make<T>(tc::size_raw(rng.base_range()))
		);
	}

	namespace no_adl {
		template<typename...>
		struct smallest_numeric_type;

		template<typename A>
		struct smallest_numeric_type<A> {
			using type = A;
		};

		template<typename A, typename B, typename... Rest>
		struct smallest_numeric_type<A, B, Rest...>
			: smallest_numeric_type<std::conditional_t<std::numeric_limits<B>::max() < std::numeric_limits<A>::max(), B, A>, Rest...>
		{};

		template<typename... T>
		using smallest_numeric_type_t = typename smallest_numeric_type<T...>::type;

		template<typename T, typename ConstIndex, typename... Rng>
		using zip_adaptor_with_generator_forwarding_tuple_t = tc::mp_transform<
			std::add_rvalue_reference_t,
			boost::mp11::mp_replace_at<
				boost::mp11::mp_transform_if<
					TC_IS_RANGE_WITH_ITERATORS_WORKAROUND,
					tc::mp_chained<std::iter_reference_t, tc::iterator_t>::template fn, 
					tc::tuple<Rng...>
				>,
				ConstIndex, T
			>
		>;

		template<typename Rng, typename Self>
		using apply_cvref_to_base_range_t = decltype(std::declval<tc::apply_cvref_t<tc::range_adaptor_base_range<Rng>, Self>>().base_range());

		namespace trait_from_concept_workaround { // workaround Xcode14.1 segmentation fault
			template<typename Rng>
			using has_constexpr_size = tc::constant<tc::has_constexpr_size<Rng>>;
		}

		template<typename... Rng>
		struct [[nodiscard]] zip_adaptor</*HasIterator*/false, Rng...> : tc::enable_structured_bindings {
		protected:
			TC_NO_UNIQUE_ADDRESS tc::tuple<tc::range_adaptor_base_range<Rng>...> m_tupleadaptbaserng;

			template<typename Self, typename Sink, bool bReverse, typename PrefixSeq, typename SuffixSeq>
			friend struct zip_detail::no_adl::zip_adaptor_sink;

		public:
			static consteval auto c_nZipAdaptorFactors() noexcept { return sizeof...(Rng); }
			friend TC_CONSTEVAL auto prefers_for_each_impl(zip_adaptor const&) noexcept {
				return tc::constant<(... || tc::prefers_for_each<Rng>)>{};
			}

			static consteval std::size_t generator_index() noexcept
				requires (... || tc::prefers_for_each<Rng>) // Otherwise, use generic for_each_impl(index_range)
					&& (... || !tc::tuple_range<Rng>) // Otherwise, use generic for_each_impl(tuple_range)
			{
				return tc::select_generator_index<Rng...>();
			}

		public:
			template<typename... RngRef>
			TC_DEBUGINLINE constexpr zip_adaptor(aggregate_tag_t, RngRef&&... rng) noexcept
				: m_tupleadaptbaserng{{ {{aggregate_tag, tc_move_if_owned(rng)}}... }}
			{}

			template<tc::reference_derived_from<zip_adaptor> Self, typename Sink> requires (std::remove_reference_t<Self>::generator_index() < sizeof...(Rng))
			friend constexpr auto for_each_impl(Self&& self, Sink&& sink) noexcept(
				noexcept(tc::for_each(
					tc::at<generator_index()>(tc_move_if_owned(self).m_tupleadaptbaserng).base_range(),
					std::ref(tc::as_lvalue(tc::zip_detail::no_adl::zip_adaptor_sink<std::remove_reference_t<Self>, tc::decay_t<Sink>, /*bReverse*/false>(self, tc_move_if_owned(sink))))
				))
			) {
				tc::zip_detail::no_adl::zip_adaptor_sink<std::remove_reference_t<Self>, tc::decay_t<Sink>, /*bReverse*/false> adaptedsink(self, tc_move_if_owned(sink)); // MAYTHROW
				auto const boc = tc::for_each(
					tc::at<generator_index()>(tc_move_if_owned(self).m_tupleadaptbaserng).base_range(),
					std::ref(adaptedsink)
				);  // MAYTHROW
				_ASSERTE( tc::break_ == boc || adaptedsink.SameLength() );
				return boc;
			}

			template<tc::reference_derived_from<zip_adaptor> Self, typename Sink> requires (std::remove_reference_t<Self>::generator_index() < sizeof...(Rng))
			friend constexpr auto for_each_reverse_impl(Self&& self, Sink&& sink) noexcept(
				noexcept(tc::for_each(
					tc::reverse(tc::at<generator_index()>(tc_move_if_owned(self).m_tupleadaptbaserng).base_range()),
					std::ref(tc::as_lvalue(zip_detail::no_adl::zip_adaptor_sink<std::remove_reference_t<Self>, tc::decay_t<Sink>, /*bReverse*/true>(self, tc_move_if_owned(sink))))
				))
			) {
				zip_detail::no_adl::zip_adaptor_sink<std::remove_reference_t<Self>, tc::decay_t<Sink>, /*bReverse*/true> adaptedsink(self, tc_move_if_owned(sink)); // MAYTHROW
				auto const boc = tc::for_each(
					tc::reverse(tc::at<generator_index()>(tc_move_if_owned(self).m_tupleadaptbaserng).base_range()),
					std::ref(adaptedsink)
				); // MAYTHROW
				_ASSERTE( tc::break_ == boc || adaptedsink.SameLength() );
				return boc;
			}

			template<typename Self, std::enable_if_t<tc::reference_derived_from<Self, zip_adaptor>>* = nullptr> // use terse syntax when Xcode supports https://cplusplus.github.io/CWG/issues/2369.html
			friend auto range_output_t_impl(Self&&) TC_UNEVALUATED -> boost::mp11::mp_unique<tc::mp_transform<
				boost::mp11::mp_bind_back<
					zip_adaptor_with_generator_forwarding_tuple_t,
					tc::constant<std::remove_reference_t<Self>::generator_index()>,
					apply_cvref_to_base_range_t<Rng, Self>...
				>::template fn,
				tc::range_output_t<apply_cvref_to_base_range_t<tc::mp_pack_at<std::remove_reference_t<Self>::generator_index(), Rng...>, Self>>
			>> {}

			template<tc::reference_derived_from<zip_adaptor> Self, auto n>
				requires (... || tc::has_constexpr_size<Rng>) && (... && tc::has_at<tc::return_reference, Rng, tc::constant<n>>)
			TC_DEBUGINLINE friend constexpr decltype(auto) at_impl(std::type_identity<tc::return_reference>, Self&& self, tc::constant<n>) noexcept {
				return tc::tuple_transform(
					tc_rewrap_temporary(Self, tc_unwrap_temporary(tc_move_if_owned(self)).m_tupleadaptbaserng),
					zip_detail::fn_at_base_range<n>
				);
			}

			constexpr auto size() const& noexcept((... || tc::has_nothrow_size<Rng>)) requires (... || tc::has_size<Rng>) && (!(... || tc::has_constexpr_size<Rng>)) {
				return tc::all_same_element<tc::return_value>(tc::transform(
					tc::filter(m_tupleadaptbaserng, zip_detail::fn_has_size</*c_bNothrow*/(... || tc::has_nothrow_size<Rng>)>),
					zip_detail::fn_size_raw<smallest_numeric_type_t<decltype(tc::size_linear_raw(std::declval<Rng const&>()))...>>
				));
			}

			TC_DEBUGINLINE static constexpr auto size() noexcept requires (... || tc::has_constexpr_size<Rng>) {
				using sized_rng = boost::mp11::mp_front<boost::mp11::mp_filter<trait_from_concept_workaround::has_constexpr_size, boost::mp11::mp_list<Rng...>>>;
				return tc::constexpr_size<sized_rng>;
			}
		};

		template<typename... Index>
		struct zip_index : tc::tuple<Index...> {
			friend constexpr bool operator==(zip_index const& lhs, zip_index const& rhs) noexcept {
				return tc::at<0>(lhs) == tc::at<0>(rhs);
			}
		};

		template<typename... Rng>
		struct TC_EMPTY_BASES zip_adaptor_select_view_base {};

		template<tc::dense_map_like... Rng>
		struct TC_EMPTY_BASES zip_adaptor_select_view_base<Rng...>
			: tc::dense_map_view<
				/*Derived*/zip_adaptor<true, Rng...>,
				// Do not zip dense_maps with different keys
				/*Key*/tc::mp_only<boost::mp11::mp_unique<boost::mp11::mp_list<typename std::remove_reference_t<Rng>::dense_map_key_type...>>>
			>
		{};

		template<typename... Rng>
		struct TC_EMPTY_BASES [[nodiscard]] zip_adaptor<true, Rng...>
			: product_index_range_adaptor<zip_adaptor, zip_index, Rng...>
			, zip_adaptor_select_view_base<Rng...>
		{
		private:
			TC_DEFINE_THIS_TYPE;
			using distance_to_index_t = smallest_numeric_type_t<tc::distance_to_index_t<Rng>...>;
		public:
			using product_index_range_adaptor<zip_adaptor, zip_index, Rng...>::product_index_range_adaptor;

			using typename this_type::range_iterator_from_index::tc_index;

		private:
			TC_STATIC_FINAL_MOD(constexpr, begin_index)() const& return_ctor_MAYTHROW(tc_index,
				{tc::tuple_transform(this->m_tupleadaptbaserng, zip_detail::fn_base_begin_index)}
			)

			TC_STATIC_FINAL_MOD(constexpr, end_index)() const& return_specifier_MAYTHROW(
				requires (... && tc::has_end_index<std::remove_reference_t<Rng>>),
				tc_index{tc::tuple_transform(this->m_tupleadaptbaserng, zip_detail::fn_base_end_index)}
			)

			TC_STATIC_FINAL_MOD(constexpr, at_end_index)(tc_index const& idx) const& noexcept(
				noexcept(tc::at_end_index(tc::at<0>(this->m_tupleadaptbaserng).base_range(), tc::at<0>(idx)))
			) -> bool {
				auto MemberRangeAtEnd =
					[&](auto const nconstIndex) MAYTHROW { // return_MAYTHROW doesn't compile with gcc14
						return tc::at_end_index(tc::at<nconstIndex()>(this->m_tupleadaptbaserng).base_range(), tc::at<nconstIndex()>(idx));
					};

				bool const bAtEnd = MemberRangeAtEnd(tc::constant<tc::make<std::size_t>(0)>());

				_ASSERTE(tc::all_of(
					tc::make_integer_sequence<std::size_t, 1, sizeof...(Rng)>(),
					[&](auto const nconstIndex) noexcept {
						if constexpr(noexcept(tc::at_end_index(tc::at<nconstIndex()>(this->m_tupleadaptbaserng).base_range(), tc::at<nconstIndex()>(idx)))) {
							return MemberRangeAtEnd(nconstIndex) == bAtEnd;
						} else {
							return true;
						}
					}
				));

				return bAtEnd;
			}

			TC_STATIC_FINAL_MOD(constexpr, increment_index)(tc_index& idx) const& return_void_MAYTHROW(
				tc::for_each(
					tc::zip(this->m_tupleadaptbaserng, idx),
					zip_detail::fn_increment_index
				)
			)

			TC_STATIC_FINAL_MOD(constexpr, decrement_index)(tc_index& idx) const& return_void_specifier_MAYTHROW(
				requires (... && tc::has_decrement_index<std::remove_reference_t<Rng>>),
				tc::for_each(
					tc::zip(this->m_tupleadaptbaserng, idx),
					zip_detail::fn_decrement_index
				)
			)

			TC_STATIC_FINAL_MOD(constexpr, advance_index)(tc_index& idx, distance_to_index_t d) const& return_void_specifier_MAYTHROW(
				requires (... && tc::has_advance_index<std::remove_reference_t<Rng>>),
				tc::for_each(
					tc::zip(this->m_tupleadaptbaserng, idx),
					[d](auto&& adaptbaserng, auto& baseidx) noexcept {
						tc::advance_index(adaptbaserng.base_range(), baseidx, d);
					}
				)
			)

			// For consistency with other functions, distance_to_index is only available if all base ranges support it - even though we only require one of the base ranges to support it.
			TC_STATIC_FINAL_MOD(constexpr, distance_to_index)(tc_index const& idxLhs, tc_index const& idxRhs) const& noexcept(
				noexcept(tc::distance_to_index(tc::at<0>(this->m_tupleadaptbaserng).base_range(), tc::at<0>(idxLhs), tc::at<0>(idxRhs)))
			) -> distance_to_index_t
				requires (... && tc::has_distance_to_index<std::remove_reference_t<Rng>>)
			{
				tc_return_cast(tc::distance_to_index(tc::at<0>(this->m_tupleadaptbaserng).base_range(), tc::at<0>(idxLhs), tc::at<0>(idxRhs)));
			}
		};
	}

	template<bool HasIterator, typename... Rng>
	constexpr auto enable_stable_index_on_move<zip_adaptor<HasIterator, Rng...>>
		= (tc::stable_index_on_move<Rng> && ...);

	template<typename... Rng>
	TC_DEBUGINLINE constexpr tc::zip_adaptor</*HasIterator*/(... && tc::range_with_iterators<Rng>), Rng...> zip(Rng&&... rng) noexcept {
		return {tc::aggregate_tag, tc_move_if_owned(rng)...};
	}

	template<typename Rng> requires tc::instance_a<std::remove_reference_t<Rng>, no_adl::zip_adaptor>
	[[nodiscard]] TC_DEBUGINLINE constexpr decltype(auto) unzip(Rng&& rng) noexcept {
		return std::remove_reference_t<Rng>::base_ranges(tc_move_if_owned(rng));
	}

	template<typename Rng> requires tc::instance_a<std::remove_reference_t<tc::subrange_arg_t<Rng>>, no_adl::zip_adaptor>
	[[nodiscard]] constexpr auto unzip(Rng&& rng) noexcept {
		return tc::tuple_transform(
			tc::zip(
				tc::unzip(tc_move_if_owned(rng).base_range()),
				tc_move_if_owned(rng).begin_index(),
				tc_move_if_owned(rng).end_index()
			),
			tc_fn(tc::slice)
		);
	}

	/*
		TODO: RT#16520
		It is reasonable that the following use case of zip_ranges should work without copying
		the R-value range.

		if (auto o = tc::find_last<tc::return_value_or_none>(
			tc::zip_ranges( CreateRValueRngRng() ),
			predicate
		)) {
			*o; // must still be valid.
		}

		- Currently, *o is 'tc::transform(*rngrng, [n](auto const& rng) return_decltype_MAYTHROW(tc::at(rng, n)))'
		with rngrng beeing then out of scope.

		return_value_or_none.pack_element(It&&, Rng&&, Ref&& ref) is called with R-Value range, so in principle
		it can call (note && and tc_move)
		transform_adaptor::dereference_index() && {
			tc_move(m_func)(...)
		},
		and the transform functor of zip_ranges could overload for '&&' and in that case aggregating rngrng.

		This is not possible with find_last using iterators. Todo is then to
		- Specialize find_last (and similar functions) for index-based ranges
		- Introduce pack_element for index-based results
		- Introduce transform_adaptor::dereference_index &&
	*/
	template<typename RngRng>
	constexpr auto zip_ranges(RngRng&& rngrng) noexcept { // for random access ranges
		_ASSERTE(tc::all_same_element<tc::return_bool>(tc::transform(rngrng, tc_fn(tc::size))));
		auto const n = tc::empty(rngrng) ? 0 : tc::size(tc::front(rngrng)); // Do not inline, function evaluation order undefined
		return tc::transform(
			tc::iota(0, n),
			[rngrng = tc::make_reference_or_value(tc_move_if_owned(rngrng))](auto const n) noexcept {
				// return_decltype_MAYTHROW(tc::at(rng, n)) triggers segmentation fault with Xcode16
				return tc::transform(*rngrng, [n](auto const& rng) noexcept(noexcept(tc::at(rng, std::declval<std::size_t>()))) -> decltype(auto) { return tc::at(rng, n); });
			}
		);
	}

	namespace no_adl {
		template<typename Sink>
		struct enumerate_sink {
			Sink& sink;
			int& i;

			TC_DEBUGINLINE constexpr decltype(auto) operator()(auto&& t) const& return_MAYTHROW(
				tc::yield(sink, tc::tuple<int, decltype(t)>{i++, tc_move_if_owned(t)})
			)
		};
	}
	
	namespace enumerate_adl {
		template<typename Rng>
		struct enumerate_generator_adaptor : private tc::range_adaptor_base_range<Rng> {
		private:
			using base_ = tc::range_adaptor_base_range<Rng>;
		public:
			constexpr enumerate_generator_adaptor(Rng&& rng) noexcept
				: base_(tc::aggregate_tag, tc_move_if_owned(rng))
			{}

			template<tc::reference_derived_from<enumerate_generator_adaptor> Self, typename Sink>
			friend constexpr auto for_each_impl(Self&& self, Sink&& sink) noexcept(noexcept(tc::for_each(tc_move_if_owned(self).base_range(), no_adl::enumerate_sink<tc::decay_t<Sink>>{sink, std::declval<int&>()}))) {
				int i = 0;
				return tc::for_each(tc_move_if_owned(self).base_range(), no_adl::enumerate_sink<tc::decay_t<Sink>>{sink, i});
			}

			template<typename Self, std::enable_if_t<tc::reference_derived_from<Self, enumerate_generator_adaptor>>* = nullptr> // accept any cvref qualifiers. use terse syntax when Xcode supports https://cplusplus.github.io/CWG/issues/2369.html
			friend auto range_output_t_impl(Self&&) TC_UNEVALUATED -> tc::mp_transform<boost::mp11::mp_bind_front<tc::tuple, int>::template fn, tc::range_output_t<tc::no_adl::apply_cvref_to_base_range_t<Rng, Self>>> {}
		};
	}

	template<tc::has_size Rng>
	[[nodiscard]] constexpr auto indices(Rng&& rng) noexcept {
		if constexpr( tc::tuple_range<Rng> && !tc::range_with_iterators<Rng> ) {
			return tc::index_sequence_as_tuple(std::make_integer_sequence<int, tc::constexpr_size<Rng>()>());
		} else if constexpr( tc::dense_map_like<Rng> ) {
			return tc::all_values<typename std::remove_reference_t<Rng>::dense_map_key_type>();
		} else {
			return tc::iota(0, tc::size(tc_move_if_owned(rng)));
		}
	}

	// Transform [t0, t1, ..., tn] to [(0, t0), (1, t1), ..., (n, tn)]
	template <typename Rng>
	[[nodiscard]] constexpr auto enumerate(Rng&& rng) noexcept {
		if constexpr( tc::has_size<Rng> ) {
			return tc::zip(tc::indices(rng), tc_move_if_owned(rng));
		} else {
			// TODO: return forward iterator sentinel-range, if range has iterators.
			return enumerate_adl::enumerate_generator_adaptor<Rng>(tc_move_if_owned(rng));
		}
	}
}
