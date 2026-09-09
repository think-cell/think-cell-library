// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "index_iterator.h"
#include "dense_map_view.h"
#include "../base/assert_defs.h"
#include "../base/casts.h"
#include "../base/static_polymorphism.h"
#include "../algorithm/for_each.h"
#include "../algorithm/element.h"

#include <boost/mpl/has_xxx.hpp>
#include <type_traits>

// Workaround for https://developercommunity.visualstudio.com/t/Excessively-long-symbol-name-especially-/10587120
// No need for param struct to be in no_adl namespace because base class template parameters do not participate in adl.
// By not being inside any namespace they can be renamed to something very short.
template<typename Derived_, typename Index_>
struct tc_index_range_interface_params {
	using Derived = Derived_;
	using Index = Index_;
};

namespace tc {
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF(end_index, const&);

	//////////////////////////////////////////////////////////
	// range adaptors
	//
	// Basic building block for all ranges.
	// Comes in two variations, one for generator ranges, one for iterator ranges. 
	//
	namespace no_adl {
		template <typename Params>
		struct TC_EMPTY_BASES index_range_interface {
		private:
			TC_DEFINE_THIS_TYPE;
		public:
			using Derived = typename Params::Derived;
			using tc_index = typename Params::Index;

			TC_STATIC_VIRTUAL(begin_index)
			TC_STATIC_VIRTUAL(end_index)
			TC_STATIC_VIRTUAL(increment_index)
			TC_STATIC_VIRTUAL(decrement_index)
			TC_STATIC_VIRTUAL(dereference_index)
			TC_STATIC_VIRTUAL(advance_index)
			TC_STATIC_VIRTUAL(index_to_address)
			TC_STATIC_VIRTUAL(distance_to_index)
			TC_STATIC_VIRTUAL(middle_point)

			TC_STATIC_VIRTUAL_WITH_FALLBACK_MOD(
				TC_FWD(
					template<typename Derived_ = Derived> requires has_mem_fn_end_index<Derived_> && tc::is_equality_comparable<tc_index>::value
					constexpr
				),
			at_end_index)(tc_index const& idx) const&
				return_MAYTHROW(tc::equal_to(end_index(), idx))

		};

		// simulate iterator interface on top of index interface
		template <typename Params>
		struct TC_EMPTY_BASES range_iterator_from_index : tc::no_adl::index_range_interface<Params> {
			using typename range_iterator_from_index::index_range_interface::Derived;
			using typename range_iterator_from_index::index_range_interface::tc_index;
		private:
			using iterator = index_iterator<Derived, false>;
			using const_iterator = index_iterator<Derived, true>;

		public:
			TC_DEBUGINLINE constexpr iterator make_iterator(auto&& idx) & return_MAYTHROW(
				iterator(tc::derived_cast<Derived>(*this),tc_move_if_owned(idx))
			)
			TC_DEBUGINLINE constexpr const_iterator make_iterator(auto&& idx) const& return_MAYTHROW(
				const_iterator(tc::derived_cast<Derived>(*this), tc_move_if_owned(idx))
			)

			TC_DEBUGINLINE constexpr iterator begin() &
				return_MAYTHROW(make_iterator(tc::begin_index_tag))
			TC_DEBUGINLINE constexpr const_iterator begin() const&
				return_MAYTHROW(make_iterator(tc::begin_index_tag))


			template<typename Derived_ = Derived>
				requires tc::has_mem_fn_end_index<Derived_> && tc::is_equality_comparable<tc_index>::value
			TC_DEBUGINLINE constexpr iterator end() &
				return_MAYTHROW(make_iterator(tc::end_index_tag))
			template<typename Derived_ = Derived>
				requires tc::has_mem_fn_end_index<Derived_> && tc::is_equality_comparable<tc_index>::value
			TC_DEBUGINLINE constexpr const_iterator end() const&
				return_MAYTHROW(make_iterator(tc::end_index_tag))

			template<typename Derived_ = Derived> // no requires, so lower priority
			TC_DEBUGINLINE constexpr std::default_sentinel_t end() const& noexcept {
				return {};
			}

			template<typename It>
			TC_DEBUGINLINE constexpr static decltype(auto) iterator_to_index(It&& it) noexcept {
				if constexpr(std::same_as<tc_index, tc::decay_t<It>>) {
					return tc_move_if_owned(it);
				} else {
					static_assert(std::same_as<tc_index, tc::decay_t<decltype(tc_unwrap_temporary(tc_move_if_owned(it)).m_idx)>>);
					return tc_rewrap_temporary(It, tc_unwrap_temporary(tc_move_if_owned(it)).m_idx);
				}
			}
		};
	}
	template<typename Derived, typename Index>
	using range_iterator_from_index = no_adl::range_iterator_from_index<tc_index_range_interface_params<Derived, Index>>;

	namespace no_adl {
		template<typename Rng>
		struct TC_EMPTY_BASES range_adaptor_base_range : /*not private to enable use as non-type template parameter*/ tc::reference_or_value<Rng, /*bBestAccess*/true>, tc::enable_structured_bindings {
		private:
			static_assert(!std::is_rvalue_reference<Rng>::value);
			using base_= tc::reference_or_value<Rng, true>;
			using base_::operator->;
			using base_::operator*;
			using base_::best_access;

		public:
			constexpr range_adaptor_base_range()=default;
			template<typename Rhs>
			TC_DEBUGINLINE constexpr range_adaptor_base_range(tc::aggregate_tag_t, Rhs&& rhs) noexcept
				: tc::reference_or_value<Rng, /*bBestAccess*/true>(tc::aggregate_tag, tc_move_if_owned(rhs))
			{}

			TC_DEBUGINLINE constexpr decltype(auto) base_range() & noexcept { return **this; }
			TC_DEBUGINLINE constexpr decltype(auto) base_range() const& noexcept { return **this; }
			TC_DEBUGINLINE constexpr decltype(auto) base_range() && noexcept { return *tc_move_always(*this); }
			TC_DEBUGINLINE constexpr decltype(auto) base_range() const&& noexcept { return *tc_move_always_even_const(*this); }
			TC_DEBUGINLINE constexpr decltype(auto) base_range_best_access() const& noexcept { return this->best_access(); }

			template<TC_ENABLE_SFINAE>
			TC_DEBUGINLINE constexpr auto base_begin_index() const& return_decltype_MAYTHROW(
				tc::begin_index(TC_SFINAE_VALUE(this)->base_range_best_access())
			)
			template<TC_ENABLE_SFINAE>
			TC_DEBUGINLINE constexpr auto base_end_index() const& return_decltype_MAYTHROW(
				tc::end_index(TC_SFINAE_VALUE(this)->base_range_best_access())
			)
		};
	}
	using no_adl::range_adaptor_base_range;

	namespace generator_range_adl {
		//-------------------------------------------------------------------------------------------------------------------------
		// First generator ranges
		//
		// a generator range is any type that supports an operator() with a template parameter that is a Function that can be 
		// called with the element type of the range. 
		// The generator range should support the break_or_continue protocol

		template<typename Rng>
		struct TC_EMPTY_BASES generator_range_adaptor : tc::range_adaptor_base_range<Rng> {
			constexpr generator_range_adaptor()=default;
			using range_adaptor_base_range<Rng>::range_adaptor_base_range;
			using is_generator_range_adaptor = void;
		};

		template<typename Self, typename Sink, typename std::remove_reference_t<Self>::is_generator_range_adaptor* = nullptr>
		TC_DEBUGINLINE constexpr auto for_each_impl(Self&& self, Sink&& sink) return_decltype_MAYTHROW(
			tc::for_each(
				tc_move_if_owned(self).base_range(),
				tc_move_if_owned(self).adapted_sink(tc_move_if_owned(sink), /*bReverse*/tc::constant<false>())
			)
		)
	}
	using generator_range_adl::generator_range_adaptor;

	namespace generator_range_output_detail::no_adl {
		template<typename Derived, typename T>
		struct generator_range_output_sink_base {
			static_assert(std::same_as< T, std::remove_cv_t<T>>, "range output must be a reference or cv-unqualified object type");

			template<typename Derived_ = Derived>
			TC_DEBUGINLINE constexpr auto operator()(T t) const& return_decltype_MAYTHROW(
				tc_invoke(tc::derived_cast<Derived_>(*this).m_sink, tc_move_if_owned(t))
			)
		};

		template<typename Sink, typename... T>
		struct generator_range_output_sink : generator_range_output_sink_base<generator_range_output_sink<Sink, T...>, T>... {
			static_assert(tc::decayed<Sink>);
			using guaranteed_break_or_continue = guaranteed_break_or_continue_t<Sink>;
			TC_NO_UNIQUE_ADDRESS Sink m_sink;

			template<typename Sink_>
			TC_DEBUGINLINE constexpr generator_range_output_sink(tc::aggregate_tag_t, Sink_&& sink) noexcept : m_sink(tc_move_if_owned(sink)) {}

			using generator_range_output_sink_base<generator_range_output_sink<Sink, T...>, T>::operator()...;

			// generator_range_output_sink forwards chunks without modifications.
			// This is relevant when m_sink is a tc::contiguous_chunk_appender or tc::no_adl::with_iterator_range.
			// To enforce consistency with operator(), we enforce all output types of a chunk to be similar to
			// one of the declared output types.
			template<typename U>
			using is_valid_chunk_output = tc::constant<
				((
					std::is_reference<T>::value && !std::is_const<std::remove_reference_t<T>>::value
						? std::same_as<T, U&&> // require exact match for mutable references
						: std::same_as< // bind immutable references and prvalues from any reference to same underlying object type
							std::remove_const_t<std::remove_reference_t<T>>,
							std::remove_const_t<std::remove_reference_t<U>>
						>
				) || ...)
			>;

			template<typename Rng> requires tc::has_mem_fn_chunk<Sink const&, Rng> && boost::mp11::mp_all_of<tc::range_output_t<Rng>, is_valid_chunk_output>::value
			TC_DEBUGINLINE constexpr auto chunk(Rng&& rng) const& return_MAYTHROW(
				m_sink.chunk(tc_move_if_owned(rng))
			)
		};
	}

	namespace generator_range_output_adaptor_adl {
		template<typename Rng, typename... T>
		struct [[nodiscard]] TC_EMPTY_BASES generator_range_output_adaptor : generator_range_output_adaptor<Rng, boost::mp11::mp_list<T...>> {
			using generator_range_output_adaptor<Rng, boost::mp11::mp_list<T...>>::generator_range_output_adaptor;
		};

		template<typename Rng, typename... T>
		struct [[nodiscard]] TC_EMPTY_BASES generator_range_output_adaptor<Rng, boost::mp11::mp_list<T...>> : tc::generator_range_adaptor<Rng> {
			using generator_range_adaptor<Rng>::generator_range_adaptor;
			friend auto range_output_t_impl(generator_range_output_adaptor const&) TC_UNEVALUATED
				-> boost::mp11::mp_unique<boost::mp11::mp_list<tc::remove_rvalue_reference_t<T>...>>;

			template<typename Sink>
			TC_DEBUGINLINE constexpr auto adapted_sink(Sink&& sink, bool /*bReverse*/) const& noexcept {
				return generator_range_output_detail::no_adl::generator_range_output_sink<tc::decay_t<Sink>, T...>(tc::aggregate_tag, tc_move_if_owned(sink));
			}
		};
	}

	template<typename... TypeListOrTs, typename Rng>
	TC_DEBUGINLINE constexpr auto generator_range_output(Rng&& rng) noexcept {
		return generator_range_output_adaptor_adl::generator_range_output_adaptor<Rng, TypeListOrTs...>(tc::aggregate_tag, tc_move_if_owned(rng));
	}

	namespace range_output_from_base_range_adl {
		struct TC_EMPTY_BASES range_output_from_base_range {
			template<typename Derived, std::enable_if_t<tc::reference_derived_from<Derived, range_output_from_base_range>>* = nullptr> // use terse syntax when Xcode supports https://cplusplus.github.io/CWG/issues/2369.html
			friend auto range_output_t_impl(Derived&&) TC_UNEVALUATED -> tc::range_output_t<decltype(std::declval<Derived>().base_range())> {}
		};
	}
	using range_output_from_base_range_adl::range_output_from_base_range;

#ifdef TC_CHECKS
	namespace no_adl {
		template< typename Rng >
		struct SSinglePassRange : tc::noncopyable {
			TC_DEBUGINLINE explicit SSinglePassRange(Rng&& rng) noexcept
			: m_rng(tc_move(rng)) {}
			template< typename Sink >
			constexpr auto operator()(Sink&& sink) && MAYTHROW {
				_ASSERTE( tc::change(m_bFirstPass, false) );
				return tc::for_each(tc_move(m_rng), tc_move_if_owned(sink));
			}

			Rng m_rng;
			bool mutable m_bFirstPass = true;
		};
	}

	template< typename Rng >
	auto assert_single_pass(Rng&& rng) noexcept {
		return no_adl::SSinglePassRange<Rng>(tc_move(rng)); // Disallow lvalue references.
	}
#else
	template< typename Rng >
	decltype(auto) assert_single_pass(Rng&& rng) noexcept {
		return tc_move_if_owned(rng);
	}
#endif

	//-------------------------------------------------------------------------------------------------------------------------
	// iterator/index based ranges
	//
	// they derive from the generator case, because the generator interface can transparently and efficiently be added
	// to any iterator or index based range.
	//
	namespace index_range_adaptor_flags_adl {
		// Cannot use tc::enumset due to cyclic dependency.
		enum class index_range_adaptor_flags {
			inherit_none = 0,

			inherit_begin = 1 << 0,
			inherit_end = 1 << 1,
			inherit_begin_end = inherit_begin | inherit_end,

			inherit_dereference = 1 << 2,
			inherit_traversal = 1 << 3,
			inherit_begin_end_traversal = inherit_begin_end | inherit_traversal,
			inherit_behavior = inherit_dereference | inherit_traversal,
			inherit_all = inherit_begin_end | inherit_behavior,
		};
		TC_BITMASK_OPS(index_range_adaptor_flags)
	}
	using index_range_adaptor_flags_adl::index_range_adaptor_flags;

	namespace no_adl {
		namespace index_range_adaptor_detail {
			template <typename Params, bool InheritBehavior>
			struct iterator_range_interface;

			template <typename Params>
			struct iterator_range_interface<Params, false> : tc::no_adl::range_iterator_from_index<Params> {};

			template <typename Params>
			struct iterator_range_interface<Params, true> : tc::no_adl::index_range_interface<Params> {
				using typename iterator_range_interface::index_range_interface::Derived;
			private:
				using Rng = typename Params::Rng;
				static_assert(tc::has_index<Rng>);
				using iterator = tc::iterator_t<decltype(*std::declval<tc::reference_or_value<Rng>&>())>;
				using const_iterator = tc::iterator_t<decltype(*std::declval<tc::reference_or_value<Rng> const&>())>;
				
				struct sentinel {
					Derived const* self;

					TC_DEBUGINLINE constexpr bool operator==(auto const& it) const MAYTHROW {
						return tc::at_end_index(*self, tc::iterator_to_index<Rng>(it));
					}
				};

			public:
				TC_DEBUGINLINE constexpr iterator make_iterator(auto&& idx) & return_MAYTHROW(
					tc::make_iterator(tc::derived_cast<Derived>(*this).base_range(), tc_move_if_owned(idx))
				)
				TC_DEBUGINLINE constexpr const_iterator make_iterator(auto&& idx) const& return_MAYTHROW(
					tc::make_iterator(tc::derived_cast<Derived>(*this).base_range(), tc_move_if_owned(idx))
				)

				TC_DEBUGINLINE constexpr iterator begin() &
					return_MAYTHROW(make_iterator(this->begin_index()))
				TC_DEBUGINLINE constexpr const_iterator begin() const&
					return_MAYTHROW(make_iterator(this->begin_index()))

				template<typename Derived_ = Derived>
					requires tc::has_mem_fn_end_index<Derived_>
				TC_DEBUGINLINE constexpr iterator end() &
					return_MAYTHROW(make_iterator(this->end_index()))
				template<typename Derived_ = Derived>
					requires tc::has_mem_fn_end_index<Derived_>
				TC_DEBUGINLINE constexpr const_iterator end() const&
					return_MAYTHROW(make_iterator(this->end_index()))

				template<typename Derived_ = Derived> // no requires, so lower priority
				TC_DEBUGINLINE constexpr auto end() const& noexcept {
					return sentinel{tc::derived_cast<Derived>(this)};
				}

				template<typename It>
				TC_DEBUGINLINE constexpr static decltype(auto) iterator_to_index(It&& it) noexcept {
					return tc::iterator_to_index<Rng>(tc_move_if_owned(it));
				}
			};
		}


		template<typename Params>
		struct TC_EMPTY_BASES index_range_adaptor
			: Params::Base
			, tc::no_adl::index_range_adaptor_detail::iterator_range_interface<
				Params,
				(tc::is_subset(tc::index_range_adaptor_flags::inherit_behavior, Params::c_nFlags))
			>
			, tc::no_adl::dense_map_view_adaptor<Params, tc::is_subset(index_range_adaptor_flags::inherit_begin_end_traversal, Params::c_nFlags)>
		{
		private:
			TC_DEFINE_THIS_TYPE;
			using Base = typename Params::Base;
			using Rng = typename Params::Rng;

		public:
			constexpr index_range_adaptor() = default;
			using Base::Base;

			using typename index_range_adaptor::iterator_range_interface::Derived;
			using typename index_range_adaptor::iterator_range_interface::tc_index;

		private:
			TC_STATIC_OVERRIDE_MOD(TC_DEBUGINLINE constexpr,begin_index)() const& return_specifier_MAYTHROW(
				requires (tc::is_subset(index_range_adaptor_flags::inherit_begin, Params::c_nFlags)),
				this->base_begin_index()
			)

			TC_STATIC_OVERRIDE_MOD(TC_DEBUGINLINE constexpr,end_index)() const& return_specifier_MAYTHROW(
				requires (tc::is_subset(index_range_adaptor_flags::inherit_end, Params::c_nFlags))
					&& tc::has_end_index<Rng>,
				this->base_end_index()
			)

			TC_STATIC_OVERRIDE_MOD(TC_DEBUGINLINE constexpr,at_end_index)(tc_index const& idx) const& return_specifier_MAYTHROW(
				requires (tc::is_subset(index_range_adaptor_flags::inherit_end, Params::c_nFlags)),
				tc::at_end_index(this->base_range(),idx)
			)

		public:
			static consteval bool c_bHasStashingIndex() noexcept requires (tc::is_subset(index_range_adaptor_flags::inherit_dereference, Params::c_nFlags)) {
				return tc::has_stashing_index<std::remove_reference_t<Rng>>::value;
			}

		private:
			TC_STATIC_OVERRIDE_MOD_FORWARD(
				TC_FWD(template<typename Self, typename Index> TC_DEBUGINLINE constexpr),
				dereference_index
			)(TC_EXPLICIT_THIS Self&& self, Index&& idx) return_specifier_MAYTHROW(
				TC_FWD(
					-> decltype(auto)
					requires (tc::is_subset(index_range_adaptor_flags::inherit_dereference, Params::c_nFlags))
				),
				tc::dereference_index(tc_move_if_owned(self).base_range(), tc_move_if_owned(idx))
			)

		public:
			static consteval bool c_bHasStashingIndexUntransform() noexcept requires (tc::is_subset(index_range_adaptor_flags::inherit_dereference, Params::c_nFlags)) {
				return std::remove_reference_t<Rng>::c_bHasStashingIndexUntransform();
			}

			TC_DEBUGINLINE constexpr decltype(auto) dereference_untransform(auto&& idx) const& noexcept
				requires (tc::is_subset(index_range_adaptor_flags::inherit_dereference, Params::c_nFlags))
			{
				return this->base_range().dereference_untransform(tc_move_if_owned(idx));
			}

			TC_DEBUGINLINE static constexpr decltype(auto) element_base_index(auto&& idx) noexcept
				requires (tc::is_subset(index_range_adaptor_flags::inherit_dereference, Params::c_nFlags))
			{
				return tc_move_if_owned(idx);
			}

		private:
			TC_STATIC_OVERRIDE_MOD(TC_DEBUGINLINE constexpr,increment_index)(tc_index& idx) const& return_void_specifier_MAYTHROW(
				requires (tc::is_subset(index_range_adaptor_flags::inherit_traversal, Params::c_nFlags)),
				tc::increment_index(this->base_range(),idx)
			)

			TC_STATIC_OVERRIDE_MOD(TC_DEBUGINLINE constexpr, decrement_index)(tc_index& idx) const& return_void_specifier_MAYTHROW(
				requires (tc::is_subset(index_range_adaptor_flags::inherit_traversal, Params::c_nFlags))
					 && tc::has_decrement_index<std::remove_reference_t<Rng>>,
				tc::decrement_index(this->base_range(),idx)
			)

			TC_STATIC_OVERRIDE_MOD(TC_DEBUGINLINE constexpr, advance_index)(tc_index& idx, tc::distance_to_index_t<Rng> d) const& return_void_specifier_MAYTHROW(
				requires (tc::is_subset(index_range_adaptor_flags::inherit_traversal, Params::c_nFlags))
					&& tc::has_advance_index<std::remove_reference_t<Rng>>,
				tc::advance_index(this->base_range(),idx,d)
			)

			TC_STATIC_OVERRIDE_MOD(TC_DEBUGINLINE constexpr, distance_to_index)(tc_index const& idxLhs, tc_index const& idxRhs) const& return_specifier_MAYTHROW(
				requires (tc::is_subset(index_range_adaptor_flags::inherit_traversal, Params::c_nFlags))
					&& tc::has_distance_to_index<std::remove_reference_t<Rng>>,
				tc::distance_to_index(this->base_range(),idxLhs,idxRhs)
			)

			TC_STATIC_OVERRIDE_MOD(TC_DEBUGINLINE constexpr, middle_point)( tc_index & idxBegin, tc_index const& idxEnd ) const& return_void_specifier_MAYTHROW(
				requires (tc::is_subset(index_range_adaptor_flags::inherit_traversal, Params::c_nFlags))
					&& tc::has_middle_point<std::remove_reference_t<Rng>>,
				tc::middle_point(this->base_range(),idxBegin,idxEnd)
			)

			TC_STATIC_OVERRIDE_MOD(TC_DEBUGINLINE constexpr, index_to_address)(tc_index const& idx) & noexcept
				requires (tc::is_subset(index_range_adaptor_flags::inherit_behavior, Params::c_nFlags)) && tc::has_index_to_address<std::remove_reference_t<Rng>>
			{
				return tc::index_to_address(this->base_range(), idx);
			}
			TC_STATIC_OVERRIDE_MOD(TC_DEBUGINLINE constexpr, index_to_address)(tc_index const& idx) const& noexcept
				requires (tc::is_subset(index_range_adaptor_flags::inherit_behavior, Params::c_nFlags)) && tc::has_index_to_address<std::remove_reference_t<Rng>>
			{
				return tc::index_to_address(this->base_range(), idx);
			}
		};

		// If we are adapting a Rng which does not natively support the index interface and do not change its behavior (so only begin/end),
		// we don't provide an index interface in the adaptor at all - it would just mean we unnecessarily forward all operations through the non-member wrappers back to the iterator.
		template<typename Params>
			requires (!tc::has_index<typename Params::Rng>)
				&& (tc::is_subset(index_range_adaptor_flags::inherit_behavior, Params::c_nFlags))
		struct TC_EMPTY_BASES index_range_adaptor<Params> : Params::Base {
		private:
			using Base = Params::Base;
		public:
			constexpr index_range_adaptor() = default;
			using Base::Base;

			TC_DEBUGINLINE constexpr auto begin() & return_specifier_MAYTHROW(
				requires (tc::is_subset(index_range_adaptor_flags::inherit_begin, Params::c_nFlags)),
				tc::begin(this->base_range())
			)
			TC_DEBUGINLINE constexpr auto begin() const& return_specifier_MAYTHROW(
				requires (tc::is_subset(index_range_adaptor_flags::inherit_begin, Params::c_nFlags)),
				tc::begin(this->base_range())
			)
			TC_DEBUGINLINE constexpr auto end() & return_specifier_MAYTHROW(
				requires (tc::is_subset(index_range_adaptor_flags::inherit_end, Params::c_nFlags)),
				tc::end(this->base_range())
			)
			TC_DEBUGINLINE constexpr auto end() const& return_specifier_MAYTHROW(
				requires (tc::is_subset(index_range_adaptor_flags::inherit_end, Params::c_nFlags)),
				tc::end(this->base_range())
			)
		};
	}
}

template<tc::index_range_adaptor_flags Flags>
struct tc_index_range_adaptor_params_base {
	static auto constexpr c_nFlags = Flags;
};

template<typename Derived, typename Rng_, tc::index_range_adaptor_flags Flags>
struct tc_index_range_adaptor_params
	: tc_index_range_interface_params<Derived, tc::index_t<Rng_>>
	, tc_index_range_adaptor_params_base<Flags>
{
	using Rng = Rng_;
	using Base = tc::range_adaptor_base_range<Rng>;
};

namespace tc {
	template<typename Derived, typename Rng, tc::index_range_adaptor_flags Flags>
	using index_range_adaptor = no_adl::index_range_adaptor<tc_index_range_adaptor_params<Derived, Rng, Flags>>;

	namespace product_index_range_adaptor_detail {
		 // MSVC workaround: move lambdas out of product_index_range_adaptor to shorten symbol names
		template<typename CvRefOfAdaptor, typename CvrefOfIndex>
		auto constexpr fn_dereference_index = [](auto&& adaptbaserng, auto&& baseidx) return_decltype_allow_xvalue_MAYTHROW(
			tc::dereference_index(tc::forward_like<CvRefOfAdaptor>(adaptbaserng).base_range(), tc::forward_like<CvrefOfIndex>(baseidx))
		);
	}
}

template<template<bool, typename...> typename AdaptorTemplate, template<typename...> typename IndexTemplate, typename... Rng>
struct tc_product_index_range_interface_params : tc_index_range_interface_params<
	/*Derived*/AdaptorTemplate<true, Rng...>,
	/*Index*/IndexTemplate<tc::index_t<std::remove_reference_t<Rng>>...>
> {};

namespace tc {
	namespace no_adl {
		template<template<bool, typename...> typename AdaptorTemplate, template<typename...> typename IndexTemplate, typename... Rng>
		struct product_index_range_adaptor
			: AdaptorTemplate<false, Rng...>
			, range_iterator_from_index<
				tc_product_index_range_interface_params<AdaptorTemplate, IndexTemplate, Rng...>
			>
		{
			static consteval bool c_bHasStashingIndex() noexcept {
				return (... || tc::has_stashing_index<std::remove_reference_t<Rng>>::value);
			}

			using AdaptorTemplate<false, Rng...>::AdaptorTemplate;
			using typename product_index_range_adaptor::range_iterator_from_index::tc_index;

			template<typename Self>
			TC_DEBUGINLINE static constexpr auto base_ranges(Self&& self) noexcept { // TODO C++23 deducing *this
				return tc::tuple_transform(
					tc_move_if_owned(self).m_tupleadaptbaserng,
					tc_mem_fn(.base_range)
				);
			}

		private:
			using Derived = AdaptorTemplate<true, Rng...>;
			TC_DEFINE_THIS_TYPE;

			TC_STATIC_OVERRIDE_MOD_FORWARD(
				TC_FWD(template<typename Self, typename Index> constexpr),
				dereference_index
			)(TC_EXPLICIT_THIS Self&& self, Index&& idx) return_MAYTHROW(
				tc::tuple_transform(
					tc::zip(self.m_tupleadaptbaserng, idx),
					product_index_range_adaptor_detail::fn_dereference_index<tc::cvref_of<decltype(self)>, tc::cvref_of<decltype(idx)>>
				)
			)
		};
	}
	using no_adl::product_index_range_adaptor;
}
