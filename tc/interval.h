// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "base/type_traits.h"
#include "base/tag_type.h"
#include "base/integer.h"
#include "algorithm/binary_operators.h"
#include "algorithm/round.h"
#include "algorithm/algorithm.h"
#include "container/container.h" 
#include "range/iota_range.h"
#include "range/join_adaptor.h"
#include "next.h"
#include "interval_types.h"
#include "dense_map.h"

#ifdef TC_PRIVATE
#include "Library/Persistence/PersistentType.h"
#include "Library/Persistence/PersistentStruct.h"
#endif

#include <chrono>
#include <set>

namespace tc {
	template<typename T>
	constexpr auto all_values_interval = tc::static_verify<tc::dependent_false<T>::value>;

	// It is expected that the semantic of comparisons between objects is not influenced by cvref/volatile qualifiers.
	template<typename T> requires (!tc::decayed<T>)
	constexpr tc::interval<tc::decay_t<T>> all_values_interval<T> = all_values_interval<tc::decay_t<T>>;

	template<std::integral T>
	constexpr tc::interval<T> all_values_interval<T> = tc::interval<T>(std::numeric_limits<T>::lowest(), std::numeric_limits<T>::max());

	template<std::floating_point T>
	constexpr tc::interval<T> all_values_interval<T> = tc::interval<T>(-std::numeric_limits<T>::infinity(), std::numeric_limits<T>::infinity());

	template<typename... T>
	constexpr auto all_values_interval<tc::tuple<T...>> = tc::interval(tc::make_tuple(tc::all_values_interval<T>[tc::lo]...), tc::make_tuple(tc::all_values_interval<T>[tc::hi]...));

	template<typename Clock, typename Duration>
	constexpr tc::interval<std::chrono::time_point<Clock, Duration>> all_values_interval<std::chrono::time_point<Clock, Duration>> = tc::interval<std::chrono::time_point<Clock, Duration>>(std::chrono::time_point<Clock, Duration>::min(), std::chrono::time_point<Clock,Duration>::max());

	template <typename T> requires requires { tc::all_values_interval<T>; }
	auto constexpr empty_interval = tc::interval(tc::all_values_interval<T>[tc::hi], tc::all_values_interval<T>[tc::lo]);

	namespace zero_adl {
		TC_DEFINE_ADL_TAG_TYPE(zero)

		template<tc::actual_arithmetic T>
		constexpr T make_impl(std::type_identity<T>, zero_t) noexcept {
			return 0;
		}

		template<tc::instance<std::chrono::duration> Duration>
		constexpr Duration make_impl(std::type_identity<Duration>, zero_t) noexcept {
			return Duration::zero();
		}
	}
	using zero_adl::zero_t;
	using zero_adl::zero;

	template< typename T >
	concept chrono_like =
		tc::instance<T, std::chrono::time_point> ||
		tc::instance<T, std::chrono::duration>;

	template< typename T >
	concept floating_point_or_chrono_like =
		tc::floating_point_like<T> ||
		chrono_like<T>;

	namespace no_adl {
		struct use_set_impl_tag_t;
		struct use_vector_impl_tag_t;
	}
	using no_adl::use_set_impl_tag_t;
	using no_adl::use_vector_impl_tag_t;

	namespace interval_set_adl {
		template<typename T, typename PredLess = std::less<void>, typename TInterval=tc::interval<T>, typename SetOrVectorImpl=use_set_impl_tag_t, typename Alloc=std::allocator<TInterval>> struct interval_set;
	}
	using interval_set_adl::interval_set;

	namespace no_adl {
		template< typename T >
		struct difference {
			using type = decltype(std::declval<T>() - std::declval<T>());
		};
	}
	TC_HAS_EXPR(minus, (T), std::declval<T>()-std::declval<T>())

	template<typename T1, typename T2>
	[[nodiscard]] constexpr interval<tc::common_type_t<T1, T2>> make_interval_sort(T1&& t1, T2&& t2) noexcept;

	namespace interval_detail::no_adl {
		struct swap_if_negative_scalar final : tc::no_prepost_scalar_operation {
			template<typename T, typename Scalar>
			static void post(tc::interval<T>& intvl, Scalar const& scalar) noexcept {
				if( scalar < tc::make<Scalar>(tc::zero) ) intvl.swap();
			}
		};
	}

	namespace interval_adl {
		template<typename T>
		struct interval
			: tc::dense_map<tc::lohi, T>
			,
#ifdef TC_PRIVATE
			  PersistentTypeT<
#endif
				tc::scalar_multipliable<
					tc::scalar_dividable<
						tc::scalar_addable<tc::scalar_subtractable<>>,
						/*nTransformDepth*/0,
						interval_detail::no_adl::swap_if_negative_scalar
					>,
					/*nTransformDepth*/0,
					interval_detail::no_adl::swap_if_negative_scalar
				>
#ifdef TC_PRIVATE
			> 
#endif
		{
		private:
			using difference_type = typename std::conditional_t<
				tc::has_minus<T>
				,/*?*/tc::no_adl::difference<T const&> //Evaluation of ::type must be delayed, because it only compiles if the predicate is true
				,/*:*/boost::mpl::identity<void>
			>::type;

		public:
			using base_ = typename interval::dense_map;

			TC_DENSE_MAP_SUPPORT(interval)

			template< typename Func > 
			[[nodiscard]] constexpr auto transform_sort(Func func) const& MAYTHROW {
				// _ASSERT( !((*this)[tc::hi] < (*this)[tc::lo]) ); // see comments for AssertSameOrder(...) below
				return tc::make_interval_sort( func((*this)[tc::lo]), func((*this)[tc::hi]) );
			}

		private:
			template< typename TPos, typename TExtent >
			static constexpr interval<T> from_extent_impl( TPos&& pos, TExtent&& extent, tc::lohi const lohi ) noexcept {
				switch_no_default(lohi) {
					case tc::lo: {
						auto end = pos + tc_move_if_owned(extent);
						static_assert(tc::safely_convertible_to<decltype(end)&&, T>, "Cannot initialize an interval with an unsafe conversion");
						return interval<T>(tc_move_if_owned(pos), tc_move(end));
					}
					case tc::hi: {
						auto begin = pos - tc_move_if_owned(extent);
						static_assert(tc::safely_convertible_to<decltype(begin)&&, T>, "Cannot initialize an interval with an unsafe conversion");
						return interval<T>(tc_move(begin), tc_move_if_owned(pos));
					}
				}
			}

			template< bool bGeneralized, typename TPos, typename TExtent >
			static constexpr interval<T> centered_interval_impl(TPos&& pos, TExtent&& extent) noexcept {
				static_assert(std::same_as<tc::decay_t<TExtent>, difference_type>, "Ambiguous interpretation: convert the base position or the provided extent, so that their types match");
				// make use of the precondition center(a + c, b + c) = c + center(a, b)
				auto begin = tc_move_if_owned(pos) - tc::internal_lower_half<bGeneralized>(extent);
				auto end = begin + tc_move_if_owned(extent);
				static_assert( tc::safely_convertible_to<decltype(begin)&&, T> );
				static_assert( tc::safely_convertible_to<decltype(end)&&, T> );
				return interval<T>( tc_move(begin), tc_move(end) );
			}

		public:
			template< typename TPos, typename TExtent >
			[[nodiscard]] static constexpr interval<T> from_extent( TPos&& pos, TExtent&& extent, tc::lohi const lohi ) noexcept
			{
				return from_extent_impl(tc_move_if_owned(pos), tc_move_if_owned(extent), lohi);
			}

			template< bool bGeneralized, typename TPos, typename TExtent >
			[[nodiscard]] static constexpr interval<T> centered_interval(TPos&& pos, TExtent&& extent) noexcept 
			{
				return centered_interval_impl<bGeneralized>(tc_move_if_owned(pos), tc_move_if_owned(extent));
			}

			template< typename TPos, typename TExtent >
			[[nodiscard]] static constexpr interval<T> from_extent( TPos&& pos, TExtent&& extent, EAlign const ealign ) noexcept
			{
				switch_no_default(ealign) {
					case ealignLOW: {
						return from_extent_impl(tc_move_if_owned(pos), tc_move_if_owned(extent), tc::lo);
					}
					case ealignHIGH: {
						return from_extent_impl(tc_move_if_owned(pos), tc_move_if_owned(extent), tc::hi);
					}
					case ealignCENTER: {
						return centered_interval_impl</*bGeneralized*/false>(tc_move_if_owned(pos), tc_move_if_owned(extent));
					}
				}
			}

			template< typename TExtent >
			constexpr void expand(TExtent&& extent) & noexcept {
				(*this)[tc::lo] -= extent;
				(*this)[tc::hi] += tc_move_if_owned(extent);
			}

			template< typename TExtent >
			constexpr void expand_to(TExtent&& extent) & noexcept {
				*this = interval<tc::decay_t<T>>::template centered_interval</*bGeneralized*/true>(
					tc::internal_midpoint</*bGeneralized*/true>((*this)[tc::lo], (*this)[tc::hi]),
					tc::implicit_cast<difference_type>(tc_move_if_owned(extent))
				);
			}

			constexpr void expand_to_integer() & noexcept {
				static_assert(std::floating_point<T>);
				// Rounding an empty interval may make it non-empty, which might not be intended.
				_ASSERTE(!empty());
				(*this)[tc::lo] = tc::floor((*this)[tc::lo]);
				(*this)[tc::hi] = std::ceil((*this)[tc::hi]);
			}

			template <typename TTarget>
			[[nodiscard]] interval<TTarget> expanding_cast() const& noexcept;

			template <typename TTarget>
			[[nodiscard]] interval<TTarget> expanding_cast_inclusive() const& noexcept;

			template< typename TExtent >
			constexpr void expand_length(TExtent&& extent) & noexcept {
				expand_to(length() + tc_move_if_owned(extent));
			}

			template< typename TExtent >
			constexpr void ensure_length(TExtent&& extent) & noexcept {
				if (tc::less(length(), extent)) {
					expand_to(tc_move_if_owned(extent));
				}
			}

			constexpr void swap() & noexcept {
				tc::swap((*this)[tc::lo], (*this)[tc::hi]);
			}

			template<typename PredLess = std::less<void>>
			[[nodiscard]] constexpr bool empty(PredLess predLess = PredLess()) const& noexcept {
				return !predLess( (*this)[tc::lo], (*this)[tc::hi] );
			}

			[[nodiscard]] constexpr bool empty_inclusive() const& noexcept {
				return tc::less((*this)[tc::hi], (*this)[tc::lo]);
			}

			[[nodiscard]] constexpr difference_type distance(T const& t) const& noexcept {
				_ASSERTE( !empty() );
				if (tc::less(t, (*this)[tc::lo])) {
					return (*this)[tc::lo] - t;
				} else if (tc::less((*this)[tc::hi], t)) {
					return tc::next(t - (*this)[tc::hi]);
				} else {
					tc_return_cast(tc::zero);
				}
			}

			[[nodiscard]] constexpr difference_type distance_inclusive(T const& t) const& noexcept {
				_ASSERTE( !empty_inclusive() );
				if (tc::less(t, (*this)[tc::lo])) {
					return (*this)[tc::lo] - t;
				} else if (tc::less((*this)[tc::hi], t)) {
					return t - (*this)[tc::hi];
				} else {
					tc_return_cast(tc::zero);
				}
			}

			[[nodiscard]] constexpr difference_type distance_inclusive(interval const& intvl) const& noexcept {
				_ASSERTE( !empty_inclusive() );
				_ASSERTE( !intvl.empty_inclusive() );
				if (tc::less(intvl[tc::hi], (*this)[tc::lo])) {
					return (*this)[tc::lo] - intvl[tc::hi];
				} else if (tc::less((*this)[tc::hi], intvl[tc::lo])) {
					return intvl[tc::lo] - (*this)[tc::hi];
				} else {
					tc_return_cast(tc::zero);
				}
			}

		private:
			template<typename Self, typename S, typename R = tc::common_reference_t<tc::apply_cvref_t<T, Self&&>, S&&>>
			static R clamp_inclusive_(Self&& self, S&& s) noexcept {
				_ASSERT( !self.empty_inclusive() );
				if (tc::less(s, self[tc::lo])) {
					return static_cast<R>(tc_move_if_owned(self)[tc::lo]); // static_cast to convert from const& to const&&.
				} else if (tc::less(self[tc::hi], s)) {
					return static_cast<R>(tc_move_if_owned(self)[tc::hi]);
				} else {
					return static_cast<R>(tc_move_if_owned(s));
				}
			}

			template<typename Self, typename S>
			static tc::apply_cvref_t<T, Self&&> closest_boundary_(Self&& self, S&& s) noexcept {
				_ASSERTE( !self.empty_inclusive() );
				return tc_move_if_owned(self)[tc::not_if(tc::less(s, self.midpoint()), tc::hi)];
			}

			template<typename Self, typename S>
			static tc::apply_cvref_t<T, Self&&> farthest_boundary_(Self&& self, S&& s) noexcept {
				_ASSERTE( !self.empty_inclusive() );
				return tc_move_if_owned(self)[tc::not_if(tc::less(s, self.midpoint()), tc::lo)];
			}

			template<typename Self, typename S>
			static tc::apply_cvref_t<T, Self&&> opposite_boundary_(Self&& self, S&& s) noexcept {
				return tc_move_if_owned(self)[tc::not_if(self[tc::lo] == s || (_ASSERTE(self[tc::hi] == s), false), tc::lo)];
			}

		public:
			TC_RVALUE_THIS_OVERLOAD_MOVABLE_MUTABLE_REF(clamp_inclusive)
			TC_RVALUE_THIS_OVERLOAD_MOVABLE_MUTABLE_REF(closest_boundary)
			TC_RVALUE_THIS_OVERLOAD_MOVABLE_MUTABLE_REF(farthest_boundary)
			TC_RVALUE_THIS_OVERLOAD_MOVABLE_MUTABLE_REF(opposite_boundary)

			template<TC_ENABLE_SFINAE, typename T2>
			[[nodiscard]] constexpr tc::common_type_t<TC_SFINAE_TYPE(T), T2&&> clamp_exclusive(T2&& t) const& noexcept {
				static_assert(
#ifdef TC_PRIVATE
					!tc::floating_point_or_chrono_like<tc::decay_t<decltype(t)>>,
#else
					!tc::floating_point_like<tc::decay_t<decltype(t)>>,
#endif
					"For floating-point-like types, use clamp_inclusive and clearly state what you want"
				);
				if (tc::less(t, (*this)[tc::lo])) {
					return (*this)[tc::lo];
				} else {
					return tc::min(tc::prev((*this)[tc::hi]), tc_move_if_owned(t));
				}
			}

			[[nodiscard]] constexpr auto midpoint() const& noexcept {
				return tc::midpoint((*this)[tc::lo], (*this)[tc::hi]);
			}

			[[nodiscard]] constexpr auto midpoint_rounded() const& noexcept {
				return tc::internal_midpoint</*bGeneralized*/true>((*this)[tc::lo], (*this)[tc::hi]);
			}

			[[nodiscard]] constexpr decltype(auto) length() const& noexcept {
				// overflows with tc::empty_interval<T>
				return (*this)[tc::hi] - (*this)[tc::lo];
			}

			[[nodiscard]] constexpr difference_type saturated_length() const& noexcept {
				// This should also work for unsigned integers (returning length clamped to [0..max]), but this probably wouldn't be an intended behavior
				static_assert(tc::actual_signed_integer<T>);
				return tc::less((*this)[tc::lo], 0)
					? tc::less((*this)[tc::hi], std::numeric_limits<T>::max() + (*this)[tc::lo]) ? (*this)[tc::hi] - (*this)[tc::lo] : std::numeric_limits<T>::max()
					: tc::less(std::numeric_limits<T>::lowest() + (*this)[tc::lo], (*this)[tc::hi]) ? (*this)[tc::hi] - (*this)[tc::lo] : std::numeric_limits<T>::lowest();
			}

			//returns a value X such that tc_modified(intvl, _.ensure_length(this->length())).contains(*this + X)
			[[nodiscard]] constexpr difference_type OffsetToFit(interval<T> const& intvl) const& noexcept {
				_ASSERTE( !empty_inclusive() ); // intvl[tc::lo]==intvl[tc::hi] is treated like intvl very small
				if (tc::less((*this)[tc::lo], intvl[tc::lo])) {
					auto t=intvl[tc::lo]-(*this)[tc::lo];
					if (tc::less(intvl[tc::hi], (*this)[tc::hi]+t)) {
						// if *this does not fit into intvl, center *this on intvl
						t=tc::internal_midpoint</*bGeneralized*/true>(intvl[tc::lo],intvl[tc::hi])-tc::internal_midpoint</*bGeneralized*/true>((*this)[tc::lo],(*this)[tc::hi]);
					}
					return t;
				} else if (tc::less(intvl[tc::hi], (*this)[tc::hi])) {
					auto t=intvl[tc::hi]-(*this)[tc::hi];
					if (tc::less((*this)[tc::lo]+t, intvl[tc::lo])) {
						// if *this does not fit into intvl, center *this on intvl
						t=tc::internal_midpoint</*bGeneralized*/true>(intvl[tc::lo],intvl[tc::hi])-tc::internal_midpoint</*bGeneralized*/true>((*this)[tc::lo],(*this)[tc::hi]);
					}
					return t;
				} else {
					tc_return_cast( tc::zero );
				}
			}

			constexpr void FitInsideOf(interval<T> const& intvl) & noexcept {
				tc_auto_cref(tLength, length());
				if (!tc::less(tLength, intvl.length())) {
					*this = intvl;
				} else if (tc::less((*this)[tc::lo], intvl[tc::lo])) {
					(*this)[tc::hi]=intvl[tc::lo]+tLength;
					(*this)[tc::lo]=intvl[tc::lo];
					_ASSERTE(!(intvl[tc::hi]<(*this)[tc::hi]));
				} else if (tc::less(intvl[tc::hi], (*this)[tc::hi])) {
					(*this)[tc::lo]=intvl[tc::hi]-tLength;
					(*this)[tc::hi]=intvl[tc::hi];
					_ASSERTE(!((*this)[tc::lo]<intvl[tc::lo]));
				}
			}

			auto gaps_around(interval<T> const& intvlInner) const& noexcept {
				return tc::transform(tc::enumerate(tc::zip(*this, intvlInner)), tc_fn(tc::interval));
			}

			auto margins_around(interval<T> const& intvlInner) const& noexcept {
				_ASSERT(!empty_inclusive());
				_ASSERT(!intvlInner.empty_inclusive());
				return tc::transform(gaps_around(intvlInner), tc_mem_fn(.length));
			}

			[[nodiscard]] constexpr auto Val(EAlign const ealign) const& noexcept {
				switch_no_default(ealign) {
					case ealignLOW:
						return (*this)[tc::lo];
					case ealignHIGH:
						return (*this)[tc::hi];
					case ealignCENTER:
						return midpoint();
				}
			}

			template<typename SetOrVectorImpl, typename Alloc>
			[[nodiscard]] bool contains( interval_set<T, std::less<void>, interval<T>, SetOrVectorImpl, Alloc> const& intvlset ) const& noexcept {
				return tc::empty(intvlset) || contains( intvlset.bound_interval() );
			}

			template<typename U>
			[[nodiscard]] constexpr bool naive_contains( interval<U> const& intvl ) const& noexcept {
				// no special treatment for empty or inverse intervals
				return !(tc::less(intvl[tc::lo], (*this)[tc::lo]) || tc::less((*this)[tc::hi], intvl[tc::hi]));
			}

			template<typename U>
			[[nodiscard]] constexpr bool contains( interval<U> const& intvl ) const& noexcept {
				return intvl.empty() || naive_contains(intvl);
			}

			template<typename S> 
			[[nodiscard]] constexpr bool contains(S const& t) const& noexcept {
				return !tc::less(t, (*this)[tc::lo]) && tc::less(t, (*this)[tc::hi]);
			}

			template<typename S> 
			[[nodiscard]] constexpr bool contains_inclusive(S const& t) const& noexcept {
				return !(tc::less(t, (*this)[tc::lo]) || tc::less((*this)[tc::hi], t));
			}

			template<typename S>
			[[nodiscard]] constexpr bool contains_exclusive(S const& t) const& noexcept {
				return tc::less((*this)[tc::lo], t) && tc::less(t, (*this)[tc::hi]);
			}

			template<typename SetOrVectorImpl, typename Alloc>
			[[nodiscard]] bool intersects( interval_set<T, std::less<void>, interval<T>, SetOrVectorImpl, Alloc> const& intvlset ) const& noexcept {
				auto itinterval=tc::upper_bound<tc::return_border>(intvlset, *this);
				return (itinterval!=tc::end(intvlset) && intersects(*itinterval)) 
					|| (itinterval!=tc::begin(intvlset) && intersects(*(--itinterval)));
			}

			template<typename S> 
			[[nodiscard]] constexpr bool intersects(interval<S> const& intvl) const& noexcept {
				bool const bLhsEndFirst= tc::less((*this)[tc::hi], intvl[tc::hi]);
				if (tc::less((*this)[tc::lo], intvl[tc::lo])) {
					return bLhsEndFirst ? tc::less(intvl[tc::lo], (*this)[tc::hi]) : tc::less(intvl[tc::lo], intvl[tc::hi]);
				} else {
					return bLhsEndFirst ? tc::less((*this)[tc::lo], (*this)[tc::hi]) : tc::less((*this)[tc::lo], intvl[tc::hi]);
				}
			}

			template<typename S> 
			[[nodiscard]] constexpr bool naive_intersects(interval<S> const& intvl) const& noexcept {
				// no special treatment for empty or inverse intervals
				return tc::less((*this)[tc::lo], intvl[tc::hi]) && tc::less(intvl[tc::lo], (*this)[tc::hi]);
			}

			template<typename S>
			[[nodiscard]] constexpr bool intersects_inclusive(interval<S> const& intvl) const& noexcept {
				// no special treatment for empty or inverse intervals
				return !tc::less(intvl[tc::hi], (*this)[tc::lo]) && !tc::less((*this)[tc::hi], intvl[tc::lo]);
			}

			template<typename Rhs> requires tc::instance_or_derived<std::remove_reference_t<Rhs>, tc::interval>
			constexpr interval<T>& operator&=(Rhs&& rhs) & noexcept {
				static_assert(
					std::same_as<tc::decay_t<T>, tc::range_value_t<Rhs>>,
					"Are you sure you want to intersect intervals of different types? "
					"Consider tc::all_values_interval<T> != tc::all_values_interval<U>. "
					"Use implicit_cast to enable the operation."
				);
				tc::assign_max( (*this)[tc::lo], tc_move_if_owned(rhs)[tc::lo] );
				tc::assign_min( (*this)[tc::hi], tc_move_if_owned(rhs)[tc::hi] );
				return *this;
			}

			constexpr void CanonicalEmpty() & noexcept {
				if (empty()) {
					*this = tc::empty_interval<T>;
				}
			}

			template<typename U>
			constexpr void include(U&& u) & noexcept {
				static_assert( tc::safely_convertible_to<U&&, tc::decay_t<T>> );
				_ASSERTE( tc::empty_interval<T> == *this || !empty() );
				tc::decay_t<T> t = tc_move_if_owned(u);
				tc::assign_min( (*this)[tc::lo], t );
				tc::next_inplace(t);
				tc::assign_max( (*this)[tc::hi], tc_move(t) );
			}

			template<typename U>
			constexpr void include_inclusive(U&& u) & noexcept {
				_ASSERTE( tc::empty_interval<T> == *this || !empty_inclusive() );
				tc::assign_min( (*this)[tc::lo], u );
				tc::assign_max( (*this)[tc::hi], tc_move_if_owned(u) );
			}

			template<typename Rhs> requires tc::instance_or_derived<std::remove_reference_t<Rhs>, tc::interval>
			constexpr interval<T>& operator|=(Rhs&& rhs) & noexcept {
				static_assert(
					std::same_as<tc::decay_t<T>, tc::range_value_t<Rhs>>,
					"Are you sure you want to take the union of intervals of different types? "
					"Consider tc::empty_interval<T> != tc::empty_interval<U>. "
					"Use implicit_cast to enable the operation."
				);
				_ASSERTDEBUG( tc::empty_interval<T> == *this || !empty_inclusive() );
				_ASSERTDEBUG( tc::empty_interval<tc::range_value_t<Rhs>> == rhs || !rhs.empty_inclusive() );
				tc::assign_min( (*this)[tc::lo], tc_move_if_owned(rhs)[tc::lo] );
				tc::assign_max( (*this)[tc::hi], tc_move_if_owned(rhs)[tc::hi] );
				return *this;
			}

			[[nodiscard]] constexpr auto operator-() const& noexcept {
				interval<tc::decay_t<T>> copy=*this;
				copy.negate();
				return copy;
			}

			constexpr void negate() & noexcept {
				-tc::inplace((*this)[tc::lo]);
				-tc::inplace((*this)[tc::hi]);
				swap();
			}

			[[nodiscard]] constexpr auto range() const& noexcept {
				// tc::iota does not support end < begin. So for such empty ranges, we need to return tc::iota(begin, begin)
				return tc::iota( (*this)[tc::lo], tc::max((*this)[tc::lo], (*this)[tc::hi]) );
			}

#ifdef TC_PRIVATE
		private:
			void LoadTypeImpl(CVersionedLoadHandler& loadhandler) & THROW(ExLoadFail);
			friend void LoadType_impl(interval& intvl, CVersionedLoadHandler& loadhandler) THROW(ExLoadFail) {
				intvl.LoadTypeImpl(loadhandler); // THROW(ExLoadFail)
			}
			LOADMETHODDECL( typename interval::PersistentType )
			SAVEMETHODDECL;
#endif
		};

		TC_DENSE_MAP_DEDUCTION_GUIDES(interval)

		template<typename T>
		template<typename TTarget>
		interval<TTarget> interval<T>::expanding_cast_inclusive() const& noexcept {
			_ASSERT(!empty_inclusive());
			return {
				tc::rounding_cast<TTarget>( (*this)[tc::lo], tc::roundFLOOR ),
				tc::rounding_cast<TTarget>( (*this)[tc::hi], tc::roundCEIL )
			};
		}

		template<typename T>
		template<typename TTarget>
		interval<TTarget> interval<T>::expanding_cast() const& noexcept {
			_ASSERT(!empty()); // Rounding an empty interval may make it non-empty, which might not be intended.
			return expanding_cast_inclusive<TTarget>();
		}

		template<typename T>
		[[nodiscard]] constexpr tc::enumset<T> operator~(tc::interval<T> const& intvl) noexcept {
			return ~tc::enumset<T>(intvl);
		}
	}

// In addition to intervals where the values of .begin and .end represent definite geometric positions in a 1-dimenional, ordered universe modelled by T, we use
// interval<T> for ordered pairs of T where values form abstract positions in a more general sense, e.g., interval< Ref<CGridline> >.
//
// For intervals of the second kind, T::operator< might not exist at all, or - as in Ref<CGridline> - may implement a different ordering than the one we mean.
// One must not perform any operation involving operator< on such intervals. This includes algebraic operators, tests for emptiness and intersection, but also
// AssertSameOrder, which was formerly used for checking the result of interval<T>::transform. We clearly want to use interval<T>::transform for intervals of the
// second kind, so I took it out. -- Valentin
//
// Alternative paths (discussion with Volker, Vladimir, Edgar):
//
// - "use a std::pair for intervals of the second type"
//   BAD IDEA, obscures semantic, we clearly want some parts of the interval interface, e.g., transform.
//
// - "intervals of non-fundamental T are of second type"
//   COUNTEREXAMPLE: gridvalue.
//
// - "intervals of fundamental T are of first type". (path taken by Volker for former implementation of AssertSameOrder, see below)
//   COUNTEREXAMPLE: ForEachPentagonSpan, [tc::lo] and [tc::hi] are gridline anchor indices.
//
// - "customize interval with a predicate for less"
//   Blows up the type for something that was never needed until today (with exception of AssertSameOrder). In addition, the order may be incomputable
//   from the values of T alone.
//
// - "provide a second interval type implementing the non-arithmetic parts of the interval interface only"
//   Sensible, could be considered later.
//		- Make sure intervals of the first kind can be passed as intervals of the second kind (could use inheritance).
//		- In generic code, can we always tell which type of interval interface should be used (in particular, when passing intervals to some facility specified by user)?

//template<typename T1, typename T2>
//std::enable_if_t< std::is_arithmetic<T1>::value && std::is_arithmetic<T2>::value >
//AssertSameOrder(interval<T1> const& intvl1, interval<T2> const& intvl2) {
//	_ASSERTEQUAL( tc::empty(intvl1), tc::empty(intvl2) );
//}
//
//template<typename T1, typename T2>
//std::enable_if_t<!( std::is_arithmetic<T1>::value && std::is_arithmetic<T2>::value )>
//AssertSameOrder(interval<T1> const& intvl1, interval<T2> const& intvl2) {
//	/* cannot evaluate order */;
//}

	template<typename T1, typename T2>
	[[nodiscard]] constexpr interval< tc::common_type_t< T1, T2 > > make_interval_sort(T1&& t1, T2&& t2) noexcept {
		tc::assert_not_isnan(t1); // TODO: remove once tc::less takes care of this
		tc::assert_not_isnan(t2); // TODO: remove once tc::less takes care of this
		if (tc::less(t2, t1)) {
			return interval< tc::common_type_t< T1, T2 > >(tc_move_if_owned(t2), tc_move_if_owned(t1));
		} else {
			return interval< tc::common_type_t< T1, T2 > >(tc_move_if_owned(t1), tc_move_if_owned(t2));
		}
	}

	template<typename T, typename Extent>
	[[nodiscard]] constexpr auto make_interval(T&& pos, Extent&& extent, EAlign ealign)
		return_decltype_noexcept( interval< tc::decay_t<T> >::from_extent(tc_move_if_owned(pos), tc_move_if_owned(extent), ealign) )
	
	template<typename T, typename Extent>
	[[nodiscard]] constexpr auto make_interval(T&& pos, Extent&& extent, tc::lohi lohi)
		return_decltype_noexcept( interval< tc::decay_t<T> >::from_extent(tc_move_if_owned(pos), tc_move_if_owned(extent), lohi) )

	template<typename Rng> requires tc::is_iota_range<Rng>::value
	[[nodiscard]] constexpr auto make_interval(Rng const& rng) return_decltype_MAYTHROW(
		tc::interval(*tc::begin(rng), *tc::end(rng))
	)

	template<typename T, typename Extent>
	[[nodiscard]] constexpr auto make_centered_interval(T&& pos, Extent&& extent)
		return_decltype_noexcept(interval< tc::decay_t<T> >::template centered_interval</*bGeneralized*/false>(tc_move_if_owned(pos), tc_move_if_owned(extent) ) )
		
	template<typename T>
	[[nodiscard]] constexpr auto make_singleton_interval(T&& value) noexcept {
		return interval<tc::decay_t<T>>(tc_move_if_owned(value), tc::next(value));
	}

	namespace interval_adl {
		template<typename Lhs, typename Rhs> requires
			tc::instance_or_derived<std::remove_reference_t<Lhs>, tc::interval> &&
			tc::instance_or_derived<std::remove_reference_t<Rhs>, tc::interval>
		[[nodiscard]] constexpr auto operator&(Lhs&& lhs, Rhs&& rhs) noexcept {
			static_assert(
				std::same_as<tc::range_value_t<Lhs>, tc::range_value_t<Rhs>>,
				"Are you sure you want to intersect intervals of different types? "
				"Consider tc::all_values_interval<T> != tc::all_values_interval<U>. "
				"Use implicit_cast to enable the operation."
			);
			return tc::interval(
				tc::max(tc_move_if_owned(lhs)[tc::lo], tc_move_if_owned(rhs)[tc::lo]),
				tc::min(tc_move_if_owned(lhs)[tc::hi], tc_move_if_owned(rhs)[tc::hi])
			);
		}

		template<typename Lhs, typename Rhs> requires
			tc::instance_or_derived<std::remove_reference_t<Lhs>, tc::interval> &&
			tc::instance_or_derived<std::remove_reference_t<Rhs>, tc::interval>
		[[nodiscard]] constexpr auto operator|(Lhs&& lhs, Rhs&& rhs) noexcept {
			static_assert(
				std::same_as<tc::range_value_t<Lhs>, tc::range_value_t<Rhs>>,
				"Are you sure you want to take the union of intervals of different types? "
				"Consider tc::empty_interval<T> != tc::empty_interval<U>. "
				"Use implicit_cast to enable the operation."
			);
			_ASSERTE( tc::empty_interval<tc::range_value_t<Lhs>> == lhs || !lhs.empty_inclusive() );
			_ASSERTE( tc::empty_interval<tc::range_value_t<Rhs>> == rhs || !rhs.empty_inclusive() );
			return tc::interval(
				tc::min(tc_move_if_owned(lhs)[tc::lo], tc_move_if_owned(rhs)[tc::lo]),
				tc::max(tc_move_if_owned(lhs)[tc::hi], tc_move_if_owned(rhs)[tc::hi])
			);
		}
	}

	template< typename T, typename Rng >
	[[nodiscard]] constexpr interval<T> bound_interval( Rng const& rngintvl ) noexcept {
		return tc::accumulate(rngintvl, tc::empty_interval<T>, tc::fn_assign_bit_or());
	}

	template<typename Rng, typename Pred>
	[[nodiscard]] constexpr auto minmax_interval(Rng&& rng, Pred const& pred) noexcept {
		std::optional<tc::interval<tc::range_value_t<Rng>>> ointvlMinMax;
		tc::for_each(tc_move_if_owned(rng), [&](auto&& t) noexcept {
			if(!ointvlMinMax) {
				tc::optional_emplace(ointvlMinMax, tc::fill_tag, tc_move_if_owned(t));
			} else if(!tc::assign_better(pred, (*ointvlMinMax)[tc::lo], tc_move_if_owned(t))) {
				tc::assign_better(tc::not_fn(pred), (*ointvlMinMax)[tc::hi], tc_move_if_owned(t));
			}
		});
		return *VERIFY(tc_move(ointvlMinMax));
	}

	template<typename Rng>
	[[nodiscard]] constexpr auto minmax_interval(Rng&& rng) noexcept {
		return tc::minmax_interval(tc_move_if_owned(rng), fn_less());
	}

	template<typename Rng>
	[[nodiscard]] auto minmax_interval_elements(Rng&& rng) noexcept {
		auto pairit = std::minmax_element(tc::begin(rng), tc::end(rng)); // libcxx doesn't have std::ranges::minmax_element yet
		return tc::interval(pairit.first, pairit.second);
	}

	template<typename Rng, typename T>
	[[nodiscard]] constexpr auto slice_by_interval(Rng&& rng, tc::interval<T> const& intvl) noexcept(tc::nothrow_traversable<Rng>) {
		if constexpr (tc::instance<tc::slice_t<Rng>, tc::no_adl::slice_range>) { // Avoid intermediate construction of index_iterator and optimize TC_CHECKS.
			tc_auto_cref(nLo, intvl[tc::lo]);
			tc_auto_cref(nHi, intvl[tc::hi]);
#ifdef TC_CHECKS
			// The debug-only asserts are subsumed by other asserts below, if size_raw(rng) < SIZE_T_MAX/2.
			_ASSERTDEBUG(0 <= nLo);
			_ASSERTDEBUG(0 <= nHi);
			auto const uHi = static_cast<std::size_t>(nHi); // if nHi < 0, uHi would be SIZE_T_MAX + nHi + 1
			_ASSERTE(static_cast<std::size_t>(nLo) <= uHi);
			_ASSERTE(uHi <= tc::size_raw(rng));
#endif
			return tc::slice_t<Rng>(tc::no_adl::from_and_length_tag, tc_move_if_owned(rng), nLo, nHi - nLo);
		} else {
			_ASSERTE(!intvl.empty_inclusive());
			return tc::slice(
				tc_move_if_owned(rng),
				tc::begin_next<tc::return_border>(rng, intvl[tc::lo]),
				tc::begin_next<tc::return_border>(rng, intvl[tc::hi])
			);
		}
	}

	template<typename Rng, typename T>
	[[nodiscard]] constexpr auto linear_slice_by_interval(Rng&& rng, tc::interval<T> const& intvl) noexcept(tc::nothrow_traversable<Rng>) {
		if constexpr (tc::has_advance_index<Rng>) {
			return tc::slice_by_interval(tc_move_if_owned(rng), intvl);
		} else {
			_ASSERT(!intvl.empty_inclusive());
			auto const itBegin = tc::linear_begin_next<tc::return_border>(rng, intvl[tc::lo]);
			auto itEnd = itBegin;
			for (auto n = intvl.length(); 0 < n; --n) {
				_ASSERT(itEnd != tc::end(rng));
				++itEnd;
			}
			return tc::slice(itBegin, itEnd);
		}
	}

	template<typename RngIntvl, typename Less>
	[[nodiscard]] auto ordered_overlapping_intervals_raw(RngIntvl&& rngintvl, Less less) noexcept {
		return [rngintvl=tc::make_reference_or_value(tc_move_if_owned(rngintvl)), less = tc_move(less)](auto sink) noexcept {
			if(!tc::empty(*rngintvl)) {
				_ASSERTDEBUG(tc::is_sorted(*rngintvl, tc::projected(less, tc_member([tc::lo]))));
				auto itintvlOverlapBegin=tc::begin(*rngintvl);
				auto itintvlLastOverlap=itintvlOverlapBegin;
				tc_return_if_break(tc::for_each(tc::make_range_of_iterators(tc::begin_next<tc::return_drop>(*rngintvl)), [&](auto const& itintvlCurr) noexcept {
					tc_auto_cref(intvlLastOverlap, *itintvlLastOverlap);
					tc_auto_cref(intvlCurr, *itintvlCurr);
					if(less(intvlLastOverlap[tc::hi], intvlCurr[tc::lo])) {
						tc_return_if_break(tc::yield(sink, *rngintvl, itintvlOverlapBegin, itintvlCurr, itintvlLastOverlap))
						itintvlOverlapBegin=itintvlCurr;
						itintvlLastOverlap=itintvlCurr;
					} else if(less(intvlLastOverlap[tc::hi], intvlCurr[tc::hi])) {
						itintvlLastOverlap=itintvlCurr;
					}
					return tc::continue_;
				}));
				tc_return_if_break(tc::yield(sink, *rngintvl, itintvlOverlapBegin, tc::end(*rngintvl), itintvlLastOverlap))
			}
			return tc::continue_;
		};
	}

	template<typename RngIntvl, typename Less = tc::fn_less>
	[[nodiscard]] auto ordered_overlapping_intervals(RngIntvl&& rngintvl, Less&& less = Less()) noexcept {
		return tc::transform(
			ordered_overlapping_intervals_raw(
				tc_move_if_owned(rngintvl),
				tc_move_if_owned(less)
			),
			[](auto const& rngintvl, auto const& itBegin, auto const& itEnd, tc::unused /*itMax*/) noexcept {
				return tc::slice(rngintvl, itBegin, itEnd);
			}
		);
	}

	// tc::interval_set like range of non-overlapping / non-touching intervals, given that rngintvl is ordered by intvl[tc::lo]
	template<typename RngIntvl, typename Less = tc::fn_less>
	[[nodiscard]] auto ordered_intervals(RngIntvl&& rngintvl, Less&& less = Less()) noexcept {
		return tc::generator_range_output<tc::range_value_t<RngIntvl>>(
			tc::transform(
				ordered_overlapping_intervals_raw(
					tc_move_if_owned(rngintvl),
					tc_move_if_owned(less)
				),
				[](tc::unused/*rngintvl*/, auto const& itBegin, tc::unused /*itEnd*/, auto const& itMax) noexcept {
					return tc::interval((*itBegin)[tc::lo], (*itMax)[tc::hi]);
				}
			)
		);
	}

	template<typename RngIntvl, typename Project, typename Less = tc::fn_less>
	auto ordered_concatenated_intervals(RngIntvl&& rngintvl, Project project, Less&& less = Less()) noexcept {
		return tc::transform(
			ordered_overlapping_intervals_raw(
				tc::transform(
					tc_move_if_owned(rngintvl),
					[project = tc_move(project)](auto const& intvl) noexcept {
						return intvl.transform(project);
					}
				),
				tc_move_if_owned(less)
			),
			[&](tc::unused /*rng*/, auto const& itBegin, auto const& itEnd, auto const& itMax) noexcept {
				return tc::make_tuple(
					tc::interval((*itBegin.element_base())[tc::lo], (*itMax.element_base())[tc::hi]),
					tc::slice(rngintvl,itBegin.border_base(), itEnd.border_base())
				);
			}
		);
	}
} // namespace tc
