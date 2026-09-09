// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt
#pragma once
#include "../interval.h"

namespace tc {
	namespace no_adl {
		template<typename T, typename TInterval, typename PredLess>
		struct less_begin : private PredLess {
			less_begin() noexcept = default;

			explicit less_begin(PredLess predLess) noexcept
				: PredLess(tc_move(predLess))
			{}

			bool operator()(TInterval const& intvlLeft, TInterval const& intvlRight) const& noexcept {
				return less_key()(intvlLeft[tc::lo], intvlRight[tc::lo]);
			}

			using is_transparent = void;
			bool operator()(TInterval const& intvlLeft, T const& tRight) const& noexcept {
				return less_key()(intvlLeft[tc::lo], tRight);
			}
			bool operator()(T const& tLeft, TInterval const& intvlRight) const& noexcept {
				return less_key()(tLeft, intvlRight[tc::lo]);
			}
		private:
			TC_DEFINE_THIS_TYPE;
			static decltype(auto) less_key_(auto&& self) noexcept {
				return tc::base_cast<PredLess>(tc_move_if_owned(self));
			}
		public:
			TC_RVALUE_THIS_OVERLOAD_MOVABLE_MUTABLE_REF(less_key);
		};	

		// deprecated, had disadvantage that you can only sort by one criterion, not different criterions in different parts of the code
		template<typename T, typename PredLess, typename Alloc>
		struct vector_as_set : tc::vector< T, Alloc >, private PredLess {
			using iterator = tc::iterator_t<tc::vector<T, Alloc>>;
			using const_iterator = tc::iterator_t<tc::vector<T, Alloc> const>;
			using base_ = tc::vector< T, Alloc >;

			using key_type = T; // detection as set-like
	
			iterator lower_bound(T const& t) & noexcept {
				return tc::lower_bound<tc::return_border>(tc::base_cast<tc::vector<T>>(*this), t, key_comp());
			}

			const_iterator lower_bound(T const& t) const& noexcept {
				return tc::lower_bound<tc::return_border>(tc::base_cast<tc::vector<T>>(*this), t, key_comp());
			}

			iterator upper_bound(T const& t) & noexcept {
				return tc::upper_bound<tc::return_border>(tc::base_cast<tc::vector<T>>(*this), t, key_comp());
			}

			const_iterator upper_bound(T const& t) const& noexcept {
				return tc::upper_bound<tc::return_border>(tc::base_cast<tc::vector<T>>(*this), t, key_comp());
			}

			template< typename A0 >
			iterator emplace_hint(iterator& itWhere, A0&& a0) & noexcept {
				iterator it = base_::emplace(itWhere, tc_move_if_owned(a0) );
				itWhere = it;
				++itWhere;
				return it;
			}

			template< typename A0, typename A1 >
			iterator emplace_hint(iterator& itWhere, A0&& a0, A1&& a1) & noexcept {
				iterator it = base_::emplace(itWhere, tc_move_if_owned(a0), tc_move_if_owned(a1) );
				itWhere = it;
				++itWhere;
				return it;
			}
		private:
			TC_DEFINE_THIS_TYPE;
			static decltype(auto) key_comp_(auto&& self) noexcept {
				return tc::base_cast<PredLess>(tc_move_if_owned(self));
			}
		public:
			TC_RVALUE_THIS_OVERLOAD_MOVABLE_MUTABLE_REF(key_comp);
		};
	}

	namespace interval_set_adl {
		template<typename T, typename PredLess, typename TInterval, typename SetOrVectorImpl, typename Alloc>
		struct interval_set :
			tc::setlike<tc::addable<>>
		{
		private:
			using Cont=std::conditional_t<
				std::same_as< SetOrVectorImpl, use_set_impl_tag_t >,
				tc::set< TInterval, tc::no_adl::less_begin< T, TInterval, PredLess >, Alloc >,
				tc::no_adl::vector_as_set< TInterval, tc::no_adl::less_begin< T, TInterval, PredLess >, Alloc >
			>;
			Cont m_cont;

		public:
			using const_iterator = tc::iterator_t<Cont const>;
	
			interval_set() noexcept
			{}

			explicit interval_set(PredLess predLess) noexcept
				: m_cont(tc::no_adl::less_begin< T, TInterval, PredLess >(tc_move(predLess)))
			{}

			explicit interval_set(TInterval const& intvl) noexcept {
				*this |= intvl;
			}

			template<tc::instance<tc::interval_set> IntervalSetSrc>
			friend interval_set make_impl(std::type_identity<interval_set>, IntervalSetSrc const& intvlsetSrc) noexcept {
				return tc_modified(interval_set(), tc::assign(_.m_cont, intvlsetSrc));
			}

			const_iterator begin() const& noexcept {
				return tc::begin(m_cont);
			}

			const_iterator end() const& noexcept {
				return tc::end(m_cont);
			}

			bool empty() const& noexcept {
				return tc::empty(m_cont);
			}

			TInterval bound_interval() const& noexcept {
				_ASSERT(!empty());
				return TInterval(tc::front(*this)[tc::lo], tc::back(*this)[tc::hi]);
			}

			interval_set& operator|=(TInterval const& interval) & noexcept {
				tc_auto_cref(less,m_cont.key_comp().less_key());
				if (!interval.empty(less)) {
					auto itinterval = tc::upper_bound<tc::return_border>(m_cont, interval);

					tc::iterator_t<Cont> itintervalAdd;

					if (itinterval != tc::begin(m_cont)) {
						itintervalAdd = itinterval;
						--itintervalAdd;
						if (less((*itintervalAdd)[tc::hi],interval[tc::lo])) {
							itintervalAdd = m_cont.emplace_hint(itinterval, interval);
						} else if (!(less((*itintervalAdd)[tc::hi],interval[tc::hi]))) {
							return *this;
						}
					} else {
						itintervalAdd = m_cont.emplace_hint(itinterval, interval);
					}

					while (itinterval != tc::end(m_cont) && !less(interval[tc::hi], (*itinterval)[tc::hi])) {
						itinterval = m_cont.erase(itinterval);
					}

					if (itinterval != tc::end(m_cont) && !less(interval[tc::hi], (*itinterval)[tc::lo])) {
						tc::as_mutable(*itintervalAdd)[tc::hi] = (*itinterval)[tc::hi];
						m_cont.erase(itinterval);
					} else {
						tc::as_mutable(*itintervalAdd)[tc::hi] = interval[tc::hi];
					}
				}
				return *this;
			}

			interval_set& operator-=(TInterval const& interval) & noexcept {
				tc_auto_cref(less,m_cont.key_comp().less_key());
				if (!interval.empty(less)) {
					auto itinterval = tc::lower_bound<tc::return_border>(m_cont, interval);

					if (itinterval != tc::begin(m_cont)) {
						auto itintervalOverlap = itinterval;
						--itintervalOverlap;
						if (less(interval[tc::lo], (*itintervalOverlap)[tc::hi])) {
							if (less(interval[tc::hi], (*itintervalOverlap)[tc::hi])) {
								TInterval intervalRemainder(interval[tc::hi], (*itintervalOverlap)[tc::hi]);
								tc::as_mutable(*itintervalOverlap)[tc::hi] = interval[tc::lo];
								m_cont.emplace_hint(itinterval, intervalRemainder);
								return *this;
							} else {
								tc::as_mutable(*itintervalOverlap)[tc::hi] = interval[tc::lo];
							}
						}
					}

					while (itinterval != tc::end(m_cont) && !less(interval[tc::hi], (*itinterval)[tc::hi])) {
						itinterval = m_cont.erase(itinterval);
					}

					if (itinterval != tc::end(m_cont) && less((*itinterval)[tc::lo], interval[tc::hi])) {
						TInterval intervalInsert(interval[tc::hi], (*itinterval)[tc::hi]);
						_ASSERT(!intervalInsert.empty());
						itinterval = m_cont.erase(itinterval);
						m_cont.emplace_hint(itinterval, intervalInsert);
					}
				}
				return *this;
			}

			template<typename OtherSetOrVectorImpl, typename OtherAlloc>
			interval_set& operator-=(interval_set<T, PredLess, TInterval, OtherSetOrVectorImpl, OtherAlloc> const& intvlset) & noexcept {
				tc::for_each(intvlset.all_intervals(), [this]( TInterval const& intvl ) noexcept {
					*this-=intvl;
				});
				return *this;
			}

			void erase(T const& t) & noexcept {
				*this -= TInterval(t, tc::next(t));
			}

			template<typename U> requires
				(
					tc::actual_arithmetic<T> && tc::actual_arithmetic<U>
					||
					tc::chrono_like<T> && tc::instance<U, std::chrono::duration>
				) &&
				requires { std::declval<T&>()+=std::declval<U const&>(); } &&
				(
					tc::instance<PredLess, std::less> ||
					std::same_as<PredLess, tc::fn_less>
				)
			interval_set& operator+=(U const& u) & noexcept {
				tc::for_each(tc::join(m_cont), [&](auto const& t) noexcept {
					tc::as_mutable(t)+=u;
				});
				return *this;
			}

			bool intersects(TInterval const& intvl) const& noexcept {
				const_iterator it=upper_bound(intvl);
				return (it!=end() && it->intersects(intvl))
				|| (it!=begin() && (--it)->intersects(intvl));
			}

			bool intersects_inclusive(TInterval const& intvl) const& noexcept {
				const_iterator it=upper_bound(intvl);
				return (it!=end() && it->intersects_inclusive(intvl))
				|| (it!=begin() && (--it)->intersects_inclusive(intvl));
			}

			bool contains(TInterval const& intvl) const& noexcept {
				return intvl.empty() || tc::and_then(
					upper_bound<tc::return_element_before_or_null>(intvl),
					[&](auto const& intvlInsideSet) noexcept {
						return !m_cont.key_comp().less_key()(intvlInsideSet[tc::hi],intvl[tc::hi]);
					}
				);
			}

			bool contains(T const& t) const& noexcept {
				return tc::and_then(
					upper_bound<tc::return_element_before_or_null>(t),
					[&](auto const& intvlInsideSet) noexcept {
						return m_cont.key_comp().less_key()(t,intvlInsideSet[tc::hi]);
					}
				);
			}

			void erase_to(T const& t) & noexcept {
				auto itinterval = tc::lower_bound<tc::return_border>(m_cont, t);
				if( itinterval!=tc::begin(m_cont) ) {
					auto itintervalPartial=itinterval;
					--itintervalPartial;
					if(m_cont.key_comp().less_key()(t, (*itintervalPartial)[tc::hi] )) {
						itinterval=tc::cont_must_emplace_before( m_cont, itinterval, t, (*itintervalPartial)[tc::hi] );
					}
				}
				m_cont.erase( tc::begin(m_cont), itinterval );
			}

			void erase_from(T const& t) & noexcept {
				auto itinterval = tc::lower_bound<tc::return_border>(m_cont, t);
				if( itinterval!=tc::begin(m_cont) ) {
					auto itintervalPartial=itinterval;
					--itintervalPartial;
					if(m_cont.key_comp().less_key()(t, (*itintervalPartial)[tc::hi] )) {
						tc::as_mutable(*itintervalPartial)[tc::hi]=t;
					}
				}
				tc::take_inplace( m_cont, itinterval );
			}

			interval_set& operator&=(TInterval const& interval) & noexcept {
				// special case not for correctness, but only to avoid superfluous insert below
				if (interval.empty()) {
					m_cont.clear();
					return *this;
				}

				erase_to(interval[tc::lo]);
				erase_from(interval[tc::hi]);
				return *this;
			}

			const_iterator interval_below( T const& t ) const& noexcept {
				return upper_bound<tc::return_element_before_must_be_inside>(t);
			}

			// closest_below must exist
			T const& closest_below( T const& t) const& noexcept {
				return tc::min(t, (*interval_below(t))[tc::hi]);
			}

			const_iterator interval_above( T const& t ) const& noexcept {
				_ASSERT( !tc::empty(m_cont) );

				auto itintervalSup = tc::upper_bound<tc::return_border>(m_cont, t);
		
				if( itintervalSup==tc::begin(m_cont) ) {
					return itintervalSup;
				} else {
					auto itintervalInf = itintervalSup;
					--itintervalInf;
					if(m_cont.key_comp().less_key()(t,(*itintervalInf)[tc::hi] )) {
						return itintervalInf;
					} else {
						_ASSERT( itintervalSup!=tc::end(m_cont) ); // there must be interval space at or above t
						return itintervalSup;
					}
				}
			}

			// closest_above must exist
			T const& closest_above( T const& t) const& noexcept {
				_ASSERT( !tc::empty(m_cont) );

				auto itinterval = tc::upper_bound<tc::return_border>(m_cont, t);

				if( itinterval != tc::begin(m_cont) && m_cont.key_comp().less_key()(t, (*tc::prev(itinterval))[tc::hi]) ) {
					return t;
				} else {
					return (*itinterval)[tc::lo];
				}
			}

			T const& closest_missing_above( T const& t) const& noexcept {
				return closest_missing(t, tc::hi);
			}

			T const& closest_missing_below( T const& t) const& noexcept {
				return closest_missing(t, tc::lo);
			}

			T const& closest_missing(T const& t, tc::lohi const lohi) const& noexcept {
				if (tc_auto_cref(itinterval, upper_bound<tc::return_element_before_or_null>(t))) {
					if(m_cont.key_comp().less_key()(t, (*itinterval)[tc::hi] )) {
						return (*itinterval)[lohi];
					}
				}
				return t;
			}

			T closest_missing_above(T t, T const& tLength) const& noexcept {
				auto itinterval = upper_bound<tc::return_element_before_or_null>(t);
				if (itinterval) {
					t = tc::max(t, (*itinterval)[tc::hi]);
					++itinterval;
				} else {
					itinterval = tc::begin(m_cont);
				}
				while(itinterval != tc::end(m_cont) && m_cont.key_comp().less_key()((*itinterval)[tc::lo], t + tLength)) {
					t = (*itinterval)[tc::hi];
					++itinterval;
				}
				return t;
			}

			// returns end() if empty()
			const_iterator closest_interval( T const& t ) const& noexcept {
				auto itintervalSup = tc::upper_bound<tc::return_border>(m_cont, t);

				// below first one or empty
				if( itintervalSup == tc::begin(m_cont) ) return itintervalSup;

				auto itintervalInf=itintervalSup;
				--itintervalInf;
				if( itintervalSup==tc::end(m_cont) || m_cont.key_comp().less_key()(t-(*itintervalInf)[tc::hi], (*itintervalSup)[tc::lo]-t )) {
					return itintervalInf;
				} else {
					return itintervalSup;
				}
			}

			T const& closest( T const& t) const& noexcept {
				_ASSERT( !tc::empty(m_cont) );

				auto itintervalSup = tc::upper_bound<tc::return_border>(m_cont, t);
				tc_auto_cref(less,m_cont.key_comp().less_key());

				// below first one
				if( itintervalSup == tc::begin(m_cont) ) return (*itintervalSup)[tc::lo];

				auto itintervalInf=itintervalSup;
				--itintervalInf;
				if( less(t, (*itintervalInf)[tc::hi])) {
					return t;
				} else if( itintervalSup==tc::end(m_cont) || less(t-(*itintervalInf)[tc::hi], (*itintervalSup)[tc::lo]-t )) {
					return (*itintervalInf)[tc::hi];
				} else {
					return (*itintervalSup)[tc::lo];
				}
			}

			T strict_closest(T const& t) const& noexcept {
				static_assert(std::integral<T>);
				_ASSERT( !tc::empty(m_cont) );

				auto itintervalSup = tc::upper_bound<tc::return_border>(m_cont, t);
				if( itintervalSup == tc::begin(m_cont) ) return (*itintervalSup)[tc::lo];
				tc_auto_cref(less,m_cont.key_comp().less_key());

				T const& tInfEnd = (*tc::prev(itintervalSup))[tc::hi];
				if( less(t, tInfEnd) ) {
					return t;
				} else {
					T tInfLast=tInfEnd;
					--tInfLast;
					if( itintervalSup == tc::end(m_cont) || less(t - tInfLast, (*itintervalSup)[tc::lo] - t) ) {
						return tInfLast;
					} else {
						return (*itintervalSup)[tc::lo];
					}
				}
			}

			template<typename OtherSetOrVectorImpl>
			bool contains( interval_set<T, PredLess, TInterval, OtherSetOrVectorImpl> const& intvlset ) const& noexcept {
				if( tc::empty(intvlset) ) return true;
				if( empty() ) return false;

				auto itintervalA = tc::begin(m_cont);
				auto itintervalB = tc::begin(intvlset.m_cont);
				tc_auto_cref(less,m_cont.key_comp().less_key());

				for(;;) {
					if( less((*itintervalA)[tc::hi],(*itintervalB)[tc::hi]) ) {
						++itintervalA;
						if( itintervalA==tc::end(m_cont) ) return false;
					} else {
						if( less((*itintervalB)[tc::lo], (*itintervalA)[tc::lo]) ) return false;
						++itintervalB;
						if( itintervalB==tc::end(intvlset.m_cont) ) return true;
					}
				}
			}

			friend bool operator==( interval_set<T, PredLess, TInterval, SetOrVectorImpl, Alloc> const& lhs, interval_set<T, PredLess, TInterval, SetOrVectorImpl, Alloc> const& rhs ) noexcept {
				return tc::equal(lhs,rhs);
			}

			interval_set operator~() const& noexcept {
				interval_set intvlset;
				if(empty()) {
					tc::cont_must_emplace( intvlset.m_cont, tc::all_values_interval<T> );
				} else {
					tc_auto_cref(less,m_cont.key_comp().less_key());

					const_iterator itintervalPrevious=begin();
					const_iterator itinterval=itintervalPrevious;
					++itinterval;

					TInterval intvl( tc::all_values_interval<T>[tc::lo], (*itintervalPrevious)[tc::lo] );
					if(!intvl.empty(less)) tc::cont_must_emplace_before( intvlset.m_cont, tc::end(intvlset.m_cont), intvl );
			
					for(; itinterval!=end(); ++itinterval) {
						intvl=TInterval( (*itintervalPrevious)[tc::hi], (*itinterval)[tc::lo] );
						_ASSERT(!intvl.empty(less));
						tc::cont_must_emplace_before( intvlset.m_cont, tc::end(intvlset.m_cont), intvl );
				
						itintervalPrevious=itinterval;
					}

					intvl=TInterval( (*itintervalPrevious)[tc::hi], tc::all_values_interval<T>[tc::hi] );
					if(!intvl.empty(less)) tc::cont_must_emplace_before( intvlset.m_cont, tc::end(intvlset.m_cont), intvl );
				}
				return intvlset;
			}

			interval_set& operator|=( interval_set<T, PredLess, TInterval, SetOrVectorImpl, Alloc> const& intvlset) & noexcept {
				Cont cont;

				auto itintervalA = tc::begin(m_cont);
				auto itintervalB = tc::begin(intvlset.m_cont);

				for(;;) {
					if( itintervalA==end() ) {
						tc::for_each(tc::drop(intvlset.m_cont, itintervalB), [&](auto&& t) noexcept { tc::cont_must_emplace_back(cont, tc_move_if_owned(t)); });
						break;
					} else if( itintervalB==tc::end(intvlset) ) {
						tc::for_each(tc::drop(m_cont, itintervalA), [&](auto&& t) noexcept { tc::cont_must_emplace_back(cont, tc_move_if_owned(t)); });
						break;
					}

					T tIntervalBegin=tc::min( (*itintervalA)[tc::lo], (*itintervalB)[tc::lo] );
					for(;;) {
						if( (*itintervalA)[tc::hi] < (*itintervalB)[tc::lo] ) goto end_from_A;
						if( (*itintervalB)[tc::hi] < (*itintervalA)[tc::lo] ) goto end_from_B;

						if( (*itintervalA)[tc::hi] < (*itintervalB)[tc::hi] ) {
							++itintervalA;
							if( itintervalA==end() ) goto end_from_B;
						} else {
							++itintervalB;
							if( itintervalB==tc::end(intvlset) ) goto end_from_A;
						}
					}

		end_from_A:
					tc::cont_must_emplace_before( cont, tc::end(cont), tc::interval( tIntervalBegin, (*itintervalA)[tc::hi] ) );
					++itintervalA;
					continue;
		end_from_B:
					tc::cont_must_emplace_before( cont, tc::end(cont), tc::interval( tIntervalBegin, (*itintervalB)[tc::hi] ) );
					++itintervalB;
					continue;
				}
				m_cont.swap( cont );
				return *this;
			}

			auto all_intervals() const& noexcept -> Cont const& {
				return m_cont;
			}

			auto range() const& noexcept {
				return tc::join(tc::transform(all_intervals(), tc_mem_fn(.range)));
			}

			void filter_inplace(auto func) & noexcept {
				tc::filter_inplace(m_cont, func);
			}

			template<typename OtherSetOrVectorImpl, typename OtherAlloc, typename Func>
			auto for_each_intersecting_interval(interval_set<T, PredLess, TInterval, OtherSetOrVectorImpl, OtherAlloc> const& intvlset, Func func) const& MAYTHROW  -> tc::common_type_t<
				decltype(tc::yield(func, *tc::begin(m_cont), *tc::begin(intvlset), std::declval<TInterval&>())),
				tc::constant<tc::continue_>
			> {
				if(!empty() && !intvlset.empty()) {
					auto itintervalA = tc::begin(m_cont);
					auto itintervalB = tc::begin(intvlset);
					if((*itintervalA)[tc::lo]<(*itintervalB)[tc::lo]) {
						itintervalA=tc::upper_bound<tc::return_border>(m_cont,  *itintervalB );
						--itintervalA;
					} else {
						itintervalB=tc::upper_bound<tc::return_border>(intvlset, *itintervalA );
						--itintervalB;
					}

					while(itintervalA!=tc::end(m_cont) && itintervalB!=tc::end(intvlset)) {
						TInterval intvl=*itintervalA & *itintervalB;
						if( !intvl.empty() ) {
							tc_return_if_break(tc::yield( func, *itintervalA, *itintervalB, intvl))
						}
						if((*itintervalA)[tc::hi] < (*itintervalB)[tc::hi]) {
							++itintervalA;
						} else {
							++itintervalB;
						}
					}
				}
				return tc::constant<tc::continue_>();
			}

			template<typename OtherSetOrVectorImpl, typename OtherAlloc>
			bool intersects(interval_set<T, PredLess, TInterval, OtherSetOrVectorImpl, OtherAlloc> const& intvlset ) const& noexcept {
				bool bIntersects = false;
				for_each_intersecting_interval(intvlset,
					[&]( tc::unused, tc::unused, tc::unused) noexcept {
						VERIFYPRED(bIntersects, !_) = true;
						return tc::constant<tc::break_>();
					}
				);
				return bIntersects;
			}

			template<typename OtherSetOrVectorImpl, typename OtherAlloc>
			interval_set<T, PredLess, TInterval, SetOrVectorImpl, Alloc>& operator&=( interval_set<T, PredLess, TInterval, OtherSetOrVectorImpl, OtherAlloc> const& intvlset) & noexcept {
				Cont contIntersection;
				for_each_intersecting_interval(intvlset, 
					[&]( tc::unused, tc::unused, TInterval const& intvl ) noexcept {
						tc::cont_must_emplace_before( contIntersection, tc::end(contIntersection),intvl);
					});
				m_cont=tc_move(contIntersection);
				return *this;
			}

			friend void swap( interval_set& lhs, interval_set& rhs ) noexcept {
				tc::swap( lhs.m_cont, rhs.m_cont );
			}

			friend bool operator==(  interval_set<T, PredLess, TInterval, SetOrVectorImpl, Alloc> const& lhs, TInterval const& rhs ) noexcept {
				if( rhs.empty() ) {
					return lhs.empty();
				} else {
					return tc::contains_single( lhs.m_cont, rhs );
				}
			}

#ifdef TC_PRIVATE
			void DoSave(CSaveHandler& savehandler) const& MAYTHROW;
			template<typename U, typename UInterval, typename USetOrVectorImpl, typename UAlloc>
			friend void LoadType_impl(interval_set<U, std::less<void>, UInterval, USetOrVectorImpl, UAlloc>& ent, CVersionedLoadHandler& loadhandler) THROW(ExLoadFail);
#endif

			// DEPRECATED
			using iterator = tc::iterator_t<Cont>;

			using key_type = TInterval; // detection as set-like

			template <typename RangeReturn = tc::return_border, typename K>
			decltype(auto) lower_bound(K const& k) const& noexcept {
				return tc::lower_bound<RangeReturn>(m_cont, k);
			}

			template <typename RangeReturn = tc::return_border, typename K>
			decltype(auto) upper_bound(K const& k) const& noexcept {
				return tc::upper_bound<RangeReturn>(m_cont, k);
			}

			iterator begin() & noexcept {
				return tc::begin(m_cont);
			}

			iterator end() & noexcept {
				return tc::end(m_cont);
			}

			std::size_t interval_count() const& noexcept {
				return tc::size(m_cont);
			}

			T accumulated_length() const& noexcept {
				return tc::accumulate( tc::transform( m_cont, tc_mem_fn(.length) ), tc::make<T>(tc::zero), tc::fn_assign_plus() );
			}

			T accumulated_length_bounded(tc::actual_arithmetic auto const tBound) const& noexcept {
				_ASSERT(0<=tBound);
				return tc::accumulate( tc::transform( m_cont, tc_mem_fn(.length) ), tc::make<T>(tc::zero), [&](auto& tLengthAccu, auto const tLength) noexcept {
					if(auto const tLengthNext=tLengthAccu+tLength; tLengthNext<tBound) {
						tc::assign(tLengthAccu, tLengthNext);
						return tc::continue_;
					} else {
						tc::assign(tLengthAccu, tBound);
						return tc::break_;
					}
				});
			}
		};
	}
}
