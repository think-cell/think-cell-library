// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../base/enum.h"
#include "../container/insert.h"
#include "../inplace_vector.h"
#include "../interval_types.h"
#include "../range/reverse_adaptor.h"

#include <boost/multi_index/ordered_index.hpp>

#include <functional>

namespace tc {
	TC_DEFINE_SCOPED_ENUM(checks, /*no prefix*/, TC_IF_DEBUG((all))(same_complexity))

#ifdef TC_DEBUG
	inline auto constexpr checks_default = tc::checks::all;
#else
	inline auto constexpr checks_default = tc::checks::same_complexity;
#endif

	namespace iterator {

		template<typename It> constexpr It middle_point(It const&, It const&) noexcept;

		namespace middle_point_default {
			// default forward iterator implementation
			template<typename It> requires true // to make it more constrained than tc::iterator::middle_point
			It 
			middle_point( It const& itBegin, It const& itEnd ) noexcept {
				// SEnumerateGapConstraints::SEnumerateGapConstraints calls intersect on transforms of counting ranges of tree iterators
				// intersect calls tc::upper_bound
				// TODO efficient implementation for tree iterators
				// static_assert(!std::same_as<It, It>, "provide more efficient middle_point or apply linear search");
				return itBegin;
			}

			template< typename It, typename UnaryPred >
			std::reverse_iterator<It>
			middle_point(std::reverse_iterator<It> const& itBegin, std::reverse_iterator<It> const& itEnd ) noexcept {
				static_assert(!std::same_as<It, It>, "This code has never been tested");
				return std::reverse_iterator<It>(
					tc::iterator::middle_point(
						itEnd.base(),
						itBegin.base()
					)
				);
			}

			// NodeBase is a base type of the multi_index_container's node (internal data
			// structure used to store elements).
#if defined(BOOST_MULTI_INDEX_ENABLE_SAFE_MODE)
				template< typename AugmentPolicy, typename NodeBase >
				boost::multi_index::safe_mode::safe_iterator<
					boost::multi_index::detail::bidir_node_iterator<boost::multi_index::detail::ordered_index_node<AugmentPolicy, NodeBase> >
				>
				middle_point( 
					boost::multi_index::safe_mode::safe_iterator<
						boost::multi_index::detail::bidir_node_iterator<boost::multi_index::detail::ordered_index_node<AugmentPolicy, NodeBase> >
					> itBegin,
					boost::multi_index::safe_mode::safe_iterator<
						boost::multi_index::detail::bidir_node_iterator<boost::multi_index::detail::ordered_index_node<AugmentPolicy, NodeBase> >
					> itEnd
				)
#else
				template< typename AugmentPolicy, typename NodeBase >
				boost::multi_index::detail::bidir_node_iterator<boost::multi_index::detail::ordered_index_node<AugmentPolicy, NodeBase> >
				middle_point( 
					boost::multi_index::detail::bidir_node_iterator<boost::multi_index::detail::ordered_index_node<AugmentPolicy, NodeBase> > itBegin,
					boost::multi_index::detail::bidir_node_iterator<boost::multi_index::detail::ordered_index_node<AugmentPolicy, NodeBase> > itEnd
				) noexcept
#endif
			{
				using node_type = boost::multi_index::detail::ordered_index_node<AugmentPolicy, NodeBase>;
				using TNodeVector = typename tc::inplace_vector<
					node_type*, 
					2* // 2*log(N) is maximum hight of RB tree
						(CHAR_BIT*sizeof(std::size_t)-3) // 2^3==8 roughly minimum size of node
				>;

				// The parent of the root of the tree is a special header node (representing end()) whose
				// parent is again the root node.
				static auto constexpr PathToRoot = []( node_type* pnode ) noexcept ->TNodeVector {
					TNodeVector vecpnode;
					node_type* pnodeParent=node_type::from_impl(pnode->parent());

					for(;;) {
						tc::cont_emplace_back(vecpnode, pnode);
						node_type* pnodeGrandparent=node_type::from_impl(pnodeParent->parent());
						if(pnode==pnodeGrandparent) return vecpnode; // abort if pnode is root
						pnode=pnodeParent;
						pnodeParent=pnodeGrandparent;
					}
				};
				TNodeVector vecpnodeBegin=PathToRoot(itBegin.get_node());
				TNodeVector vecpnodeEnd=PathToRoot(tc::prev(itEnd).get_node());
				_ASSERTEQUAL( tc::back(vecpnodeBegin), tc::back(vecpnodeEnd) ); // both paths terminate at the root
				node_type* pnodeCommon = *tc::prev(std::ranges::mismatch(
					tc::as_lvalue(tc::reverse(vecpnodeBegin)), // lie to ensure the range is borrowed (tc::reverse isn't)
					tc::reverse(vecpnodeEnd)
				).in1); // or in2, same thing
#if defined(BOOST_MULTI_INDEX_ENABLE_SAFE_MODE)
					return boost::multi_index::safe_mode::safe_iterator<boost::multi_index::detail::bidir_node_iterator<boost::multi_index::detail::ordered_index_node<AugmentPolicy, NodeBase> >>(pnodeCommon, tc::as_mutable_ptr(itBegin.owner()));
#else
					return boost::multi_index::detail::bidir_node_iterator<boost::multi_index::detail::ordered_index_node<AugmentPolicy, NodeBase> >(pnodeCommon);
#endif
			}
		}

		template<typename It>
		[[nodiscard]] constexpr It middle_point(It const& itBegin, It const& itEnd) noexcept {
			if constexpr(requires { itBegin + (itEnd - itBegin) / 2; }) {
				return itBegin+(itEnd-itBegin)/2;
			} else {
				using middle_point_default::middle_point;
				return /*ADL*/middle_point(itBegin, itEnd);
			}
		}

		namespace partition_point_detail {
			template<tc::checks checks, typename It, typename UnaryPred>
			[[nodiscard]] constexpr It partition_point(It itBegin, It itEnd, UnaryPred pred) noexcept {
#ifdef TC_DEBUG
				if constexpr (tc::checks::all == checks) { // is pred a partitioning? All true must be before all false.
					It itPartitionPoint = itBegin;
					while (itPartitionPoint != itEnd && pred(tc::as_const(itPartitionPoint))) {
						++itPartitionPoint;
					}
					for (It itRest = itPartitionPoint; itRest != itEnd; ++itRest) {
						_ASSERT(!tc::make<bool>(pred(tc::as_const(itRest))));
					}
					return VERIFYEQUAL(partition_point_detail::partition_point<tc::checks::same_complexity>(tc_move(itBegin), tc_move(itEnd), tc_move(pred)), itPartitionPoint);
				} else
#endif
				{
					while (itBegin != itEnd) {
						It itMid = iterator::middle_point(itBegin, itEnd); // may return any itMid in [itBegin,itEnd[
						_ASSERTDEBUG(itMid != itEnd);
						if (pred(tc::as_const(itMid))) {
							itBegin = tc_move(itMid);
							++itBegin;
						} else {
							itEnd = tc_move(itMid);
						}
					}
					return itBegin;
				}
			}
		}

		template<tc::checks checks = tc::checks_default, typename It, typename UnaryPred>
		[[nodiscard]] constexpr It partition_point(It itBegin, It itEnd, UnaryPred pred) noexcept {
			return partition_point_detail::partition_point<checks>(tc_move(itBegin), tc_move(itEnd), [&pred](It it) noexcept {
				return tc_invoke(pred, tc::as_const(*it));
			});
		}

		template<tc::checks checks = tc::checks_default, typename It, typename UnaryPred>
		[[nodiscard]] It partition_pair(It itBegin, It itEnd, UnaryPred pred) noexcept {
			_ASSERT(itBegin != itEnd);
			--itEnd;
			return partition_point_detail::partition_point<checks>(tc_move(itBegin), tc_move(itEnd), [&pred](It it) noexcept {
				return pred(tc::as_const(*it),tc::as_const(*tc::next(it)));
			});
		}

		////////////////////////////////////////////////////////////////////////
		// Iterator functions forwarding to partition_point

		namespace lower_bound_detail::no_adl {
			template<typename Value, typename Less>
			struct fn_lower_bound_pred final { // MSVC workaround: not a lambda for shorter symbol names
				Value const& m_val;
				Less const& m_less;
				constexpr bool operator()(auto const& _) const& noexcept { return m_less(_, m_val); }
			};
		}

		template <tc::checks checks = tc::checks_default, typename It, typename Value, typename Less = tc::fn_less>
		[[nodiscard]] constexpr It lower_bound(It itBegin,It itEnd,Value const& val,Less less = {}) noexcept {
			return iterator::partition_point<checks>(
				itBegin,
				itEnd,
				lower_bound_detail::no_adl::fn_lower_bound_pred<Value, Less>(val, less)
			);
		}

		template <tc::checks checks = tc::checks_default, typename It, typename Value, typename UnaryPredicate = tc::fn_less>
		[[nodiscard]] constexpr It upper_bound(It itBegin,It itEnd,Value const& val,UnaryPredicate&& pred = {}) noexcept {
			return iterator::partition_point<checks>(itBegin,itEnd,[&](auto const& _) noexcept { return !pred(val, _); });
		}

		template <typename It, typename Value, typename SortPredicate = tc::fn_less>
		[[nodiscard]] constexpr tc::slice_t<It,It> equal_range(It itBegin,It itEnd,Value const& val,SortPredicate pred = {}) noexcept {
			It itEqualBegin=iterator::lower_bound(itBegin,itEnd,val,pred);
			return tc::slice( itEqualBegin, iterator::upper_bound(itEqualBegin,itEnd,val,pred) );
		}
	}
	using namespace iterator;
	using iterator::middle_point;
}

