// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "find_closest_if.h"
#include "../unittest.h"

namespace {
	static auto constexpr c_an = tc::make<std::array<int, 6>>(tc::func_tag, tc_fn(tc::make<int>));
	static auto constexpr c_rngnHaystack = tc::end_prev<tc::return_take>(c_an);

	struct FnSortByDistance final {
		int m_nStart;
		constexpr auto operator()(int const lhs, int const rhs) const& noexcept {
			tc_compare_expr(tc::constexpr_abs(_-m_nStart));
			return std::weak_ordering::equivalent;
		}
	};
}

TC_STATIC_UNIT_TEST_DEFINE(same_distance_ranges) {
	tc::for_each(tc::cartesian_product(c_an, tc::all_constants<bool>), [](auto const nStart, auto const bIncludeOrigin) noexcept {
		auto const bAtEnd = VERIFYPRED(tc::size(c_rngnHaystack),nStart<=_)==nStart;
		if (!bIncludeOrigin || !bAtEnd) {
			_ASSERT(tc::equal(
				tc::same_distance_ranges<bIncludeOrigin>(c_rngnHaystack, tc::begin_next<tc::return_border>(c_rngnHaystack, nStart)),
				tc::begin_next<tc::return_drop>(
					tc::as_lvalue(tc::stable_sort_unique_range(c_rngnHaystack, FnSortByDistance{nStart})),
					bIncludeOrigin || bAtEnd ? 0 : 1
				),
				tc::fn_equal()
			));
		}
	});
}

TC_STATIC_UNIT_TEST_DEFINE(find_closest_if) {
	tc::for_each(
		tc::cartesian_product(c_an, c_an, tc::all_constants<bool>),
		[](auto const nStart, auto const nTarget, auto const bIncludeOrigin) noexcept {
			if (!bIncludeOrigin || VERIFYPRED(tc::size(c_rngnHaystack), nStart<=_)!=nStart) {
				auto rngnExpected = tc::droppable(tc::stable_sort(c_rngnHaystack, FnSortByDistance{nStart}));
				if constexpr (!bIncludeOrigin) {
					if (nStart==tc::front(rngnExpected)) {
						tc::drop_first_inplace(rngnExpected);
					}
				}
				auto const onExpected = tc::find_unique<tc::return_value_or_none>(rngnExpected, nTarget);
				_ASSERTEQUAL(
					TC_FWD(tc::find_closest_if_with_index<bIncludeOrigin, tc::return_element_index_or_none>(c_rngnHaystack, nStart, [&](int const& n) noexcept {
						tc_scope_exit{ tc::drop_first_inplace(rngnExpected); };
						return nTarget==VERIFYEQUAL(n, tc::front(rngnExpected));
					})),
					onExpected
				);
			}
		}
	);
}
