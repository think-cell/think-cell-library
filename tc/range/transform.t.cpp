// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "../base/assert_defs.h"
#include "../unittest.h"
#include "../algorithm/element.h"
#include "../algorithm/size.h"
#include "../algorithm/best_element.h"
#include "../array.h"
#include "filter_adaptor.h"
#include "transform_adaptor.h"

namespace {
	[[maybe_unused]] void static_tests() noexcept {
		auto rngSize = tc::transform(tc::vector<int>(), [](int) noexcept { return 0; });
		static_assert(tc::has_size<decltype(rngSize)>);
		static_assert(!tc::borrowed_range<decltype(rngSize)>);

		auto rngNoSize = tc::transform(tc::filter(tc::vector<int>(), [](int) noexcept { return false; }), [](int) noexcept { return 0; });
		static_assert(!tc::has_size<decltype(rngNoSize)>);

		int anNative[] = {1,2,3,4,5};
		auto anTc = tc::make_array(anNative);
		auto anTc2 = tc::make_array(anTc);
		auto anNativeTrans = tc::make_array(tc::transform(anNative, std::identity()));
		auto anTcTrans = tc::make_array(tc::transform(anTc, std::identity()));

		static_assert( tc::constexpr_size<decltype(anTc)>() == tc::constexpr_size<decltype(anNative)>() );
		static_assert( tc::constexpr_size<decltype(anTc2)>() == tc::constexpr_size<decltype(anNative)>() );
		static_assert( tc::constexpr_size<decltype(anNativeTrans)>() == tc::constexpr_size<decltype(anNative)>() );
		static_assert( tc::constexpr_size<decltype(anTcTrans)>() == tc::constexpr_size<decltype(anNative)>() );

		auto rngnoncopy = tc::transform(tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1,2)), [](int) noexcept {
			struct NonCopyNonMoveable final {
				NonCopyNonMoveable(NonCopyNonMoveable const&) = delete;
				NonCopyNonMoveable(NonCopyNonMoveable&&) = delete;

				NonCopyNonMoveable() {}
			};
			return NonCopyNonMoveable();
		});
		tc::for_each(
			rngnoncopy,
			[](auto&& noncopy) noexcept {}
		);
		[[maybe_unused]] auto noncopy = tc::front(rngnoncopy);

		auto rngStashing = tc::zip_with_transform(tc::iota(0, 10), [](int i) { return i * 2; });
		static_assert(tc::has_stashing_index<decltype(rngStashing)>::value);
	}
}

TC_STATIC_UNIT_TEST_DEFINE(vector_int_ref_need_sfinae_transform) {
	tc::vector<int> vecn{1,2,3};
	auto rngtrnsfn = tc::transform(vecn, [](int& n) noexcept {return n*n;});
	static_assert(tc::borrowed_range<decltype(rngtrnsfn)>);
	auto it = tc::begin(rngtrnsfn);
	_ASSERTEQUAL(*it++,1);
	_ASSERTEQUAL(*it++,4);
	_ASSERTEQUAL(*it++,9);
}

TC_UNIT_TEST_DEFINE(throwing_begin) {
	try {
		tc::discard(tc::max_element<tc::return_element_or_null>(
			tc::filter(
				tc::transform(tc::iota(0, 2), [](auto const n) THROW(int) {
					if (0 < n) throw n;
					return n;
				}),
				[](auto const n) THROW(int) { throw n; return 0 < n; }
			)
		));
	} catch (int const&) {
		return;
	} catch (...) {
		_ASSERTFALSE;
	}
	_ASSERTFALSE;
}

TC_UNIT_TEST_DEFINE(throwing_dereference) {
	try {
		tc::discard(tc::front(tc::transform(tc::iota(0, 2), [](auto const n) THROW(int) {
			if (0 == n) throw n;
			return n;
		})));
	} catch (int const&) {
		return;
	} catch (...) {
		_ASSERTFALSE;
	}
	_ASSERTFALSE;
}

TC_UNIT_TEST_DEFINE(end_on_non_common_range) {
	char const* str = "abc";
	auto const rng = tc::transform(str, [](auto const& ch) noexcept { return tc::single(ch); });
	tc::discard(tc::begin(rng));
	tc::discard(tc::end(rng));

	auto const rng2=tc::join(rng);
	tc::discard(tc::begin(rng2));
	tc::discard(tc::end(rng2));
}
