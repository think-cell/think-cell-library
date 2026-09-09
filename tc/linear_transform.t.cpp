#include "linear_transform.h"
#include "unittest.h"

TC_STATIC_UNIT_TEST_DEFINE(linear_invert) {
	tc::linear_interval_transform<int> intvltransformf(tc::interval(2, 5), tc::interval(1, 5));
	auto const intvltransformfInverse = intvltransformf.inverted();
	_ASSERTEQUAL(intvltransformfInverse(intvltransformf(0)), 0);
	_ASSERTEQUAL(intvltransformfInverse(intvltransformf(1)), 1);
}

TC_STATIC_UNIT_TEST_DEFINE(linear_interval_transform) {
	auto constexpr Test = [](auto srcLo, auto srcHi, auto dstLo, auto dstHi, auto... pairsrcdst) noexcept {
		tc::linear_interval_transform const intvltrans(tc::interval(srcLo, srcHi), tc::interval(dstLo, dstHi));
		tc::for_each(
			tc::tie(
				// check exactness
				std::make_pair(srcLo, dstLo),
				std::make_pair(srcHi, dstHi),
				pairsrcdst...
			),
			[&](auto const src, auto const dst) noexcept {
				_ASSERTEQUAL( intvltrans(src), dst );
				// check monotonicity
				if !consteval {
					if (srcLo != srcHi) { //  // TODO C++23 constexpr std::nextafter
						if (dstLo == dstHi) {
							_ASSERTEQUAL(intvltrans(tc::next(src)), dst);
							_ASSERTEQUAL(intvltrans(tc::prev(src)), dst);
						} else if( srcLo < srcHi == dstLo < dstHi ) {
							_ASSERT(dst <= intvltrans(tc::next(src)));
							_ASSERT(intvltrans(tc::prev(src)) <= dst);
						} else {
							_ASSERT(intvltrans(tc::next(src)) <= dst);
							_ASSERT(dst <= intvltrans(tc::prev(src)));
						}
					}
				}
			}
		);
	};

	// int -> int
	Test(0, 0, 0, 0);
	Test(0, 3, 1, 1);
	Test(0, 3, -100, -200, std::make_pair(-1, -67), std::make_pair(1, -133), std::make_pair(2, -167), std::make_pair(4, -233));

	// int -> double
	Test(0, 3, 1.0, 1.0);
	Test(0, 3, 0.0, 1.0, std::make_pair(1, tc::fdiv(1, 3)), std::make_pair(2, 1 - tc::fdiv(1, 3)));
	Test(0, 4, -1.0, -2.0, std::make_pair(-1, -0.75), std::make_pair(1, -1.25), std::make_pair(2, -1.5), std::make_pair(3, -1.75), std::make_pair(5, -2.25));

	// double -> int
	Test(0.0, 1.0, 0, 0);
	Test(0.0, 1.0, 0, 4, std::make_pair(0.25, 1), std::make_pair(0.5, 2), std::make_pair(0.75, 3));

	// double -> double
	Test(0.0, 1.0, 0.0, 0.0, std::make_pair(1e308, 0.0));
	Test(-1.0, 1.0, -1.0, -2.0, std::make_pair(-0.5, -1.25), std::make_pair(0.0, -1.5), std::make_pair(0.5, -1.75), std::make_pair(2.0, -2.5), std::make_pair(3.0, -3));
	Test(1e-20, 1e20, 1e30, -1e-20);
}
