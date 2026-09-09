#include "format.h"
#include "../unittest.h"

TC_STATIC_UNIT_TEST_DEFINE(as_dec_integer) {
	tc::for_each(boost::mp11::mp_list<
		std::int8_t,
		std::int16_t,
		std::int32_t,
		std::int64_t,
		std::uint8_t,
		std::uint16_t,
		std::uint32_t,
		std::uint64_t
	>(), []<typename Integer>(std::type_identity<Integer>) noexcept {
		tc::discard(tc::as_dec(tc::all_values_interval<Integer>[tc::lo]));
		if constexpr (tc::is_signed<Integer>::value) {
			TC_TEST_RANGE_EQUAL(tc::as_dec(tc::make<Integer>(-100)), "-100");
		}
		TC_TEST_RANGE_EQUAL(tc::as_dec(tc::make<Integer>(0)), "0");
		TC_TEST_RANGE_EQUAL(tc::as_dec(tc::make<Integer>(100)), "100");
		tc::discard(tc::as_dec(tc::all_values_interval<Integer>[tc::hi]));
	});
}

TC_STATIC_UNIT_TEST_DEFINE(as_padded_dec) {
	TC_TEST_RANGE_EQUAL(tc::as_padded_dec<1>(0), "0");
	TC_TEST_RANGE_EQUAL(tc::as_padded_dec<2>(0), "00");
	TC_TEST_RANGE_EQUAL(tc::as_padded_dec<3>(0), "000");

	TC_TEST_RANGE_EQUAL(tc::as_padded_dec<1>(10), "10");
	TC_TEST_RANGE_EQUAL(tc::as_padded_dec<2>(10), "10");
	TC_TEST_RANGE_EQUAL(tc::as_padded_dec<3>(10), "010");

	TC_TEST_RANGE_EQUAL((tc::as_padded_dec<1, tc::char_ascii(' ')>(0)), "0");
	TC_TEST_RANGE_EQUAL((tc::as_padded_dec<2, tc::char_ascii(' ')>(0)), " 0");
	TC_TEST_RANGE_EQUAL((tc::as_padded_dec<3, tc::char_ascii(' ')>(0)), "  0");

	TC_TEST_RANGE_EQUAL((tc::as_padded_dec<1, tc::char_ascii(' ')>(10)), "10");
	TC_TEST_RANGE_EQUAL((tc::as_padded_dec<2, tc::char_ascii(' ')>(10)), "10");
	TC_TEST_RANGE_EQUAL((tc::as_padded_dec<3, tc::char_ascii(' ')>(10)), " 10");

	TC_TEST_RANGE_EQUAL((tc::as_padded_dec<19, tc::char_ascii(' ')>(tc::all_values_interval<std::uint64_t>[tc::hi])), "18446744073709551615");
	TC_TEST_RANGE_EQUAL((tc::as_padded_dec<20, tc::char_ascii(' ')>(tc::all_values_interval<std::uint64_t>[tc::hi])), "18446744073709551615");
	TC_TEST_RANGE_EQUAL((tc::as_padded_dec<21, tc::char_ascii(' ')>(tc::all_values_interval<std::uint64_t>[tc::hi])), " 18446744073709551615");
	TC_TEST_RANGE_EQUAL((tc::as_padded_dec<30, tc::char_ascii(' ')>(tc::all_values_interval<std::uint64_t>[tc::hi])), "          18446744073709551615");
}
