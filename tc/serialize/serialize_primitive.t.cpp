// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "serialize.h"
#include "../unittest.h"


namespace {
	static auto constexpr c_nBuild = 1;
}

TC_UNIT_TEST_DEFINE(BoolSerialization) {
	tc::vector<unsigned char> vecbyte;
	tc::for_each(tc::all_values<bool>(), [&](auto const& b) noexcept {
		tc::append(vecbyte, tc::serialized(b));
	});
	{
		tc::versioned_serializer<c_nBuild, c_nBuild> serializer(vecbyte);
		tc::for_each(tc::all_values<bool>(), [&](auto const& b) noexcept {
			tc::append(vecbyte, serializer(b));
		});
	}
	tc::readmemory memfile(tc::aggregate_tag, vecbyte);
	tc::for_each(tc::all_values<bool>(), [&](auto const& b) noexcept {
		_ASSERTEQUAL(tc::make<bool>(tc::read_tag, memfile), b);
	});
	{
		tc::versioned_reader<decltype(memfile), c_nBuild> verreader(memfile);
		tc::for_each(tc::all_values<bool>(), [&](auto const& b) noexcept {
			_ASSERTEQUAL(tc::make<bool>(tc::read_tag, verreader), b);
		});
	}
}

TC_UNIT_TEST_DEFINE(VersionedSerialization) {
	auto const c_tpl = tc::make_tuple(
		false,
		true,
		tc::make<unsigned char>(218),
		tc::make<unsigned char>(227),
		218,
		227,
		tc::make<tc::vector>(tc::iota(0, 0)),
		tc::make<tc::vector>(tc::iota(0, 10)),
		// https://en.wikipedia.org/wiki/Haiku#Examples
		tc::make<tc::string>("\u53E4\u6C60\u3084\u86D9\u98DB\u3073\u8FBC\u3080\u6C34\u306E\u97F3\u3075\u308B\u3044\u3051\u3084\u304B\u308F\u305A\u3068\u3073\u3053\u3080\u307F\u305A\u306E\u304A\u3068"),
		tc::make<tc::string>(tc_utf16("\u53E4\u6C60\u3084\u86D9\u98DB\u3073\u8FBC\u3080\u6C34\u306E\u97F3\u3075\u308B\u3044\u3051\u3084\u304B\u308F\u305A\u3068\u3073\u3053\u3080\u307F\u305A\u306E\u304A\u3068")),
		std::make_pair(true, false),
		tc::make_tuple(
			tc::make_tuple(-1, 1, 1U),
			tc::make_tuple(-2L, 2L, 2UL),
			tc::make_tuple(-3LL, 3LL, 3ULL)
		)
	);
	static auto constexpr c_nLastVersion = tc::size(c_tpl);
	auto const vecbyteNew = [&]() noexcept {
		tc::vector<unsigned char> vecbyteNew;
		tc::versioned_serializer<0, c_nLastVersion> serializer(vecbyteNew);
		tc::for_each(tc::enumerate(c_tpl), [&]<int n>(std::integral_constant<int, n>, auto const& value) noexcept {
			tc::append(vecbyteNew, serializer(tc::as_serializable([&](auto sink) noexcept {
				sink.template serialize_from<c_nLastVersion - n>(value);
			})));
		});
		return vecbyteNew;
	}();
	// auto const strOld = tc::make<tc::string<char>>(tc::join_with_separator(", ", tc::transform(vecbyteNew, [](auto const byte) noexcept { return tc::concat("0x", tc::as_padded_hex(byte)); })));
	static unsigned char constexpr c_abyteOld[] = {0x00, 0x0C, 0xDA, 0xE3, 0x17, 0xB6, 0x46, 0xEA, 0x0D, 0x35, 0x75, 0x4A, 0xFE, 0x36, 0xFF, 0x95, 0x89, 0x5D, 0xDA, 0xE3, 0x17, 0xB6, 0x46, 0xEA, 0x0D, 0x35, 0x75, 0x4A, 0xFE, 0x36, 0xFF, 0x95, 0x89, 0x5D, 0x0C, 0x01, 0x00, 0xDA, 0xE3, 0x17, 0xB6, 0x46, 0xEA, 0x0D, 0x35, 0x75, 0x4A, 0xFE, 0x36, 0xFF, 0x95, 0x89, 0x5D, 0x0B, 0x01, 0x01, 0xDA, 0xE3, 0x17, 0xB6, 0x46, 0xEA, 0x0D, 0x35, 0x75, 0x4A, 0xFE, 0x36, 0xFF, 0x95, 0x89, 0x5D, 0x0A, 0x01, 0xDA, 0xDA, 0xE3, 0x17, 0xB6, 0x46, 0xEA, 0x0D, 0x35, 0x75, 0x4A, 0xFE, 0x36, 0xFF, 0x95, 0x89, 0x5D, 0x09, 0x01, 0xE3, 0xDA, 0xE3, 0x17, 0xB6, 0x46, 0xEA, 0x0D, 0x35, 0x75, 0x4A, 0xFE, 0x36, 0xFF, 0x95, 0x89, 0x5D, 0x08, 0x02, 0xB4, 0x02, 0xDA, 0xE3, 0x17, 0xB6, 0x46, 0xEA, 0x0D, 0x35, 0x75, 0x4A, 0xFE, 0x36, 0xFF, 0x95, 0x89, 0x5D, 0x07, 0x02, 0xC6, 0x02, 0xDA, 0xE3, 0x17, 0xB6, 0x46, 0xEA, 0x0D, 0x35, 0x75, 0x4A, 0xFE, 0x36, 0xFF, 0x95, 0x89, 0x5D, 0x06, 0x01, 0x00, 0xDA, 0xE3, 0x17, 0xB6, 0x46, 0xEA, 0x0D, 0x35, 0x75, 0x4A, 0xFE, 0x36, 0xFF, 0x95, 0x89, 0x5D, 0x05, 0x0B, 0x0A, 0x00, 0x02, 0x04, 0x06, 0x08, 0x0A, 0x0C, 0x0E, 0x10, 0x12, 0xDA, 0xE3, 0x17, 0xB6, 0x46, 0xEA, 0x0D, 0x35, 0x75, 0x4A, 0xFE, 0x36, 0xFF, 0x95, 0x89, 0x5D, 0x04, 0x55, 0x54, 0xE5, 0x8F, 0xA4, 0xE6, 0xB1, 0xA0, 0xE3, 0x82, 0x84, 0xE8, 0x9B, 0x99, 0xE9, 0xA3, 0x9B, 0xE3, 0x81, 0xB3, 0xE8, 0xBE, 0xBC, 0xE3, 0x82, 0x80, 0xE6, 0xB0, 0xB4, 0xE3, 0x81, 0xAE, 0xE9, 0x9F, 0xB3, 0xE3, 0x81, 0xB5, 0xE3, 0x82, 0x8B, 0xE3, 0x81, 0x84, 0xE3, 0x81, 0x91, 0xE3, 0x82, 0x84, 0xE3, 0x81, 0x8B, 0xE3, 0x82, 0x8F, 0xE3, 0x81, 0x9A, 0xE3, 0x81, 0xA8, 0xE3, 0x81, 0xB3, 0xE3, 0x81, 0x93, 0xE3, 0x82, 0x80, 0xE3, 0x81, 0xBF, 0xE3, 0x81, 0x9A, 0xE3, 0x81, 0xAE, 0xE3, 0x81, 0x8A, 0xE3, 0x81, 0xA8, 0xDA, 0xE3, 0x17, 0xB6, 0x46, 0xEA, 0x0D, 0x35, 0x75, 0x4A, 0xFE, 0x36, 0xFF, 0x95, 0x89, 0x5D, 0x03, 0x39, 0x1C, 0xE4, 0x53, 0x60, 0x6C, 0x84, 0x30, 0xD9, 0x86, 0xDB, 0x98, 0x73, 0x30, 0xBC, 0x8F, 0x80, 0x30, 0x34, 0x6C, 0x6E, 0x30, 0xF3, 0x97, 0x75, 0x30, 0x8B, 0x30, 0x44, 0x30, 0x51, 0x30, 0x84, 0x30, 0x4B, 0x30, 0x8F, 0x30, 0x5A, 0x30, 0x68, 0x30, 0x73, 0x30, 0x53, 0x30, 0x80, 0x30, 0x7F, 0x30, 0x5A, 0x30, 0x6E, 0x30, 0x4A, 0x30, 0x68, 0x30, 0xDA, 0xE3, 0x17, 0xB6, 0x46, 0xEA, 0x0D, 0x35, 0x75, 0x4A, 0xFE, 0x36, 0xFF, 0x95, 0x89, 0x5D, 0x02, 0x02, 0x01, 0x00, 0xDA, 0xE3, 0x17, 0xB6, 0x46, 0xEA, 0x0D, 0x35, 0x75, 0x4A, 0xFE, 0x36, 0xFF, 0x95, 0x89, 0x5D, 0x01, 0x09, 0x01, 0x02, 0x01, 0x03, 0x04, 0x02, 0x05, 0x06, 0x03};
	_ASSERT(!tc::equal(vecbyteNew, c_abyteOld)); // would only match on skip pattern collisions
	tc::for_each(std::make_index_sequence<c_nLastVersion + 1>(), [&]<std::size_t c_nReaderVersion>(std::integral_constant<std::size_t, c_nReaderVersion>) noexcept {
		auto const TryToRead = [&](tc::span<unsigned char const> const rngbyte) noexcept {
			tc::readmemory TC_IF_GCC(<tc::span<unsigned char const> const&>) memfile(tc::aggregate_tag, rngbyte);
			tc::versioned_reader<decltype(memfile), c_nReaderVersion> verreader(memfile);
			tc::for_each(tc::enumerate(c_tpl), [&]<int n>(std::integral_constant<int, n>, auto const& valueOriginal) noexcept {
				if constexpr (c_nLastVersion - n <= c_nReaderVersion) {
					auto const valueRead = NOEXCEPT(tc::make<std::decay_t<decltype(valueOriginal)>>(tc::read_tag, verreader));
					_ASSERTEQUAL(valueRead, valueOriginal);
				}
			});
		};
		TryToRead(vecbyteNew);
		TryToRead(c_abyteOld);
	});
}

TC_UNIT_TEST_DEFINE(ReadFromWriterVersion) {
	tc::vector<unsigned char> vecbyte;
	tc::versioned_serializer<0, 1> serializer(vecbyte);
	static auto constexpr c_strWritten = tc::as_span("A");
	tc::append(vecbyte, serializer(tc::as_serializable([&](auto sink) {
		sink.template serialize_from<1>(c_strWritten);
	})));
	auto memfile = tc::readmemory(tc::aggregate_tag, vecbyte);
	tc::versioned_reader<decltype(memfile), 1> verreader(memfile);
	auto const ostrRead = NOEXCEPT(verreader.template read_from<tc::string<char>, 1>());
	_ASSERT(tc::equal(c_strWritten, *ostrRead));
}

namespace {
	template <typename TReads>
	void TestReadingWith(auto const nSerialized) noexcept {
		tc::vector<unsigned char> vecbyte;
		tc::append(vecbyte, tc::versioned_serializer<c_nBuild, c_nBuild>(vecbyte)(nSerialized));
		tc::for_each(TReads(), [&]<typename TRead>(std::type_identity<TRead>) noexcept {
			tc::readmemory memfile(tc::aggregate_tag, vecbyte);
			tc::versioned_reader<decltype(memfile), c_nBuild> verreader(memfile);
			try {
				VERIFYEQUAL(tc::make<TRead>(tc::read_tag, verreader), nSerialized); // THROW(tc::file_failure)
				_ASSERTEQUAL(memfile.tell(), memfile.total_size());
			} catch (tc::file_failure const&) {
				_ASSERT(!tc::in_range<TRead>(nSerialized));
			}
		});
	}
}

TC_UNIT_TEST_DEFINE(UnsignedIntegerVersionedSerialization) {
	using UnsignedIntegerTypes = boost::mp11::mp_list</* intentionally skipping std::uint8_t because it may not use integer serialization */std::uint16_t, std::uint32_t, std::uint64_t>;
	tc::for_each(UnsignedIntegerTypes(), []<typename TSerialized>(std::type_identity<TSerialized>) noexcept {
		tc::for_each(
			tc::concat(
				tc::all_values_interval<TSerialized>,
				tc::transform(
					tc::cartesian_product(tc::iota(-1, 2), tc::iota(0, std::numeric_limits<TSerialized>::digits)),
					[](auto const nOffset, auto const nShift) noexcept {
						return tc::make<TSerialized>((tc::make<TSerialized>(1) << nShift) + VERIFYPRED(nOffset, tc::interval(-1, 2).contains(_)));
					}
				)
			),
			tc_fn_raw(TestReadingWith<UnsignedIntegerTypes>)
		);
	});
}

TC_UNIT_TEST_DEFINE(SignedIntegerVersionedSerialization) {
	using SignedIntegerTypes = boost::mp11::mp_list<std::int8_t, std::int16_t, std::int32_t, std::int64_t>;
	tc::for_each(SignedIntegerTypes(), []<typename TSerialized>(std::type_identity<TSerialized>) noexcept {
		tc::for_each(
			tc::concat(
				tc::all_values_interval<TSerialized>,
				tc::transform(
					tc::cartesian_product(tc::all_values<bool>(), tc::iota(-1, 2), tc::iota(0, std::numeric_limits<TSerialized>::digits)),
					[](auto const bNegate, auto const nOffset, auto const nShift) noexcept {
						return tc::make<TSerialized>(tc::negate_if(bNegate, (tc::make<TSerialized>(1) << nShift) + VERIFYPRED(nOffset, tc::interval(-1, 2).contains(_))));
					}
				)
			),
			tc_fn_raw(TestReadingWith<SignedIntegerTypes>)
		);
	});
}

TC_DEFINE_ENUM(ETestEnum, etestenum, (C0)(C1));
TC_DEFINE_ENUM_WITH_OFFSET(ETestEnumWithOffset, etestenumwithoffset, -1, (C0)(C1));

// Our TC_DEFINE_ENUM doesn't work for enums with more than 256 constants, so define an enum directly.
enum class ETestLargeEnum : std::int64_t {
	N00 = -tc::make<std::int64_t>(0x0000000000000001), P00 = tc::make<std::int64_t>(0x0000000000000001),
	N01 = -tc::make<std::int64_t>(0x0000000000000002), P01 = tc::make<std::int64_t>(0x0000000000000002),
	N02 = -tc::make<std::int64_t>(0x0000000000000004), P02 = tc::make<std::int64_t>(0x0000000000000004),
	N03 = -tc::make<std::int64_t>(0x0000000000000008), P03 = tc::make<std::int64_t>(0x0000000000000008),
	N04 = -tc::make<std::int64_t>(0x0000000000000010), P04 = tc::make<std::int64_t>(0x0000000000000010),
	N05 = -tc::make<std::int64_t>(0x0000000000000020), P05 = tc::make<std::int64_t>(0x0000000000000020),
	N06 = -tc::make<std::int64_t>(0x0000000000000040), P06 = tc::make<std::int64_t>(0x0000000000000040),
	N07 = -tc::make<std::int64_t>(0x0000000000000080), P07 = tc::make<std::int64_t>(0x0000000000000080),
	N08 = -tc::make<std::int64_t>(0x0000000000000100), P08 = tc::make<std::int64_t>(0x0000000000000100),
	N09 = -tc::make<std::int64_t>(0x0000000000000200), P09 = tc::make<std::int64_t>(0x0000000000000200),
	N0A = -tc::make<std::int64_t>(0x0000000000000400), P0A = tc::make<std::int64_t>(0x0000000000000400),
	N0B = -tc::make<std::int64_t>(0x0000000000000800), P0B = tc::make<std::int64_t>(0x0000000000000800),
	N0C = -tc::make<std::int64_t>(0x0000000000001000), P0C = tc::make<std::int64_t>(0x0000000000001000),
	N0D = -tc::make<std::int64_t>(0x0000000000002000), P0D = tc::make<std::int64_t>(0x0000000000002000),
	N0E = -tc::make<std::int64_t>(0x0000000000004000), P0E = tc::make<std::int64_t>(0x0000000000004000),
	N0F = -tc::make<std::int64_t>(0x0000000000008000), P0F = tc::make<std::int64_t>(0x0000000000008000),
	N10 = -tc::make<std::int64_t>(0x0000000000010000), P10 = tc::make<std::int64_t>(0x0000000000010000),
	N11 = -tc::make<std::int64_t>(0x0000000000020000), P11 = tc::make<std::int64_t>(0x0000000000020000),
	N12 = -tc::make<std::int64_t>(0x0000000000040000), P12 = tc::make<std::int64_t>(0x0000000000040000),
	N13 = -tc::make<std::int64_t>(0x0000000000080000), P13 = tc::make<std::int64_t>(0x0000000000080000),
	N14 = -tc::make<std::int64_t>(0x0000000000100000), P14 = tc::make<std::int64_t>(0x0000000000100000),
	N15 = -tc::make<std::int64_t>(0x0000000000200000), P15 = tc::make<std::int64_t>(0x0000000000200000),
	N16 = -tc::make<std::int64_t>(0x0000000000400000), P16 = tc::make<std::int64_t>(0x0000000000400000),
	N17 = -tc::make<std::int64_t>(0x0000000000800000), P17 = tc::make<std::int64_t>(0x0000000000800000),
	N18 = -tc::make<std::int64_t>(0x0000000001000000), P18 = tc::make<std::int64_t>(0x0000000001000000),
	N19 = -tc::make<std::int64_t>(0x0000000002000000), P19 = tc::make<std::int64_t>(0x0000000002000000),
	N1A = -tc::make<std::int64_t>(0x0000000004000000), P1A = tc::make<std::int64_t>(0x0000000004000000),
	N1B = -tc::make<std::int64_t>(0x0000000008000000), P1B = tc::make<std::int64_t>(0x0000000008000000),
	N1C = -tc::make<std::int64_t>(0x0000000010000000), P1C = tc::make<std::int64_t>(0x0000000010000000),
	N1D = -tc::make<std::int64_t>(0x0000000020000000), P1D = tc::make<std::int64_t>(0x0000000020000000),
	N1E = -tc::make<std::int64_t>(0x0000000040000000), P1E = tc::make<std::int64_t>(0x0000000040000000),
	N1F = -tc::make<std::int64_t>(0x0000000080000000), P1F = tc::make<std::int64_t>(0x0000000080000000),
	N20 = -tc::make<std::int64_t>(0x0000000100000000), P20 = tc::make<std::int64_t>(0x0000000100000000),
	N21 = -tc::make<std::int64_t>(0x0000000200000000), P21 = tc::make<std::int64_t>(0x0000000200000000),
	N22 = -tc::make<std::int64_t>(0x0000000400000000), P22 = tc::make<std::int64_t>(0x0000000400000000),
	N23 = -tc::make<std::int64_t>(0x0000000800000000), P23 = tc::make<std::int64_t>(0x0000000800000000),
	N24 = -tc::make<std::int64_t>(0x0000001000000000), P24 = tc::make<std::int64_t>(0x0000001000000000),
	N25 = -tc::make<std::int64_t>(0x0000002000000000), P25 = tc::make<std::int64_t>(0x0000002000000000),
	N26 = -tc::make<std::int64_t>(0x0000004000000000), P26 = tc::make<std::int64_t>(0x0000004000000000),
	N27 = -tc::make<std::int64_t>(0x0000008000000000), P27 = tc::make<std::int64_t>(0x0000008000000000),
	N28 = -tc::make<std::int64_t>(0x0000010000000000), P28 = tc::make<std::int64_t>(0x0000010000000000),
	N29 = -tc::make<std::int64_t>(0x0000020000000000), P29 = tc::make<std::int64_t>(0x0000020000000000),
	N2A = -tc::make<std::int64_t>(0x0000040000000000), P2A = tc::make<std::int64_t>(0x0000040000000000),
	N2B = -tc::make<std::int64_t>(0x0000080000000000), P2B = tc::make<std::int64_t>(0x0000080000000000),
	N2C = -tc::make<std::int64_t>(0x0000100000000000), P2C = tc::make<std::int64_t>(0x0000100000000000),
	N2D = -tc::make<std::int64_t>(0x0000200000000000), P2D = tc::make<std::int64_t>(0x0000200000000000),
	N2E = -tc::make<std::int64_t>(0x0000400000000000), P2E = tc::make<std::int64_t>(0x0000400000000000),
	N2F = -tc::make<std::int64_t>(0x0000800000000000), P2F = tc::make<std::int64_t>(0x0000800000000000),
	N30 = -tc::make<std::int64_t>(0x0001000000000000), P30 = tc::make<std::int64_t>(0x0001000000000000),
	N31 = -tc::make<std::int64_t>(0x0002000000000000), P31 = tc::make<std::int64_t>(0x0002000000000000),
	N32 = -tc::make<std::int64_t>(0x0004000000000000), P32 = tc::make<std::int64_t>(0x0004000000000000),
	N33 = -tc::make<std::int64_t>(0x0008000000000000), P33 = tc::make<std::int64_t>(0x0008000000000000),
	N34 = -tc::make<std::int64_t>(0x0010000000000000), P34 = tc::make<std::int64_t>(0x0010000000000000),
	N35 = -tc::make<std::int64_t>(0x0020000000000000), P35 = tc::make<std::int64_t>(0x0020000000000000),
	N36 = -tc::make<std::int64_t>(0x0040000000000000), P36 = tc::make<std::int64_t>(0x0040000000000000),
	N37 = -tc::make<std::int64_t>(0x0080000000000000), P37 = tc::make<std::int64_t>(0x0080000000000000),
	N38 = -tc::make<std::int64_t>(0x0100000000000000), P38 = tc::make<std::int64_t>(0x0100000000000000),
	N39 = -tc::make<std::int64_t>(0x0200000000000000), P39 = tc::make<std::int64_t>(0x0200000000000000),
	N3A = -tc::make<std::int64_t>(0x0400000000000000), P3A = tc::make<std::int64_t>(0x0400000000000000),
	N3B = -tc::make<std::int64_t>(0x0800000000000000), P3B = tc::make<std::int64_t>(0x0800000000000000),
	N3C = -tc::make<std::int64_t>(0x1000000000000000), P3C = tc::make<std::int64_t>(0x1000000000000000),
	N3D = -tc::make<std::int64_t>(0x2000000000000000), P3D = tc::make<std::int64_t>(0x2000000000000000),
	N3E = -tc::make<std::int64_t>(0x4000000000000000), P3E = tc::make<std::int64_t>(0x4000000000000000)
};

namespace {
	auto constexpr c_rngrngEnumAndEnumSetSerialization = tc::make_tuple(
		tc::all_values<ETestEnum>(),
		tc::all_values<tc::enumset<ETestEnum>>(),
		tc::all_values<tc::enumset<tc::enumset<ETestEnum>>>(),
		tc::all_values<ETestEnumWithOffset>(),
		tc::all_values<tc::enumset<ETestEnumWithOffset>>(),
		tc::all_values<tc::enumset<tc::enumset<ETestEnumWithOffset>>>()
	);
}

TC_UNIT_TEST_DEFINE(EnumAndEnumSetSerialization) {
	tc::vector<unsigned char> vecbyte;
	tc::for_each(c_rngrngEnumAndEnumSetSerialization, [&](auto const& rng) noexcept {
		tc::append(vecbyte, tc::join(tc::transform(rng, tc_fn(tc::serialized))));
	});
	tc::readmemory memfile(tc::aggregate_tag, vecbyte);
	tc::for_each(c_rngrngEnumAndEnumSetSerialization, [&](auto const& rng) noexcept {
		tc::for_each(rng, [&](auto const& e) noexcept {
			_ASSERTEQUAL(tc::make<std::decay_t<decltype(e)>>(tc::read_tag, memfile), e);
		});
	});
}

TC_UNIT_TEST_DEFINE(EnumAndEnumSetVersionedSerialization) {
	tc::vector<unsigned char> vecbyte;
	static auto constexpr rngrng = tc::tuple_cat(
		c_rngrngEnumAndEnumSetSerialization,
		tc::make_tuple(
			tc::make_array<ETestLargeEnum>(tc::aggregate_tag,
				ETestLargeEnum::N00, ETestLargeEnum::P00,
				ETestLargeEnum::N01, ETestLargeEnum::P01,
				ETestLargeEnum::N02, ETestLargeEnum::P02,
				ETestLargeEnum::N03, ETestLargeEnum::P03,
				ETestLargeEnum::N04, ETestLargeEnum::P04,
				ETestLargeEnum::N05, ETestLargeEnum::P05,
				ETestLargeEnum::N06, ETestLargeEnum::P06,
				ETestLargeEnum::N07, ETestLargeEnum::P07,
				ETestLargeEnum::N08, ETestLargeEnum::P08,
				ETestLargeEnum::N09, ETestLargeEnum::P09,
				ETestLargeEnum::N0A, ETestLargeEnum::P0A,
				ETestLargeEnum::N0B, ETestLargeEnum::P0B,
				ETestLargeEnum::N0C, ETestLargeEnum::P0C,
				ETestLargeEnum::N0D, ETestLargeEnum::P0D,
				ETestLargeEnum::N0E, ETestLargeEnum::P0E,
				ETestLargeEnum::N0F, ETestLargeEnum::P0F,
				ETestLargeEnum::N10, ETestLargeEnum::P10,
				ETestLargeEnum::N11, ETestLargeEnum::P11,
				ETestLargeEnum::N12, ETestLargeEnum::P12,
				ETestLargeEnum::N13, ETestLargeEnum::P13,
				ETestLargeEnum::N14, ETestLargeEnum::P14,
				ETestLargeEnum::N15, ETestLargeEnum::P15,
				ETestLargeEnum::N16, ETestLargeEnum::P16,
				ETestLargeEnum::N17, ETestLargeEnum::P17,
				ETestLargeEnum::N18, ETestLargeEnum::P18,
				ETestLargeEnum::N19, ETestLargeEnum::P19,
				ETestLargeEnum::N1A, ETestLargeEnum::P1A,
				ETestLargeEnum::N1B, ETestLargeEnum::P1B,
				ETestLargeEnum::N1C, ETestLargeEnum::P1C,
				ETestLargeEnum::N1D, ETestLargeEnum::P1D,
				ETestLargeEnum::N1E, ETestLargeEnum::P1E,
				ETestLargeEnum::N1F, ETestLargeEnum::P1F,
				ETestLargeEnum::N20, ETestLargeEnum::P20,
				ETestLargeEnum::N21, ETestLargeEnum::P21,
				ETestLargeEnum::N22, ETestLargeEnum::P22,
				ETestLargeEnum::N23, ETestLargeEnum::P23,
				ETestLargeEnum::N24, ETestLargeEnum::P24,
				ETestLargeEnum::N25, ETestLargeEnum::P25,
				ETestLargeEnum::N26, ETestLargeEnum::P26,
				ETestLargeEnum::N27, ETestLargeEnum::P27,
				ETestLargeEnum::N28, ETestLargeEnum::P28,
				ETestLargeEnum::N29, ETestLargeEnum::P29,
				ETestLargeEnum::N2A, ETestLargeEnum::P2A,
				ETestLargeEnum::N2B, ETestLargeEnum::P2B,
				ETestLargeEnum::N2C, ETestLargeEnum::P2C,
				ETestLargeEnum::N2D, ETestLargeEnum::P2D,
				ETestLargeEnum::N2E, ETestLargeEnum::P2E,
				ETestLargeEnum::N2F, ETestLargeEnum::P2F,
				ETestLargeEnum::N30, ETestLargeEnum::P30,
				ETestLargeEnum::N31, ETestLargeEnum::P31,
				ETestLargeEnum::N32, ETestLargeEnum::P32,
				ETestLargeEnum::N33, ETestLargeEnum::P33,
				ETestLargeEnum::N34, ETestLargeEnum::P34,
				ETestLargeEnum::N35, ETestLargeEnum::P35,
				ETestLargeEnum::N36, ETestLargeEnum::P36,
				ETestLargeEnum::N37, ETestLargeEnum::P37,
				ETestLargeEnum::N38, ETestLargeEnum::P38,
				ETestLargeEnum::N39, ETestLargeEnum::P39,
				ETestLargeEnum::N3A, ETestLargeEnum::P3A,
				ETestLargeEnum::N3B, ETestLargeEnum::P3B,
				ETestLargeEnum::N3C, ETestLargeEnum::P3C,
				ETestLargeEnum::N3D, ETestLargeEnum::P3D,
				ETestLargeEnum::N3E, ETestLargeEnum::P3E
			)
		)
	);
	{
		tc::versioned_serializer<c_nBuild, c_nBuild> serializer(vecbyte);
		tc::for_each(rngrng, [&](auto const& rng) noexcept {
			tc::append(vecbyte, tc::join(tc::transform(rng, serializer)));
		});
	}
	{
		tc::readmemory memfile(tc::aggregate_tag, vecbyte);
		tc::versioned_reader<decltype(memfile), c_nBuild> verreader(memfile);
		tc::for_each(rngrng, [&](auto const& rng) noexcept {
			tc::for_each(rng, [&](auto const& e) noexcept {
				_ASSERTEQUAL(tc::make<std::decay_t<decltype(e)>>(tc::read_tag, verreader), e);
			});
		});
	}
}

namespace {
	template <typename T, typename U>
	void AllValuesToAllValuesTest() noexcept {
		static_assert(tc::size(tc::all_values<T>()) <= tc::size(tc::all_values<U>()));
		{
			tc::vector<unsigned char> vecbyte;
			tc::append(vecbyte, tc::join(tc::transform(tc::all_values<T>(), tc::versioned_serializer<c_nBuild, c_nBuild>(vecbyte))));
			{
				tc::readmemory memfile(tc::aggregate_tag, vecbyte);
				tc::versioned_reader<decltype(memfile), c_nBuild> verreader(memfile);
				tc::for_each(tc::all_values<T>(), [&](auto const t) noexcept {
					auto const u = tc::make<U>(tc::read_tag, verreader);
					if constexpr (requires { tc::to_underlying(u); }) {
						_ASSERTEQUAL(tc::to_underlying(u), tc::to_underlying(t));
					} else {
						_ASSERTEQUAL(u.m_bitset_(), t.m_bitset_());
					}
				});
				_ASSERTEQUAL(memfile.tell(), memfile.total_size());
			}
		}
		{
			tc::vector<unsigned char> vecbyte;
			tc::append(vecbyte, tc::join(tc::transform(tc::all_values<U>(), tc::versioned_serializer<c_nBuild, c_nBuild>(vecbyte))));
			{
				tc::readmemory memfile(tc::aggregate_tag, vecbyte);
				tc::versioned_reader<decltype(memfile), c_nBuild> verreader(memfile);
				tc::for_each(tc::all_values<T>(), [&](auto const tExpected) noexcept {
					auto const tRead = tc::make<T>(tc::read_tag, verreader);
					_ASSERTEQUAL(tRead, tExpected);
				});
			}
		}
	}

	template <typename EnumA, typename EnumB>
	void EnumAndEnumSetVersionedSerializationWithSizeChangeTest() noexcept {
		AllValuesToAllValuesTest<EnumA, EnumB>();
		AllValuesToAllValuesTest<tc::enumset<EnumA>, tc::enumset<EnumB>>();
	}

	TC_DEFINE_ENUM(E7, e7, (c1)(c2)(c3)(c4)(c5)(c6)(c7));
	TC_DEFINE_ENUM(E8, e8, (c1)(c2)(c3)(c4)(c5)(c6)(c7)(c8));
	TC_DEFINE_ENUM(E9, e9, (c1)(c2)(c3)(c4)(c5)(c6)(c7)(c8)(c9));
}

TC_UNIT_TEST_DEFINE(EnumAndEnumSetVersionedSerializationWithSizeChange) {
	EnumAndEnumSetVersionedSerializationWithSizeChangeTest<E7, E7>();
	EnumAndEnumSetVersionedSerializationWithSizeChangeTest<E7, E8>();
	EnumAndEnumSetVersionedSerializationWithSizeChangeTest<E7, E9>();

	EnumAndEnumSetVersionedSerializationWithSizeChangeTest<E8, E8>();
	EnumAndEnumSetVersionedSerializationWithSizeChangeTest<E8, E9>();

	EnumAndEnumSetVersionedSerializationWithSizeChangeTest<E9, E9>();
}

TC_UNIT_TEST_DEFINE(OptionalSerialization) {
	using OptionalTypes = boost::mp11::mp_list<
		std::optional<int>,
		std::optional<std::int16_t>,
		tc::optional<short>,
		tc::optional<std::int64_t>
	>;
	tc::for_each(tc::cartesian_product(OptionalTypes(), OptionalTypes()), []<typename TSerialized, typename TDeserialized>(std::type_identity<TSerialized>, std::type_identity<TDeserialized>) noexcept {
		auto const SerializeAndDeserialize = [&](TSerialized const& oSerialized) noexcept {
			tc::vector<unsigned char> vecbyte;
			tc::append(vecbyte, tc::versioned_serializer<c_nBuild, c_nBuild>(vecbyte)(oSerialized));
			tc::readmemory memfile(tc::aggregate_tag, vecbyte);
			tc::versioned_reader<decltype(memfile), c_nBuild> verreader(memfile);
			return tc::make<TDeserialized>(tc::read_tag, verreader);
		};
		_ASSERTEQUAL(SerializeAndDeserialize(std::nullopt), std::nullopt);
		tc::for_each(tc::iota(-1, 2), [&](auto const n) noexcept {
			_ASSERTEQUAL(SerializeAndDeserialize(tc::make<TSerialized>(std::in_place, n)), n);
		});
	});
}
