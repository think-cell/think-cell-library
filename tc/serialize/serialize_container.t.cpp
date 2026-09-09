
// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "serialize.h"
#include "../unittest.h"

#include <boost/multi_index_container.hpp>
#include <boost/multi_index/hashed_index.hpp>
#include <boost/multi_index/identity.hpp>


int g_n;

struct SConvertsToIntAndIncrements final {
	operator int() const& noexcept {
		return g_n++;
	}
};

template<typename Tuple>
void Test() noexcept {
	g_n=0;
	auto const pairnn=Tuple{SConvertsToIntAndIncrements(),SConvertsToIntAndIncrements()};
	_ASSERTEQUAL(tc::at<0>(pairnn),0);
	_ASSERTEQUAL(tc::at<1>(pairnn),1);
}

TC_UNIT_TEST_DEFINE(pair) {
	Test<std::pair<int,int>>();
	Test<tc::tuple<int,int>>();
}

TC_UNIT_TEST_DEFINE(DenseMapSerialization) {
	static auto constexpr AssertRoundtrips = [](auto const& t) noexcept {
		_ASSERTEQUAL(
			NOEXCEPT(
				tc::make<tc::decay_t<decltype(t)>>(
					tc::read_tag,
					tc::readmemory(tc::aggregate_tag, tc::make<tc::vector>(tc::serialized(t)))
				)
			),
			t
		);
	};
	AssertRoundtrips(tc::interval(1, 2));
}

namespace {
	static auto constexpr c_nBuild = 1;

	template <tc::actual_integer T>
	[[nodiscard]] T MakeRandom(std::mt19937& gen) noexcept {
		return std::uniform_int_distribution<T>(tc::all_values_interval<T>[tc::lo], tc::all_values_interval<T>[tc::hi])(gen);
	}

	template <typename T> requires tc::instance_or_derived<T, std::basic_string>
	[[nodiscard]] T MakeRandom(std::mt19937& gen) noexcept {
		tc_return_cast(std::to_string(MakeRandom<int>(gen)));
	}

	template <typename T> requires tc::instance_or_derived<T, std::vector>
	[[nodiscard]] T MakeRandom(std::mt19937& gen) noexcept {
		tc_return_cast(tc::transform(
			tc::iota(0, tc::make<int>(MakeRandom<std::uint64_t>(gen) % 8)),
			[&](tc::unused) noexcept {
				return MakeRandom<typename T::value_type>(gen);
			}
		));
	}

	template <typename Cont>
	void TestSetAndMapSerialization() noexcept {
		std::mt19937 gen;
		tc::for_each(
			tc::concat(
				tc::iota(0, 2),
				tc::transform(tc::iota(0, 4), [&](tc::unused) noexcept { return std::uniform_int_distribution<>(2, 32)(gen); })
			),
			[&](auto const nSize) noexcept {
				auto const cont = [&]() noexcept {
					Cont cont;
					tc::for_each(tc::iota(0, nSize), [&](tc::unused) noexcept {
						if constexpr (requires { typename Cont::mapped_type; }) {
							auto key = MakeRandom<typename Cont::key_type>(gen);
							tc::cont_try_emplace(cont, tc_move(key), MakeRandom<typename Cont::mapped_type>(gen));
						} else {
							tc::cont_try_emplace(cont, MakeRandom<typename Cont::key_type>(gen));
						}
					});
					return cont;
				}();
				{
					tc::vector<unsigned char> vecbyte;
					tc::append(vecbyte, tc::serialized(cont));
					tc::readmemory memfile(tc::aggregate_tag, vecbyte);
					auto const contRead = tc::make<decltype(cont)>(tc::read_tag, memfile);
					_ASSERTEQUAL(cont, contRead);
				}
				static auto constexpr VersionedSerialize = [](auto const& cont) noexcept {
					tc::vector<unsigned char> vecbyte;
					tc::append(vecbyte, tc::versioned_serializer<c_nBuild, c_nBuild>(vecbyte)(cont));
					return vecbyte;
				};
				static auto constexpr TestVersionedRoundTrip = [](auto const& cont) MAYTHROW {
					auto const vecbyte = VersionedSerialize(cont);
					tc::readmemory memfile(tc::aggregate_tag, vecbyte);
					tc::versioned_reader<decltype(memfile), c_nBuild> verreader(memfile);
					auto const contRead = tc::make<
						Cont // not `tc::decay_t<decltype(cont)>`, we pass in `vector` and read `set` or `map`
					>(tc::read_tag, verreader); // MAYTHROW
					_ASSERTEQUAL(
						tc::make<Cont>(cont), // needed because `cont` may be a vector
						contRead
					);
				};
				TestVersionedRoundTrip(cont);
				if (0 < nSize) {
					try {
						auto const vecbyte = VersionedSerialize(cont);
						tc::readmemory memfile(tc::aggregate_tag, vecbyte);
						tc::size_constrained_versioned_reader<decltype(memfile), c_nBuild> verreader(memfile, nSize - 1);
						tc::discard(tc::make<decltype(cont)>(tc::read_tag, verreader));
						_ASSERTFALSE;
					} catch (tc::file_failure const&) {
					}
					TestVersionedRoundTrip(tc::make<tc::vector>(cont));
					try {
						TestVersionedRoundTrip(tc::make<tc::vector>(tc::concat(cont, cont)));
						_ASSERTFALSE;
					} catch (tc::file_failure const&) {
					}
				}
			}
		);
	}

	using KeyTypes = boost::mp11::mp_list<
		int
		, tc::string<char>
		, tc::string<tc::char16>
#ifdef TC_PRIVATE
		, tc::vector<tc::string<tc::char16>>
#endif
	>;
}

TC_UNIT_TEST_DEFINE(SetSerialization) {
	tc::for_each(KeyTypes(), []<typename TKey>(std::type_identity<TKey>) noexcept {
		TestSetAndMapSerialization<tc::set<TKey>>();
	});
}

TC_UNIT_TEST_DEFINE(MapSerialization) {
	tc::for_each(KeyTypes(), []<typename TKey>(std::type_identity<TKey>) noexcept {
		TestSetAndMapSerialization<tc::map<TKey, int>>();
	});
}

TC_UNIT_TEST_DEFINE(UnorderedSetSerialization) {
	tc::for_each(KeyTypes(), []<typename TKey>(std::type_identity<TKey>) noexcept {
		TestSetAndMapSerialization<tc::unordered_set<TKey>>();
	});
}

TC_UNIT_TEST_DEFINE(UnorderedMapSerialization) {
	tc::for_each(KeyTypes(), []<typename TKey>(std::type_identity<TKey>) noexcept {
		TestSetAndMapSerialization<tc::unordered_map<TKey, int>>();
	});
}

TC_UNIT_TEST_DEFINE(MultiIndexContainerSerialization) {
	tc::for_each(KeyTypes(), []<typename TKey>(std::type_identity<TKey>) noexcept {
		TestSetAndMapSerialization<boost::multi_index_container<
			TKey,
			boost::multi_index::indexed_by<
				boost::multi_index::ordered_unique<boost::multi_index::identity<TKey>>
			>
		>>();
		TestSetAndMapSerialization<boost::multi_index_container<
			TKey,
			boost::multi_index::indexed_by<
				boost::multi_index::ordered_unique<boost::multi_index::identity<TKey>>,
				boost::multi_index::hashed_unique<boost::multi_index::identity<TKey>>
			>
		>>();
	});
}

TC_UNIT_TEST_DEFINE(InplaceVectorSerialization) {
	tc::for_each(
		tc::cartesian_product(tc::make_integer_sequence<int, 1, 3>(), tc::make_integer_sequence<int, 1, 3>()),
		[]<int c_nSerializedCapacity, int c_nReadCapacity>(tc::constant<c_nSerializedCapacity>, tc::constant<c_nReadCapacity>) noexcept {
			tc::for_each(tc::iota(0, c_nSerializedCapacity + 1), [&](auto const nSerializedSize) noexcept {
				tc::vector<unsigned char> vecbyte;
				auto const vecSerialized = tc::make<tc::inplace_vector<int, c_nSerializedCapacity>>(tc::iota(0, nSerializedSize));
				static auto constexpr build = 1;
				tc::append(vecbyte, tc::versioned_serializer<build, build>(vecbyte)(vecSerialized));
				auto memfile = tc::readmemory(tc::aggregate_tag, vecbyte);
				try {
					auto const vecRead = tc::make<tc::inplace_vector<int, c_nReadCapacity>>(
						tc::read_tag,
						tc::versioned_reader<decltype(memfile), build>(memfile)
					); // THROW(tc::file_failure)
					_ASSERT(tc::equal(vecSerialized, vecRead));
				} catch (tc::file_failure const&) {
					_ASSERT(c_nReadCapacity < nSerializedSize);
				}
			});
		}
	);
}
