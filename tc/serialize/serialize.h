// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once
#include "read.h"
#include "../interval.h"
#include "../dense_map.h"
#include "../enumset.h"
#include "../container/random_bytes.h"
#include "../base/make.h"
#include "../restricted_enum.h"
#include "../base/bit_cast.h"
#include "../base/return_decltype.h"
#include "../range/meta.h"

#include <boost/multi_index_container.hpp>

namespace tc {
	namespace no_adl {
		template<typename T>
		struct unrestricted final {
			using type=T;
		};

		template<typename T, T tFirst, T tLast>
		struct unrestricted<tc::restricted_enum<T,tFirst,tLast>> final {
			using type=T;
		};
	}
	template<typename T>
	using unrestricted_t=typename no_adl::unrestricted<T>::type;
}

namespace tc {
	namespace no_adl {
		struct serialize_normal final {};
		struct serialize_as_blob_with_check final {};
		struct serialize_as_blob_no_check final {};
	}
	using no_adl::serialize_normal;
	using no_adl::serialize_as_blob_with_check;
	using no_adl::serialize_as_blob_no_check;

	namespace serialize_as_blob_default {
		template<typename T>
		constexpr tc::serialize_normal serialize_as_blob_impl(T const& t) noexcept { return {}; }
	}

	TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(serialize_as_blob)

	TC_HAS_MEM_FN_XXX_CONCEPT_DEF(versioned_read, &, nullptr, 0)
	TC_HAS_MEM_FN_XXX_CONCEPT_DEF(check_size_limit, &, 0)

	// tc::serialize_as_blob is only customizable for unversioned serialization.
	// For versioned serialization, the datastream should depend only on the sequence of persisted types, not their particular layout,
	// and custom types must go through the version mechanism on read to enable backward and forward compatibility.
	namespace serialize_as_blob_detail {
		TC_DEFINE_ADL_TAG_TYPE(adl_tag)

		namespace no_adl {
			template<bool bVersioned>
			struct serialize_as_blob_result {
				template<typename T>
				using type = decltype(serialize_as_blob_internal(adl_tag, std::integral_constant<bool, bVersioned>(), std::declval<T>()));
			};
		}

		template<bool bVersioned, typename Rng>
		void check_blob_range(std::integral_constant<bool, bVersioned> b, Rng const& rng) MAYTHROW {
			if constexpr (boost::mp11::mp_contains<tc::mp_transform<no_adl::serialize_as_blob_result<bVersioned>::template type, tc::range_output_t<Rng const&>>, tc::serialize_as_blob_with_check>::value) {
				tc::for_each(rng, [&](auto&& t) MAYTHROW {
					serialize_as_blob_internal( adl_tag, b, tc_move_if_owned(t)); // MAYTHROW
				});
			}
		}

		///////////////////////
		// forwarding to customization point for unversioned serialization
		template<bool bVersioned, typename T >
		auto serialize_as_blob_internal(adl_tag_t, std::integral_constant<bool, bVersioned> b, T const& t) noexcept (bVersioned || noexcept(tc::serialize_as_blob(t))) {
			if constexpr(bVersioned) {
				return tc::serialize_normal();
			} else {
				return tc::serialize_as_blob(t);
			}
		}

		///////////////////////
		// char/float/double
		template<bool bVersioned, typename T> requires std::floating_point<T> || tc::actual_char<T>
		tc::serialize_as_blob_no_check serialize_as_blob_internal(adl_tag_t, std::integral_constant<bool, bVersioned>, T const& t) noexcept {
			static_assert(!bVersioned || std::floating_point<T> || std::same_as<T, char>); // TODO: decide how to compactly serialize UTF-16
			return {};
		}

		///////////////////////
		// enum
		template<bool bVersioned, typename T> requires (!bVersioned && std::is_enum<T>::value)
		tc::serialize_as_blob_with_check serialize_as_blob_internal(adl_tag_t, std::integral_constant<bool, bVersioned>, T const& t) THROW(tc::file_failure) {
			static_assert(sizeof(T) <= 2); // if it is 4, we may only want to store 3 bytes, but are there ever enums with that many symbols?
			if (!tc::is_enum_value<T>(tc::bit_cast<std::underlying_type_t<T>>(t))) throw tc::file_failure();
			return {};
		}

		///////////////////////
		// tc::restricted_enum
		template<bool bVersioned, typename T, T tFirst, T tLast> requires (!bVersioned)
		tc::serialize_as_blob_with_check serialize_as_blob_internal(adl_tag_t, std::integral_constant<bool, bVersioned>, tc::restricted_enum<T, tFirst, tLast> const& t) THROW(tc::file_failure) {
			static_assert(!bVersioned
				|| std::is_enum<T>::value && sizeof(T) <= 2 // if it is 4, we may only want to store 3 bytes, but are there ever enums with that many symbols?
				|| std::same_as<T, char> // TODO: decide how to compactly serialize UTF-16
			);
			if(!tc::is_enum_value<tc::restricted_enum<T, tFirst, tLast>>(tc::bit_cast<std::underlying_type_t<T>>(t))) throw tc::file_failure();
			return {};
		}

		///////////////////////
		// tc::actual_integer
		template<bool bVersioned, tc::actual_integer T> requires (!bVersioned || std::same_as<std::remove_cv_t<T>, unsigned char> )
		tc::serialize_as_blob_no_check serialize_as_blob_internal(adl_tag_t, std::integral_constant<bool, bVersioned>, T const& t) noexcept {
			return {};
		}

		///////////////////////
		// tc::tuple
		template<bool bVersioned, typename... T >
		std::conditional_t<
			(sizeof(T) + ...)==sizeof(tc::tuple<T...>) &&
			(!std::is_reference<T>::value && ...),
			std::common_type_t< decltype(serialize_as_blob_internal( adl_tag, tc::constant<bVersioned>(), std::declval<T const&>())) ... >,
			tc::serialize_normal
		> serialize_as_blob_internal(adl_tag_t, std::integral_constant<bool, bVersioned> b, tc::tuple<T...> const& t) MAYTHROW {
			check_blob_range(b, t); // MAYTHROW
			return {};
		}

		///////////////////////
		// std::array
		template<bool bVersioned, typename T, std::size_t N >
		decltype(serialize_as_blob_internal( adl_tag, tc::constant<bVersioned>(), std::declval<T const&>()))
		serialize_as_blob_internal(adl_tag_t, std::integral_constant<bool, bVersioned> b, std::array<T, N> const& t) MAYTHROW {
			static_assert(sizeof(t)==sizeof(T)*N);
			check_blob_range(b, t); // MAYTHROW
			return {};
		}

		///////////////////////
		// tc::dense_map
		template<bool bVersioned, typename K, typename T >
		decltype(serialize_as_blob_internal( adl_tag, tc::constant<bVersioned>(), std::declval<T const&>()))
		serialize_as_blob_internal(adl_tag_t, std::integral_constant<bool, bVersioned> b, tc::dense_map<K, T> const& t) MAYTHROW {
			static_assert(sizeof(t)==sizeof(T)*tc::size(tc::all_values<K>()));
			check_blob_range(b, t); // MAYTHROW
			return {};
		}
	}

	TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(serialize_via_customization, serialize)

	//////////////////
	// Basics
	// multiple arguments
	template<typename Sink, typename T, typename... Ts>
	void serialize(Sink sink, T const& t, Ts const&... ts) MAYTHROW {
		if constexpr(0 < sizeof...(ts)) {
			( tc::serialize(sink, t), ..., tc::serialize(sink, ts) );
		} else {
			static_assert(
				!/*ambiguous pointer*/requires { requires std::is_pointer<T>::value && tc::actual_char<std::remove_pointer_t<T>>; },
				"pointers are ambiguous, cannot distinguish between \\0-terminated string and element_t<char*>."
			);
			if constexpr(std::same_as<tc::serialize_normal, decltype(
				/*adl*/serialize_as_blob_internal( serialize_as_blob_detail::adl_tag, tc::constant<requires{ typename Sink::versioned; }>(), t)
			)>) {
				tc::serialize_via_customization(sink, t); // MAYTHROW
			} else {
				// blob writer
				static_assert(std::is_trivially_copyable<T>::value);
				tc::for_each(tc::as_blob(t), sink); // MAYTHROW
			}
		}
	}

	namespace read_tag_adl {
		TC_DEFINE_ADL_TAG_TYPE(read_tag)

		// blob reader
		template< typename Reader, typename T > requires (!std::same_as<tc::serialize_normal, decltype(
			serialize_as_blob_internal(serialize_as_blob_detail::adl_tag, tc::constant<tc::has_mem_fn_versioned_read<Reader>>(), std::declval<T const&>())
		)>)
		T make_impl(std::type_identity<T>, read_tag_t, Reader& reader) MAYTHROW {
			static_assert(std::is_trivially_copyable<T>::value);
			if constexpr (tc::has_mem_fn_versioned_read<Reader>) {
				T t=reader.template versioned_read<T>(); // MAYTHROW
				serialize_as_blob_internal( serialize_as_blob_detail::adl_tag, tc::constant<true>(), t); // THROW(tc::file_failure)
				return t;
			} else {
				T t=tc::read<T>(reader); // MAYTHROW
				serialize_as_blob_internal( serialize_as_blob_detail::adl_tag, tc::constant<false>(), t); // THROW(tc::file_failure)
				return t;
			}
		}

		// rvalue Reader
		template< typename Reader, typename T > requires (!std::is_reference<Reader>::value)
		T make_impl(std::type_identity<T>, read_tag_t, Reader&& reader) MAYTHROW {
			return tc::make<T>(read_tag, reader);
		}
	}
	using read_tag_adl::read_tag_t;
	using read_tag_adl::read_tag;

	///////////////////////
	// empty classes
	namespace serialize_adl {
		template< typename Sink, typename T> requires std::is_empty<T>::value
		void serialize_impl(adl_tag_t, Sink, T const&) noexcept {}
	}

	namespace make_adl {
		template<typename T, typename Reader> requires std::is_empty<T>::value && std::is_default_constructible<T>::value
		T make_impl(adl_tag_t, std::type_identity<T>, read_tag_t, Reader& reader) noexcept {
			return T{};
		}
	}

	///////////////////////
	// bool
	namespace serialize_adl {
		template <typename Sink>
		void serialize_impl(adl_tag_t, Sink sink, bool const& b) MAYTHROW {
			tc::serialize(sink, tc::to_underlying(b));
		}
	}

	namespace make_adl {
		template <typename T, typename Reader> requires std::same_as<T, bool>
		T make_impl(adl_tag_t, std::type_identity<T>, read_tag_t, Reader& reader) MAYTHROW {
			static_assert(std::same_as<tc::underlying_type_t<bool>, unsigned char>);
			auto const n = tc::make<tc::underlying_type_t<bool>>(tc::read_tag, reader);
			if (0 != n && 1 != n) {
				throw tc::file_failure();
			}
			return 1 == n;
		}
	}

	///////////////////////
	// tc::enumset
	namespace detail {
		template <bool bVersioned, typename Enum>
		[[nodiscard]] constexpr auto to_integer_serializable_bitset(tc::enumset<Enum> const& sete) noexcept {
			auto const n = sete.m_bitset_();
			if constexpr (bVersioned && std::same_as<tc::decay_t<decltype(n)>, unsigned char>) {
				return tc::make<std::uint16_t>(n);
			} else {
				return n;
			}
		}
	}

	namespace serialize_adl {
		template< typename Sink, typename Enum>
		void serialize_impl(adl_tag_t, Sink sink, tc::enumset<Enum> const& sete) MAYTHROW {
			tc::serialize(sink, tc::detail::to_integer_serializable_bitset<requires { typename Sink::versioned; }>(sete));
		}
	}

	namespace make_adl {
		template<typename Enum, typename Reader>
		tc::enumset<Enum> make_impl(adl_tag_t, std::type_identity<tc::enumset<Enum>>, read_tag_t, Reader& reader) MAYTHROW {
			static auto constexpr c_bVersioned = tc::has_mem_fn_versioned_read<Reader>;
			using T = decltype(tc::detail::to_integer_serializable_bitset<c_bVersioned>(std::declval<tc::enumset<Enum> const&>()));
			static_assert(!tc::is_signed<T>::value);
			static_assert(!(c_bVersioned && std::same_as<T, unsigned char>));
			T bitset;
			if constexpr (c_bVersioned) {
				tc::assign_THROW(bitset, tc::read_tag, reader); // MAYTHROW
			} else {
				bitset = tc::read<T>(reader); // MAYTHROW
			}
			if (bitset & ~tc::enumset<Enum>::mask()) {
				throw tc::file_failure();
			}
			return tc::enumset<Enum>(tc::enumset_from_bitset_tag, tc::make<typename tc::enumset<Enum>::bitset_type>(bitset));
		}
	}

	inline auto constexpr c_nContinuationBit = tc::make<unsigned char>(1u<<(CHAR_BIT-1));

	///////////////////////
	// enum
	namespace serialize_adl {
		template <typename Sink, tc::enum_type T>
		void serialize_impl(adl_tag_t, Sink sink, T const& t) MAYTHROW {
			static_assert( requires { typename Sink::versioned; } );
			static_assert(!std::same_as<tc::underlying_type_t<T>, unsigned char>);
			tc::serialize(sink, VERIFYPRED(tc::to_underlying(t), tc::is_enum_value<T>(_))); // MAYTHROW
		}
	}

	namespace make_adl {
		template <typename Reader, tc::enum_type T>
		T make_impl(adl_tag_t, std::type_identity<T>, read_tag_t, Reader& reader) MAYTHROW {
			static_assert(!std::same_as<tc::underlying_type_t<T>, unsigned char>);
			auto const t = tc::make<tc::underlying_type_t<T>>(tc::read_tag, reader); // MAYTHROW
			if (!tc::is_enum_value<T>(t)) {
				throw tc::file_failure();
			}
			return tc::from_underlying<T>(t);
		}
	}

	///////////////////////
	// tc::actual_integer
	namespace serialize_adl {
		template<typename Sink, tc::actual_integer T>
		void serialize_impl(adl_tag_t, Sink sink, T const& t) MAYTHROW {
			static_assert( requires { typename Sink::versioned; } );
			// We persist signed chars as regular integers, even though this will cause some values to take two bytes.
			// This way, if an enum (or any small signed integer) needs to be made larger at some point, no serialization changes are needed.
			// unsigned integers encoded as described in https://en.wikipedia.org/wiki/Variable-length_quantity#Removing_redundancy
			auto const WriteUnsigned=[&](auto t) MAYTHROW {
				for(;;) {
					unsigned char byte = t&(c_nContinuationBit-1);
					t>>=CHAR_BIT-1;
					if(0==t) {
						sink(byte);
						return;
					}
					--t;
					byte |= c_nContinuationBit;
					sink(byte);
				}
			};
			if constexpr( tc::is_signed<T>::value ) {
				// zigzag encoding: https://en.wikipedia.org/wiki/Variable-length_quantity#Zigzag_encoding
				// C++20 defines >> and << on signed integers like for 2's complement
				WriteUnsigned( static_cast<std::make_unsigned_t<T>>((t << 1) ^ (t >> (sizeof(T)*CHAR_BIT-1)) ));
			} else {
				WriteUnsigned(t);
			}
		}
	}

	namespace make_adl {
		template< typename Reader, tc::actual_integer T>
		T make_impl(adl_tag_t, std::type_identity<T>, read_tag_t, Reader& reader) MAYTHROW {
			// unsigned integers encoded as described in https://en.wikipedia.org/wiki/Variable-length_quantity#Removing_redundancy
			using U = std::make_unsigned_t<T>;
			U ut = 0;
			auto byte = reader.template versioned_read<unsigned char>(); // MAYTHROW
			for (unsigned int nShift = 0;;) {
				ut += static_cast<U>(byte) << nShift;
				if (!(byte & c_nContinuationBit)) break;
				byte = tc::read<unsigned char>(reader); // MAYTHROW
				nShift += CHAR_BIT - 1;
				// `lhs << rhs`: if the value of rhs is negative or is not less than the number of bits in lhs, the behavior is undefined.
				_ASSERTDEBUG(nShift < std::numeric_limits<U>::digits); // This holds, as the previous iteration would have overflowed due to the continuation bit:
				// - we increase the shift by 7 (in our platforms) per iteration,
				// - the previous iteration must have had the continuation bit set,
				// - if that did not overflow, then the new shift amount is less than the number of bits.

				// We do not have to check if shifting `byte` shifts a bit out, as we can just shift the maximum addend right with no change to the test.
				if ((tc::all_values_interval<U>[tc::hi] - ut) >> nShift < byte) { // overflow
					throw tc::file_failure();
				}
			}
			if constexpr( tc::is_signed<T>::value ) {
				// zigzag decoding: https://en.wikipedia.org/wiki/Variable-length_quantity#Zigzag_encoding
				tc_disable_warnings_begin(((MSVC)(4146))) // unary minus operator applied to unsigned type, result still unsigned
				return static_cast<T>( ( ut >> 1 ) ^ -( ut & 1u ) );
				tc_disable_warnings_end
			} else {
				return ut;
			}
		}
	}

	//////////////////
	// Optional
	namespace serialize_adl {
		// optional
		// Pointers are ambiguous, are they (zero-terminated) arrays or optionals?
		// For optional references, we should use tc::optional<T&> now.
		template< typename Sink, typename T > requires tc::optional_like<T const&> && (!std::is_pointer<std::remove_cv_t<T>>::value)
		void serialize_impl(adl_tag_t, Sink sink, T const& ot) MAYTHROW {
			auto const b=tc::make<bool>(ot);
			tc::serialize(sink, b);
			if(b) {
				tc::serialize(sink, *ot);
			}
		}
	}

	namespace make_adl {
		template<typename Reader, tc::optional_instance Optional>
		Optional make_impl(adl_tag_t, std::type_identity<Optional>, read_tag_t, Reader& reader) MAYTHROW {
			if (tc::make<bool>(read_tag, reader)) { // MAYTHROW
				return tc::make<Optional>(std::in_place, read_tag, reader); // MAYTHROW
			} else {
				return std::nullopt;
			}
		}
	}

	//////////////////
	// Variant
	namespace no_adl {
		template<typename Sink>
		struct fn_serialize_element { // MSVC workaround: not a lambda for shorter symbol names
			Sink& m_sink;
			void operator()(auto const& t) const& MAYTHROW {
				tc::serialize(m_sink, t);
			}
		};

		template<typename Sink>
		struct fn_serialize_element_indirect { // MSVC workaround: not a lambda for shorter symbol names
			Sink& m_sink;
			void operator()(auto const& t) const& MAYTHROW {
				tc::serialize(m_sink, *t);
			}
		};
	}

	namespace serialize_adl {
		template< typename Sink, tc::instance<std::variant> Variant >
		void serialize_impl(adl_tag_t, Sink sink, Variant const& var) MAYTHROW {
			tc::serialize(sink, [&]() noexcept {
				if constexpr (requires { typename Sink::versioned; }) {
					return var.index();
				} else {
					return tc::make<unsigned char>(var.index());
				}
			}());
			tc::fn_visit(no_adl::fn_serialize_element<Sink>(sink))(var);
		}
	}

	namespace make_adl {
		template<typename Reader, tc::instance<std::variant> Variant>
		Variant make_impl(adl_tag_t, std::type_identity<Variant>, read_tag_t, Reader& reader) MAYTHROW {
			return tc::invoke_with_constant<std::make_index_sequence<std::variant_size<Variant>::value>>(
				[&]<std::size_t I>(std::integral_constant<std::size_t, I>) MAYTHROW {
					return tc::make<Variant>(std::in_place_index<I>, read_tag, reader);
				},
				[&]() MAYTHROW {
					auto const nIndex = tc::make<std::conditional_t<tc::has_mem_fn_versioned_read<Reader>, std::size_t, unsigned char>>(read_tag, reader);
					if (std::variant_size<Variant>::value <= nIndex) throw tc::file_failure();
					return nIndex;
				}()
			);
		}
	}

	///////////////////////
	// std::pair
	namespace serialize_adl {
		template< typename Sink, typename T, typename U >
		void serialize_impl(adl_tag_t, Sink sink, std::pair<T,U> const& t) MAYTHROW {
			tc::serialize(sink, t.first);
			tc::serialize(sink, t.second);
		}
	}
	namespace make_adl {
		template<typename Reader, typename T, typename U >
		std::pair<T,U> make_impl(adl_tag_t, std::type_identity<std::pair<T,U>>, read_tag_t, Reader& reader) MAYTHROW {
			auto const tplreader=tc::make_tuple(tc::read_tag, std::ref(reader));
			return tc::make<std::pair<T,U>>(tplreader, tplreader);
		}
	}

	///////////////////////
	// tc::tuple
	namespace serialize_adl {
		template< typename Sink, typename... T >
		void serialize_impl(adl_tag_t, Sink sink, tc::tuple<T...> const& t) MAYTHROW {
			tc::for_each(t, no_adl::fn_serialize_element<Sink>(sink));
		}
	}
	namespace make_adl {
		template<typename Reader, typename... T >
		tc::tuple<T...> make_impl(adl_tag_t, std::type_identity<tc::tuple<T...>>, read_tag_t, Reader& reader) MAYTHROW {
			return [&]<std::size_t... I>(std::index_sequence<I...>) MAYTHROW {
				auto const tplreader=tc::make_tuple(tc::read_tag, std::ref(reader));
				return tc::make<tc::tuple<T...>>((static_cast<void>(I), tplreader) ...);
			}(std::make_index_sequence<sizeof...(T)>());
		}
	}

	///////////////////////
	// std::array
	namespace serialize_adl {
		template< typename Sink, typename T, std::size_t N >
		void serialize_impl(adl_tag_t, Sink sink, std::array<T,N> const& t) MAYTHROW {
			tc::for_each(t, [&](T const& elem) MAYTHROW {
				tc::serialize(sink, elem);
			});
		}
	}

	namespace make_adl {
		template<typename Reader, typename T, std::size_t N >
		std::array<T,N> make_impl(adl_tag_t, std::type_identity<std::array<T,N>>, read_tag_t, Reader& reader) MAYTHROW {
			return tc::make<std::array<T,N>>(tc::fill_tag, read_tag, reader);
		}
	}

	///////////////////////
	// tc::dense_map
	namespace serialize_adl {
		template <typename Sink, typename DenseMap> requires tc::instance<DenseMap, tc::dense_map> || DenseMap::template uses_dense_map_serialization<DenseMap>::value
		void serialize_impl(adl_tag_t, Sink sink, DenseMap const& a) MAYTHROW {
			tc::for_each(a, no_adl::fn_serialize_element<Sink>(sink));
		}
	}

	namespace make_adl {
		template <typename Reader, typename DenseMap> requires tc::instance<DenseMap, tc::dense_map> || DenseMap::template uses_dense_map_serialization<DenseMap>::value
		DenseMap make_impl(adl_tag_t, std::type_identity<DenseMap>, read_tag_t, Reader& reader) MAYTHROW {
			return tc::make<DenseMap>(tc::fill_tag, read_tag, reader);
		}
	}

	//////////////////
	// Ranges
	namespace serialize_adl {
		// ranges
		template< typename Sink, typename Rng, bool bVersioned=requires{ typename Sink::versioned; } > requires
			tc::has_range_value<Rng const&> &&
			(!tc::has_constexpr_size<Rng>) &&
			(!tc::optional_like<Rng const&>)
		void serialize_impl(adl_tag_t, Sink sink, Rng const& rng) MAYTHROW {
			// \0-terminated string should be persisted here, but we cannot distinguish it from element_t<char*>.
			static_assert(!std::is_pointer<std::remove_cvref_t<Rng>>::value);
			//static_assert(tc::instance<Rng, std::vector> || tc::instance<Rng, std::basic_string> || tc::instance<Rng, tc::subrange>);
			tc::serialize(sink, tc::size_linear(rng)); // use persistence of size_proxy
			if constexpr(tc::contiguous_range<Rng> && !std::same_as< tc::serialize_normal, decltype(
				serialize_as_blob_internal( serialize_as_blob_detail::adl_tag, tc::constant<bVersioned>(), std::declval<tc::range_value_t<Rng const&> const&>())
			)>) {
				static_assert(std::same_as<std::remove_cvref_t<decltype(*tc::ptr_begin(rng))>, tc::range_value_t<Rng const&>>);
				tc::for_each(tc::range_as_blob(rng), sink);
			} else {
				tc::for_each(rng, [&](tc::range_value_t<Rng const&> const& t) MAYTHROW {
					tc::serialize(sink, t); // MAYTHROW
				});
			}
		}

		// empty_range
		template< typename Sink >
		void serialize_impl(adl_tag_t, Sink sink, tc::empty_range const&) MAYTHROW {
			tc::serialize(sink, tc::size_proxy<unsigned char>(0)); // use persistence of size_proxy
		}

		template<typename Sink, typename T>
		void serialize_impl(adl_tag_t, Sink sink, tc::size_proxy<T> const t) MAYTHROW {
			tc::serialize(sink, tc::implicit_cast<std::uint32_t>(t));
		}
	}

	namespace make_adl {
		template< typename Reader, typename Cont, bool bVersioned = tc::has_mem_fn_versioned_read<Reader>> requires
			tc::instance<Cont, std::basic_string> ||
			tc::instance<Cont, std::vector> ||
			tc::instance_ta<Cont, tc::inplace_vector>
		Cont make_impl(adl_tag_t, std::type_identity<Cont>, read_tag_t, Reader& reader) MAYTHROW {
			auto const n=tc::make<std::uint32_t>(tc::read_tag, reader); // MAYTHROW
			if constexpr (
				tc::has_mem_fn_check_size_limit<Reader> && (
					tc::instance<Cont, std::basic_string> ||
					tc::instance<Cont, std::vector>
				)
			) {
				reader.check_size_limit(n); // THROW(tc::file_failure)
			}
			if constexpr (tc::instance_ta<Cont, tc::inplace_vector>) {
				if (Cont::max_size() < n) {
					throw tc::file_failure();
				}
			}
			if constexpr(std::same_as< tc::serialize_normal,
				decltype(serialize_as_blob_internal( serialize_as_blob_detail::adl_tag, tc::constant<bVersioned>(), std::declval<typename Cont::value_type const&>()))
			>) {
				return tc::make<Cont>(tc::repeat_n(n, tc::tuple<tc::read_tag_t, Reader&>{tc::read_tag, reader}));
			} else {
				auto cont=tc::read_container<Cont>(reader, n); // MAYTHROW
				serialize_as_blob_detail::check_blob_range( tc::constant<bVersioned>(), cont); // MAYTHROW
				return cont;
			}
		}

		template <typename Reader, typename Cont> requires
			tc::instance<Cont, std::set> || tc::instance<Cont, std::unordered_set> ||
			tc::instance<Cont, std::map> || tc::instance<Cont, std::unordered_map> ||
			tc::instance<Cont, boost::multi_index_container>
		[[nodiscard]] Cont make_impl(adl_tag_t, std::type_identity<Cont>, read_tag_t, Reader& reader) MAYTHROW {
			auto const n = tc::make<std::uint32_t>(tc::read_tag, reader); // MAYTHROW
			if constexpr (tc::has_mem_fn_check_size_limit<Reader>) {
				reader.check_size_limit(n); // THROW(tc::file_failure)
			}
			Cont cont;
			if constexpr (tc::has_mem_fn_reserve<Cont>) {
				cont.reserve(n);
			}
			tc::for_each(tc::iota(tc::make<std::uint32_t>(0), n), [&](tc::unused) MAYTHROW {
				if (!tc::cont_try_emplace(cont, tc::read_tag, reader).second) { // MAYTHROW
					if constexpr (!tc::has_mem_fn_versioned_read<Reader>) {
						_ASSERTFALSE;
					}
					throw tc::file_failure();
				}
			});
			return cont;
		}
	}

	///////////////////////
	// std::duration
	namespace serialize_adl {
		template< typename Sink, typename Rep, typename Period >
		void serialize_impl(adl_tag_t, Sink sink, std::chrono::duration<Rep,Period> const& dur) MAYTHROW {
			tc::serialize(sink, dur.count()); // use persistence of integers
		}
	}

	namespace make_adl {
		template< typename Reader, typename Rep, typename Period >
		auto make_impl(adl_tag_t, std::type_identity<std::chrono::duration<Rep,Period>>, read_tag_t, Reader& reader) MAYTHROW {
			return std::chrono::duration<Rep,Period>(tc::make<Rep>(read_tag, reader)); // use persistence of integers
		}
	}

	///////////////////////
	// std::time_point
	namespace serialize_adl {
		template< typename Sink, typename Clock, typename Duration >
		void serialize_impl(adl_tag_t, Sink sink, std::chrono::time_point<Clock,Duration> const& tp) MAYTHROW {
			tc::serialize(sink, tp.time_since_epoch()); // use persistence of Duration
		}
	}

	namespace make_adl {
		template< typename Reader, typename Clock, typename Duration >
		auto make_impl(adl_tag_t, std::type_identity<std::chrono::time_point<Clock,Duration>>, read_tag_t, Reader& reader) MAYTHROW {
			return std::chrono::time_point<Clock,Duration>(tc::make<Duration>(read_tag, reader)); // use persistence of Duration
		}
	}

#ifdef TC_WIN
	///////////////////////
	// HWND
	namespace serialize_adl {
		template<typename Sink>
		void serialize_impl(adl_tag_t, Sink sink, HWND const& hwnd) MAYTHROW {
			static_assert( !requires { typename Sink::versioned; } );
			tc::for_each(tc::as_blob(HandleToULong(hwnd)), sink);
		}
	}

	namespace make_adl {
		template< typename Reader >
		auto make_impl(adl_tag_t, std::type_identity<HWND>, read_tag_t, Reader& reader) MAYTHROW {
			static_assert(!tc::has_mem_fn_versioned_read<Reader>);
			return static_cast<HWND>(ULongToHandle(tc::read<ULONG>(reader)));
		}
	}

	///////////////////////
	// FILETIME
	namespace serialize_adl {
		template<typename Sink>
		void serialize_impl(adl_tag_t, Sink sink, FILETIME const& _) MAYTHROW {
			static_assert( !requires { typename Sink::versioned; } );
			tc::for_each(tc::as_blob(_), sink);
		}
	}

	namespace make_adl {
		template< typename Reader >
		auto make_impl(adl_tag_t, std::type_identity<FILETIME>, read_tag_t, Reader& reader) MAYTHROW {
			static_assert(!tc::has_mem_fn_versioned_read<Reader>);
			return tc::read<FILETIME>(reader);
		}
	}
#endif

	namespace no_adl {
		template<typename... T>
		struct serialized_t {
		private:
			tc::tuple<tc::reference_or_value<T>...> m_tpl;

		public:
			serialized_t(T&&... t) noexcept
				: m_tpl{{ {{tc::aggregate_tag, tc_move_if_owned(t)}}... }}
			{}

			friend auto range_output_t_impl(serialized_t const&) TC_UNEVALUATED -> boost::mp11::mp_list<unsigned char>;

			void operator()(auto sink) const& MAYTHROW {
				tc::for_each(m_tpl, no_adl::fn_serialize_element_indirect<decltype(sink)>(sink));
			}
		};
	}
	
	template<typename... T>
	auto serialized(T&&... t) noexcept {
		return no_adl::serialized_t<T...>(tc_move_if_owned(t)...);
	}

	using version_t=unsigned int;

	namespace no_adl {
		static std::size_t constexpr c_cbyteSkip=16;

		struct counting_sink /*not final*/ {
			unsigned long long& m_n;
			void operator()(tc::unused) const& noexcept {
				++m_n;
			}
			void chunk(auto const& rng) const& MAYTHROW {
				m_n+=tc::size_linear(rng);
			}
			unsigned long long count() const& noexcept {
				return m_n;
			}
		};

		template<typename Sink, version_t c_versionReqToRead, version_t c_versionWriter>
		struct versioned_appender : Sink {
			using versioned=void;

			std::array<unsigned char, c_cbyteSkip> const& m_abyteSkip;

			explicit versioned_appender(Sink sink, std::array<unsigned char, c_cbyteSkip> const& abyteSkip) noexcept
				: Sink(tc_move(sink))
				, m_abyteSkip(abyteSkip)
			{}

			template<version_t versionBegin, typename T>
			void serialize_from(T const& t) /*no &*/ MAYTHROW {
				static_assert(versionBegin<=c_versionWriter);
				if constexpr(c_versionReqToRead<versionBegin) {
					// tell versions between versionReqToRead and versionBegin to skip this
					tc::for_each(m_abyteSkip, *this);
					tc::serialize(*this, versionBegin);
					if constexpr(std::same_as<Sink, counting_sink>) {
						auto const nBefore=tc::base_cast<Sink>(*this).count();
						// order of serialization does not matter, we are just counting bytes
						tc::serialize(versioned_appender<Sink, versionBegin, c_versionWriter>(tc::base_cast<Sink>(*this), m_abyteSkip), t);
						tc::serialize(*this, VERIFYPRED(tc::base_cast<Sink>(*this).count()-nBefore, 0<_));
					} else {
						unsigned long long cbyte=0;
						tc::serialize(versioned_appender<counting_sink, versionBegin, c_versionWriter>(counting_sink{cbyte}, m_abyteSkip), t);
						tc::serialize(*this, VERIFYPRED(cbyte, 0<_));
						tc::serialize(versioned_appender<Sink, versionBegin, c_versionWriter>(tc::base_cast<Sink>(*this), m_abyteSkip), t);
					}
				} else {
					tc::serialize(*this, t);
				}
			}

			template<version_t versionBegin, version_t versionEnd /*exclusive*/, typename T>
			void serialize_from_to(T const& t) /*no &*/ MAYTHROW {
				static_assert(versionEnd<=c_versionWriter);
				if constexpr(c_versionReqToRead<versionEnd) {
					serialize_from<versionBegin>(t);
				} // else noone needs to read this, do not write it
			}

			template<version_t versionEnd /*exclusive*/, typename T>
			void serialize_to(T const& t) /*no &*/ MAYTHROW {
				static_assert(versionEnd<=c_versionWriter);
				if constexpr(c_versionReqToRead<versionEnd) {
					tc::serialize(*this, t);
				} // else noone needs to read this, do not write it
			}

			auto write_stream_pos(std::size_t n) const& MAYTHROW {
				if constexpr(std::same_as<Sink, counting_sink>) {
					struct dummy_stream_pos_writer final {
						void mark() const& noexcept {}
						void mark_null() const& noexcept {}
						void write_marks() const& noexcept {}
					};
					tc::base_cast<counting_sink>(*this).m_n += n * sizeof(tc::stream_pos_offset);
					return dummy_stream_pos_writer{};
				} else {
					return tc::base_cast<Sink>(*this).write_stream_pos(n); // MAYTHROW
				}
			}
		};

		template<version_t c_versionReqToRead, version_t c_versionWriter, typename... T>
		struct versioned_serialized {
		private:
			std::array<unsigned char, c_cbyteSkip> const& m_abyteSkip;
			tc::tuple<tc::reference_or_value<T>...> m_tpl;

		public:
			versioned_serialized(std::array<unsigned char, c_cbyteSkip> const& abyteSkip, T&&... t) noexcept
				: m_abyteSkip(abyteSkip)
				, m_tpl{{ {{tc::aggregate_tag, tc_move_if_owned(t)}}... }}
			{}

			friend auto range_output_t_impl(versioned_serialized const&) TC_UNEVALUATED -> boost::mp11::mp_list<unsigned char>;

			void operator()(auto sink) const& MAYTHROW {
				versioned_appender<decltype(sink), c_versionReqToRead, c_versionWriter> sinkVersioned(sink, m_abyteSkip);
				tc::for_each(m_tpl, no_adl::fn_serialize_element_indirect<decltype(sinkVersioned)>(sinkVersioned));
			}
		};

		template<version_t c_versionReqToRead, version_t c_versionWriter>
		struct versioned_serializer final {
			// in UTF-8 encodings of various languages and of simple decimal numbers encoded as double,
			// 218 was the rarest byte, and the rarest byte following it was 227.
			static auto constexpr c_abyteSkipStart = tc::make_array<unsigned char>(tc::aggregate_tag, 218, 227);

			template<typename... T>
			[[nodiscard]] auto operator()(T&&... t) const& MAYTHROW {
				return versioned_serialized<c_versionReqToRead,c_versionWriter,T...>{m_abyteSkip, tc_move_if_owned(t)...};
			}

			template <typename Cont> requires (!tc::reference_derived_from<Cont, versioned_serializer>)
			explicit versioned_serializer(Cont& cont) MAYTHROW
				: tc_member_init(m_abyteSkip, tc::concat(
					c_abyteSkipStart,
					tc::transform(tc::iota(0, 16 - tc::size(c_abyteSkipStart)), [](tc::unused) noexcept {
						return tc::make<unsigned char>(tc_modified(
							std::uniform_int_distribution<int/*standard does not allow unsigned char here*/>(0, 254)(tc::as_lvalue(std::random_device())),
							// Avoid the first byte of the skip sequence in the rest of the sequence so after a partial match we do not need to recheck the matched prefix again.
							if (tc::front(c_abyteSkipStart) <= _) ++_
						));
					})
				))
			{
				tc::append(cont, (*this)(c_versionReqToRead, c_versionWriter)); // MAYTHROW
				if constexpr (c_versionReqToRead < c_versionWriter) {
					tc::append(cont, (*this)(m_abyteSkip)); // MAYTHROW
				}
			}

		private:
			std::array<unsigned char, c_cbyteSkip> const m_abyteSkip;
		};
	}
	using no_adl::versioned_serializer;

	namespace no_adl {
		template<typename Sink>
		struct single_version_appender : Sink {
			using versioned=void;

			explicit single_version_appender(Sink sink, version_t versionWriter) noexcept
				: Sink(tc_move(sink))
				, m_versionWriter(versionWriter)
			{}

			template<version_t versionBegin, typename T>
			void serialize_from(T const& t) /*no &*/ MAYTHROW {
				if(versionBegin<=m_versionWriter) {
					tc::serialize(*this, t);
				} // else the reader won't expect that we have written this
			}

			template<version_t versionBegin, version_t versionEnd /*exclusive*/, typename T>
			void serialize_from_to(T const& t) /*no &*/ MAYTHROW {
				if(m_versionWriter<versionEnd) {
					serialize_from<versionBegin>(t);
				} // else noone needs to read this, do not write it
			}

			template<version_t versionEnd /*exclusive*/, typename T>
			void serialize_to(T const& t) /*no &*/ MAYTHROW {
				if(m_versionWriter<versionEnd) {
					tc::serialize(*this, t);
				} // else noone needs to read this, do not write it
			}

		private:
			version_t m_versionWriter;
		};

		template<typename... T>
		struct single_version_serialized {
		private:
			version_t m_versionWriter;
			tc::tuple<tc::reference_or_value<T>...> m_tpl;

		public:
			single_version_serialized(version_t versionWriter, T&&... t) noexcept
				: m_versionWriter(versionWriter)
				, m_tpl{{ {{tc::aggregate_tag, tc_move_if_owned(t)}}... }}
			{}

			friend auto range_output_t_impl(single_version_serialized const&) TC_UNEVALUATED -> boost::mp11::mp_list<unsigned char>;

			void operator()(auto sink) const& MAYTHROW {
				single_version_appender<decltype(sink)> sinkVersioned(sink, m_versionWriter);
				tc::for_each(m_tpl, no_adl::fn_serialize_element_indirect<decltype(sinkVersioned)>(sinkVersioned));
			}
		};

		struct single_version_serializer final {
			template<typename... T>
			[[nodiscard]] auto operator()(T&&... t) const& MAYTHROW {
				return single_version_serialized<T...>{m_versionWriter, tc_move_if_owned(t)...};
			}

			template<typename Cont>
			single_version_serializer(version_t versionWriter, Cont& cont) MAYTHROW
				: m_versionWriter(versionWriter)
			{
				tc::append(cont, (*this)(/*versionReqToRead*/m_versionWriter, m_versionWriter)); // MAYTHROW
			}

		private:
			version_t m_versionWriter;
		};
	}
	using no_adl::single_version_serializer;

	namespace no_adl {
		template<typename ReadFile, version_t c_versionReader, version_t c_versionFirstSupported>
		struct versioned_reader_base /*not final*/ {

			template<typename ReadFile2, version_t c_versionCurrent2, version_t c_versionFirstSupported2> friend struct versioned_reader_base;

			explicit versioned_reader_base(ReadFile& file) THROW(tc::file_failure)
				: m_file(file)
				, m_versionReqToRead([&]() THROW(tc::file_failure) {
					auto const versionReqToRead=tc::make<version_t>(read_tag, *this);
					if(c_versionReader<versionReqToRead) {
						throw tc::file_failure();
					}
					return versionReqToRead;
				}())
				, m_versionWriter([&]() THROW(tc::file_failure) {
					auto const versionWriter=tc::make<version_t>(read_tag, *this);
					if(versionWriter<m_versionReqToRead || versionWriter<c_versionFirstSupported) {
						throw tc::file_failure();
					}
					return versionWriter;
				}())
				, m_oabyteSkip([&]() THROW(tc::file_failure) -> decltype(m_oabyteSkip) {
					if (m_versionReqToRead < m_versionWriter) {
						tc_return_cast(std::in_place, read_tag, *this); // THROW(tc::file_failure)
					} else {
						return std::nullopt;
					}
				}())
			{}

			template<typename ReadFile2, version_t c_versionReader2, version_t c_versionFirstSupported2>
			explicit versioned_reader_base(ReadFile& file, versioned_reader_base<ReadFile2, c_versionReader2, c_versionFirstSupported2> const& readerParent) noexcept
				: m_file(file)
				, m_versionReqToRead(readerParent.m_versionReqToRead)
				, m_versionWriter(readerParent.m_versionWriter)
				, m_oabyteSkip(readerParent.m_oabyteSkip)
			{}

			auto try_read(void* pv, std::size_t const cbyte) & MAYTHROW {
				return this->m_file.try_read(pv, cbyte);
			}

			// We pretend to be versioned for tc::read_tag by implementing versioned_read because the header is saved in compact format.
			void versioned_read(void* pv, std::size_t const cbyte) & MAYTHROW {
				tc::read(m_file, pv, cbyte); // MAYTHROW
			}

			template<typename T>
			T versioned_read() & MAYTHROW {
				return tc::read<T>(m_file); // MAYTHROW
			}

		protected:
			ReadFile& m_file;

			// The header information itself must of course be unversioned.
			version_t m_versionReqToRead;
			version_t m_versionWriter;
			tc::optional<std::array<unsigned char, c_cbyteSkip>> m_oabyteSkip;
		};

		template<typename ReadFile, version_t c_versionReader, version_t c_versionFirstSupported=tc::all_values_interval<version_t>[tc::lo]>
		struct versioned_reader : versioned_reader_base<ReadFile, c_versionReader, c_versionFirstSupported> {
			friend struct stream_pos;
		private:
			using base_ = versioned_reader_base<ReadFile, c_versionReader, c_versionFirstSupported>;
		public:
			using base_::base_;

		private:
			unsigned int m_iBufferBegin=0;
			unsigned int m_iBufferEnd=0;
			unsigned char m_byteBufferLast;

			template<typename T, version_t versionBegin, version_t versionEnd /*inclusive*/>
			std::optional<T> read_from_to_internal() & MAYTHROW {
				static_assert(versionBegin<=versionEnd);
				if (versionBegin<=this->m_versionWriter && this->m_versionReqToRead<=versionEnd) {
					tc_scoped_assign_max(this->m_versionReqToRead, versionBegin);
					if(this->m_versionWriter<=versionEnd) {
						return tc::make<std::optional<T>>(std::in_place, tc::read_tag, *this);
					}
					// this was written only for compatibility, skip it
					tc::discard(tc::make<T>(tc::read_tag, *this));
				} // else nothing was written
				return std::nullopt;
			}

		public:
			std::streamoff tell() const& MAYTHROW {
				return this->m_file.tell() - (m_iBufferEnd-m_iBufferBegin); // MAYTHROW
			}

			void seek(std::streamoff cb, std::ios_base::seekdir dir = std::ios_base::beg) & MAYTHROW {
				if (std::ios_base::cur==dir) {
					cb-=m_iBufferEnd-m_iBufferBegin;
				}
				m_iBufferBegin=0;
				m_iBufferEnd=0;
				this->m_file.seek(cb, dir); // MAYTHROW
			}

			auto try_read(void* pv, std::size_t const cbyteTotal) & MAYTHROW {
				unsigned char* const pbyteTarget=tc::void_cast<unsigned char>(pv);

				if(m_iBufferBegin<m_iBufferEnd) {
					// A non-empty buffer agrees with m_oabyteSkip except for its last element.
					auto cbyteReadFromBuffer=tc::min(cbyteTotal, m_iBufferEnd-m_iBufferBegin-1);
					std::memcpy(pbyteTarget, &(*this->m_oabyteSkip)[m_iBufferBegin], cbyteReadFromBuffer);
					if(cbyteReadFromBuffer<cbyteTotal) {
						pbyteTarget[cbyteReadFromBuffer]=m_byteBufferLast;
						++cbyteReadFromBuffer;
					}
					m_iBufferBegin+=cbyteReadFromBuffer;
					return cbyteReadFromBuffer+this->m_file.try_read(pbyteTarget+cbyteReadFromBuffer, cbyteTotal-cbyteReadFromBuffer);
				} else {
					return this->m_file.try_read(pbyteTarget, cbyteTotal);
				}
			}

			void versioned_read(void* pv, std::size_t const cbyteTotal) & MAYTHROW {
				unsigned char* const pbyteTarget=tc::void_cast<unsigned char>(pv);

				decltype(m_iBufferEnd) cbyteReadFromBuffer=0;
				if (this->m_oabyteSkip) {
					tc_auto_cref(abyteSkip, *this->m_oabyteSkip);
					bool bMaybeSkip;
					if(m_iBufferBegin<m_iBufferEnd) {
						// Skip sequence can only start at end of buffer because we stop loading the buffer as soon as we encounter a mismatch, which m_abyteSkip[0] always is.
						bMaybeSkip=m_iBufferBegin+1==m_iBufferEnd && m_byteBufferLast==abyteSkip[0];
						tc::assign(cbyteReadFromBuffer, tc::min(cbyteTotal, m_iBufferEnd-m_iBufferBegin-1));
						std::memcpy(pbyteTarget, &abyteSkip[m_iBufferBegin], cbyteReadFromBuffer);
						if(cbyteReadFromBuffer<cbyteTotal) {
							pbyteTarget[cbyteReadFromBuffer]=m_byteBufferLast;
							++cbyteReadFromBuffer;
						}
						m_iBufferBegin+=cbyteReadFromBuffer;
					} else {
						bMaybeSkip=true;
					}

					if(bMaybeSkip) {
						for(;;) {
							// if possibility of match, read up to c_cbyteSkip bytes into target
							auto const cbyteReadFromFileAndBuffer=tc::min(cbyteTotal, c_cbyteSkip);
							tc::read(this->m_file, pbyteTarget+cbyteReadFromBuffer, cbyteReadFromFileAndBuffer-cbyteReadFromBuffer); // MAYTHROW
							auto cbyteChecked=cbyteReadFromBuffer;
							for(;;) {
								if(c_cbyteSkip==cbyteChecked) {
									goto skip;
								}
								if(cbyteTotal==cbyteChecked) {
									// we are done reading but need to continue filling the buffer and check for skipping
									m_iBufferBegin=cbyteChecked;
									m_iBufferEnd=cbyteChecked;
									for(;;) {
										if(c_cbyteSkip==m_iBufferEnd) {
											m_iBufferBegin=0;
											m_iBufferEnd=0;
											goto skip;
										}
										if(0==this->m_file.try_read(&m_byteBufferLast, 1)) break;
										++m_iBufferEnd;
										if(m_byteBufferLast!=abyteSkip[m_iBufferEnd-1]) break;
									}
									break;
								}
								if(pbyteTarget[cbyteChecked]!=abyteSkip[cbyteChecked]) {
									tc::read(this->m_file, pbyteTarget+cbyteReadFromFileAndBuffer, cbyteTotal-cbyteReadFromFileAndBuffer); // MAYTHROW
									break;
								}
								++cbyteChecked;
							}
							return;

						skip:
							auto const versionReqToRead=tc::make<version_t>(read_tag, tc::base_cast<base_>(*this)); // MAYTHROW
							auto cbyteSkip=tc::make<unsigned long long>(read_tag, tc::base_cast<base_>(*this)); // MAYTHROW
							if(c_versionReader<versionReqToRead) {
								unsigned char abyte[8192];
								while(sizeof(abyte)<cbyteSkip) {
									tc::read(this->m_file, abyte, sizeof(abyte)); // MAYTHROW
									cbyteSkip-=sizeof(abyte);
								}
								tc::read(this->m_file, abyte, tc::make<std::size_t>(cbyteSkip)); // MAYTHROW
							}
							_ASSERTEQUAL(m_iBufferBegin, m_iBufferEnd); // nothing to read from buffer and must check for skip sequence
							cbyteReadFromBuffer=0;
						}
					}
				}
				tc::read(this->m_file, pbyteTarget+cbyteReadFromBuffer, cbyteTotal-cbyteReadFromBuffer); // MAYTHROW
			}

			void versioned_skip() & MAYTHROW {
				versioned_read(nullptr, 0); // MAYTHROW
			}

			template<typename T>
			T versioned_read() & MAYTHROW {
				static_assert(std::is_trivially_copyable<T>::value);
				T t;
				versioned_read(std::addressof(t), sizeof(T)); // MAYTHROW
				return t;
			}

			template<typename T, version_t versionBegin, version_t versionEnd /*exclusive*/>
			std::optional<T> read_from_to() /*no &*/ MAYTHROW {
				static_assert(versionEnd<=c_versionReader, "use read_from(...)");
				return read_from_to_internal<T, versionBegin, versionEnd-1>();
			};

			template<typename T, version_t versionBegin>
			std::optional<T> read_from() /*no &*/ MAYTHROW {
				return read_from_to_internal<T, versionBegin, tc::all_values_interval<version_t>[tc::hi]>();
			};

			template<typename T, version_t versionEnd /*exclusive*/>
			std::optional<T> read_to() /*no &*/ MAYTHROW {
				static_assert(versionEnd<=c_versionReader, "use tc::make<...>(tc::read_tag, ...)");
				return read_from_to_internal<T, tc::all_values_interval<version_t>[tc::lo], versionEnd-1>();
			};

			version_t writer_version() const& noexcept {
				return this->m_versionWriter;
			}
		};
		
		template<typename ReadFile, version_t c_versionReader, version_t c_versionFirstSupported=tc::all_values_interval<version_t>[tc::lo]>
		struct size_constrained_versioned_reader final : versioned_reader<ReadFile, c_versionReader, c_versionFirstSupported> {
			size_constrained_versioned_reader(ReadFile& file, std::uint32_t nSizeLimit) THROW(tc::file_failure)
				: versioned_reader<ReadFile, c_versionReader, c_versionFirstSupported>(file)
				, m_nSizeLimit(nSizeLimit)
			{}
			void check_size_limit(std::uint32_t n) & THROW(tc::file_failure) {
				if(m_nSizeLimit < n ) throw tc::file_failure();
				m_nSizeLimit-=n;
			}
		private:
			std::uint32_t m_nSizeLimit;
		};
	}
	using no_adl::versioned_reader;
	using no_adl::size_constrained_versioned_reader;

	namespace no_adl {
		struct stream_pos final {
			stream_pos() noexcept : m_pos(0) {}

			template<typename Reader, version_t c_versionCurrent>
			stream_pos(tc::read_tag_t, tc::versioned_reader<Reader, c_versionCurrent>& reader) MAYTHROW
				: m_pos([&]() MAYTHROW {
					auto const posoffset = reader.template versioned_read<stream_pos_offset>(); // MAYTHROW
					if (tc::all_values_interval<tc::stream_pos_offset>[tc::hi] == posoffset) {
						return tc::make<decltype(m_pos)>(0);
					} else {
						return tc::make<decltype(m_pos)>(reader.tell() + posoffset);
					}
				}())
			{}

			template<typename Reader, version_t c_versionCurrent>
			void operator()(tc::versioned_reader<Reader, c_versionCurrent>& reader) const& MAYTHROW {
				_ASSERT(*this);
				return reader.seek(tc::make<decltype(reader.tell())>(m_pos));
			}

			explicit operator bool() const& noexcept {
				return 0!=m_pos;
			};

		private:
			TC_PRIVATE_MEMBER_PUBLIC_ACCESSOR_INVARIANT(std::streamoff, _ASSERT(*this), m_pos);
		};
	}
	using no_adl::stream_pos;

	namespace no_adl {
		template<typename Func>
		struct as_serializable final {
			Func m_func;

			as_serializable(Func func) noexcept
				: m_func(tc_move(func))
			{}

			friend void serialize_impl(auto sink, as_serializable<Func> const& t) MAYTHROW {
				tc_invoke(t.m_func, sink); // MAYTHROW
			}
		};
	}
	using no_adl::as_serializable;
}
