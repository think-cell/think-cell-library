// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once
#include "array.h" // tc::single
#include "container/container.h" // tc::vector

namespace tc {
	// create a generator range that gives the same values as the rng it takes (for testing)
	template<typename Output, typename Rng> 
	constexpr auto make_generator_range(Rng&& rng) noexcept {
		return tc::generator_range_output<Output>([rng=tc::make_reference_or_value(tc_move_if_owned(rng))](auto&& sink) noexcept {
			return tc::for_each(*rng, tc_move_if_owned(sink));
		});
	}

	template<typename Rng> 
	constexpr auto make_generator_range(Rng&& rng) noexcept {
		return tc::make_generator_range<tc::mp_transform<std::add_rvalue_reference_t, tc::range_output_t<decltype(*tc::as_const(tc::as_lvalue(tc::make_reference_or_value(tc_move_if_owned(rng)))))>>>(tc_move_if_owned(rng));
	}
	
	//--------------------------------------------------------------------------------------------------------------------------
	// chunk_range
	// convert range to range of chunks

	namespace no_adl {
		template<typename RngChunk, typename Sink>
		struct chunk_range_sink {
			Sink& m_sink;

			constexpr auto chunk(RngChunk rng) const& return_decltype_MAYTHROW(m_sink(static_cast<RngChunk&&>(rng)))

			template<typename T>
			constexpr auto operator()(T&& t) const& return_decltype_MAYTHROW(chunk(tc::single(tc_move_if_owned(t))))
		};

		template<typename RngChunk, typename Rng>
		struct chunk_range_adaptor {
			tc::reference_or_value<Rng> m_baserng;
			friend auto range_output_t_impl(chunk_range_adaptor const&) TC_UNEVALUATED -> boost::mp11::mp_list<RngChunk>;

			template<typename Sink>
			constexpr auto operator()(Sink sink) const& noexcept {
				return tc::for_each(*m_baserng, chunk_range_sink<RngChunk, Sink&>{sink});
			}
		};
	}

	template<typename RngChunk, typename Rng>
	constexpr no_adl::chunk_range_adaptor<RngChunk, Rng> chunk_range(Rng&& rng) noexcept {
		return {tc::make_reference_or_value(tc_move_if_owned(rng))};
	}

	template<tc::actual_char T, std::size_t N>
// https://developercommunity.visualstudio.com/t/MSVC-miscalculates-consteval-basic_strin/11160368
#if defined(TC_PRIVATE) || !defined(TC_MSVC_WORKAROUND)
	consteval
#else
	constexpr
#endif
	auto as_char_array(T (&at)[N]) noexcept {
		return tc::end_prev<tc::return_take>(tc::as_array(at));
	}
}

//-----------------------------------------------------------------------------------------------------------------------------
// Unit test macros and output

#ifdef TC_PRIVATE

#include "Library/ErrorReporting/UnitTest.h"

#define TC_TEST_RANGE_EQUAL(IS, EXPECTED) _ASSERT(tc::equal(IS, EXPECTED))
#define TC_TEST_OUTPUT(...)

#else

#include <ostream>
#include <sstream>
#include <iostream>

#define TC_UNIT_TEST_DEFINE(testname) \
	void testname##UnitTest() noexcept; \
	struct C##testname##UnitTest { \
		C##testname##UnitTest() MAYTHROW { \
			std::cerr << "Running Unit test '" << #testname << "' ..." << std::endl; \
			testname##UnitTest(); \
		} \
	}; \
	C##testname##UnitTest g_unittest##testname; \
	void testname##UnitTest() noexcept


namespace tc {
	//-------------------------------------------------------------------------------------------------------------------------
	// print_range - debug helper
	namespace detail {
		template<typename OStream>
		struct print_elem final {
			print_elem(OStream& os_, std::size_t max_elems) noexcept : os(os_), elems(max_elems) {} 

			template<typename Elem>
			break_or_continue operator()(Elem&& e) noexcept {
				if constexpr (requires (OStream& os, Elem& e) { os << e; }) {
					os << e;
				} else {
					os << "???";
				}
				os << ", ";
				--elems;
				if (0 < elems) {
					return continue_;
				} else {
					return break_;
				}
			}
			
			private:
				OStream& os;
				std::size_t elems;
		};
	}

	template<typename Rng>
	auto dbg_print_rng(Rng&& rng, std::size_t const max_elems = 50) noexcept {
		std::stringstream os;
		os << "[";
		for_each(rng, std::ref(tc::as_lvalue(detail::print_elem<std::stringstream>(os, max_elems))) );
		os << "]";
		return os.str();
	}
}

#define TC_TEST_RANGE_EQUAL(IS, EXPECTED) { \
	if (!tc::equal(IS, EXPECTED)) { \
		std::cerr << "Fail: Ranges differ:\n" \
		"Is      : " << tc::dbg_print_rng(IS) << "\n" \
		"Expected: " << tc::dbg_print_rng(EXPECTED) << std::endl; \
		_ASSERT(tc::equal(IS, EXPECTED)); \
	} \
}
#define TC_TEST_OUTPUT(...) std::cerr __VA_ARGS__

#endif

#define TC_TEST_RANGE_LENGTH(RNG, LENGTH) _ASSERTEQUAL(tc::size(RNG), LENGTH)
#define TC_TEST_RANGE_NOT_EQUAL(IS, EXPECTED) _ASSERT(!tc::equal(IS, EXPECTED))


#define TC_STATIC_UNIT_TEST_DEFINE(testname) \
	constexpr void testname ## ActualTest() noexcept; \
	namespace { \
		void testname ## Caller(auto) noexcept; \
		void testname ## CallerInstantiator() noexcept { \
			testname ## Caller(0); /* Instantiation deferred until end of translation unit because testname ## Caller is not defined yet. */ \
		} \
		void testname ## Caller(auto n) noexcept { \
			static_assert((sizeof(n), testname ## ActualTest(), true)); \
		} \
	} \
	\
	/* Perform runtime test as well to detect issues is_constant_evaluated() and compiler bugs. */ \
	TC_UNIT_TEST_DEFINE(testname) { \
		testname ## ActualTest(); \
	} \
	\
	constexpr void testname ## ActualTest() noexcept
