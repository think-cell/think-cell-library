// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "../unittest.h"

#include "../array.h"
#include "../container/container.h" // tc::vector
#include "../algorithm/append.h"
#include "../algorithm/best_element.h"
#include "../algorithm/algorithm.h"

#include "adjacent_adaptor.h"
#include "cartesian_product_adaptor.h"
#include "concat_adaptor.h"
#include "filter_adaptor.h"
#include "join_adaptor.h"
#include "sparse_adaptor.h"
#include "partial_sum.h"

namespace {

//---- Basic ------------------------------------------------------------------------------------------------------------------
TC_STATIC_UNIT_TEST_DEFINE( basic ) {
	tc_auto_cref(v, tc::make<tc::vector>(tc::iota(1, 21)));

	auto evenvr = tc::filter(v, [](int const v) noexcept { return v%2==0;});

	tc_auto_cref(vexp, tc::make<tc::vector>(tc::make_array(tc::aggregate_tag, 2, 4, 6, 8, 10, 12, 14, 16, 18, 20)));
	TC_TEST_RANGE_EQUAL(vexp, evenvr);
}

	template<typename Func>
	struct WrapVoidFunc final {
		static_assert(
			std::is_reference<Func>::value,
			"type must be a reference type"
		);

		WrapVoidFunc(Func func, tc::break_or_continue& boc) noexcept :
			m_func(tc_move(func)), m_boc(boc)
		{}

		template<typename Arg>
		void operator()(Arg&& arg) & noexcept {
			if (tc::continue_ == m_boc) {
				if constexpr( std::same_as<decltype(std::declval<std::remove_reference_t<Func> >()(std::declval<Arg>())), tc::break_or_continue> ) {
					m_boc = m_func(tc_move_if_owned(arg));
				} else {
					m_func(tc_move_if_owned(arg));
				}
			}
		}

		private:
			Func m_func;
			tc::break_or_continue& m_boc;
	};

	template<typename Rng>
	struct void_range_struct final : std::remove_reference_t<Rng> {

		using base_ = std::remove_reference_t<Rng>;

		template< typename Func>
		tc::break_or_continue operator()(Func&& func) & noexcept {
			if constexpr( std::same_as<decltype(std::declval<base_>()(std::declval<Func>())), tc::break_or_continue> ) {
				return base_::operator()(tc_move_if_owned(func));
			} else {
				tc::break_or_continue boc = tc::continue_;
				base_::operator()(WrapVoidFunc<Func&&>(tc_move_if_owned(func), boc));
				return boc;
			}
		}

		template< typename Func>
		tc::break_or_continue operator()(Func&& func) const& noexcept {
			if constexpr( std::same_as<decltype(std::declval<base_>()(std::declval<Func>())), tc::break_or_continue> ) {
				return base_::operator()(tc_move_if_owned(func));
			} else {
				tc::break_or_continue boc = tc::continue_;
				base_::operator()(WrapVoidFunc<Func&&>(tc_move_if_owned(func), boc));
				return boc;
			}
		}
	};

	template<typename Rng>
	auto void_range(Rng&& rng) return_decltype_allow_xvalue_MAYTHROW(
		tc::derived_cast<void_range_struct<Rng&&>>(tc_move_if_owned(rng))
	)


//---- Generator Range --------------------------------------------------------------------------------------------------------
namespace {
	struct generator_range {
		template< typename Func >
		void operator()(Func func) const& noexcept {
			for(int i=0;i<50;++i) {
				func(i);
			}
		}
	};
}

TC_UNIT_TEST_DEFINE( generator_range ) {
	tc_auto_cref(vexp, tc::make<tc::vector>(tc::make_array(tc::aggregate_tag, 0, 2, 4, 6, 8, 10, 12, 14, 16, 18, 20, 22, 24, 26, 28, 30, 32, 34, 36, 38, 40, 42, 44, 46, 48)));

	TC_TEST_RANGE_EQUAL(vexp, tc::filter( void_range(generator_range()), [](int const i) noexcept { return i%2==0; } ));
	TC_TEST_RANGE_EQUAL(tc::filter( void_range(generator_range()), [](int const i) noexcept { return i%2==0; } ), vexp);
}

//---- Generator Range (with break) -------------------------------------------------------------------------------------------
namespace {
	struct generator_range_break final {
		template< typename Func >
		tc::break_or_continue operator()(Func func) noexcept {
			for(int i=0;i<5000;++i) {
				if (func(i)==tc::break_) { return tc::break_; }
			}
			return tc::continue_;
		}
	};
}

//---- N3752 filters examples  ------------------------------------------------------------------------------------------------
TC_STATIC_UNIT_TEST_DEFINE( N3752 ) {
	tc_auto_cref(v, tc::make<tc::vector>(tc::iota(1, 21)));

	auto r =  tc::filter( tc::filter( tc::filter(
								v,
								[](int const i) noexcept { return i%2!=0; } ),
								[](int const i) noexcept { return i%3!=0; } ),
								[](int const i) noexcept { return i%5!=0; } );

	tc_auto_cref(vexp, tc::make<tc::vector>(tc::make_array(tc::aggregate_tag, 1, 7, 11, 13, 17, 19)));
	TC_TEST_RANGE_EQUAL(vexp, r);

	auto ir = tc::slice(std::begin(r), std::end(r));    // you shouldn't do this in real code! 
	TC_TEST_RANGE_EQUAL(vexp, ir);
}

TC_STATIC_UNIT_TEST_DEFINE( zero_termination ) {
	// only char is treated as zero-terminated character array.
	// signed/unsigned char is treated as a regular array
	{
		char const ach[]={ 0x20, 0 };
		_ASSERTEQUAL( tc::size(ach), 1 );
		char const* pch=ach;
		_ASSERTEQUAL( tc::size_linear(pch), 1 );
	}
	{
		signed char const ach[]={ 0x20, 0 };
		_ASSERTEQUAL( tc::size(ach), 2 );
		// signed char const* pch=ach;
		// _ASSERTEQUAL( tc::size(pch), 2 ); // correctly refuses to compile
	}
	{
		unsigned char const ach[]={ 0x20, 0 };
		_ASSERTEQUAL( tc::size(ach), 2 );
		// unsigned char const* pch=ach;
		// _ASSERTEQUAL( tc::size(pch), 2 ); // correctly refuses to compile
	}
}

TC_STATIC_UNIT_TEST_DEFINE( ensure_index_range_on_chars ) {
	static_assert( tc::range_with_iterators<char*> );
	static_assert( tc::range_with_iterators<char const*> );
	static_assert( tc::range_with_iterators<char* &> );
	static_assert( tc::range_with_iterators<char* const&> );

	struct check_5_chars final {
		constexpr void operator()( char ) noexcept {
			++m_cch;
		}
		constexpr ~check_5_chars() {
			_ASSERTEQUAL(m_cch,5u);
		}
	private:
		std::size_t m_cch = 0;
	};

	{
		char ach[] = "Hello";
		char * str=ach;
		{
			check_5_chars chk;
			tc::for_each(str, std::ref(chk));
		}
		{
			check_5_chars chk;
			tc::for_each(tc::as_const(str), std::ref(chk));
		}
		{
			check_5_chars chk;
			tc::for_each(tc_move(str), std::ref(chk));
		}
	}
	{
		char str[]="Hello";
		{
			check_5_chars chk;
			tc::for_each(str, std::ref(chk));
		}
		{
			check_5_chars chk;
			tc::for_each(tc::as_const(str), std::ref(chk));
		}
	}
	{
		char const* str="Hello";
		{
			check_5_chars chk;
			tc::for_each(str, std::ref(chk));
		}
		{
			check_5_chars chk;
			tc::for_each(tc::as_const(str), std::ref(chk));
		}
		{
			check_5_chars chk;
			tc::for_each(tc_move(str), std::ref(chk));
		}
	}
	{
		char const str[]="Hello";
		{
			check_5_chars chk;
			tc::for_each(str, std::ref(chk));
		}
		{
			check_5_chars chk;
			tc::for_each(tc::as_const(str), std::ref(chk));
		}
	}
}

TC_STATIC_UNIT_TEST_DEFINE( construct_array_from_range ) {
	auto rng=tc::iota(0, 10);
	auto an=tc::make<std::array<int, 10>>(rng);
	auto anCopy=an;
	tc::array<int&, 10> anRef(an);
	tc::for_each(rng, [&](int const n) noexcept {
		_ASSERTEQUAL(tc::at(an, n), n);
		_ASSERTEQUAL(tc::at(anCopy, n), n);
		_ASSERTEQUAL(tc::at(anRef, n), n);
	});
}

struct GeneratorInt {
	friend auto range_output_t_impl(GeneratorInt const&) TC_UNEVALUATED -> boost::mp11::mp_list<int>;
	template<typename Func>
	constexpr tc::break_or_continue operator()(Func func) const& noexcept {
		tc_return_if_break(tc::yield(func, 1))
		tc_return_if_break(tc::yield(func, 6))
		tc_return_if_break(tc::yield(func, 3))
		tc_return_if_break(tc::yield(func, 4))
		return tc::continue_;
	}
};

struct GeneratorLong {
	friend auto range_output_t_impl(GeneratorLong const&) TC_UNEVALUATED -> boost::mp11::mp_list<long>;
	template<typename Func>
	constexpr tc::break_or_continue operator()(Func func) const& noexcept {
		tc_return_if_break(tc::yield(func, 1l))
		tc_return_if_break(tc::yield(func, 6l))
		tc_return_if_break(tc::yield(func, 3l))
		tc_return_if_break(tc::yield(func, 4l))
		return tc::continue_;
	}

};

struct GeneratorGeneratorInt {
	friend auto range_output_t_impl(GeneratorGeneratorInt const&) TC_UNEVALUATED -> boost::mp11::mp_list<GeneratorInt>;
	template<typename Func>
	constexpr tc::break_or_continue operator()(Func func) const& noexcept {
		tc_return_if_break(tc::yield(func, GeneratorInt()))
		tc_return_if_break(tc::yield(func, GeneratorInt()))
		return tc::continue_;
	}
};

struct GeneratorMutableInt {
	int m_an[3] = {1,2,3};

	friend auto range_output_t_impl(GeneratorMutableInt&) TC_UNEVALUATED -> boost::mp11::mp_list<int&>;

	template<typename Func>
	constexpr tc::break_or_continue operator()(Func func) & noexcept {
		tc_return_if_break(tc::yield(func, m_an[0]))
		tc_return_if_break(tc::yield(func, m_an[1]))
		tc_return_if_break(tc::yield(func, m_an[2]))
		return tc::continue_;
	}
};

} // end anonymous namespace

namespace {

struct dummy_pred {
	bool operator()(tc::unused) const& noexcept { return false; }
};

static_assert(
	!tc::has_range_value<decltype(
			tc::filter(
				std::declval<GeneratorMutableInt>(),
				dummy_pred()
			)
	)>
);

static_assert(
	!tc::has_range_value<std::add_const_t<decltype(
		tc::filter(
			std::declval<GeneratorMutableInt>(),
			dummy_pred()
		)
	)>>
);

static_assert(
	std::same_as<
		tc::range_value_t<
			decltype(
				tc::filter(
					std::declval<GeneratorMutableInt&>(),
					dummy_pred()
				)
			)
		>,
		int
	>
);

static_assert(
	std::same_as<
		tc::range_value_t<
			std::add_const_t<decltype(
				tc::filter(
					std::declval<GeneratorMutableInt&>(),
					dummy_pred()
				)
			)>
		>,
		int
	>
);

static_assert(
	!tc::has_range_value<
		decltype(
			tc::filter(
				std::declval<GeneratorMutableInt const&>(),
				dummy_pred()
			)
		)
	>
);

static_assert(
	!tc::has_range_value<
		std::add_const_t<decltype(
			tc::filter(
				std::declval<GeneratorMutableInt const&>(),
				dummy_pred()
			)
		)>
	>
);

static_assert(
	std::same_as<
		tc::range_value_t<
			std::add_const_t<decltype(
				tc::concat(
					std::declval<GeneratorMutableInt&>(),
					std::declval<GeneratorMutableInt&>()
				)
			)>
		>,
		int
	>
);

static_assert(
	std::same_as<
		tc::range_value_t<
			decltype(
				tc::concat(
					std::declval<GeneratorInt&>(),
					std::declval<GeneratorMutableInt&>()
				)
			)
		>,
		int
	>
);

TC_STATIC_UNIT_TEST_DEFINE(filter_with_generator_range) {
	_ASSERTEQUAL(
		tc::max_element<tc::return_value>(
			GeneratorInt()
		),
		6
	);
	
	_ASSERTEQUAL(
		tc::max_element<tc::return_value>(
			tc::filter(
				GeneratorInt(),
				[](int const n) noexcept {return 1==n%2;}
			)
		),
		3
	);

	tc::for_each(
		GeneratorInt(),
		[](int&& n) noexcept {
			n += 1;
		}
	);

	_ASSERTEQUAL(
		tc::max_element<tc::return_value>(
			tc::transform(
				GeneratorInt(),
				[](int const n) noexcept {return -n;}
			)
		),
		-1
	);

	auto const tr1 = tc::transform(
		GeneratorInt(),
		[](int const n) noexcept {return -n;}
	);

	static_assert(
		std::same_as<
			tc::range_value_t<decltype(tr1)>,
			int
		>
	);

	auto const filtered = tc::filter(
		GeneratorInt(),
		[](int const n) noexcept {return n>0;}
	);
	static_assert(
		std::same_as<
			tc::range_value_t<decltype(filtered)>,
			int
		>
	);


	auto vecn = tc::make<tc::vector>(GeneratorInt());

	{
		auto vecn2 = tc::make<tc::vector>(tc::join(GeneratorGeneratorInt()));
		_ASSERTEQUAL(
			tc::size(vecn2),
			8
		);
	}

	auto vecgenint = tc::make<tc::vector>(GeneratorGeneratorInt());
	{
		auto vecn2 = tc::make<tc::vector>(tc::join(vecgenint));
		_ASSERTEQUAL(
			tc::size(vecn2),
			8
		);
	}

	static_assert(
		std::same_as<
			tc::range_value_t<
				decltype(tc::join(vecgenint))
			>,
			int
		>
	);
	auto vecnx = tc::make<tc::vector>(GeneratorInt(), GeneratorInt());
	_ASSERTEQUAL(tc::size(vecnx), 8);

	static_assert(
		std::same_as<
			tc::range_value_t<
				decltype(tc::concat(GeneratorInt(), GeneratorLong()))
			>,
			long
		>
	);

	static_assert(
		std::same_as<
			tc::range_value_t<
				decltype(tc::concat(GeneratorLong(), GeneratorLong()))
			>,
			long
		>
	);
}

TC_STATIC_UNIT_TEST_DEFINE(concat_iterator) {
	_ASSERTE(tc::equal(
		tc::at<tc::return_drop_before>(tc::transform(
			tc::concat(tc::single('\0'), "\1", "\2", "\3", "\4", "\5", "\6", "\7", "\010", "\011", "\012", "\013", "\014", "\015", "\016"),
			tc::fn_static_cast<int>()
		), 0),
		tc::iota(0, 017)
	));
}

TC_STATIC_UNIT_TEST_DEFINE(make_constexpr_array_test) {
	constexpr auto const& an = tc_as_constexpr(tc::make_array(tc::aggregate_tag, 1, 2, 3));
	static_assert(tc::at(an, 0) == 1);
	static_assert(tc::at(an, 1) == 2);
	static_assert(tc::at(an, 2) == 3);
	static_assert(tc::size(an) == 3);
	_ASSERT(tc::equal(an, tc::iota(1, 4)));
}

TC_STATIC_UNIT_TEST_DEFINE(join_repeat) {
	_ASSERTEQUAL(tc::make<tc::string>(tc::join(tc::repeat_n(3, "ab"))), "ababab");
}

}

//---- Cartesian product ------------------------------------------------------------------------------------------------------

static_assert(std::same_as<
	tc::range_output_t<decltype(tc::cartesian_product(
		std::declval<tc::tuple<int, short>>(),
		std::declval<tc::tuple<char, float>>()
	))>,
	boost::mp11::mp_list<
		tc::tuple<int const&&, char const&&>,
		tc::tuple<int const&&, float const&&>,
		tc::tuple<short const&&, char const&&>,
		tc::tuple<short const&&, float const&&>
	>
>);

static_assert(std::same_as<
	tc::range_output_t<decltype(tc::cartesian_product(
		tc::transform(std::declval<tc::tuple<int, short>>(), tc_fn(tc::decay_copy)),
		tc::transform(std::declval<tc::tuple<char, float>>(), tc_fn(tc::decay_copy))
	))>,
	boost::mp11::mp_list<
		tc::tuple<int const&&, char&&>,
		tc::tuple<int const&&, float&&>,
		tc::tuple<short const&&, char&&>,
		tc::tuple<short const&&, float&&>
	>
>);

namespace {
	// cannot be local to workaround MSVC compiler bugs
	auto constexpr an1 = std::array<int, 5>{ 0, 1, 2, 3, 4 };
	auto constexpr an2 = std::array<int, 3>{ 0, 1, 2 };
	[[maybe_unused]] void cartesian_product_test(std::array<int, 2>& an) noexcept {
		tc::for_each(tc::cartesian_product(an, an), [](auto&& x) noexcept {
			static_assert(std::same_as<decltype(x), tc::tuple<int&, int&>&&>);
		});
		tc::for_each(tc::cartesian_product(tc::as_const(an), tc::as_const(an)), [](auto&& x) noexcept {
			static_assert(std::same_as<decltype(x), tc::tuple<int const&, const int&>&&>);
		});
		static auto constexpr rvaluerng = [](auto sink) noexcept { sink(1); };
		tc::for_each(tc::cartesian_product(rvaluerng, rvaluerng), [](auto&& x) noexcept {
			static_assert(std::same_as<decltype(x), tc::tuple<int const&&, int&&>&&>);
		});

		static auto constexpr rng = tc::cartesian_product(an1, an2);

		static_assert( *++tc::begin(rng) == tc::make_tuple(0, 1) );
		static_assert( *--tc::end(rng) == tc::make_tuple(4, 2) );
		static_assert( tc::at(rng, 7) == tc::make_tuple(2, 1) );
		static_assert( int(tc::begin(rng) - tc::end(rng)) == -15 );
		static_assert( int(++tc::begin(rng) - --tc::end(rng)) == -13 );

		static_assert( tc::find_unique<tc::return_element_index>(rng, tc::make_tuple(2, 1)) == 7 );
		static_assert( tc::find_unique<tc::return_element>(rng, tc::make_tuple(2, 1)) - tc::begin(rng) == 7 );
	}
}

//---- Adjacent tuples ------------------------------------------------------------------------------------------------------

namespace {
	namespace adjacent_tuples_iterator_test {
		auto constexpr an = std::array<int, 5>{ 1, 2, 3, 4, 5 };
		namespace non_empty {
			auto constexpr rng = tc::adjacent<3>(an);

			static_assert( 3 == tc::size(rng) );
			static_assert( *tc::begin(rng) == tc::make_tuple(1, 2, 3) );
			auto constexpr it = []() noexcept { auto _ = tc::begin(rng); ++_; return _; }();
			static_assert( *it == tc::make_tuple(2,3,4) );
			auto constexpr it2 = []() noexcept { auto _ = tc::end(rng); --_; return _; }();
			static_assert( *it2 == tc::make_tuple(3,4,5) );
			static_assert( it + 1 == it2 );
			static_assert( *(tc::begin(rng) + 2) == tc::make_tuple(3, 4, 5) );
			auto constexpr it3 = []() noexcept { auto _ = tc::begin(rng); ++_; ++_; ++_; return _; }();
			static_assert( tc::begin(rng) + 3 == it3 );
			static_assert( tc::begin(rng) + 3 == tc::end(rng) );
			static_assert( tc::begin(rng) + 3 == std::default_sentinel );
			static_assert( tc::end(rng) == std::default_sentinel );
			static_assert( tc::end(rng) - tc::begin(rng) == 3 );
			static_assert( *tc::middle_point(tc::begin(rng), tc::end(rng)) == tc::make_tuple(2,3,4) );
		}
		namespace empty {
			auto constexpr rng = tc::adjacent<6>(an);
			static_assert( tc::empty(rng) );
			static_assert( tc::begin(rng) == tc::end(rng) );
			static_assert( tc::begin(rng) == std::default_sentinel );
			static_assert( tc::end(rng) == std::default_sentinel );
			static_assert( tc::begin(rng) + 0 == tc::begin(rng) );
			static_assert( tc::end(rng) - tc::begin(rng) == 0 );
		}
	}
}

static_assert(std::same_as<tc::range_output_t<tc::tuple<int, double, int, double const&>>, boost::mp11::mp_list<int, double, double const&>>);
#ifndef TC_PRIVATE
static_assert(std::same_as<tc::range_output_t<std::tuple<int, double, int, double const&>>, boost::mp11::mp_list<int, double, double const&>>);
#endif
static_assert(std::same_as<tc::range_value_t<decltype(tc::concat_nonempty_with_separator("-", "1", "2"))>, char>);
static_assert(std::same_as<tc::range_value_t<decltype(tc::concat_nonempty_with_separator("-", "1", tc::string<char>("2")))>, char>);
static_assert(std::same_as<tc::range_value_t<decltype(tc::concat_nonempty_with_separator("-", "1", tc::empty_range()))>, char>);

//---- Adjacent tuples ------------------------------------------------------------------------------------------------------

namespace {
	TC_STATIC_UNIT_TEST_DEFINE(range_of_elements__dereference_index) {
		tc::discard(tc::make<tc::vector>(tc::transform(
			tc::make_range_of_iterators(tc::filter(tc::vector<void*>())),
			[&](auto&& it) noexcept {
				_ASSERT( std::same_as<decltype(it), decltype(tc::begin(tc::as_const(tc::as_lvalue(tc::filter(tc::vector<void*>()))))) &&> );
				return 7;
			}
		)));
	}
}

//---- Join ------------------------------------------------------------------------------------------------------

namespace {
	namespace join_test_detail {
		static auto constexpr as_non_tuple = [](auto&& tpl) noexcept {
			auto rng = tc::as_span(tpl);
			static_assert(!tc::has_constexpr_size<decltype(rng)>);
			return rng;
		};

		constexpr void internal_test(auto const rngn, auto const constbRandomAccess) noexcept {
			_ASSERTEQUAL(tc::front(rngn), 0);
			_ASSERTEQUAL(tc::back(rngn), 5);
			if constexpr(!decltype(constbRandomAccess)::value) {
				_ASSERTEQUAL(tc::begin(rngn) - tc::end(rngn), -6);
				_ASSERTEQUAL(tc::end(rngn) - tc::end(rngn), 0);
				_ASSERTE(tc::all_of(tc::iota(0,6), [&](auto const i) noexcept {
					return i == tc::find_unique<tc::return_element_index>(rngn, i)
						&& i == tc::find_last<tc::return_element_index>(rngn, i)
						&& i == tc::at(rngn, i)
						&& 5 - i == tc::reverse_at(rngn, i);
				}));
			}
		};

		constexpr void test(auto const fn1, auto const fn2) noexcept {
			internal_test(
				tc::join(fn1(tc::make_array(tc::aggregate_tag,
					fn2(tc::make_array(tc::aggregate_tag, 0, 1, 2)),
					fn2(tc::make_array(tc::aggregate_tag, 3, 4, 5))
				))),
				/*bRandomAccess*/std::is_same<decltype(fn2), decltype(as_non_tuple)>()
			);
		};
	}

	TC_STATIC_UNIT_TEST_DEFINE(join) {
		join_test_detail::test(std::identity(), std::identity());
		join_test_detail::test(std::identity(), join_test_detail::as_non_tuple);
		join_test_detail::test(join_test_detail::as_non_tuple, std::identity());
		join_test_detail::test(join_test_detail::as_non_tuple, join_test_detail::as_non_tuple);
	}
}

//---- extractable_range ------------------------------------------------------------------------------------------------------

static_assert(tc::prefers_for_each<std::unordered_set<int>>);
static_assert(std::same_as<tc::range_output_t<std::unordered_set<int>>, boost::mp11::mp_list<int>>);

TC_STATIC_UNIT_TEST_DEFINE(partialsum) {
	tc::for_each(
		tc::zip(
			tc::partial_sum_excluding_init(tc::iota(1,10),0),
			tc::partial_sum_excluding_init(tc::iota(1,10),0),
			tc::make_array(tc::aggregate_tag, 1,3,6,10,15,21,28,36,45)
		),
		[&](int nLeft, int nRight, int nResult) noexcept {
			_ASSERTEQUAL(nRight, nLeft);
			_ASSERTEQUAL(nRight, nResult);
		}
	);
	tc::for_each(
		tc::zip(
			tc::partial_sum_including_init(tc::iota(1,10),0),
			tc::partial_sum_including_init(tc::iota(1,10),0),
			tc::make_array(tc::aggregate_tag, 0,1,3,6,10,15,21,28,36,45)
		),
		[&](int nLeft, int nRight, int nResult) noexcept {
			_ASSERTEQUAL(nRight, nLeft);
			_ASSERTEQUAL(nRight, nResult);
		}
	);

	auto rng = tc::partial_sum_including_init(tc::iota(1,10),tc::vector<int>(),tc_fn(tc::cont_emplace_back));
	auto it1 = tc::begin(rng);
	auto it2 = tc::begin(rng);
	_ASSERT(std::addressof(*it1) != std::addressof(*it2));

	++it1;
	++it2;
	static_assert(std::is_same<tc::vector<int> const&, decltype(*it1)>::value);
	_ASSERTEQUAL(tc::size(*it1),1);
	_ASSERT(std::addressof(*it1) != std::addressof(*it2));
}
