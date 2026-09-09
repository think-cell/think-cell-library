// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#include "base/assert_defs.h"
#include "unittest.h"
#include "optional.h"
#include "array.h"
#include "algorithm/append.h"
#include "range/cartesian_product_adaptor.h"

namespace {
	template <typename T>
	constexpr void test_optional_ctor(T const& value) noexcept {
		tc::optional<T> const def;
		_ASSERT(!def);

		tc::optional<T> const nullopt(std::nullopt);
		_ASSERT(!nullopt);

		tc::optional<T> const inplace(std::in_place, value);
		_ASSERT(inplace);
		_ASSERTEQUAL(*inplace, value);

		tc::optional<T> const copy_def(def);
		_ASSERT(!copy_def);
		tc::optional<T> const copy_inplace(inplace);
		_ASSERT(copy_inplace);
		_ASSERTEQUAL(*copy_inplace, value);

		tc::optional<T> const move_def(tc::optional<T>{});
		_ASSERT(!move_def);
		tc::optional<T> const move_inplace(tc::optional<T>{std::in_place, value});
		_ASSERT(move_inplace);
		_ASSERTEQUAL(*move_inplace, value);

		tc::optional<T> const generic_empty(tc::make<T*>(nullptr));
		_ASSERT(!generic_empty);
		tc::optional<T> const generic_value(&value);
		_ASSERT(generic_value);
		_ASSERTEQUAL(*generic_value, value);
	}

	template <typename T, typename U>
	constexpr void test_optional_ops(T const& value1, U const& value2) noexcept {
		tc::optional<T> opt;
		_ASSERT(!opt);

		auto const fn_emplace = [&](T const& value) noexcept {
			tc::optional_emplace(opt, value);
			_ASSERT(opt);
			_ASSERTEQUAL(*opt, value);
		};
		auto const fn_assign_nullopt = [&] noexcept {
			opt = std::nullopt;
			_ASSERT(!opt);
		};
		auto const fn_assign_opt = [&](auto&& other) noexcept {
			auto save = other;

			opt = tc_move_if_owned(other);
			if (save) {
				_ASSERT(opt);
				_ASSERTEQUAL(*opt, *save);
			} else {
				_ASSERT(!opt);
			}
		};

		// reset operations on empty
		opt = std::nullopt; fn_assign_nullopt();
		opt = std::nullopt; fn_assign_opt(tc::optional<T>());
		opt = std::nullopt; fn_assign_opt(tc::as_lvalue(tc::optional<T>()));
		opt = std::nullopt; fn_assign_opt(tc::make<T*>(nullptr));

		// emplace operations on empty
		opt = std::nullopt; fn_emplace(value1);
		opt = std::nullopt; fn_assign_opt(tc::optional<T>(std::in_place, value1));
		opt = std::nullopt; fn_assign_opt(tc::as_lvalue(tc::optional<T>(std::in_place, value1)));
		opt = std::nullopt; fn_assign_opt(&value1);

		// reset operations on non-empty
		tc::optional_emplace(opt, value1); fn_assign_nullopt();
		tc::optional_emplace(opt, value1); fn_assign_opt(tc::optional<T>());
		tc::optional_emplace(opt, value1); fn_assign_opt(tc::as_lvalue(tc::optional<T>()));
		tc::optional_emplace(opt, value1); fn_assign_opt(tc::make<T*>(nullptr));

		// emplace operations on non-empty
		tc::optional_emplace(opt, value2); fn_emplace(value1);
		tc::optional_emplace(opt, value2); fn_assign_opt(tc::optional<T>(std::in_place, value1));
		tc::optional_emplace(opt, value2); fn_assign_opt(tc::as_lvalue(tc::optional<T>(std::in_place, value1)));
		tc::optional_emplace(opt, value2); fn_assign_opt(&value1);

		// self-assign
		opt = std::nullopt; fn_assign_opt(opt);
		opt = std::nullopt; fn_assign_opt(tc_move(opt));
		tc::optional_emplace(opt, value1); fn_assign_opt(opt);
		// tc::optional_emplace(opt, value1); fn_assign_opt(tc_move(opt)); - self-move assign is not guaranteed to work according to the standard
	}
}

TC_STATIC_UNIT_TEST_DEFINE(optional) {
	test_optional_ctor(11);
	test_optional_ops(11, 42);

	test_optional_ctor(std::string("This is a string longer than SSO, so we can test actual heap allocation and stuff."));
	test_optional_ops(std::string("This is a string longer than SSO, so we can test actual heap allocation and stuff."), std::string("short"));

	struct SEmpty {
		constexpr SEmpty() = default;
		constexpr SEmpty(int) noexcept {}

		bool operator==(SEmpty const&) const = default;
		bool operator==(int) const noexcept { return true; }
	};
	test_optional_ctor(SEmpty{});
	test_optional_ops(SEmpty{}, 11);
}

TC_STATIC_UNIT_TEST_DEFINE(make_optional_reference_or_value) {
	int obj = 42;
	int const cobj = 42;

	std::same_as<tc::optional<int&>> auto opt_obj = tc::make_optional_reference_or_value(obj);
	_ASSERTEQUAL(&*opt_obj, &obj);

	std::same_as<tc::optional<int const&>> auto opt_cobj = tc::make_optional_reference_or_value(cobj);
	_ASSERTEQUAL(&*opt_cobj, &cobj);

	std::same_as<std::optional<int>> auto opt_rvalue = tc::make_optional_reference_or_value(42);
	_ASSERTEQUAL(*opt_rvalue, 42);

	struct empty {};
	empty empty_obj;
	empty const empty_cobj;

	std::same_as<tc::optional<empty>> auto opt_empty_obj = tc::make_optional_reference_or_value(empty_obj);
	_ASSERT(opt_empty_obj);

	std::same_as<tc::optional<empty>> auto opt_empty_cobj = tc::make_optional_reference_or_value(empty_cobj);
	_ASSERT(opt_empty_cobj);

	std::same_as<tc::optional<empty>> auto opt_empty_rvalue = tc::make_optional_reference_or_value(empty());
	_ASSERT(opt_empty_rvalue);
}

TC_STATIC_UNIT_TEST_DEFINE(optional_as_range) {
	std::optional<int> on;
	_ASSERT(tc::empty(on));
	_ASSERTEQUAL(tc::begin(on), tc::end(on));
	_ASSERTEQUAL(tc::end(on)-tc::begin(on), 0);
	on = 5;
	auto const it1 = tc::begin(on);
	_ASSERTEQUAL(*it1, 5);
	auto& n1 = *it1;
	++n1;
	_ASSERT(tc::equal(tc::single(6), on));
	_ASSERTEQUAL(tc::size(on), 1);
	tc::for_each(on, [](auto const n) noexcept {
		_ASSERTEQUAL(n, 6);
	});

	std::optional<int> const on2 = 8;
	auto itBegin = tc::begin(on2);
	auto const itEnd = tc::end(on2);
	_ASSERTEQUAL(itBegin+1, itEnd);
	_ASSERTEQUAL(itEnd-1, itBegin);
	_ASSERTEQUAL(itEnd-itBegin, 1);
	++itBegin;
	_ASSERTEQUAL(itBegin, itEnd);
	--itBegin;
	_ASSERTEQUAL(itBegin, tc::begin(on2));

	constexpr std::optional<bool> ob;
	static_assert(!tc::any_of(ob));

	constexpr std::optional<int> on3 = 10;
	constexpr int n3 = *tc::begin(on3);
	static_assert(n3 == 10);
	static_assert(tc::all_of(on3, [](auto const n) noexcept { return 8 < n; }));
}

TC_STATIC_UNIT_TEST_DEFINE(optional_transform) {
	std::optional<int> const on(10);

	auto const onIncremented = tc::optional_transform(on,
		[](int const n) noexcept { return 1 + n; },
		std::identity(), // Test prvalue handling
		std::identity()
	);
	_ASSERTEQUAL(onIncremented.value(), 11);
	_ASSERTEQUAL(on.value(), 10);

	auto ovecn = tc::make<std::optional<std::vector<int>>>(std::in_place, tc::single(1));
	auto const ovecnAfterMove = tc::optional_transform(tc_move(ovecn), [](std::vector<int>&& vecn) noexcept { vecn.push_back(2); return vecn; });
	_ASSERTEQUAL(ovecnAfterMove.value().size(), 2);
	_ASSERTEQUAL(ovecn.value().size(), 0);

	std::optional<int> const onConst(10);

	auto const onConstIncremented = tc::optional_transform(onConst, [](int const n) noexcept { return 1 + n; });
	_ASSERTEQUAL(onConstIncremented.value(), 11);
	_ASSERTEQUAL(onConst.value(), 10);

	std::optional<int> const onEmpty;
	_ASSERT(!tc::optional_transform(
		onEmpty,
		[](int const n) noexcept { _ASSERTFALSE; return n; }
	).has_value());

	auto const ostrChained = tc::optional_transform(on,
		[](int const n) noexcept { return 5 + n; },
		[](int const n) noexcept { return 2 * n; },
		[](int const n) noexcept { return std::string(n, 't'); }
	);
	_ASSERTEQUAL(std::string(30, 't'), ostrChained);

	int const* pn = nullptr;
	_ASSERT(!tc::optional_transform(pn));
	int const n = 5;
	int const* pn2 = &n;
	_ASSERTEQUAL(*tc::optional_transform(pn2), 5);
}

TC_STATIC_UNIT_TEST_DEFINE(optional_transform_tc_optional) {
	tc::optional<int> const on = tc::make_optional_reference_or_value(10);

	tc::optional<int> const onIncremented = tc::optional_transform(on, [](int const n) noexcept { return 1 + n; });
	_ASSERTEQUAL(*onIncremented, 11);
	_ASSERTEQUAL(*on, 10);

	int n = 5;
	tc::optional<int&> const orefn = tc::make_optional_reference_or_value(n);
	tc::optional<int&> const orefnTransformed = tc::optional_transform(orefn, [](int& n) noexcept -> int& { n += 1; return n; });
	(*orefnTransformed)++;
	_ASSERTEQUAL(n, 7);
	_ASSERTEQUAL(*orefnTransformed, 7);
}

TC_STATIC_UNIT_TEST_DEFINE(nullopt_range) {
	_ASSERT(tc::empty(std::nullopt));
	tc::for_each(std::nullopt, tc::never_called());
	tc::for_each(tc::reverse(std::nullopt), tc::never_called());
}

// Test operator==/operator<=>(tc::optional, x)

namespace {
	template<typename OptionalInt>
	constexpr void TestOptionalComparison(OptionalInt&& on) noexcept {
		_ASSERT( !OptionalInt() );
		_ASSERT( on );

		tc::for_each(
			tc::tie(
				std::nullopt,
				OptionalInt(),
				tc::optional<int>(),
				tc::optional<int&>(),
				std::optional<int>(),
				tc::optional<int const&&>()
			),
			[](auto const& nothing) noexcept {
				_ASSERT( OptionalInt() == nothing );
				_ASSERT( nothing == OptionalInt() );
				_ASSERT( std::weak_ordering::equivalent == OptionalInt() <=> nothing );
				_ASSERT( std::weak_ordering::equivalent == nothing <=> OptionalInt() );
				_ASSERT( !(OptionalInt() < nothing) );
			}
		);
		tc::for_each(
			tc::tie(
				3,
				on,
				std::optional<int>(3),
				tc::optional<int>(std::in_place, 3)
			),
			[](auto const& something) noexcept {
				_ASSERT( OptionalInt() != something );
				_ASSERT( something != OptionalInt() );
				_ASSERT( std::weak_ordering::less == OptionalInt() <=> something );
				_ASSERT( std::weak_ordering::greater == something <=> OptionalInt() );
				_ASSERT( OptionalInt() < something );
			}
		);

		enum class B {};
		static_assert( !requires { OptionalInt() == B{}; } );
		static_assert( !requires { OptionalInt() == ""; } );
		static_assert( !requires { OptionalInt() == tc::implicit_cast<void*>(nullptr); } );

		// sfinae-friendlyness needed?
		// static_assert( !requires { OptionalInt() <=> B{}; } );
		// static_assert( !requires { OptionalInt() <=> ""; } );
		// static_assert( !requires { OptionalInt() <=> tc::implicit_cast<void*>(nullptr); } );
		
		tc::for_each(
			tc::tie(
				tc::tie(std::nullopt, std::weak_ordering::less),
				tc::tie(0, std::weak_ordering::less),
				tc::tie(tc::optional<int>(std::in_place, 0), std::weak_ordering::less),
				tc::tie(std::optional<int>(0), std::weak_ordering::less),
				tc::tie(tc::optional<int const&&>(0), std::weak_ordering::less),
				tc::tie(2, std::weak_ordering::less),
				tc::tie(tc::optional<int>(std::in_place, 2), std::weak_ordering::less),
				tc::tie(std::optional<int>(2), std::weak_ordering::less),
				tc::tie(tc::optional<int const&&>(2), std::weak_ordering::less),
				tc::tie(3, std::weak_ordering::equivalent),
				tc::tie(tc::optional<int>(std::in_place, 3), std::weak_ordering::equivalent),
				tc::tie(std::optional<int>(3), std::weak_ordering::equivalent),
				tc::tie(tc::optional<int const&&>(3), std::weak_ordering::equivalent),
				tc::tie(4, std::weak_ordering::greater),
				tc::tie(tc::optional<int>(std::in_place, 4), std::weak_ordering::greater),
				tc::tie(std::optional<int>(4), std::weak_ordering::greater),
				tc::tie(tc::optional<int const&&>(4), std::weak_ordering::greater)
			),
			[&](auto&& onConstant, std::weak_ordering const order) noexcept {
				_ASSERT( order == tc_move_if_owned(onConstant) <=> on );
				_ASSERT( (0 <=> order) == on <=> tc_move_if_owned(onConstant) );
			}
		);

		tc::for_each(
			tc::cartesian_product(
				tc::tie(
					on,
					tc_move(on),
					tc::as_const(on),
					tc_const_forward(on)
				),
				tc::tie(
					tc::tie(std::nullopt, false),
					tc::tie(2, false),
					tc::tie(3, true),
					tc::tie(tc::optional<int>(std::in_place, 3), true),
					tc::tie(std::optional<int>(3), true),
					tc::tie(tc::optional<int const&&>(3), true)
				)
			),
			[](auto&& on, auto&& onConstant, auto const bEqual) noexcept {
				_ASSERTEQUAL(tc_move_if_owned(on) == tc_move_if_owned(onConstant), bEqual);
				_ASSERTEQUAL(tc_move_if_owned(on) != tc_move_if_owned(onConstant), !bEqual);
				_ASSERTEQUAL(tc_move_if_owned(onConstant) == tc_move_if_owned(on), bEqual);
				_ASSERTEQUAL(tc_move_if_owned(onConstant) != tc_move_if_owned(on), !bEqual);
			}
		);
	}

	TC_STATIC_UNIT_TEST_DEFINE(optional_comparison) {
		TestOptionalComparison(tc::optional<int>(std::in_place, 3));
		TestOptionalComparison(tc::optional<tc::constant<3>>(std::in_place, tc::constant<3>()));
#ifdef __GNUC__ // Rejected by gcc up to 15.1. Fixed in gcc trunk (https://godbolt.org/z/hEPE9dqWq)
		if !consteval
#endif
		{
			TestOptionalComparison(tc::optional<int&>(tc::as_lvalue(3)));
			TestOptionalComparison(tc::optional<int&&>(3));
			TestOptionalComparison(tc::optional<int const&>(tc::as_lvalue(3)));
			TestOptionalComparison(tc::optional<int const&&>(3));
		}
	}

	// Compiler bug since VS17.4: https://developercommunity.visualstudio.com/t/regression-lambda-capture-nonmovable-b/10962703
	void test_msvc_bug_10962703() noexcept {
		tc::optional<tc::nonmovable> on;
		[&]() noexcept {
			tc::discard(on);
		}();
	}
}

TC_UNIT_TEST_DEFINE(throwing_optional_emplace) {
	struct S final {
		S() noexcept {};
		S(int n1, int n2) THROW(int) : m_n1(n1), m_n2(n2) {
			if(10 < n2) throw n2;
		}
		S(int n1) THROW(int): S(n1, n1) {}
		int m_n1, m_n2;
	};
	static auto constexpr fTestOptionalEmplace = [](auto os) noexcept {
		static auto constexpr fThrowingEmplaceTest = [](auto& os, auto&&... args) noexcept {
			try {
				os.emplace(tc_move_if_owned(args)...); // throwing
				_ASSERTFALSE;
			} catch(...) {}
			_ASSERT(!os);
		};
		os = std::nullopt;
		fThrowingEmplaceTest(os, 42);
		fThrowingEmplaceTest(os, 15, 42);
		os.emplace(5);
		os.emplace(3, 5);
		fThrowingEmplaceTest(os, 42);
		fThrowingEmplaceTest(os, 15, 42);
	};
	fTestOptionalEmplace(std::optional<S>());
	fTestOptionalEmplace(tc::optional<S>());
}

static_assert(!tc::ptr_like<std::optional<int>>);
static_assert(!tc::ptr_like<tc::optional<int>>);
static_assert(tc::ptr_like<int* const&>);


static_assert([](auto tin) consteval noexcept {
	return !requires { tc::optional<int&>() == tc::ptr<typename decltype(tin)::type>(); };
}(std::type_identity<int>()));

namespace {
	struct C { void f() & noexcept; };

	void C::f() & noexcept {
		// https://developercommunity.visualstudio.com/t/Incorrect-template-argument-deduction-fo/11054088
		using MsvcWorkaroundTest = decltype(tc::ptr<C>(this) == this);
	}
}

static_assert(std::same_as<tc::range_element_reference_t<std::optional<int>>, int&&>);
static_assert(std::same_as<tc::range_element_reference_t<tc::optional<int>>, int&&>);
static_assert(std::same_as<tc::range_element_reference_t<tc::optional<int&>>, int&>);
static_assert(std::same_as<tc::range_element_reference_t<tc::optional<int&&>>, int&&>);

TC_STATIC_UNIT_TEST_DEFINE(and_then_with_nullopt) {
	tc::and_then(std::nullopt, [](std::nullopt_t) noexcept { return 0; });
	tc::and_then(std::nullopt, [](int) noexcept { return 0; });
	tc::and_then(std::nullopt, [](unsigned char) noexcept { return ""; }, [](int) noexcept {});
}
