// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt


#include "base/assert_defs.h"
#include "unittest.h"
#include "base/enum.h"
#include "variant.h"

namespace {
	TC_DEFINE_ENUM(EState, estate, (COPIEDONCE)(ONLYMOVED)(COPIEDFROM)(MOVEDFROM))
	struct copy_move_tracker {
		mutable EState m_estate;
		constexpr copy_move_tracker() : m_estate(estateONLYMOVED) {}
		constexpr copy_move_tracker(copy_move_tracker const& tracker) noexcept
			: m_estate(estateCOPIEDONCE)
		{
			VERIFYPRED(tracker.m_estate, estateONLYMOVED == _) = estateCOPIEDFROM;
		}
		constexpr copy_move_tracker(copy_move_tracker&& tracker) noexcept
			: m_estate(VERIFYPRED(tracker.m_estate, estateONLYMOVED == _ || estateCOPIEDONCE == _))
		{
			VERIFYPRED(tracker.m_estate, estateONLYMOVED == _ || estateCOPIEDONCE == _) = estateMOVEDFROM;
		}
		copy_move_tracker& operator=(copy_move_tracker const& rhs) = delete;
	};

	struct convert1to2_tag {};
	struct copy_move_tracker1 : copy_move_tracker {};
	struct copy_move_tracker2 : copy_move_tracker {
		using copy_move_tracker::copy_move_tracker;
		copy_move_tracker2(copy_move_tracker2 const&) noexcept = delete;
		copy_move_tracker2(copy_move_tracker2&&) noexcept = default;
		constexpr copy_move_tracker2(convert1to2_tag, copy_move_tracker const& tracker) noexcept : copy_move_tracker(tracker) {}
		constexpr copy_move_tracker2(convert1to2_tag, copy_move_tracker&& tracker) noexcept : copy_move_tracker(tc_move(tracker)) {}
	};

	constexpr copy_move_tracker2 make_impl(tc::make_adl::adl_tag_t, std::type_identity<copy_move_tracker2>, copy_move_tracker1 const& tracker) noexcept {
		return {convert1to2_tag{}, tracker};
	}
	constexpr copy_move_tracker2 make_impl(tc::make_adl::adl_tag_t, std::type_identity<copy_move_tracker2>, copy_move_tracker1&& tracker) noexcept {
		return {convert1to2_tag{}, tc_move(tracker)};
	}

	TC_STATIC_UNIT_TEST_DEFINE(VariantMovedByExplicitCast) { // TODO: naming

		// Check that make<variant> moves the variant's internal data when possible (depending on the category of variant being passed to the function).
		// Variants cannot hold references so we don't need to test different reference types held within the source and target variants - only the type of the variant itself.

		{
			std::variant<copy_move_tracker1, int> vars;
			auto vart = tc::make<std::variant<copy_move_tracker2, double>>(vars);
			static_assert(std::same_as<decltype(vart), std::variant<copy_move_tracker2, double>>);
			_ASSERTEQUAL(tc::get<0>(vars).m_estate, estateCOPIEDFROM);
			_ASSERTEQUAL(tc::get<0>(vart).m_estate, estateCOPIEDONCE);
		}

		{
			std::variant<copy_move_tracker1, int> vars;
			auto vart = tc::make<std::variant<copy_move_tracker2, double>>(static_cast<decltype(vars) const&>(vars));
			static_assert(std::same_as<decltype(vart), std::variant<copy_move_tracker2, double>>);
			_ASSERTEQUAL(tc::get<0>(vars).m_estate, estateCOPIEDFROM);
			_ASSERTEQUAL(tc::get<0>(vart).m_estate, estateCOPIEDONCE);
		}

		{
			std::variant<copy_move_tracker1, int> vars;
			auto vart = tc::make<std::variant<copy_move_tracker2, double>>(static_cast<decltype(vars)&&>(vars));
			static_assert(std::same_as<decltype(vart), std::variant<copy_move_tracker2, double>>);
			_ASSERTEQUAL(tc::get<0>(vars).m_estate, estateMOVEDFROM);
			_ASSERTEQUAL(tc::get<0>(vart).m_estate, estateONLYMOVED);
		}

		{
			std::variant<copy_move_tracker1, int> vars;
			auto vart = tc::make<std::variant<copy_move_tracker2, double>>(static_cast<decltype(vars) const&&>(vars));
			static_assert(std::same_as<decltype(vart), std::variant<copy_move_tracker2, double>>);
			_ASSERTEQUAL(tc::get<0>(vars).m_estate, estateCOPIEDFROM);
			_ASSERTEQUAL(tc::get<0>(vart).m_estate, estateCOPIEDONCE);
		}
	}

	TC_STATIC_UNIT_TEST_DEFINE(and_then_visit) {
		_ASSERTEQUAL(
			tc::and_then(std::make_optional(std::variant<int, void*>(0)), tc::fn_visit(
				[](int) noexcept { return 1; },
				[](void*) noexcept { _ASSERTFALSE; return 0; }
			)),
			1
		);
	}

	struct SBase {};
	struct SDerived: SBase {};

	TC_STATIC_UNIT_TEST_DEFINE(default_constexpr_function) {
		_ASSERT(
			tc::fn_visit(
				[](SBase const&) { return true; },
				tc::constexpr_function<false>()
			)(std::variant<SBase, SDerived, int>(std::in_place_type<SDerived>))
		);
	}
}
