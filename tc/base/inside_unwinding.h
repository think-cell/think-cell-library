#pragma once

#include "assert_defs.h"
#include <exception>

namespace tc {
	namespace no_adl {
		struct inside_unwinding {
			inside_unwinding() noexcept
			: m_nUncaughtExceptions(std::uncaught_exceptions())
			{}
			inside_unwinding(inside_unwinding const&) noexcept
			: inside_unwinding()
			{}
			inside_unwinding& operator=(inside_unwinding const&) & noexcept {
				return *this;
			}
			[[nodiscard]] bool inside_stack_unwinding() const& noexcept {
				return m_nUncaughtExceptions < VERIFYPRED(std::uncaught_exceptions(), m_nUncaughtExceptions <= _);
			}
		private:
			int const m_nUncaughtExceptions;
		};
	}
	using no_adl::inside_unwinding;
}
