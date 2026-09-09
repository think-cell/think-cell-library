// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "empty_range.h"
#include "join_adaptor.h"
#include "../algorithm/for_each.h"
#include "../algorithm/empty.h"
#include "../base/reference_or_value.h"

namespace tc {
	namespace no_adl {
		template<typename FuncBegin, typename FuncElem, typename FuncSeparator>
		struct framed_for_each_sink { // MSVC workaround: not a lambda for shorter symbol names
			FuncBegin const& m_funcBegin;
			FuncElem const& m_funcElement;
			FuncSeparator const& m_funcSeparator;
			bool& m_bEmpty;

			constexpr auto operator()(auto&& t) const& noexcept(
				noexcept(tc::continue_if_not_break(m_funcBegin)) &&
				noexcept(tc::continue_if_not_break(m_funcSeparator)) &&
				noexcept(tc::continue_if_not_break(m_funcElement, tc_move_if_owned(t)))
			) {
				tc_return_break_or_continue(
					(tc_conditional_prvalue_as_val(tc::change(m_bEmpty, false),
						tc::continue_if_not_break(m_funcBegin),
						tc::continue_if_not_break(m_funcSeparator)
					))
					(tc::continue_if_not_break(m_funcElement, tc_move_if_owned(t)))
				);
			}
		};
	}

	template<typename Rng, typename FuncBegin, typename FuncElem, typename FuncSeparator, typename FuncEnd>
	constexpr auto framed_for_each(Rng&& rng, FuncBegin funcBegin, FuncElem funcElement, FuncSeparator funcSeparator, FuncEnd funcEnd) noexcept(
		noexcept(tc::for_each(tc_move_if_owned(rng), no_adl::framed_for_each_sink<FuncBegin, FuncElem, FuncSeparator>{funcBegin, funcElement, funcSeparator, std::declval<bool&>()})) &&
		noexcept(funcEnd())
	) {
		bool bEmpty = true;

		tc_return_break_or_continue(
			(tc::for_each(tc_move_if_owned(rng), no_adl::framed_for_each_sink<FuncBegin, FuncElem, FuncSeparator>{funcBegin, funcElement, funcSeparator, bEmpty}))
			(tc_conditional_prvalue_as_val(!bEmpty,
				tc_internal_continue_if_not_break(funcEnd()),
				tc::constant<tc::continue_>()
			))
		);
	}

	namespace framed_detail::no_adl {
		template<typename T, typename Sink>
		struct FSinkBeginEnd final { // MSVC workaround: not a lambda for shorter symbol names
			T&& m_t;
			Sink& m_sink;

			constexpr auto operator()() const& return_MAYTHROW(
				tc_invoke(m_sink, tc_move_if_owned(m_t))
			)
		};

		template<typename T, typename Sink>
		FSinkBeginEnd(T&&, Sink&) -> FSinkBeginEnd<T, Sink>;

		template<typename T, typename Sink>
		struct FSinkSep final { // MSVC workaround: not a lambda for shorter symbol names
			T const& m_t;
			Sink& m_sink;

			constexpr auto operator()() const& return_MAYTHROW(
				tc_invoke(m_sink, m_t)
			)
		};

		template<typename T, typename Sink>
		FSinkSep(T const&, Sink&) -> FSinkSep<T, Sink>;
	}

	namespace framed_adaptor_adl {
		template<typename Begin, typename Rng, typename Sep, typename End>
		struct [[nodiscard]] framed_adaptor : tc::enable_structured_bindings {
			// public to allow NTTP
			TC_NO_UNIQUE_ADDRESS tc::reference_or_value<Begin> m_begin;
			TC_NO_UNIQUE_ADDRESS tc::reference_or_value<Rng> m_rng;
			TC_NO_UNIQUE_ADDRESS tc::reference_or_value<Sep> m_sep;
			TC_NO_UNIQUE_ADDRESS tc::reference_or_value<End> m_end;

		public:
			constexpr framed_adaptor() = default;
			constexpr framed_adaptor(tc::aggregate_tag_t, Begin&& begin, Rng&& rng, Sep&& sep, End&& end) noexcept
				: m_begin(tc::aggregate_tag, tc_move_if_owned(begin)), m_rng(tc::aggregate_tag, tc_move_if_owned(rng)), m_sep(tc::aggregate_tag, tc_move_if_owned(sep)), m_end(tc::aggregate_tag, tc_move_if_owned(end))
			{}

			constexpr auto size() const& noexcept requires tc::has_size<Rng> {
				return tc::compute_range_adaptor_size<[](auto const n) noexcept {
					return tc::as_unsigned(0 == n ? 0 : 2 * n + 1);
				}>(*m_rng);
			}

			template<typename Self, std::enable_if_t<tc::reference_derived_from<Self, framed_adaptor>>* = nullptr> // use terse syntax when Xcode supports https://cplusplus.github.io/CWG/issues/2369.html
			friend auto range_output_t_impl(Self&& self) TC_UNEVALUATED -> boost::mp11::mp_unique<boost::mp11::mp_push_back<
				tc::range_output_t<decltype(*tc_move_if_owned(self).m_rng)>,
				tc::remove_rvalue_reference_t<decltype(*tc_move_if_owned(self).m_begin)>,
				tc::remove_rvalue_reference_t<decltype(*tc_move_if_owned(self).m_sep)>,
				tc::remove_rvalue_reference_t<decltype(*tc_move_if_owned(self).m_end)>
			>> {}

			template<tc::reference_derived_from<framed_adaptor> Self, typename Sink>
			friend constexpr auto for_each_impl(Self&& self, Sink sink) noexcept(
				noexcept(tc_invoke(sink, *tc_move_if_owned(self).m_begin)) &&
				noexcept(tc::for_each(*tc_move_if_owned(self).m_rng, sink)) &&
				noexcept(tc_invoke(sink, *tc_move_if_owned(self).m_sep)) &&
				noexcept(tc_invoke(sink, *tc_move_if_owned(self).m_end))
			) {
				return tc::framed_for_each(*tc_move_if_owned(self).m_rng,
					framed_detail::no_adl::FSinkBeginEnd{*tc_move_if_owned(self).m_begin, sink},
					sink,
					framed_detail::no_adl::FSinkSep{*self.m_sep, sink},
					framed_detail::no_adl::FSinkBeginEnd{*tc_move_if_owned(self).m_end, sink}
				);
			}

			template<tc::reference_derived_from<framed_adaptor> Self, auto n> requires tc::tuple_range<Rng>
			TC_DEBUGINLINE friend constexpr decltype(auto) at_impl(std::type_identity<tc::return_reference>, Self&& self, tc::constant<n>) noexcept {
				static_assert(0 <= n && n < decltype(tc_unwrap_temporary(self).size())::value);
				// 0 -> begin, 1 -> rng[0], 2 -> sep, 3 -> rng[1], ..., size - 1 -> end
				if constexpr(0 == n) {
					if constexpr(std::is_reference<Begin>::value) {
						return *tc_unwrap_temporary(self).m_begin;
					} else {
						return tc_rewrap_temporary(Self, *tc_unwrap_temporary(tc_move_if_owned(self)).m_begin);
					}
				} else if constexpr(2 * tc::constexpr_size<Rng>() == n) {
					if constexpr(std::is_reference<End>::value) {
						return *tc_unwrap_temporary(self).m_end;
					} else {
						return tc_rewrap_temporary(Self, *tc_unwrap_temporary(tc_move_if_owned(self)).m_end);
					}
				} else if constexpr(0 == n % 2) {
					auto&& sep = tc_unwrap_temporary(tc_move_if_owned(self)).m_sep;
					if constexpr(std::is_reference<Sep>::value || tc::empty_type<Sep>) {
						static_assert(std::is_lvalue_reference<Sep>::value || tc::empty_type<Sep>, "rvalues must not be passed to range adaptors");
						return *tc_move_if_owned(sep);
					} else if constexpr(2 == tc::constexpr_size<Rng>()) {
						// We only have one separator, so we can move it out if possible.
						return tc_rewrap_temporary(Self, *tc_move_if_owned(sep));
					} else {
						// We cannot move it out, as it is needed multiple times.
						return *sep;
					}
				} else {
					return tc::at(tc_rewrap_temporary(Self, *tc_unwrap_temporary(tc_move_if_owned(self)).m_rng), tc::constant<(n - 1) / 2>());
				}
			}
		};
	}
	using framed_adaptor_adl::framed_adaptor;

	template<typename Begin, typename Rng, typename Sep, typename End>
	constexpr auto enable_empty_msvc_workaround<tc::framed_adaptor<Begin, Rng, Sep, End>> =
		tc::empty_type<tc::reference_or_value<Begin>> &&
		tc::empty_type<tc::reference_or_value<Rng>> &&
		tc::empty_type<tc::reference_or_value<Sep>> &&
		tc::empty_type<tc::reference_or_value<End>>;

	template<typename Begin, typename Rng, typename Sep, typename End>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto framed(Begin&& begin, Rng&& rng, Sep&& sep, End&& end) return_ctor_noexcept(
		TC_FWD(framed_adaptor<Begin, Rng, Sep, End>),
		(tc::aggregate_tag, tc_move_if_owned(begin), tc_move_if_owned(rng), tc_move_if_owned(sep), tc_move_if_owned(end))
	)
	template<typename Begin, typename Rng, typename Sep, typename End> requires (0 == tc::constexpr_size<Rng>())
	[[nodiscard]] TC_DEBUGINLINE constexpr tc::empty_range framed(Begin&&, Rng&&, Sep&&, End&&) {
		return {};
	}

	template<typename Begin, typename Rng, typename End>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto framed(Begin&& begin, Rng&& rng, End&& end) noexcept {
		return tc::framed(tc_move_if_owned(begin), tc_move_if_owned(rng), tc::empty_range(), tc_move_if_owned(end));
	}

	template<typename RngSep, typename RngRng>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto join_with_separator(RngSep&& rngSep, RngRng&& rngrng) noexcept {
		return tc::join(tc::framed(tc::empty_range(), tc_move_if_owned(rngrng), tc_move_if_owned(rngSep), tc::empty_range()));
	}
}
