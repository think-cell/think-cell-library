// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "transform_adaptor.h"
#include "../base/functors.h"
#include "../algorithm/compare.h"
#include "../algorithm/append.h"
#include "../optional.h"
#include "../array.h"
#include "../interval.h"
#include "../container/container.h"

namespace tc {
	namespace no_adl {
		template<typename Sink>
		struct sink_ref {
		private:
			Sink& m_sink;

		public:
			constexpr sink_ref(Sink& sink) noexcept
				: m_sink(sink) {}

			template<typename T>
			constexpr auto operator()(T&& t) const& return_decltype_MAYTHROW(
				m_sink(tc_move_if_owned(t))
			)

			template<typename Rng>
			constexpr auto chunk(Rng&& rng) const& return_decltype_MAYTHROW(
				m_sink.chunk(tc_move_if_owned(rng))
			)
		};
	}
	using no_adl::sink_ref;

	namespace no_adl {
		template<typename Sink, typename BreakOrContinue, typename SubRng>
		struct CReplacerSink final {
			Sink& m_sink;
			SubRng&& m_subrng;
			decltype(tc::begin(m_subrng)) m_it;
			decltype(tc::begin(m_subrng)) m_itUnreplacedStart;

			constexpr explicit CReplacerSink(Sink& sink, SubRng&& subrng) noexcept
				: m_sink(sink)
				, m_subrng(tc_move_if_owned(subrng))
				, m_it(tc::begin(m_subrng))
				, m_itUnreplacedStart(m_it)
			{}

			template<bool bconstUpdateStart>
			constexpr BreakOrContinue SinkUnreplaced() & noexcept(noexcept(tc::for_each(tc::slice(m_subrng, m_itUnreplacedStart, m_it), m_sink))) {
				if(m_it != m_itUnreplacedStart) {
					tc_return_if_break( tc::for_each(tc::slice(m_subrng, m_itUnreplacedStart, m_it), m_sink) ); // MAYTHROW
					if constexpr( bconstUpdateStart ) m_itUnreplacedStart = m_it;
				}
				return tc::constant<tc::continue_>();
			};

			template<typename T>
			constexpr auto operator()(T&& t) & noexcept(
				noexcept(SinkUnreplaced<true>()) &&
				noexcept(tc::yield(m_sink, tc_move_if_owned(t)))
			) code_return_decltype(
				tc_return_if_break( SinkUnreplaced<true>() );, // Sink preceding not replaced elements MAYTHROW
				tc::yield(m_sink, tc_move_if_owned(t)) // MAYTHROW
			)

			template<typename Rng>
			constexpr auto chunk(Rng&& rng) & noexcept(
				noexcept(SinkUnreplaced<true>()) &&
				noexcept(tc::for_each(tc_move_if_owned(rng), m_sink))
			) {
				tc_return_if_break( SinkUnreplaced<true>() ); // Sink preceding not replaced elements MAYTHROW
				return tc::for_each(tc_move_if_owned(rng), m_sink); // MAYTHROW
			}
		};

		template<typename Sink, typename SubRng>
		using replacer_sink_t=CReplacerSink<Sink, tc::common_type_t<decltype(tc::for_each(std::declval<tc::slice_t<SubRng&>>(), std::declval<Sink&>())), tc::constant<tc::continue_>>, SubRng>;

		template<typename Replacer, typename Sink>
		struct [[nodiscard]] replace_range_sink {
			static_assert(!std::is_const<Replacer>::value); // Replacer may have state
			Replacer& m_replacer;
			Sink& m_sink;

			template<typename T>
			constexpr auto operator()(T&& t) const& noexcept(
				noexcept(m_replacer(t, m_sink)) &&
				noexcept(tc::yield(m_sink, tc_move_if_owned(t)))
			) requires requires { m_replacer(t, m_sink); tc::yield( m_sink, tc_move_if_owned(t) ); } {
				return tc::value_or(
					m_replacer(t, m_sink), // MAYTHROW
					tc_lazy(tc::yield( m_sink, tc_move_if_owned(t) )) // MAYTHROW
				);
			}

			template<typename SubRng> requires tc::has_mem_fn_chunk<Sink&, tc::slice_t<SubRng&>>
			constexpr auto chunk(SubRng&& subrng) const& noexcept(
				noexcept(m_replacer(tc::as_const(*std::declval<replacer_sink_t<Sink, SubRng>&>().m_it), tc::sink_ref(std::declval<replacer_sink_t<Sink, SubRng>&>()) /*MAYTHROW*/)) &&
				noexcept(std::declval<replacer_sink_t<Sink, SubRng>&>().template SinkUnreplaced<false>())
			) {
				replacer_sink_t<Sink, SubRng> rs(m_sink, tc_move_if_owned(subrng));
				for(auto const itEnd = tc::end(rs.m_subrng); rs.m_it != itEnd; ) {
					if(auto const oboc = m_replacer(tc::as_const(*rs.m_it), tc::sink_ref(rs) /*MAYTHROW*/)) {
						 // m_replacer can only break if sink broke on generated replacement.
						_ASSERT( tc::continue_ == *oboc || rs.m_it == rs.m_itUnreplacedStart );
						tc_return_if_break( *oboc );
						tc_return_if_break( rs.template SinkUnreplaced<false>() ); // Sink preceding not replaced elements if m_replacer did non generate replacement but skipped *it. MAYTHROW
						rs.m_itUnreplacedStart = ++rs.m_it; // Skip current element
					} else {
						++rs.m_it;
					}
				}
				return rs.template SinkUnreplaced<false>(); // MAYTHROW
			}
		};

		template<typename Replacer, typename Sink>
		struct flush_replacer final {
			constexpr static tc::constant<tc::continue_> impl(Replacer&, Sink&) noexcept { return {}; }
		};

		template<typename Replacer, typename Sink>
			requires requires(Replacer& replacer, Sink& sink) { replacer.flush(sink); }
		struct flush_replacer<Replacer, Sink> final {
			constexpr static auto impl(Replacer& replacer, Sink& sink) noexcept(noexcept(replacer.flush(sink))) {
				return tc_internal_continue_if_not_break(replacer.flush(sink));
			}
		};

		template<typename Rng, typename FnReplacer>
		struct [[nodiscard]] replace_range_adaptor final {
		private:
			tc::reference_or_value<Rng> m_rng;
			static_assert(tc::decayed<FnReplacer>);
			FnReplacer m_fnreplacer;

			using Replacer = decltype(std::declval<FnReplacer const&>()());

		public:
			template<typename RngRef, typename FnReplacerRef>
			constexpr replace_range_adaptor(RngRef&& rng, FnReplacerRef&& fnReplacer) noexcept
				: m_rng(tc::aggregate_tag, tc_move_if_owned(rng))
				, m_fnreplacer(tc_move_if_owned(fnReplacer))
			{}

			template<typename Sink> requires tc::has_for_each<Rng const&, replace_range_sink<Replacer, Sink>>
			constexpr auto operator()(Sink sink) const& noexcept(
				noexcept(tc::for_each(*m_rng, replace_range_sink<Replacer, Sink>{tc::as_lvalue(m_fnreplacer()), sink})) &&
				noexcept(flush_replacer<Replacer, Sink>::impl(tc::as_lvalue(m_fnreplacer()), sink))
			) {
				auto&& replacer = m_fnreplacer(); // reference or value
				tc_return_break_or_continue(
					(tc::for_each(*m_rng, replace_range_sink<Replacer, Sink>{replacer, sink}))
					((flush_replacer<Replacer, Sink>::impl(replacer, sink)))
				);
			}

			template<typename Self, std::enable_if_t<tc::reference_derived_from<Self, replace_range_adaptor>>* = nullptr> // use terse syntax when Xcode supports https://cplusplus.github.io/CWG/issues/2369.html
			friend auto range_output_t_impl(Self const& self) TC_UNEVALUATED -> tc::range_output_t<decltype(*self.m_rng)> {}
		};
	}

	template<typename Rng, typename FnReplacer>
	constexpr tc::no_adl::replace_range_adaptor<Rng, tc::decay_t<FnReplacer>> replace_range(Rng&& rng, FnReplacer&& fnReplacer) noexcept {
		return {tc_move_if_owned(rng), tc_move_if_owned(fnReplacer)};
	}

	namespace replace_detail::no_adl {
		template<typename Sink>
		struct SFnSinkReplacement final {
			Sink&& m_sink;
			template<typename Rng>
			constexpr auto operator()(Rng&& rngReplace) && return_MAYTHROW(
				tc::for_each(tc_move_if_owned(rngReplace), tc_move_if_owned(m_sink))
			)
		};

		template<typename FnReplacement>
		struct SFnReplacer final { // MSVC workaround: not a lambda for shorter symbol names
			FnReplacement m_fnReplacement;

			struct SReplacer final { // MSVC workaround: not a lambda for shorter symbol names
				FnReplacement const& m_fnReplacement;
				constexpr auto operator()(auto&& elem, auto&& sinkReplacement) const& return_MAYTHROW(
					tc::optional_transform(
						m_fnReplacement(tc_move_if_owned(elem)),
						SFnSinkReplacement<decltype(sinkReplacement)>{tc_move_if_owned(sinkReplacement)}
					)
				)
			};

			constexpr auto operator()() const& noexcept {
				return SReplacer{m_fnReplacement};
			}
		};

		template<typename T, typename RngReplacement>
		struct SFnRngReplacer { // MSVC workaround: not a lambda for shorter symbol names
			T m_t;
			RngReplacement m_rngReplacement;

			constexpr auto operator()(auto const& elem) const& noexcept {
				return tc::equal_to(elem, m_t) ? tc::make_optional_reference_or_value(*m_rngReplacement) : std::nullopt;
			}
		};
	}

	template<typename Rng, typename FnReplacement>
	constexpr auto replace_with_range(Rng&& rng, FnReplacement&& fnReplacement) noexcept {
		return tc::replace_range(tc_move_if_owned(rng), replace_detail::no_adl::SFnReplacer{tc_move_if_owned(fnReplacement)});
	}
	
	template<typename Rng, typename T, typename RngReplacement>
	auto replace_with_range(Rng&& rng, T&& t, RngReplacement&& rngReplacement) noexcept {
		return tc::replace_with_range(tc_move_if_owned(rng), replace_detail::no_adl::SFnRngReplacer{tc_move_if_owned(t), tc::make_reference_or_value(tc_move_if_owned(rngReplacement))});
	}

	namespace replace_detail::no_adl {
		template< typename Pred, typename T >
		struct replace_if final {
		private:
			TC_NO_UNIQUE_ADDRESS tc::decay_t<Pred> m_pred;
			tc::decay_t<T> m_t;

		public:
			constexpr replace_if(Pred&& pred, T&& t) noexcept
				: m_pred(tc_move_if_owned(pred))
				, m_t(tc_move_if_owned(t))
			{}

			template <typename S>
			constexpr decltype(auto) operator()(S&& s) const& return_MAYTHROW(
				tc_conditional_rvalue_as_ref(tc_invoke(m_pred, s), m_t, tc_move_if_owned(s))
			)
		};
	}

	template<typename Rng, typename Pred, typename T>
	constexpr auto replace_if(Rng&& rng, Pred&& pred, T&& t) noexcept {
		if constexpr( tc::range_with_iterators<Rng> ) {
			return tc::transform(tc_move_if_owned(rng), replace_detail::no_adl::replace_if<Pred,T>(tc_move_if_owned(pred),tc_move_if_owned(t)));
		} else {
			return tc::replace_with_range(
				tc_move_if_owned(rng),
				[pred=tc::decay_copy(tc_move_if_owned(pred)), rngReplacement=tc::single(tc_move_if_owned(t))](auto const& elem) noexcept {
					return pred(elem) ? std::addressof(rngReplacement) : nullptr;
				}
			);
		}
	}

	namespace replace_detail::no_adl {
		template<typename S>
		struct SPred { // MSVC workaround: not a lambda for shorter symbol names
			S m_s;
			constexpr auto operator()(auto const& _) const& noexcept {
				return tc::equal_to(_, m_s);
			}
		};
	}

	template<typename Rng, typename S, typename T>
	constexpr auto replace(Rng&& rng, S&& s, T&& t) noexcept {
		return tc::replace_if( tc_move_if_owned(rng), replace_detail::no_adl::SPred{tc_move_if_owned(s)}, tc_move_if_owned(t) );
	}

	template <typename Rng, typename Pred, typename T>
	constexpr Rng& replace_if_inplace(Rng& rng, Pred pred, T const& t) noexcept {
		for_each(rng, [&](auto&& v) noexcept {
			if (pred(tc::as_const(v))) {
				v = t;
			}
		});
		return rng;
	}

	template<typename Rng, typename S, typename T>
	constexpr Rng& replace_inplace(Rng& rng, S&& s, T const& t) noexcept {
		return tc::replace_if_inplace( rng, replace_detail::no_adl::SPred<S&>{s}, t );
	}

	template <typename Container, typename RngPattern, typename RngReplacement>
	Container& replace_subrange_with_range_inplace(Container& container, RngPattern&& rngPattern, RngReplacement&& rngReplacement) noexcept {
		static_assert(tc::use_iter_move_on_xvalue_dereference_index<Container>, "Container must have ownership over the elements to replace them");
		_ASSERT(!tc::empty(rngPattern));

		auto const rngFirstMatch = tc::search_first<tc::return_view_or_empty>(container, rngPattern);
		if (!tc::empty(rngFirstMatch)) {
			auto const nPattern = tc::size_linear(rngPattern);
			auto const nReplacement = tc::size_linear(rngReplacement);
			if (nReplacement == nPattern) { // container stays the same size
				auto const itEnd = tc::end(container);
				auto it = tc::begin(rngFirstMatch);
				do {
					it = std::ranges::copy(tc::begin(rngReplacement), tc::end(rngReplacement) /* note: std::end is wrong for strings */, it).out;
					it = tc::search_first<tc::return_border_before_or_end>(tc::slice(it, itEnd), rngPattern);
				} while (it != itEnd);
			} else if (nReplacement < nPattern) { // container only shrinks
				auto itWrite = tc::begin(rngFirstMatch);
				for (auto itRead = tc::end(rngFirstMatch);;) {
					itWrite = std::ranges::copy(tc::begin(rngReplacement), tc::end(rngReplacement) /* note: std::end is wrong for strings */, itWrite).out;

					auto const rngRemaining = tc::drop(container, itRead);
					auto const rngMatch = tc::search_first<tc::return_view_or_empty>(rngRemaining, rngPattern);
					if (tc::empty(rngMatch)) {
						itWrite = std::ranges::move(tc::begin(rngRemaining), tc::end(rngRemaining), itWrite).out;
						break;
					}
					itWrite = std::ranges::move(tc::begin(rngRemaining), tc::begin(rngMatch), itWrite).out;
					itRead = tc::end(rngMatch);
				}
				tc::take_inplace(container, itWrite);
			} else { // container also grows
				auto const fnImpl = [&](Container&& contOriginal, auto rngFirstMatch) noexcept {
					tc::assign(container);
					tc::cont_reserve(container, tc::size(contOriginal) + (nReplacement - nPattern) /* at least one replacement */);
					tc::append(container, tc::transform(tc::take(contOriginal, tc::begin(rngFirstMatch)), tc_fn(tc_move_always)));

					for (auto itRead = tc::end(rngFirstMatch);;) {
						tc::append(container, rngReplacement);

						auto const rngRemaining = tc::drop(contOriginal, itRead);
						auto const rngMatch = tc::search_first<tc::return_view_or_empty>(rngRemaining, rngPattern);
						if (tc::empty(rngMatch)) {
							tc::append(container, tc::transform(rngRemaining, tc_fn(tc_move_always)));
							break;
						}
						tc::append(container, tc::transform(tc::take(rngRemaining, tc::begin(rngMatch)), tc_fn(tc_move_always)));
						itRead = tc::end(rngMatch);
					}
				};
				if constexpr (tc::stable_index_on_move<Container>) {
					fnImpl(tc::decay_copy(tc_move_always(container)), rngFirstMatch);
				} else {
					auto const nPrefix = tc::size_linear(tc::slice(tc::begin(container), tc::begin(rngFirstMatch)));
					auto contOriginal = tc_move_always(container);
					fnImpl(tc_move(contOriginal), tc::linear_slice_by_interval(contOriginal, tc::interval(nPrefix, nPrefix + nPattern)));
				}
			}
		}
		return container;
	}
}

