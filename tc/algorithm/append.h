// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../base/construction_restrictiveness.h"
#include "../base/inside_unwinding.h"

#include "../container/container_traits.h"
#include "../container/insert.h"
#include "../container/cont_reserve.h"
#include "../container/container.h"
#include "../container/string.h"
#include "../string/convert_enc.h"

#include "../range/subrange.h"
#include "../range/transform.h"
#include "../range/repeat_n.h"
#include "../range/concat_adaptor.h"

namespace tc {
	using stream_pos_offset = std::uint32_t;

	namespace append_detail {
		TC_DECLARE_TMPL_FUNC_WITH_CUSTOMIZATIONS(append)

		namespace append_default {
			template<typename Cont, typename Rng>
			TC_DEBUGINLINE constexpr auto append_impl(Cont& cont, Rng&& rng, tc::unused /*bReserved*/) return_decltype_MAYTHROW(
				tc::append_detail::append(cont, tc_move_if_owned(rng))
			)
		}
		TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(append)

		namespace append_single_default {
			template<typename Cont, typename T, typename Reserved>
			consteval auto TargetType() noexcept {
				static_assert(tc::is_constant_true<Reserved> || tc::is_constant_false<Reserved>);
				if constexpr(requires { tc::append_detail::append(std::declval<Cont&>(), tc::single(std::declval<T>()), Reserved()); }) {
					return std::type_identity<T&&>();
				} else if constexpr(requires { requires tc::safely_convertible_to<T&&, typename Cont::value_type>; }) {
					return std::type_identity<typename Cont::value_type>();
				}
			}

			template<typename Cont, typename T, typename Reserved>
			constexpr auto append_single_impl(Cont& cont, T&& t, Reserved) return_decltype_MAYTHROW(
				tc::append_detail::append(
					cont,
					tc::single(static_cast<decltype(TargetType<Cont, T, Reserved>())::type>(
						tc_move_if_owned(t)
					)),
					Reserved()
				)
			)
		}
		TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(append_single)
		TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(append_reserve)

		namespace append_reserve_adl {
			template<tc::appendable_sequence_container Cont, typename Rng> requires tc::has_mem_fn_reserve<Cont> && tc::has_size<Rng const&>
			constexpr void append_reserve_impl(adl_tag_t, Cont& cont, Rng const& rng) noexcept {
				tc::cont_reserve(cont, tc::size(cont) + tc::size(rng));
			}
		}

		namespace append_single_adl {
			template<typename Cont, typename T TC_REQUIRES_CWG2369_WORKAROUND(tc::appendable_sequence_container<Cont>)
			TC_DEBUGINLINE constexpr auto append_single_impl(adl_tag_t, Cont& cont, T&& t, tc::unused /*bReserved*/) return_decltype_MAYTHROW(
				tc::cont_emplace_back<tc::return_void>(cont, tc_move_if_owned(t))
			)
		}

		namespace append_adl {
			template<typename Cont, tc::range_of<typename Cont::value_type> Rng>
				requires (!tc::prefers_for_each<Rng>) // it might be more efficient to append by ranges than by iterators
			constexpr void append_impl(adl_tag_t, Cont& cont, Rng&& rng, tc::constant<true> /*bReserved*/) noexcept(tc::nothrow_range_of<Rng, typename Cont::value_type>) {
				if constexpr(requires { tc::as_span(rng); }) {
					// Correctly handles string literals. In constrast to tc::end, std::end and std::ranges::end consider the 0-terminator to be an element of the range.
					NOBADALLOC(cont.append_range(tc::as_span(rng)));
				} else if constexpr (std::ranges::sized_range<Rng>) {
					NOBADALLOC(cont.append_range(tc_move_if_owned(rng)));
				} else {
					// `tc::iota` is not `std::ranges::sized_range` as it is only `std::input_range`, but `tc::size` works.
					// Likewise, some range adaptors return an integral_constant from `.size()` which isn't allowed by `std::ranges::size` either.
					NOBADALLOC(cont.append_range(std::ranges::subrange(tc::begin(rng), tc::end(rng), tc::size(rng))));
				}
			}
		}

		template<typename T, typename Cont>
		concept incompatible_char_type = tc::char_like<T> && tc::char_like<typename Cont::value_type> && !tc::safely_convertible_to<T&&, typename Cont::value_type>;

		template<typename Rng, typename Cont>
		concept conv_enc_needed = incompatible_char_type<tc::range_value_t<Rng>, Cont> && tc::range_with_iterators<Rng>;

		template<typename Rng, typename Cont>
		concept has_append_reserve = requires {
			tc::append_detail::append_reserve(std::declval<Cont&>(), std::declval<Rng&>());
		};

		namespace append_stream_pos_table_default {
			template<typename Cont>
			auto append_stream_pos_table_impl(Cont& cont, std::size_t const nEntries) MAYTHROW {
				struct stream_pos_writer final {
				private:
					Cont& m_cont;
					decltype(tc::size_raw(m_cont)) m_pos;

					void mark(tc::stream_pos_offset posoffset) & noexcept {
						std::ranges::copy(tc::as_blob(posoffset), tc::begin(m_cont) + m_pos);
						m_pos += sizeof(tc::stream_pos_offset);
					}

				public:
					explicit stream_pos_writer(Cont& cont) noexcept
						: m_cont(cont)
						, m_pos(tc::size_raw(m_cont))
					{}

					void mark() & noexcept {
						// The offset is counted from _after_ the written offset.
						mark(tc::make<tc::stream_pos_offset>(tc::size_raw(m_cont) - m_pos - sizeof(tc::stream_pos_offset)));
					}

					void mark_null() & noexcept {
						mark(std::numeric_limits<tc::stream_pos_offset>::max());
					}

					void write_marks() const& noexcept {}
				};
				stream_pos_writer streamposwriter(cont);
				tc::cont_extend(cont, tc::size(cont) + sizeof(tc::stream_pos_offset) * nEntries, boost::container::default_init);
				return streamposwriter;
			}
		}
		TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(append_stream_pos_table)
	}

	namespace no_adl {
		template< typename Cont, bool c_bReserved = false>
		struct [[nodiscard]] appender_t {
			static_assert(std::same_as<Cont, std::remove_cvref_t<Cont>>);
			using guaranteed_break_or_continue = tc::constant<tc::continue_>;
			Cont& m_cont;

			template<typename T>
			TC_DEBUGINLINE constexpr void operator()(T&& t) const& code_return_requires_MAYTHROW(
				static_assert(!tc::append_detail::incompatible_char_type<T, Cont>),
				tc::append_detail::append_single(m_cont, tc_move_if_owned(t), tc::constant<c_bReserved>())
			)

			constexpr void chunk(tc::append_detail::conv_enc_needed<Cont> auto&& rng) const& noexcept(
				noexcept(tc::for_each(tc::convert_enc<typename Cont::value_type>(tc_move_if_owned(rng)), *this))
			) {
				// In general, we prefer tc::convert_enc on leaf ranges because correct encoding conversion of, e.g., concat(rng1, rng2)
				// needs to consider the case of a codepoint that consists of code units from both ranges.
				// In the usual case of concatenating actual strings this introduces unnecessary inefficiencies.
				static_assert(!c_bReserved, "Automatic encoding conversion failed. Use explicit tc::convert_enc!");
				tc::for_each(tc::convert_enc<typename Cont::value_type>(tc_move_if_owned(rng)), *this);
			}

			template<TC_ENABLE_SFINAE, typename Rng TC_REQUIRES_CWG2369_WORKAROUND(!tc::append_detail::conv_enc_needed<Rng, Cont> && !c_bReserved && tc::append_detail::has_append_reserve<Rng, Cont>)
			constexpr auto chunk(Rng&& rng) const& return_decltype_MAYTHROW(
				tc::append_detail::append_reserve(m_cont, rng),
				tc::implicit_cast<void>(tc::for_each(tc_move_if_owned(rng), TC_SFINAE_TYPE(appender_t<Cont, /*c_bReserved*/true>){m_cont}))
			)

			template<typename Rng TC_REQUIRES_CWG2369_WORKAROUND(!tc::append_detail::conv_enc_needed<Rng, Cont> && (c_bReserved || !tc::append_detail::has_append_reserve<Rng, Cont>))
			TC_DEBUGINLINE constexpr auto chunk(Rng&& rng) const& return_decltype_MAYTHROW(
				tc::append_detail::append(m_cont, tc_move_if_owned(rng), tc::constant<c_bReserved>())
			)

			auto write_stream_pos(std::size_t const nEntries) const& MAYTHROW {
				return tc::append_detail::append_stream_pos_table(m_cont, nEntries); // MAYTHROW
			}
		};
	}
	using no_adl::appender_t;

	template<typename Rng, typename Cont>
	concept appendable = tc::has_for_each<Rng, tc::appender_t<Cont>>;

	// Disallow 0 == sizeof...(Rng), so that overload taking single argument tc::tuple<Cont, Rng...> is rejected
	template< typename RangeReturn = tc::return_void, typename Cont, tc::appendable<Cont> Rng>
	constexpr decltype(auto) append(Cont& cont, Rng&& rng) noexcept(noexcept(tc::for_each(tc_move_if_owned(rng), tc::appender_t<Cont>{cont}))) {
		static_assert( !std::is_const<Cont>::value, "Cannot append to const container" );

		if constexpr( !tc::range_with_iterators<Cont> || (
			std::same_as<RangeReturn, tc::return_void> &&
			noexcept(tc::for_each(tc_move_if_owned(rng), tc::appender_t<Cont>{cont}))
		) ) {
			static_assert( std::same_as<RangeReturn, tc::return_void>, "RangeReturn not supported, if appending to stream." );

			tc::for_each(tc_move_if_owned(rng), tc::appender_t<Cont>{cont});
		} else if constexpr( tc::has_mem_fn_reserve<Cont> ) { // intent is to check if iterator is stable
			auto const nOffset = tc::size_raw(cont);
			try {
				tc::for_each(tc_move_if_owned(rng), tc::appender_t<Cont>{cont});
				if constexpr( !std::same_as<RangeReturn, tc::return_void> ) {
					return RangeReturn::pack_border(
						tc::begin_next<tc::return_border>(cont, nOffset),
						cont
					);
				}
			} catch (...) {
				tc::take_first_inplace(cont, nOffset);
				throw;
			}
		} else {
			// assume iterators are stable to get iterator to first inserted element
			auto const it = tc::back<tc::return_element_or_null>(cont);
			auto const FirstAppendedElement = [&]() noexcept {
				return it ? tc::next(it) : tc::begin(cont);
			};
			try {
				tc::for_each(tc_move_if_owned(rng), tc::appender_t<Cont>{cont}); // MAYTHROW
				if constexpr( !std::same_as<RangeReturn, tc::return_void> ) {
					return RangeReturn::pack_border(FirstAppendedElement(), cont);
				}
			} catch (...) {
				tc::take_inplace(cont, FirstAppendedElement());
				throw;
			}
		}
	}

	// Disallow 0 == sizeof...(Rng), so that overload taking single argument tc::tuple<Cont, Rng...> is rejected
	template< typename RangeReturn = tc::return_void, typename Cont, tc::appendable<std::remove_reference_t<Cont>>... Rng> requires (0 < sizeof...(Rng))
	constexpr decltype(auto) append(Cont&& cont, Rng&&... rng) code_return_MAYTHROW(
		static_assert( !tc::range_with_iterators<Cont> || std::is_lvalue_reference<Cont>::value, "Append to rvalue intentional?" );,
		tc::append<RangeReturn>(cont, tc::concat(tc_move_if_owned(rng)...))
	)

	namespace no_adl {
		template<typename Cont, typename Rng>
		struct append_on_dtor_t final : tc::noncopyable, tc::inside_unwinding {
			tc::ptr<Cont> m_ocont;
			tc::reference_or_value<Rng> m_rng;

			append_on_dtor_t(Cont& cont, Rng&& rng) noexcept
				: m_ocont(cont)
				, m_rng(tc::aggregate_tag, tc_move_if_owned(rng))
			{}

			append_on_dtor_t(append_on_dtor_t&& other) noexcept
				: m_ocont(tc_move(other).m_ocont)
				, m_rng(tc_move(other).m_rng)
			{
				other.m_ocont = std::nullopt;
			}
			TC_ASSIGN_BY_RENEW(append_on_dtor_t, append_on_dtor_t&&);

			~append_on_dtor_t() MAYTHROW {
				if(m_ocont && !inside_stack_unwinding()) {
					tc::append(*m_ocont, *tc_move(m_rng)); // MAYTHROW
				}
			}
		};
	}

	template<typename Cont, tc::appendable<Cont> Rng>
	TC_DEBUGINLINE constexpr decltype(auto) make_append_on_dtor(Cont& cont, Rng&& rng) MAYTHROW {
		return no_adl::append_on_dtor_t<Cont, Rng>(cont, tc_move_if_owned(rng));
	}

	namespace no_adl {
		template<typename TTarget, typename... Args>
		struct [[nodiscard]] safe_lazy_make final : tc::nonmovable {
			tc::tuple<tc::reference_or_value<Args>...> m_tuple;
			// std::remove_cv affects only values and leaves const/volatile references untouched, which is what we want.
			TC_DEBUGINLINE constexpr operator TTarget() && return_MAYTHROW(
				tc_apply(tc::fn_make<std::remove_cv_t<TTarget>>(), tc::tuple_transform(tc_move(m_tuple), tc::fn_indirection()))
			)
		};

		template <typename TTarget, typename... Args>
		struct is_value_safely_constructible<TTarget, safe_lazy_make<TTarget, Args...>&&> : tc::constant<true> {};
	}

	template<typename T, typename... Args> requires tc::makeable_from<T, Args&&...>
	TC_DEBUGINLINE constexpr tc::no_adl::safe_lazy_make<T, Args...> safe_lazy_make(Args&&... args) noexcept {
		return {{}, {{ {{tc::aggregate_tag, tc_move_if_owned(args)}}...}}};
	}

	namespace make_container_detail {
		template<typename TTarget, typename Rng0, typename... RngN>
		concept use_ctor=
			tc::derived_from<std::remove_cvref_t<Rng0>, TTarget> &&
			(
				0==sizeof...(RngN) ||
				(!std::is_reference<Rng0>::value && !std::is_const<Rng0>::value)
			);

		template<typename Cont, typename Rng>
		concept nonmovable_use_ctor=
			tc::has_size<Rng> // if __cpp_lib_containers_ranges is not supported, an extra iteration to get the size is needed for non random access range
			&& tc::safely_convertible_to<std::iter_reference_t<tc::iterator_t<Rng>>&&, typename Cont::value_type> // container-compatible-range required by ctor from range. convertible is required.
			&& requires { Cont(std::from_range, std::declval<Rng>()); } // ctors may not be inherited in derived class
		;
	}

	namespace make_adl {
		template<tc::appendable_sequence_container TTarget, typename Rng0, tc::appendable<TTarget>... RngN>
			requires make_container_detail::use_ctor<TTarget, Rng0, RngN...>
		constexpr TTarget make_impl(adl_tag_t, std::type_identity<TTarget>, Rng0&& rng0, RngN&&... rngN) noexcept(
			tc::nothrow_constructible_from<TTarget, Rng0&&> &&
			(
				0==sizeof...(RngN) ||
				noexcept(tc::append(std::declval<TTarget&>(), tc_move_if_owned(rngN)...))
			)
		) {
			if constexpr(0<sizeof...(RngN)) {
				TTarget cont=tc_move_if_owned(rng0);
				tc::append(cont, tc_move_if_owned(rngN)...);
				return cont;
			} else {
				return tc_move_if_owned(rng0);
			}
		}

		template<tc::appendable_sequence_container TTarget, tc::appendable<TTarget> Rng0, tc::appendable<TTarget>... RngN>
			requires (!make_container_detail::use_ctor<TTarget, Rng0, RngN...>)
		constexpr TTarget make_impl(adl_tag_t, std::type_identity<TTarget>, Rng0&& rng0, RngN&&... rngN) noexcept(
			noexcept(tc::append(std::declval<TTarget&>(), tc_move_if_owned(rng0), tc_move_if_owned(rngN)...))
		) {
			TTarget cont;
			tc::append(cont, tc_move_if_owned(rng0), tc_move_if_owned(rngN)...);
			return cont;
		}

		namespace detail {
			template<typename Cont, typename Rng>
			TC_DEBUGINLINE constexpr auto to_nonmovable_vector_impl(Rng&& rng) noexcept(tc::nothrow_range_of<Rng, typename Cont::value_type>) {
				if constexpr (std::ranges::sized_range<Rng>) {
					return NOBADALLOC(Cont(std::from_range, tc_move_if_owned(rng)));
				} else {
					// `tc::iota` is not `std::ranges::sized_range` as it is only `std::input_range`, but `tc::size` works.
					// Likewise, some range adaptors return an integral_constant from `.size()` which isn't allowed by `std::ranges::size` either.
					return NOBADALLOC(Cont(std::from_range, std::ranges::subrange(tc::begin(rng), tc::end(rng), tc::size(rng))));
				}
			}

			template<typename Cont, typename Rng>
			TC_DEBUGINLINE constexpr decltype(auto) reluctant_transform(Rng&& rng) noexcept {
				if constexpr (tc::make_container_detail::nonmovable_use_ctor<Cont, Rng>) {
					return tc_move_if_owned(rng);
				} else {
					return tc::transform(tc_move_if_owned(rng), tc_fn_raw(tc::safe_lazy_make<typename Cont::value_type>));
				}
			}
		}

		// make to std::vector of nonmovable type
		template<tc::instance_or_derived<std::vector> Cont, tc::range_with_iterators Rng> requires
			(!std::is_move_constructible<typename Cont::value_type>::value) &&
			tc::makeable_from<typename Cont::value_type, std::iter_reference_t<tc::iterator_t<Rng>>> &&
			tc::make_container_detail::nonmovable_use_ctor<Cont, decltype(detail::reluctant_transform<Cont>(std::declval<Rng>()))>
		TC_DEBUGINLINE constexpr auto make_impl(adl_tag_t, std::type_identity<Cont>, Rng&& rng) return_MAYTHROW(
			detail::to_nonmovable_vector_impl<Cont>(detail::reluctant_transform<Cont>(tc_move_if_owned(rng)))
		)
	}

	template<template<typename...> typename TCont, typename... Rng,
		// TODO CWG2369: use requires
		std::enable_if_t<tc::appendable_sequence_container<TCont<tc::range_value_t<decltype(tc::concat(std::declval<Rng>()...))>>>>* = nullptr
	>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto make(Rng&&... rng) code_return_requires_MAYTHROW(
		static_assert(std::same_as<typename TCont<tc::range_value_t<decltype(tc::concat(std::declval<Rng>()...))>>::value_type, tc::range_value_t<decltype(tc::concat(std::declval<Rng>()...))>>),
		tc::make<TCont<tc::range_value_t<decltype(tc::concat(tc_move_if_owned(rng)...))>>>(tc_move_if_owned(rng)...)
	)
}
