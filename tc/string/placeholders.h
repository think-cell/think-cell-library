// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once
//#include "_Str.h"
#include "named.h"
#include "char.h"
#include "spirit.h"
#include "../range/replace.h"
#include "../container/cont_algorithm.h"

namespace tc {
	namespace no_adl {
		template<typename Tuple>
		struct init_tuple {
			template<typename Arg>
			Tuple operator()(Arg&& arg) noexcept {
				return {tc_move_if_owned(arg)};
			}
		};

		template<>
		struct init_tuple<tc::tuple<>> {
			template<typename Arg>
			tc::tuple<> operator()(Arg&&) noexcept {
				return {};
			}
		};
	}

	template<template<typename> typename Pred, typename... Ts>
	auto filtered_forward_as_tuple(Ts&& ... ts) noexcept {
		return tc::tuple_cat(
			no_adl::init_tuple<
				std::conditional_t<
					Pred<Ts&&>::value,
					tc::tuple<Ts&&>, 
					tc::tuple<>
				>
			>{}(tc_move_if_owned(ts))...
		);
	};

	template<typename T>
	constexpr bool is_valid_named_key_char(T t) noexcept {
		/*all non-control ascii chars except "{|}~"*/
		return tc::char_ascii(' ')<=t && t<=tc::char_ascii('z');
	}

	inline constexpr std::size_t nNamedArgMaxKeyLen = 63;

	namespace placeholder_detail {
		template<typename Arg>
		using dereference_t = decltype(*std::declval<Arg>());

		template<typename Rng, typename T, typename SinkReplacement>
		using noexcept_convert_sinkable = tc::constant<noexcept(tc::for_each(tc::convert_enc<T>(std::declval<Rng const&>()), std::declval<SinkReplacement&>()))>;

		template<typename NamedArg>
		using named_replace_t = boost::mp11::mp_second<typename tc::is_instance_a<std::remove_reference_t<decltype(std::declval<NamedArg>())>, tc::no_adl::named>::arguments>;
	}

	namespace no_adl {
		template<typename TupleArgPositional, typename TupleArgNamed>
		struct placeholder_replacer final {
		private:
			template<typename T, typename SinkReplacement>
			using breakorcontinue_t = tc::common_type_t<
				decltype(tc::for_each(std::declval<tc::span<T const> const&>(), std::declval<SinkReplacement&>())),
				tc::constant<tc::continue_>
			>;

		public:
			template<tc::char_like T, typename SinkReplacement>
			std::optional<breakorcontinue_t<T, SinkReplacement>> operator()(T const& t, SinkReplacement sinkReplacement) & noexcept(
				noexcept(flush<T>(tc_move(sinkReplacement))) &&
				boost::mp11::mp_all_of<
					tc::mp_transform<tc::placeholder_detail::dereference_t, TupleArgPositional>,
					boost::mp11::mp_bind_back<tc::placeholder_detail::noexcept_convert_sinkable, T, SinkReplacement>::template fn
				>::value &&
				boost::mp11::mp_all_of<
					tc::mp_transform<tc::placeholder_detail::named_replace_t, tc::mp_transform<tc::placeholder_detail::dereference_t, TupleArgNamed>>,
					boost::mp11::mp_bind_back<tc::placeholder_detail::noexcept_convert_sinkable, T, SinkReplacement>::template fn
				>::value
			) {
				breakorcontinue_t<T, SinkReplacement> boc;
				if(tc::char_ascii('{') == t) {
					tc_scope_exit { tc::cont_emplace_back(m_str, '{'); };
					return flush<T>(tc_move(sinkReplacement)); // MAYTHROW
				} else if(1<=tc::size(m_str) &&	!m_str.full() && tc::is_valid_named_key_char(t)) {
					tc::cont_emplace_back(m_str, t);
					return tc::constant<tc::continue_>();
				} else if(
					tc::char_ascii('}') == t &&
					2 <= tc::size(m_str) &&
					(
						[&]() MAYTHROW {
							if constexpr(0 < tc::constexpr_size<TupleArgPositional>()) {
								return tc::parse(tc::begin_next<tc::return_drop>(m_str), (x3::uint_parser<std::size_t>() > x3::eoi)[([&](auto const& ctx) MAYTHROW {
									if(x3::_attr(ctx) < tc::constexpr_size<TupleArgPositional>()) {
										tc::invoke_with_constant<std::make_index_sequence<tc::constexpr_size<TupleArgPositional>()>>(
											[&](auto const nIndex) MAYTHROW {
												boc = tc::for_each(tc::convert_enc<T>(*tc::at<nIndex>(m_tupleargPositional)), sinkReplacement); // MAYTHROW
											},
											x3::_attr(ctx)
										);
										return;
									}
									x3::_pass(ctx) = false;
								})]);
							} else {
								return false;
							}
						}()
						||
						tc::any_of(m_tupleargNamed, [&](auto const& namedarg) MAYTHROW {
							static_assert(tc::size(std::remove_reference_t<decltype(*namedarg)>::c_strName)<=tc::nNamedArgMaxKeyLen, "named key is too long");
							static auto constexpr fn_valid_named_key_char = tc_fn(tc::is_valid_named_key_char); // clang workaround
							static_assert(tc::all_of(std::remove_reference_t<decltype(*namedarg)>::c_strName, fn_valid_named_key_char), "named key contains invalid character");
							if(tc::equal(namedarg->c_strName, tc::begin_next<tc::return_drop>(m_str))) {
								boc = tc::for_each(tc::convert_enc<T>(namedarg->m_t), sinkReplacement); // MAYTHROW
								return true;
							} else {
								return false;
							}
						})
					)
				) {
					tc::assign(m_str);
					return boc;
				} else {
					tc_return_if_break( flush<T>(tc_move(sinkReplacement)) ); // MAYTHROW
					return std::nullopt;
				}
			}

		private:
			template<tc::char_like T, typename SinkReplacement>
			breakorcontinue_t<T, SinkReplacement> flush(SinkReplacement&& sinkReplacement) & noexcept(noexcept(tc::for_each(m_str, tc_move_if_owned(sinkReplacement)))) {
				if( !tc::empty(m_str) ) {
					tc_scope_exit { tc::assign(m_str); };
					return tc::for_each(m_str, tc_move_if_owned(sinkReplacement)); // MAYTHROW
				} else {
					return tc::constant<tc::continue_>();
				}
			}
		public:
			TupleArgPositional const& m_tupleargPositional;
			TupleArgNamed const& m_tupleargNamed;
			tc::inplace_vector<tc::char_ascii, tc::nNamedArgMaxKeyLen+1> m_str;
		};
	}

	template<typename T>
	using is_positional = std::negation<tc::is_named<T>>;

	namespace ui {
		namespace SAttributedString_adl {
			struct SAttributedString;
		}
		using SAttributedString_adl::SAttributedString;
	}

	namespace placeholders_detail::no_adl {
		template<typename TupleargPositional, typename TupleargNamed>
		struct FnReplacer /*not final*/ { // MSVC workaround: not a lambda for shorter symbol names
			TupleargPositional m_tupleargPositional;
			TupleargNamed m_tupleargNamed;

			TC_DEBUGINLINE constexpr auto operator()() const& noexcept {
				return tc::no_adl::placeholder_replacer<TupleargPositional, TupleargNamed>{m_tupleargPositional, m_tupleargNamed};
			}
		};
	}

	template <typename Rng>
	concept placeholders_range = std::same_as<Rng, std::remove_cvref_t<Rng>> && requires (Rng rng) {
		[]<typename Src, typename TupleargPositional, typename TupleargNamed>(
			tc::no_adl::replace_range_adaptor<Src, placeholders_detail::no_adl::FnReplacer<TupleargPositional, TupleargNamed>> const&
		) noexcept {}(rng);
	};

	template<typename Rng, typename... Args> requires (!tc::reference_derived_from<Rng, tc::ui::SAttributedString>)
	auto placeholders(Rng&& rng, Args&& ... args) noexcept {
		return tc::replace_range(tc_move_if_owned(rng), placeholders_detail::no_adl::FnReplacer{
			tc::tuple_transform(tc::filtered_forward_as_tuple<is_positional>(tc_move_if_owned(args)...), tc_fn(tc::make_reference_or_value)),
			tc::tuple_transform(tc::filtered_forward_as_tuple<tc::is_named>(tc_move_if_owned(args)...), tc_fn(tc::make_reference_or_value))
		});
	}
}
