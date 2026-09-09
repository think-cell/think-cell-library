// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../base/utility.h"

#include "../range/index_range.h"
#include "../range/meta.h"
#include "../tuple.h"
#include "../base/modified.h"
#include "../next.h"

#include "break_or_continue.h"


namespace tc {
	namespace no_adl {
		template<typename... T>
		struct common_type_break_or_continue;

		template<>
		struct common_type_break_or_continue<> final {
			using type = tc::constant<tc::continue_>;
		};

		template<typename... T>
		struct common_type_break_or_continue<tc::constant<tc::continue_>, T...> {
			using type = typename common_type_break_or_continue<T...>::type;
		};

		template<typename... T>
		struct common_type_break_or_continue<tc::constant<tc::break_>, T...> {
			using type = tc::constant<tc::break_>;
		};

		template<typename... T>
		struct common_type_break_or_continue<tc::break_or_continue, T...> {
			using type = std::conditional_t<
				std::same_as<tc::constant<tc::break_>, typename common_type_break_or_continue<T...>::type>,
				tc::constant<tc::break_>,
				tc::break_or_continue
			>;
		};
	}
	template<typename... T>
	using common_type_break_or_continue_t = typename no_adl::common_type_break_or_continue<T...>::type;

	template<typename Sink, typename Rng>
	concept has_mem_fn_chunk = requires { std::declval<Sink>().chunk(std::declval<Rng>()); };

	TC_DEFINE_MEM_FN(chunk);

	namespace void_generator_type_check_no_adl {
		template<typename BreakOrContinue, tc::break_or_continue>
		struct check_sink_result;

		template<typename BreakOrContinue>
		struct check_sink_result<BreakOrContinue, tc::continue_> {
			static_assert(
				!tc::either_of<BreakOrContinue, tc::break_or_continue, tc::constant<tc::break_>>,
				"Functor may return break_, but range does not support it."
			);
		};

		template<typename BreakOrContinue>
		struct check_sink_result<BreakOrContinue, tc::break_> {
			static_assert(
				std::same_as<BreakOrContinue, tc::constant<tc::break_>>,
				"Functor does not always break, but range does (broken range implementation)."
			);
		};

		template<tc::break_or_continue boc, typename Sink>
		struct verify_sink_result_impl final : Sink {
			static_assert(tc::decayed<Sink>);
			using guaranteed_break_or_continue = tc::constant<boc>;

			template<typename... Args, typename R = decltype(std::declval<Sink const&>()(std::declval<Args>()...))>
			TC_DEBUGINLINE constexpr tc::constant<boc> operator()(Args&&... args) const& noexcept(noexcept(
				tc::base_cast<Sink>(*this)(std::declval<Args&&>()...)
			)) {
				check_sink_result<R, boc>();
				tc::base_cast<Sink>(*this)(tc_move_if_owned(args)...); // MAYTHROW
				return {};
			}

			template<typename Rng> requires tc::has_mem_fn_chunk<Sink const&, Rng>
			TC_DEBUGINLINE constexpr tc::constant<boc> chunk(Rng&& rng) const& noexcept(noexcept(
				tc::base_cast<Sink>(*this).chunk(tc_move_if_owned(rng))
			)) {
				check_sink_result<decltype(tc::base_cast<Sink>(*this).chunk(tc_move_if_owned(rng))), boc>();
				tc::base_cast<Sink>(*this).chunk(tc_move_if_owned(rng)); // MAYTHROW
				return {};
			}
		};

		template<typename Sink>
		struct guaranteed_break_or_continue final {
			using type = tc::break_or_continue;
		};

		template<typename Sink> requires requires { typename std::remove_reference_t<Sink>::guaranteed_break_or_continue; }
		struct guaranteed_break_or_continue<Sink> final {
			using type = typename std::remove_reference_t<Sink>::guaranteed_break_or_continue;
		};
	}
	template<typename Sink>
	using guaranteed_break_or_continue_t = typename void_generator_type_check_no_adl::guaranteed_break_or_continue<Sink>::type;

	template<typename BreakOrContinue, typename Sink>
		requires tc::either_of<BreakOrContinue, tc::break_or_continue, tc::guaranteed_break_or_continue_t<Sink>>
	TC_DEBUGINLINE constexpr decltype(auto) verify_sink_result(Sink&& sink) noexcept {
		return tc_move_if_owned(sink);
	}

	template<typename BreakOrContinue, typename Sink>
	TC_DEBUGINLINE constexpr void_generator_type_check_no_adl::verify_sink_result_impl<BreakOrContinue::value, tc::decay_t<Sink>> verify_sink_result(Sink&& sink) noexcept {
		static_assert( std::same_as<guaranteed_break_or_continue_t<Sink>, tc::break_or_continue>, "Mismatch between range and sink result types (broken range implementation)." );
		return {tc_move_if_owned(sink)};
	}

	//-------------------------------------------------------------------------------------------------------------------------
	// for_each

	namespace for_each_adl {
		TC_DEFINE_ADL_TAG_TYPE(adl_tag)
	}
	template<typename> \
	void for_each_impl() noexcept; /*TODO c++20: workaround for c++17*/

	namespace for_each_detail {
		TC_DEFINE_ENUM(EOverload, eoverload, (CHUNK)(ADL)(INVOKERNG)(ADLTAG)(INDEX)(ITERATOR)(NONE))

		namespace no_adl {
			template<typename BreakOrContinue>
			struct make_break_or_continue;
			template<> struct make_break_or_continue<tc::constant<tc::continue_>> { using type = tc::constant<tc::continue_>; };
			template<> struct make_break_or_continue<tc::constant<tc::break_>> { using type = tc::constant<tc::break_>; };
			template<> struct make_break_or_continue<tc::break_or_continue> { using type = tc::break_or_continue; };
			template<> struct make_break_or_continue<void> { using type = tc::constant<tc::continue_>; };
		}
		template<typename BreakOrContinue>
		using make_break_or_continue_t = typename no_adl::make_break_or_continue<BreakOrContinue>::type;

		TC_SELECT_OVERLOAD(((typename)(Rng))((typename)(Sink)),
			((0, eoverloadCHUNK, tc::has_mem_fn_chunk<tc::decay_t<Sink> const&, Rng>))
			((1, eoverloadADL, requires { for_each_impl(std::declval<Rng>(), std::declval<Sink>()); }))
			((1, eoverloadINVOKERNG, requires { typename make_break_or_continue_t<decltype(std::declval<Rng>()(std::declval<Sink>()))>; }))
			((2, eoverloadADLTAG, requires { for_each_impl(for_each_adl::adl_tag, std::declval<Rng>(), std::declval<Sink>()); }))
			((2, eoverloadINDEX, tc::has_index<std::remove_reference_t<Rng>> && (!tc::prefers_for_each<Rng>)))
			((3, eoverloadITERATOR, tc::range_with_iterators<Rng> && (!tc::prefers_for_each<Rng>)))
			((4, eoverloadNONE))
		)
	}

	template<typename Rng, typename Sink> requires (for_each_detail::eoverloadCHUNK == for_each_detail::select_overload<Rng, Sink>::value)
	constexpr auto for_each(Rng&& rng, Sink&& sink) return_MAYTHROW(
		tc_internal_continue_if_not_break(tc::as_const(tc::as_lvalue(tc::decay_copy(tc_move_if_owned(sink)))).chunk(tc_move_if_owned(rng)))
	)

	template<typename Rng, typename Sink> requires (for_each_detail::eoverloadADL == for_each_detail::select_overload<Rng, Sink>::value)
	TC_DEBUGINLINE constexpr auto for_each(Rng&& rng, Sink&& sink) return_MAYTHROW(
		for_each_impl(tc_move_if_owned(rng), tc_move_if_owned(sink))
	)

	template<typename Rng, typename Sink> requires (for_each_detail::eoverloadADLTAG == for_each_detail::select_overload<Rng, Sink>::value)
	TC_DEBUGINLINE constexpr auto for_each(Rng&& rng, Sink&& sink) return_MAYTHROW(
		for_each_impl(for_each_adl::adl_tag, tc_move_if_owned(rng), tc_move_if_owned(sink))
	)

	template<typename Rng, typename Sink> requires (for_each_detail::eoverloadINVOKERNG == for_each_detail::select_overload<Rng, Sink>::value)
	TC_DEBUGINLINE constexpr auto for_each(Rng&& rng, Sink&& sink) return_MAYTHROW(
		tc_internal_continue_if_not_break(tc_move_if_owned(rng)(tc::verify_sink_result<for_each_detail::make_break_or_continue_t<decltype(std::declval<Rng>()(std::declval<Sink>()))>>(tc_move_if_owned(sink))))
	)

	template<typename Rng, typename Sink, /*not requires because of CWG issue 2369*/std::enable_if_t<for_each_detail::eoverloadINDEX == for_each_detail::select_overload<Rng, Sink>::value>* = nullptr>
	constexpr auto for_each(Rng&& rng, Sink&& sink_) noexcept(
		noexcept(rng.at_end_index(tc::as_lvalue(tc::decay_copy(rng.begin_index())))) &&
		noexcept(rng.increment_index(tc::as_lvalue(rng.begin_index()))) &&
		noexcept(tc::yield(std::declval<tc::decay_t<Sink> const&>(), rng.dereference_index(tc::as_lvalue(rng.begin_index()))))
	) -> tc::common_type_t<decltype(tc::yield(std::declval<tc::decay_t<Sink> const&>(), rng.dereference_index(tc::as_lvalue(rng.begin_index())))), tc::constant<tc::continue_>> {
		tc::decay_t<Sink> const sink = tc_move_if_owned(sink_);
		for (auto i = rng.begin_index(); !rng.at_end_index(i); rng.increment_index(i)) {
			tc_return_if_break(tc::yield(sink, rng.dereference_index(i)))
		}
		return tc::constant<tc::continue_>();
	}

	template<typename Rng, typename Sink, /*not requires because of CWG issue 2369*/std::enable_if_t<for_each_detail::eoverloadITERATOR == for_each_detail::select_overload<Rng, Sink>::value>* = nullptr>
	constexpr auto for_each(Rng&& rng, Sink&& sink_) noexcept(
		tc::nothrow_traversable<Rng> && tc::nothrow_dereferenceable<tc::iterator_t<Rng>&> && noexcept(tc::yield(std::declval<tc::decay_t<Sink> const&>(), tc_ignore_noexcept(*std::declval<tc::iterator_t<Rng>&>())))
	) -> tc::common_type_t<decltype(tc::yield(std::declval<tc::decay_t<Sink> const&>(), *tc::as_lvalue(tc::begin(rng)))), tc::constant<tc::continue_>> {
		tc::decay_t<Sink> const sink = tc_move_if_owned(sink_);
		auto const itEnd = tc::end(rng);
		for(auto it = tc::begin(rng); it!= itEnd; ++it) {
			tc_return_if_break(tc::yield(sink, *it))
		}
		return tc::constant<tc::continue_>();
	}

	namespace for_each_detail {
		template<typename T>
		auto constexpr type_value = std::type_identity<T>{};

		template<auto Value>
		constexpr auto type_value<tc::constant<Value>> = tc::constant<Value>{};

		// If the type is a type list, we turn it into a tuple of type values.
		// That way `tc::for_each(tc::zip(list1, list2), []<typename U, typename V>(std::type_identity<U>, std::type_identity<V>) { ... })` just works.
		template<typename ... T>
		constexpr auto type_value<boost::mp11::mp_list<T...>> = tc::make_tuple(type_value<T>...);

		template<typename... T, typename Sink, typename R = typename tc::common_type_break_or_continue_t<decltype(tc::yield(std::declval<Sink>(), type_value<T>))...>>
		TC_DEBUGINLINE constexpr R for_each_parameter_pack(boost::mp11::mp_list<T...>, Sink const sink) noexcept((noexcept(tc::yield(sink, type_value<T>)) && ...)) {
			if constexpr (std::same_as<tc::constant<tc::continue_>, R>) {
				(tc_invoke(sink, type_value<T>), ...);
				return tc::constant<tc::continue_>();
			} else {
				auto const boc = tc::continue_if(((tc::continue_ == tc_internal_continue_if_not_break(tc_invoke(sink, type_value<T>))) && ...));

				if constexpr (std::same_as<tc::constant<tc::break_>, R>) {
					return tc::constant<tc::break_>();
				} else {
					return boc;
				}
			}
		}
	}

	namespace for_each_adl {
		template<typename TIndex, TIndex... Is, typename Sink>
		TC_DEBUGINLINE constexpr auto for_each_impl(adl_tag_t, std::integer_sequence<TIndex, Is...>, Sink&& sink) return_decltype_MAYTHROW(
			for_each_detail::for_each_parameter_pack(boost::mp11::mp_list<tc::constant<Is>...>(), tc_move_if_owned(sink))
		)

		template<typename... Ts, typename Sink>
		TC_DEBUGINLINE constexpr auto for_each_impl(adl_tag_t, boost::mp11::mp_list<Ts...>, Sink&& sink) return_decltype_MAYTHROW(
			for_each_detail::for_each_parameter_pack(boost::mp11::mp_list<Ts...>(), tc_move_if_owned(sink))
		)

		template<typename Rng, typename Sink TC_REQUIRES_CWG2369_WORKAROUND(tc::extractable_range<Rng>)
		constexpr auto for_each_impl(adl_tag_t, Rng&& rng, Sink&& sink_) noexcept(
			tc::nothrow_traversable<Rng> &&
			noexcept(tc::yield(std::declval<tc::decay_t<Sink> const&>(), tc_move_always(tc_ignore_noexcept(rng.extract(tc::begin(rng)).value())))) // rng.extract(it) never throws but noexcept specifier is missing
		) -> tc::common_type_t<decltype(tc::yield(std::declval<tc::decay_t<Sink> const&>(), tc_move_always(rng.extract(tc::begin(rng)).value()))), tc::constant<tc::continue_>> {
			tc::decay_t<Sink> const sink = tc_move_if_owned(sink_);

			auto it = tc::begin(rng);
			auto const itEnd = tc::end(rng);
			while (it != itEnd) {
				auto itNext = tc::next(it);
				tc_return_if_break(tc::yield(sink, tc_move_always(rng.extract(it).value())))
				it = itNext;
			}
			return tc::constant<tc::continue_>();
		}
	}

	namespace range_output_t_adl {
		template<typename... Ts>
		auto range_output_t_impl(adl_tag_t, boost::mp11::mp_list<Ts...>) TC_UNEVALUATED
			-> boost::mp11::mp_unique<boost::mp11::mp_list<std::remove_const_t<decltype(for_each_detail::type_value<Ts>)>...>>;

		template<typename Rng TC_REQUIRES_CWG2369_WORKAROUND(tc::extractable_range<Rng>)
		auto range_output_t_impl(adl_tag_t, Rng&& rng) TC_UNEVALUATED
			-> boost::mp11::mp_list<std::remove_reference_t<decltype(rng.extract(tc::begin(rng)).value())>>;
	}

	namespace prefers_for_each_adl {
		auto prefers_for_each_impl(adl_tag_t, tc::extractable_range auto&&) TC_UNEVALUATED -> tc::constant<true>;
	}
	
	namespace make_lazy_adl {
		template<typename Lazy, typename Sink,
			std::enable_if_t<tc::instance<std::remove_reference_t<Lazy>, tc::make_lazy>>* = nullptr
		>
		TC_DEBUGINLINE constexpr auto for_each_impl(Lazy&& lazy, Sink&& sink) return_decltype_MAYTHROW(
			tc::for_each(tc_move_if_owned(lazy)(),tc_move_if_owned(sink))
		)
	}

	TC_HAS_EXPR(for_each, (Rng)(Sink), tc::for_each(std::declval<Rng>(), std::declval<Sink>()))

	template <typename Rng>
	concept for_each_range = requires (Rng rng) { tc::for_each(rng, [](auto const&) noexcept {}); };
}

#define TC_RETURN_BREAK_OR_CONTINUE_SEQUENCE_TYPE(state, _, elem) \
	decltype(elem),
#define TC_RETURN_BREAK_OR_CONTINUE_SEQUENCE_EVAL(state, _, i, elem) \
	tc_return_if_break_impl( \
		tc::implicit_cast<BreakOrContinue>(tc::constant<tc::break_>()), \
		elem \
	)

#define tc_return_continue_if_not_constant_break(type) \
	static_assert(tc::decayed<type>); \
	if constexpr(!std::same_as<type, tc::constant<tc::break_>>) { \
		return tc::implicit_cast<type>(tc::constant<tc::continue_>()); \
	}

#define tc_return_break_or_continue(exprseq) \
	using BreakOrContinue = tc::common_type_break_or_continue_t< \
		BOOST_PP_SEQ_FOR_EACH(TC_RETURN_BREAK_OR_CONTINUE_SEQUENCE_TYPE, _, exprseq) \
		tc::constant<tc::continue_> \
	>; \
	BOOST_PP_SEQ_FOR_EACH_I(TC_RETURN_BREAK_OR_CONTINUE_SEQUENCE_EVAL, _, exprseq) \
	tc_return_continue_if_not_constant_break(BreakOrContinue)
