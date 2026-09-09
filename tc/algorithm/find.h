// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../base/modified.h"
#include "../range/meta.h"
#include "../range/iterator_cache.h"
#include "../base/scope.h"
#include "../base/trivial_functors.h"
#include "../storage_for.h"
#include "for_each.h"

namespace tc {
	namespace no_adl {
		template< typename Lhs, typename Rhs>
		struct has_parse_match final : tc::constant<false> {};

		template< typename Lhs, typename Rhs >
			requires requires (Lhs const& lhs, Rhs const& rhs) { lhs.parse_match(rhs); }
		struct has_parse_match<Lhs, Rhs> final : tc::constant<true> {};
	}

	template<typename Lhs, typename Rhs, std::enable_if_t<!no_adl::has_parse_match<Lhs, Rhs>::value && !no_adl::has_parse_match<Rhs, Lhs>::value>* =nullptr>
	[[nodiscard]] constexpr auto equal_to_or_parse_match(Lhs const& lhs, Rhs const& rhs) return_decltype_MAYTHROW( tc::equal_to(lhs,rhs) )

	template<typename Lhs, typename Rhs, std::enable_if_t<no_adl::has_parse_match<Lhs, Rhs>::value && !no_adl::has_parse_match<Rhs, Lhs>::value>* =nullptr>
	[[nodiscard]] constexpr auto equal_to_or_parse_match(Lhs const& lhs, Rhs const& rhs) return_decltype_MAYTHROW( tc::implicit_cast<bool>(lhs.parse_match(rhs)) )

	template<typename Lhs, typename Rhs, std::enable_if_t<!no_adl::has_parse_match<Lhs, Rhs>::value && no_adl::has_parse_match<Rhs, Lhs>::value>* =nullptr>
	[[nodiscard]] constexpr auto equal_to_or_parse_match(Lhs const& lhs, Rhs const& rhs) return_decltype_MAYTHROW( tc::implicit_cast<bool>(rhs.parse_match(lhs)) )

	TC_DEFINE_FN( tc::equal_to_or_parse_match, fn_equal_to_or_parse_match );

	template<typename RangeReturn, typename Rng>
	using element_return_type_t = decltype(RangeReturn::pack_no_element(std::declval<Rng>()));

	namespace find_first_if_detail {
		template< typename RangeReturn, TC_IF_CHECKS(bool c_bCheckUnique,) typename Rng, typename Pred > requires RangeReturn::requires_iterator
		[[nodiscard]] constexpr tc::element_return_type_t<RangeReturn, Rng> find_first_if(Rng&& rng, Pred pred) noexcept(
			tc::nothrow_traversable<Rng> &&
			tc_conditional_noexcept(
				TC_FWD(std::same_as<Pred, tc::constexpr_function<true>>),
				noexcept(RangeReturn::pack_element(tc::begin(rng), tc_move_if_owned(rng))),
				tc::nothrow_dereferenceable<tc::iterator_t<Rng>&> &&
					noexcept(tc::make<bool>(tc_invoke(pred, tc::as_const(tc_ignore_noexcept(*std::declval<tc::iterator_t<Rng>&>()))))) &&
					noexcept(RangeReturn::pack_element(tc::begin(rng), tc_move_if_owned(rng), tc_ignore_noexcept(*std::declval<tc::iterator_t<Rng>&>())))
			) &&
			noexcept(RangeReturn::pack_no_element(tc_move_if_owned(rng), tc::begin(rng)))
		) {
			auto it=tc::begin(rng); // MAYTHROW
			for( auto const itEnd=tc::end(rng) /* MAYTHROW*/; it!=itEnd; ++it /*MAYTHROW*/ ) {
				if constexpr(std::same_as<Pred, tc::constexpr_function<true>>) { // tc::front
#ifdef TC_CHECKS
					if constexpr( c_bCheckUnique ) { // tc::only
						_ASSERTE( tc::next(it) == itEnd );
					}
#endif
					return RangeReturn::pack_element(tc_move(it),tc_move_if_owned(rng)); // MAYTHROW

				} else {
					decltype(auto) ref = *it; // MAYTHROW
					if (tc::make<bool>(tc_invoke(pred, tc::as_const(ref)) /*MAYTHROW*/)) {
#ifdef TC_CHECKS
						if constexpr( c_bCheckUnique ) {
							for( auto it2 = tc::next(it); it2!=itEnd; ++it2 ) { // hand-rolled loop to avoid dependency on subrange
								_ASSERTE( !tc::make<bool>(tc_invoke(pred, tc::as_const(*it2))) );
							}
						}
#endif
						return RangeReturn::pack_element(tc_move(it),tc_move_if_owned(rng),tc_move_if_owned(ref)); // MAYTHROW
					}
				}
			}
			return RangeReturn::pack_no_element(tc_move_if_owned(rng), tc_move(it));
		}

		template <typename RangeReturn, typename Rng, typename Pred, typename T>
		inline bool constexpr c_bNoexceptSink =
			noexcept(tc::make<bool>(tc_invoke(std::declval<Pred&>(), tc::as_const(std::declval<T&>())))) &&
			noexcept(tc::make<tc::element_return_type_t<RangeReturn, Rng>>(RangeReturn::template pack_element<Rng>(std::declval<T>())));

		namespace no_adl {
			template<typename RangeReturn, typename Rng, typename Pred>
			struct FSink {
				Pred& pred;
				tc::storage_for_without_dtor<tc::element_return_type_t<RangeReturn, Rng>>& ot;
				constexpr tc::break_or_continue operator()(auto&& t) const& noexcept(c_bNoexceptSink<RangeReturn, Rng, Pred, decltype(t)>) {
					if (tc::make<bool>(tc_invoke(pred, tc::as_const(t)) /*MAYTHROW*/)) {
						ot.construct(RangeReturn::template pack_element<Rng>(tc_move_if_owned(t)) /* MAYTHROW */);
						return tc::break_; // We assume for_each never throws exceptions after the sink returned break_.
					} else {
						return tc::continue_;
					}
				}
			};
		}

		template< typename RangeReturn, TC_IF_CHECKS(bool c_bCheckUnique,) typename Rng, typename Pred > requires (!RangeReturn::requires_iterator)
		[[nodiscard]] constexpr tc::element_return_type_t<RangeReturn, Rng> find_first_if(Rng&& rng, Pred pred) noexcept(
			noexcept(tc::for_each(std::declval<Rng>(), std::declval<no_adl::FSink<RangeReturn, Rng, Pred>>())) &&
			noexcept(RangeReturn::template pack_no_element<Rng>())
		) {
#ifdef TC_CHECKS
			if constexpr( c_bCheckUnique ) {
				std::optional<tc::element_return_type_t<RangeReturn, Rng>> ot;
				tc::for_each(tc_move_if_owned(rng), [&](auto&& t) noexcept(c_bNoexceptSink<RangeReturn, Rng, Pred, decltype(t)>) {
					if( tc::make<bool>(tc_invoke(pred, tc::as_const(t)) /*MAYTHROW*/) ) {
						VERIFYPRED(ot, !_).emplace(RangeReturn::template pack_element<Rng>(tc_move_if_owned(t)) /* MAYTHROW */);
					}
				}); // MAYTHROW
				if( ot ) return *tc_move(ot);
			} else
#endif
			{
				tc::storage_for_without_dtor<tc::element_return_type_t<RangeReturn, Rng>> ot;
				if( tc::break_ == tc::for_each(tc_move_if_owned(rng), no_adl::FSink<RangeReturn, Rng, Pred>{pred, ot}) /* MAYTHROW */ ) {
					tc_scope_exit { ot.destroy(); };
					return *tc_move(ot);
				}
			}
			return RangeReturn::template pack_no_element<Rng>();
		}
	}

	template< typename RangeReturn, typename Rng, typename Pred = std::identity >
	[[nodiscard]] TC_DEBUGINLINE constexpr decltype(auto) find_first_if(Rng&& rng, Pred&& pred = Pred()) return_MAYTHROW(
		find_first_if_detail::find_first_if<RangeReturn TC_IF_CHECKS(, /*c_bCheckUnique*/false)>(tc_move_if_owned(rng), tc_move_if_owned(pred))
	)

	template< typename RangeReturn, typename Rng, typename Pred = std::identity >
	[[nodiscard]] TC_DEBUGINLINE constexpr decltype(auto) find_unique_if(Rng&& rng, Pred&& pred = Pred()) return_MAYTHROW(
		find_first_if_detail::find_first_if<RangeReturn TC_IF_CHECKS(, /*c_bCheckUnique*/true)>(tc_move_if_owned(rng), tc_move_if_owned(pred))
	)

	template< typename RangeReturn, typename Rng, typename Pred = std::identity >
	[[nodiscard]] constexpr tc::element_return_type_t<RangeReturn, Rng> find_last_if(Rng&& rng, Pred pred = Pred()) MAYTHROW {
		if constexpr (tc::common_range<Rng> && requires(tc::iterator_t<Rng> it) { --it; }) {
			auto const itBegin=tc::begin(rng);
			for( auto it=tc::end(rng); it!=itBegin; ) {
				--it;
				if constexpr(std::same_as<Pred, tc::constexpr_function<true>>) { // tc::back
					return RangeReturn::pack_element(tc_move(it), tc_move_if_owned(rng));
				} else {
					decltype(auto) ref = *it;
					if (tc::make<bool>(tc_invoke(pred, tc::as_const(ref)))) {
						return RangeReturn::pack_element(tc_move(it), tc_move_if_owned(rng), tc_move_if_owned(ref));
					}
				}
			}
			return RangeReturn::pack_no_element(tc_move_if_owned(rng));
		} else if constexpr(tc::range_with_iterators<Rng>) {
			auto it=tc::begin(rng);
			for( auto const itEnd=tc::end(rng); it!=itEnd; ++it ) {
				std::array<tc::storage_for_without_dtor<tc::iterator_cache<decltype(it)>>, 2> aic; // tc::storage_for was too slow in debug builds
				int iFound = 0;
				aic[iFound].construct(it);
				tc_scope_exit { aic[iFound].destroy(); }; //iFound captured by reference
				if (tc::make<bool>(tc_invoke(pred, tc::as_const(**aic[iFound])))) {
					for (;;) {
						++it;
						if (itEnd==it) break;
						aic[1 - iFound].construct(it);
						tc_scope_exit { aic[1 - iFound].destroy(); };
						if (tc_invoke(pred, tc::as_const(**aic[1 - iFound]))) {
							iFound = 1 - iFound;
						}
					}
					
					return RangeReturn::pack_element(
						tc_move_always(*aic[iFound]).m_it_(), // pack_element must not take iterator by value
						tc_move_if_owned(rng),
						*tc_move_always(*aic[iFound])
					);
				}
			}
			return RangeReturn::pack_no_element(tc_move_if_owned(rng), tc_move(it));
		} else {
			static_assert(!RangeReturn::requires_iterator);
			std::optional<tc::element_return_type_t<RangeReturn, Rng>> ot;
			tc::for_each(tc_move_if_owned(rng), [&](auto&& t) MAYTHROW {
				if( tc::make<bool>(tc_invoke(pred, tc::as_const(t)) /*MAYTHROW*/) ) {
					ot.emplace(RangeReturn::template pack_element<Rng>(tc_move_if_owned(t)) /* MAYTHROW */);
				}
			});
			if(ot) {
				return *tc_move(ot);
			} else {
				return RangeReturn::template pack_no_element<Rng>();
			}
		}
	}

	namespace no_adl {
		BOOST_MPL_HAS_XXX_TRAIT_DEF(key_type)
	}
	using no_adl::has_key_type;

	namespace no_adl {
		template<typename T>
		struct fn_find_pred final { // MSVC workaround: not a lambda for shorter symbol names
			T const& m_t;
			constexpr bool operator()(auto const& _) const& return_MAYTHROW(tc::equal_to(_, m_t))
		};
	}

	namespace find_first_or_unique_default {
		template< typename RangeReturn, TC_IF_CHECKS(bool c_bCheckUnique,) typename Rng, typename T >
		[[nodiscard]] TC_DEBUGINLINE constexpr decltype(auto) find_first_or_unique_impl(std::type_identity<RangeReturn>, TC_IF_CHECKS(tc::constant<c_bCheckUnique>,) Rng&& rng, T const& t) code_return_MAYTHROW(
			static_assert(
				!tc::has_key_type<std::remove_cvref_t<Rng>>::value,
				"Do you want to use tc::cont_find?"
			);,
			find_first_if_detail::find_first_if<RangeReturn TC_IF_CHECKS(, c_bCheckUnique)>(tc_move_if_owned(rng), no_adl::fn_find_pred<T>(t))
		)
	}
	TC_DEFINE_TMPL_FUNC_WITH_CUSTOMIZATIONS(find_first_or_unique)

	template< typename RangeReturn, typename Rng, typename T >
	[[nodiscard]] TC_DEBUGINLINE constexpr decltype(auto) find_unique(Rng&& rng, T&& t) return_MAYTHROW(
		tc::find_first_or_unique(std::type_identity<RangeReturn>(), TC_IF_CHECKS(tc::constant<true>(),) tc_move_if_owned(rng), tc_move_if_owned(t))
	)

	template< typename RangeReturn, typename Rng, typename T >
	[[nodiscard]] TC_DEBUGINLINE constexpr decltype(auto) find_first(Rng&& rng, T&& t) return_MAYTHROW(
		tc::find_first_or_unique(std::type_identity<RangeReturn>(), TC_IF_CHECKS(tc::constant<false>(),) tc_move_if_owned(rng), tc_move_if_owned(t))
	)

	template< typename RangeReturn, typename Rng, typename T >
	[[nodiscard]] constexpr decltype(auto) find_last(Rng&& rng, T const& t) noexcept {
		return tc::find_last_if<RangeReturn>(tc_move_if_owned(rng), no_adl::fn_find_pred<T>(t));
	}

	// 1 or more elements from rngWhat are required to match each element from rngWhere
	template<typename RangeReturn, typename RngWhere, typename RngWhat, typename Pred>
	[[nodiscard]] decltype(auto) search_first_impl(RngWhere&& rngWhere, RngWhat const& rngWhat, Pred predConsume) noexcept {
		auto const itWhereEnd = tc::end(rngWhere);
		auto const itWhatBegin = tc::begin(rngWhat);
		auto const itWhatEnd = tc::end(rngWhat);
		for (auto itWhere = tc::begin(rngWhere);; ++itWhere) {
			auto itWhere2 = itWhere;
			auto itWhat = itWhatBegin;
			for (;;) {
				if (itWhatEnd == itWhat) {
					return RangeReturn::pack_view(tc_move_if_owned(rngWhere), tc_move(itWhere), tc_move(itWhere2));
				}
				if (itWhereEnd == itWhere2) {
					return RangeReturn::pack_no_element(tc_move_if_owned(rngWhere), tc_move(itWhere2));
				}
				if (!predConsume(tc::as_const(*itWhere2), itWhat, itWhatEnd)) break;
				++itWhere2;
			}
		}
	}

	template<typename RangeReturn, typename RngWhere, typename RngWhat, typename Pred>
	[[nodiscard]] decltype(auto) search_first(RngWhere&& rngWhere, RngWhat const& rngWhat, Pred pred) noexcept {
		return search_first_impl<RangeReturn>(tc_move_if_owned(rngWhere), rngWhat, [&](auto const& valWhere, auto& itWhat, auto const& /*itWhatEnd*/) noexcept {
			return pred(valWhere, tc::as_const(*itWhat)) && (++itWhat, true);
		});
	}

	template<typename RangeReturn, typename RngWhere, typename RngWhat>
	[[nodiscard]] TC_DEBUGINLINE decltype(auto) search_first(RngWhere&& rngWhere, RngWhat const& rngWhat) noexcept {
		return tc::search_first<RangeReturn>(tc_move_if_owned(rngWhere), rngWhat, tc::fn_equal_to_or_parse_match());
	}

	namespace cont_find_detail {
		template< typename RangeReturn, typename Cont>
		decltype(auto) cont_find_impl(Cont& cont, tc::iterator_t< Cont > it) noexcept {
			if( it==tc::end(cont) ) {
				return RangeReturn::pack_no_element(
					cont
				);
			} else {
				return RangeReturn::pack_element(
					it,
					cont
				);
			}
		}
	}

	template< typename RangeReturn, typename Cont, typename Arg >
	[[nodiscard]] decltype(auto) cont_find(Cont& cont, Arg&& arg) noexcept {
		return cont_find_detail::cont_find_impl<RangeReturn>(cont, cont.find(tc_move_if_owned(arg)));
	}
}
