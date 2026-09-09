// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../algorithm/append.h"
#include "container.h"
#include "cont_reserve.h"
#include "insert.h"

namespace tc {

	////////////////////////
	// generic container algorithms

	static_assert(tc::instance<tc::vector<int>, std::vector>);

	namespace assign_no_adl {
		template<typename Rng, typename Cont>
		struct is_appendable_helper: tc::constant<tc::appendable<Rng&&, Cont>> {};

		template<typename Cont, typename ListRng>
		concept use_assign_operator =
			tc::decayed<boost::mp11::mp_front<ListRng>> &&
			tc::derived_from<boost::mp11::mp_front<ListRng>, Cont> &&
			std::is_assignable<Cont&, boost::mp11::mp_front<ListRng>&&>::value && // TODO: use tc::safely_assignable_from when it allows assigning appendable_sequence_container from derived
			boost::mp11::mp_all_of<boost::mp11::mp_pop_front<ListRng>, boost::mp11::mp_bind_back<is_appendable_helper, Cont>::template fn>::value;
	}

	namespace assign_detail {
		TC_DEBUGINLINE constexpr void assert_no_overlap(auto& cont, auto&&... rng) noexcept {
			if !consteval {
				(tc::assert_no_overlap(cont, tc_move_if_owned(rng)), ...);
			}
		}
	}

	namespace assign_adl {
		template<tc::appendable_sequence_container Cont, typename Rng0, typename... Rng> requires
			tc::assign_no_adl::use_assign_operator<Cont, boost::mp11::mp_list<Rng0, Rng...>>
		constexpr void assign_impl(adl_tag_t, Cont& cont, Rng0&& rng0, Rng&&... rng) noexcept(
			tc::nothrow_assignable_from<Cont&, Rng0&&> &&
			(... && noexcept(tc::append(cont, tc_move_if_owned(rng))))
		) {
			tc::assign_detail::assert_no_overlap(cont, rng0, rng...);
			cont=tc_move_if_owned(rng0); // MAYTHROW
			if constexpr (0<sizeof...(Rng)) {
				tc::append(cont, tc_move_if_owned(rng)...); // MAYTHROW
			}
		}

		template<tc::appendable_sequence_container Cont, typename... Rng> requires
			(!tc::assign_no_adl::use_assign_operator<Cont, boost::mp11::mp_list<Rng...>>) &&
			(... && tc::appendable<Rng&&, Cont>) &&
			tc::has_mem_fn_clear<Cont>
		constexpr void assign_impl(adl_tag_t, Cont& cont, Rng&&... rng) noexcept(
			(... && noexcept(tc::append(cont, tc_move_if_owned(rng))))
		) {
			tc::assign_detail::assert_no_overlap(cont, rng...);
			cont.clear();
			if constexpr (0<sizeof...(Rng)) {
				tc::append(cont, tc_move_if_owned(rng)...); // MAYTHROW
			}
		}

		template<tc::instance_or_derived<std::vector> Cont> requires
			(!std::is_move_constructible<typename Cont::value_type>::value)
		constexpr void assign_impl(adl_tag_t, Cont& cont) noexcept {
			cont.clear();
		}

		template<tc::has_mem_fn_clear Cont, typename... Rng> requires
			(
				tc::has_mem_fn_lower_bound<Cont> ||
				tc::has_mem_fn_hash_function<Cont>
			) &&
			(
				0==sizeof...(Rng) ||
				requires { tc::cont_must_insert_range(std::declval<Cont&>(), tc::concat(std::declval<Rng>()...)); }
			)
		constexpr void assign_impl(adl_tag_t, Cont& cont, Rng&&... rng) noexcept(
			(... && noexcept(tc::cont_must_insert_range(cont, tc_move_if_owned(rng))))
		) {
			tc::assign_detail::assert_no_overlap(cont, rng...);
			cont.clear();
			if constexpr (0<sizeof...(Rng)) {
				tc::cont_must_insert_range(cont, tc::concat(tc_move_if_owned(rng)...)); // MAYTHROW
			}
		}
	}

	template< typename Cont, typename Rng >
	bool cont_change(Cont& cont, Rng const& rng) noexcept {
		if constexpr(std::same_as<Rng, tc::empty_range>) {
			// TODO: make work with generators, then this branch should be subsumed in it
			if(!tc::empty(cont)) {
				tc::assign(cont);
				return true;
			} else {
				return false;
			}
		} else {
			auto itcont=tc::begin(cont);
			auto const itcontEnd=tc::end(cont);
			auto itrng=tc::begin(rng);
			auto const itrngEnd=tc::end(rng);
			for(;;) {
				if( itcont==itcontEnd ) {
					if( itrng==itrngEnd ) {
						return false;
					} else {
						break;
					}
				}
				if( itrng==itrngEnd || !tc::equal_to(*itcont, *itrng) ) {
					tc::take_inplace( cont, itcont );
					break;
				}
				++itcont;
				++itrng;
			}
			tc::append(cont,tc::drop(rng,itrng));
			return true;
		}
	}

	template<typename T, std::size_t N, typename Rng>
	bool cont_change(T (&a)[N], Rng const& rng) noexcept {
		auto it = tc::begin(rng);
		tc::any_accu anyChanged;
		for(std::size_t i=0; i<N; ++i) {
			_ASSERT(it != tc::end(rng));
			anyChanged(tc::change(a[i], *it));
			++it;
		}

		_ASSERTEQUAL(it, tc::end(rng));
		return anyChanged;
	}

	template<typename Cont, typename Rng>
	void cont_change_with_or(Cont& cont, Rng const& rng, bool& flag) noexcept {
		_ASSERTINITIALIZED(flag);
		if (flag) {
			tc::assign(cont, rng);
		} else {
			flag = tc::cont_change(cont, rng);
		}
	}
}
