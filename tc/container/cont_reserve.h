// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../range/meta.h"
#include "../algorithm/minmax.h"
#include "../algorithm/empty.h"
#include "../algorithm/filter_inplace.h"
#include "../algorithm/element.h"

#include <boost/container/container_fwd.hpp>

namespace tc {

	template<typename SizeT>
	constexpr SizeT cont_extended_memory(SizeT const nCurrentCapacity, std::type_identity_t<SizeT> const nRequestedCapacity) noexcept {
		// 64 bit is enough to hold any memory money can buy
		return tc::max(nRequestedCapacity, static_cast<SizeT>(static_cast<std::uint64_t>(nCurrentCapacity)*8/5));
	}

	template<tc::appendable_sequence_container Cont, typename N>
	constexpr auto cont_extended_memory(Cont const& cont, N const n) noexcept {
		// factor*cont.size() does not suffice for memory operation guarantee
		return VERIFYPRED(tc::cont_extended_memory(cont.capacity(), tc::make<decltype(cont.capacity())>(n)), _<=cont.max_size()); // std::length_error will be thrown if requested capacity is bigger than max_size()
	}

	template<tc::appendable_sequence_container Cont, typename N>
	constexpr void cont_reserve(Cont& cont, N const n) noexcept {
		if constexpr (tc::has_mem_fn_reserve<Cont>) {
			if (cont.capacity() < tc::make_size_proxy(n)) {
				NOBADALLOC(cont.reserve(tc::cont_extended_memory(cont, n)));
			}
		}
	}

	template<typename Cont>
	auto safe_cont_erase(Cont& cont, tc::iterator_t<Cont const> it) noexcept {
		[[maybe_unused]] auto vt = tc::decay_copy(tc_move_always_even_const(*it));
		return cont.erase(it);
	}

	// safer against reentrance in destructor of value by first moving the value out of the container, then erasing the element in the container and then letting the value go out of scope
	template<typename Cont>
	void safe_cont_clear(Cont& cont) noexcept {
		if constexpr (tc::bidirectional_range<Cont>) {
			while (!tc::empty(cont)) {
				[[maybe_unused]] auto vt = tc::decay_copy(tc_move_always_even_const(tc::back(cont)));
				tc::drop_last_inplace(cont);
			}
		} else {
			auto it = tc::begin(cont);
			auto const itEnd = tc::end(cont);
			while (it != itEnd) {
				it = tc::safe_cont_erase(cont,it);
			}
		}
		_ASSERT(tc::empty(cont)); // no one put anything into the container during reentrance
	}

	namespace cont_extend_detail {
		template<tc::appendable_sequence_container Cont, typename N, typename... Args> requires
			requires(Cont& cont, Args&&... args) { cont.resize(tc::size(cont), tc_move_if_owned(args)...); }
		void cont_extend_impl(Cont& cont, N const n, Args&&... args) noexcept {
			_ASSERT(tc::size(cont) <= n);
			tc::cont_reserve(cont, n);
			NOBADALLOC(cont.resize(static_cast<decltype(tc::size_raw(cont))>(n) /* already bounds checked */, tc_move_if_owned(args)...));
		}
	}

	// value initialize extended elements
	template<tc::appendable_sequence_container Cont, typename N, typename... Args> requires
		requires(Cont& cont, Args&&... args) { cont.resize(tc::size(cont), tc_move_if_owned(args)...); }
	void cont_extend(Cont& cont, N const n, Args&&... args) noexcept {
		tc::cont_extend_detail::cont_extend_impl(cont, n, tc_move_if_owned(args)...);
	}

	// default initialize extended elements
	template<tc::appendable_sequence_container Cont, typename N> requires
		// Many containers don't support default initialization of trivially default constructible types and use value initialization instead.
		// We enable boost::container::default_init tag where needed.
		//   1. for containers that support boost::container::default_init_t, forward it.
		//   2. for containers that do not support boost::container::default_init_t: do not forward it and use cont.resize(n) (most likely value initialization) if available.
		//      TODO: use the right format once default initialization is supported
		requires(Cont& cont) { cont.resize(tc::size(cont), boost::container::default_init); } ||
		requires(Cont& cont) { cont.resize(tc::size(cont)); }
	void cont_extend(Cont& cont, N const n, boost::container::default_init_t) noexcept {
		if constexpr (requires { cont.resize(tc::size(cont), boost::container::default_init); }) {
			tc::cont_extend_detail::cont_extend_impl(cont, n, boost::container::default_init);
		} else {
			tc::cont_extend_detail::cont_extend_impl(cont, n); // should be default initialized but container does not support it yet and use value initialization instead.
		}
	}

	template<tc::appendable_sequence_container Cont, typename N, typename... Args> requires
		requires(Cont& cont, Args&&... args) { tc::cont_extend(cont, tc::size(cont), tc_move_if_owned(args)...); }
	void cont_fill( Cont& cont, N const n,  Args &&... args) noexcept {
		cont.clear();
		tc::cont_extend( cont, n, tc_move_if_owned(args)...);
	}

	template<tc::appendable_sequence_container Cont, typename N, typename... Args> requires
		requires(Cont& cont, Args&&... args) { tc::cont_extend(cont, tc::size(cont), tc_move_if_owned(args)...); }
	[[nodiscard]] decltype(auto) cont_extend_at(Cont& cont, N const n, Args &&... args) noexcept {
		if (tc::size(cont) <= n) {
			tc::cont_extend(cont, n + 1, tc_move_if_owned(args)...);
		}
		static_assert(!tc::is_stashing_element<decltype(tc::at<tc::return_element>(cont,n))>::value);
		return tc::at(cont, n);
	}
}
