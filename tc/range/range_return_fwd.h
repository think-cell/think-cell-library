// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

namespace tc {
	namespace return_detail::no_adl {
		struct return_take_base;
		struct return_drop_base;
		struct return_drop_or_assert_base;

		template<typename ReturnSubrange> struct return_subrange_or_assert;
		template<typename ReturnSubrange> struct return_subrange_or_none;
		template<typename ReturnSubrange> struct return_subrange_or_all;

		template<typename ReturnBorder, bool bSupportsNoElement = true> struct pack_as_border_before;
		template<typename ReturnBorder, bool bSupportsNoElement = true> struct pack_as_border_after;

		template<typename ReturnElement> struct pack_as_element_before_may_be_outside;
		template<typename ReturnElement> struct pack_as_element_after_may_be_outside;
		template<typename ReturnElement> struct pack_as_element_before_must_be_inside;
		template<typename ReturnElement> struct pack_as_element_after_must_be_inside;
	}
	namespace no_adl {
		struct return_void;
		struct return_bool;

		struct return_border;
		struct return_border_or_begin;
		struct return_border_or_end;
		struct return_border_or_null;
		struct return_border_index;

		struct return_take_or_empty;
		struct return_drop_or_empty;

		struct return_element;
		struct return_element_or_null;
		struct return_element_or_front;
		struct return_element_or_back;

		struct return_value;
		struct return_value_or_default;
		struct return_value_or_none;

		struct return_reference;
		struct return_reference_or_none;

		struct return_ptr;
		struct return_ptr_or_null;

		struct return_element_index;
		struct return_element_index_or_none;
		struct return_element_index_or_size;

		struct return_singleton_range;
		struct return_singleton_range_or_empty;

		struct return_view;
		struct return_view_or_none;
		struct return_view_or_empty;
		struct return_begin_index;
		struct return_end_index;
	}
	using no_adl::return_void;
	using no_adl::return_bool;

	// return border
	using no_adl::return_border;
	using no_adl::return_border_or_begin;
	using no_adl::return_border_or_end;
	using no_adl::return_border_or_null;
	using no_adl::return_border_index;

	using no_adl::return_take_or_empty;
	using return_take = return_detail::no_adl::return_subrange_or_assert<tc::return_take_or_empty>;
	using return_take_or_none = return_detail::no_adl::return_subrange_or_none<return_detail::no_adl::return_take_base>;
	using return_take_or_all = return_detail::no_adl::return_subrange_or_all<return_detail::no_adl::return_take_base>;

	using no_adl::return_drop_or_empty;
	using return_drop = return_detail::no_adl::return_subrange_or_assert<return_detail::no_adl::return_drop_or_assert_base>;
	using return_drop_or_none = return_detail::no_adl::return_subrange_or_none<return_detail::no_adl::return_drop_base>;
	using return_drop_or_all = return_detail::no_adl::return_subrange_or_all<return_detail::no_adl::return_drop_base>;

	// return element
	using no_adl::return_element;
	using no_adl::return_element_or_null;
	using no_adl::return_element_or_front;
	using no_adl::return_element_or_back;
	using no_adl::return_value;
	using no_adl::return_value_or_default;
	using no_adl::return_value_or_none;
	using no_adl::return_reference;
	using no_adl::return_reference_or_none;
	using no_adl::return_ptr;
	using no_adl::return_ptr_or_null;
	using no_adl::return_element_index;
	using no_adl::return_element_index_or_none;
	using no_adl::return_element_index_or_size;
	using no_adl::return_singleton_range;
	using no_adl::return_singleton_range_or_empty;

	// return border element
	using return_element_before_may_be_outside = return_detail::no_adl::pack_as_element_before_may_be_outside<tc::return_element>;
	using return_element_after_may_be_outside = return_detail::no_adl::pack_as_element_after_may_be_outside<tc::return_element>;

	using return_element_before_must_be_inside = return_detail::no_adl::pack_as_element_before_must_be_inside<tc::return_element>;
	using return_element_before_or_null = return_detail::no_adl::pack_as_element_before_must_be_inside<tc::return_element_or_null>;
	using return_element_after_must_be_inside = return_detail::no_adl::pack_as_element_after_must_be_inside<tc::return_element>;
	using return_element_after_or_null = return_detail::no_adl::pack_as_element_after_must_be_inside<tc::return_element_or_null>;

	// return element border
	using return_border_after = return_detail::no_adl::pack_as_border_after<tc::return_border_or_end, false>;
	using return_border_after_or_begin = return_detail::no_adl::pack_as_border_after<tc::return_border_or_begin>;
	using return_border_after_or_null = return_detail::no_adl::pack_as_border_after<tc::return_border_or_null>;
	using return_border_before = return_detail::no_adl::pack_as_border_before<tc::return_border_or_begin, false>;
	using return_border_before_or_end = return_detail::no_adl::pack_as_border_before<tc::return_border_or_end>;
	using return_border_before_or_null = return_detail::no_adl::pack_as_border_before<tc::return_border_or_null>;

	// return element border or border element
	using return_border_before_or_begin = return_detail::no_adl::pack_as_border_before<tc::return_border_or_begin>;
	using return_border_after_or_end = return_detail::no_adl::pack_as_border_after<tc::return_border_or_end>;

	using return_take_before = return_detail::no_adl::pack_as_border_before<tc::return_take_or_empty, false>; // safe choice is empty because result may be empty
	using return_take_before_or_empty = return_detail::no_adl::pack_as_border_before<tc::return_take_or_empty>;
	using return_take_before_or_all = return_detail::no_adl::pack_as_border_before<tc::return_take_or_all>;
	using return_take_before_or_none = return_detail::no_adl::pack_as_border_before<tc::return_take_or_none>;
	using return_take_after = return_detail::no_adl::pack_as_border_after<tc::return_take_or_all, false>; // safe choice is all because result is never empty
	using return_take_after_or_empty = return_detail::no_adl::pack_as_border_after<tc::return_take_or_empty>;
	using return_take_after_or_all = return_detail::no_adl::pack_as_border_after<tc::return_take_or_all>;
	using return_take_after_or_none = return_detail::no_adl::pack_as_border_after<tc::return_take_or_none>;

	using return_drop_before = return_detail::no_adl::pack_as_border_before<tc::return_drop_or_all, false>; // safe choice is all because result is never empty
	using return_drop_before_or_empty = return_detail::no_adl::pack_as_border_before<tc::return_drop_or_empty>;
	using return_drop_before_or_all = return_detail::no_adl::pack_as_border_before<tc::return_drop_or_all>;
	using return_drop_before_or_none = return_detail::no_adl::pack_as_border_before<tc::return_drop_or_none>;
	using return_drop_after = return_detail::no_adl::pack_as_border_after<tc::return_drop_or_empty, false>; // safe choice is empty because result may be empty
	using return_drop_after_or_empty = return_detail::no_adl::pack_as_border_after<tc::return_drop_or_empty>;
	using return_drop_after_or_all = return_detail::no_adl::pack_as_border_after<tc::return_drop_or_all>;
	using return_drop_after_or_none = return_detail::no_adl::pack_as_border_after<tc::return_drop_or_none>;

	// return view
	using no_adl::return_view;
	using no_adl::return_view_or_none;
	using no_adl::return_view_or_empty;
	using no_adl::return_begin_index;
	using no_adl::return_end_index;
}
