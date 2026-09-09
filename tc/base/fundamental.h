// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include <boost/preprocessor/seq/elem.hpp>
#include <boost/preprocessor/seq/for_each.hpp>
#include <boost/preprocessor/seq/insert.hpp>
#include <boost/preprocessor/seq/transform.hpp>
#include <boost/preprocessor/cat.hpp>
#include <boost/preprocessor/stringize.hpp>

#include <cstdint>
#include <limits>

#ifndef TC_CHECKS
#ifdef TC_PRIVATE
#ifdef TC_DEBUG
#error TC_DEBUG should imply TC_CHECKS
#endif
#elif !defined(NDEBUG) || defined(_ASSERT) || defined(_ASSERTE) || defined(VERIFY)
#define TC_CHECKS
#endif
#endif

#if defined(_MSC_VER)
	#define TC_MODIFY_WARNING_IMPL_MSVC(option_seq) __pragma( warning( BOOST_PP_SEQ_ELEM(1, option_seq): BOOST_PP_SEQ_ELEM(2, option_seq) ) )
	#define TC_MODIFY_WARNING_IMPL_CLANG(option_seq)
	#define TC_MODIFY_WARNING_IMPL_CLANG_GCC(option_seq)
	#define TC_MODIFY_WARNING_IMPL_GCC(option_seq)
	#define TC_DISABLE_WARNINGS_PUSH __pragma( warning( push ) )
	#define TC_DISABLE_WARNINGS_POP __pragma( warning( pop ) )
	#define TC_DISABLE_WARNINGS_SPECIFIER disable
	#define TC_ENABLE_WARNINGS_SPECIFIER default
#elif defined(__clang__)
	#define TC_MODIFY_WARNING_IMPL_MSVC(option_seq)
	#define TC_MODIFY_WARNING_IMPL_CLANG(option_seq) _Pragma( BOOST_PP_STRINGIZE(clang diagnostic BOOST_PP_SEQ_ELEM(1, option_seq) BOOST_PP_STRINGIZE(BOOST_PP_SEQ_ELEM(2, option_seq))) )
	#define TC_MODIFY_WARNING_IMPL_CLANG_GCC(option_seq) MODIFY_WARNING_CLANG(option_seq)
	#define TC_MODIFY_WARNING_IMPL_GCC(option_seq)
	#define TC_DISABLE_WARNINGS_PUSH  _Pragma("clang diagnostic push")
	#define TC_DISABLE_WARNINGS_POP  _Pragma("clang diagnostic pop")
	#define TC_DISABLE_WARNINGS_SPECIFIER ignored
	#define TC_ENABLE_WARNINGS_SPECIFIER warning
#elif defined(__GNUC__)
	#define TC_MODIFY_WARNING_IMPL_MSVC(option_seq)
	#define TC_MODIFY_WARNING_IMPL_CLANG(option_seq)
	#define TC_MODIFY_WARNING_IMPL_GCC(option_seq) _Pragma( BOOST_PP_STRINGIZE(GCC diagnostic BOOST_PP_SEQ_ELEM(1, option_seq) BOOST_PP_STRINGIZE(BOOST_PP_SEQ_ELEM(2, option_seq))) )
	#define TC_MODIFY_WARNING_IMPL_CLANG_GCC(option_seq) MODIFY_WARNING_GCC(option_seq)
	#define TC_DISABLE_WARNINGS_PUSH  _Pragma("GCC diagnostic push")
	#define TC_DISABLE_WARNINGS_POP  _Pragma("GCC diagnostic pop")
	#define TC_DISABLE_WARNINGS_SPECIFIER ignored
	#define TC_ENABLE_WARNINGS_SPECIFIER warning
#endif

#define TC_MODIFY_WARNING_IMPL(s, data, option_seq) BOOST_PP_CAT(TC_MODIFY_WARNING_IMPL_, BOOST_PP_SEQ_ELEM(0, option_seq))(option_seq)

// If you want to modify compiler warnings to the end of the compilation unit, use
//     tc_modify_warnings(
//         tc_as_disable(((MSVC)(4701)))
//         tc_as_warning(((CLANG)(-Wunused-variable)))
//         tc_as_error(
//             ((MSVC)(5267))
//             ((CLANG_GCC)(-Wdeprecated-copy))
//             ((GCC)(-Wdeprecated-copy-dtor))
//         )
//     )
#define tc_modify_warnings(seqseq) \
	BOOST_PP_SEQ_FOR_EACH(TC_MODIFY_WARNING_IMPL, , seqseq)

#define TC_MODIFY_WARNINGS_SEQ_INSERT(s, data, seq) BOOST_PP_SEQ_INSERT(seq, 1, data)
#define TC_MODIFY_WARNINGS_SEQ_TRANSFORM(specifier, seqseq) BOOST_PP_SEQ_TRANSFORM(TC_MODIFY_WARNINGS_SEQ_INSERT, specifier, seqseq)
#define tc_as_disable(seqseq) TC_MODIFY_WARNINGS_SEQ_TRANSFORM(TC_DISABLE_WARNINGS_SPECIFIER, seqseq)
#define tc_as_warning(seqseq) TC_MODIFY_WARNINGS_SEQ_TRANSFORM(TC_ENABLE_WARNINGS_SPECIFIER, seqseq)
#define tc_as_error(seqseq) TC_MODIFY_WARNINGS_SEQ_TRANSFORM(error, seqseq)

// If you want to disable/ignore compiler warnings to the end of the compilation unit, use
//     tc_disable_warnings(
//         ((MSVC)(5267))
//         ((CLANG)(-Wunused-variable))
//     )
#define tc_disable_warnings(seqseq) tc_modify_warnings(tc_as_disable(seqseq))

// If you want to disable/ignore compiler warnings for some lines of code, use
//     tc_disable_warnings_begin(
//         ((MSVC)(5267))
//         ((CLANG)(-Wunused-variable))
//     )
// before the lines, and
//     tc_disable_warnings_end
// after the lines.
#define tc_disable_warnings_begin(seqseq) \
	TC_DISABLE_WARNINGS_PUSH \
	tc_disable_warnings(seqseq)

#define tc_disable_warnings_end \
	TC_DISABLE_WARNINGS_POP

#define DEPRECATED_COPY_WARNINGS \
	((MSVC)(5267)) \
	((CLANG)(-Wdeprecated-copy)) \
	((CLANG)(-Wdeprecated-copy-dtor))

#ifdef _MSC_VER
	// https://devblogs.microsoft.com/cppblog/optimizing-the-layout-of-empty-base-classes-in-vs2015-update-2-3/
	#define TC_EMPTY_BASES __declspec(empty_bases)
	#ifndef TC_ALWAYSINLINE // Allow individual compilation units to opt-out to work around https://developercommunity.visualstudio.com/t/__forceinline-and-Od-Ob1-causes-C1002:/10763006
		#define TC_ALWAYSINLINE [[msvc::forceinline]]
	#endif
	// https://devblogs.microsoft.com/cppblog/msvc-cpp20-and-the-std-cpp20-switch/#msvc-extensions-and-abi
	#define TC_NO_UNIQUE_ADDRESS // [[msvc::no_unique_address]] // workaround VS17.12.4 bug: https://developercommunity.visualstudio.com/t/std::set-broken-under-VS-17124-with-n/10837331
#else
	#define TC_EMPTY_BASES
	#define TC_ALWAYSINLINE [[gnu::always_inline, gnu::nodebug]]
	#define TC_NO_UNIQUE_ADDRESS [[no_unique_address]]
#endif

#ifdef TC_DEBUG
	#define TC_IF_DEBUG(...) __VA_ARGS__
	#define TC_IF_RELEASE(...)
#else
	#define TC_IF_DEBUG(...)
	#define TC_IF_RELEASE(...) __VA_ARGS__
#endif

#ifdef TC_CHECKS
	#define TC_IF_CHECKS(...) __VA_ARGS__
#else
	#define TC_IF_CHECKS(...)
#endif

#ifdef _MSC_VER
#define TC_MSVC_WORKAROUND // comment out this line for Microsoft internal compiler unit test
#define TC_IF_MSVC(...) __VA_ARGS__
#else
#define TC_IF_MSVC(...)
#endif

// MSVC needs /d2Obforceinline for this to work.
// https://developercommunity.visualstudio.com/t/__forceinline-should-work-in-debug-build/1690360
#define TC_DEBUGINLINE TC_IF_DEBUG(TC_ALWAYSINLINE)
#define TC_FORCEINLINE TC_IF_RELEASE(TC_ALWAYSINLINE)

#ifdef TC_CHECK_EXCEPTIONS
template<typename...>
constexpr bool bThrow = false;
#define THROW(...) noexcept(::bThrow<__VA_ARGS__>)
#else
#define THROW(...) noexcept(false)
#endif

// MAYTHROW is introduced for those very generic functions which may throw only with a few types, but we cannot
// handle the exceptions in those functions. The exceptions should be handled where the function is called.
#define MAYTHROW noexcept(false)

// Marks a function that is not defined or must not be evaluated.
#define TC_UNEVALUATED noexcept

// #define FOO(x) FOO_(TC_FWD(x))
// Always use TC_FWD instead of parentheses to forward an argument to another macro. If the expansion of x has
// unshielded comma(s), TC_FWD(x) will still be recognized as a single argument by FOO_ and then forward x
// to FOO_ with its comma(s), but without putting extra parentheses around x as FOO_((x)) would do.
#define TC_FWD(...) __VA_ARGS__

#define tc_unique_identifier BOOST_PP_CAT(unique, __COUNTER__)

#define TC_RETURNS_VOID false ? void() :

namespace tc {
	// Used for explicitly discarding return value from function decorated with [[nodiscard]] attribute.
	// Also used to suppress 'unused variable' warnings, if no better option available.
	template <typename T>
	constexpr void discard(T&&) noexcept{}
}

#ifdef TC_MSVC_WORKAROUND
	// MSVC generates null checks when casting references up or down in the class hierarchy (https://godbolt.org/z/d7h9d8shc)
	#define TC_MSVC_WORKAROUND_REF(...) (__assume(nullptr != __builtin_addressof(__VA_ARGS__)), (__VA_ARGS__))
#else
	#define TC_MSVC_WORKAROUND_REF(...) (__VA_ARGS__)
#endif

#ifdef TC_MSVC_WORKAROUND
#define TC_IF_MSVC_WORKAROUND(...) __VA_ARGS__
#define TC_IF_NO_MSVC_WORKAROUND(...)
#define TC_IF_MSVC_WORKAROUND_ELSE(argMsvc, argNoMsvc) argMsvc
#else
#define TC_IF_MSVC_WORKAROUND(...)
#define TC_IF_NO_MSVC_WORKAROUND(...) __VA_ARGS__
#define TC_IF_MSVC_WORKAROUND_ELSE(argMsvc, argNoMsvc) argNoMsvc
#endif

#ifndef __clang__ 
#define TC_REQUIRES_CWG2369_WORKAROUND(...) > requires (__VA_ARGS__)
#define TC_IF_CLANG(...)
#define TC_IF_CLANG_ELSE(argClang, argNoClang) argNoClang
#else
#define TC_REQUIRES_CWG2369_WORKAROUND(...) , /*not requires because of CWG issue 2369*/ std::enable_if_t<(__VA_ARGS__)>* = nullptr>
#define TC_IF_CLANG(...) __VA_ARGS__
#define TC_IF_CLANG_ELSE(argClang, argNoClang) argClang
#endif

#ifndef __GNUC__
#define TC_IF_GCC(...)
#define TC_IF_GCC_ELSE(argGCC, argNoGCC) argNoGCC
#else
#define TC_IF_GCC(...) __VA_ARGS__
#define TC_IF_GCC_ELSE(argGCC, argNoGCC) argGCC
#endif

#define TC_WORKAROUND_CONSTEVAL constexpr
// https://github.com/llvm/llvm-project/issues/55601
// There are some possibly consteval-related ICEs on clang which I don't want to chase right now.
#define TC_CLANG_WORKAROUND_CONSTEVAL TC_IF_CLANG_ELSE(TC_WORKAROUND_CONSTEVAL, consteval)
// https://developercommunity.visualstudio.com/t/Wrong-code-generation-when-initializing/10754777
// https://developercommunity.visualstudio.com/t/Return-type-deduction-failure-aka-declt/10753866
#define TC_MSVC_WORKAROUND_CONSTEVAL TC_IF_MSVC_WORKAROUND_ELSE(TC_WORKAROUND_CONSTEVAL, TC_CLANG_WORKAROUND_CONSTEVAL)


// consteval needs to propagate up: https://www.open-std.org/jtc1/sc22/wg21/docs/papers/2022/p2564r3.html
#if __cpp_consteval < 202211L
#define TC_CONSTEVAL TC_WORKAROUND_CONSTEVAL
#else
#define TC_CONSTEVAL consteval
#endif

#if defined(TC_PRIVATE) && defined(_MSC_VER)
// Please update *.natvis on modification
#define no_adl NQ
#define cont_emplace_back_detail NQ0
#define transform_adaptor_adl NQ1
#define join_adaptor_adl NQ2
#define RefT_adl NQ3
#define generator_range_output_adaptor_adl NQ4
#define interval_adl NQ5
#define empty_range_adl NQ6
#define select_range_adaptor_adl NQ7
#define tuple_adl NQ8
#define _precT_adl NQ9
#define point_adl NQA
#define counting_iterator_adl NQB
#define cartesian_product_adaptor_adl NQC
#define union_adaptor_adl NQD
#define dense_map_adl NQE
#define append_no_adl NQF
#define make_adl NQG
#define for_each_adl NQH
#define size_proxy_adl NQI
#define expanding_invoke_adl NQJ
#define literal_range_adl NQK
#define as_constexpr_no_adl NQL
#define less_key_adl NQM
#define lohi_adl NQN
#define sign_adl NQO
#define adjacent_adaptor_adl NQP
#define cartesian_product_adaptor_detail NQQ
#define reverse_adaptor_adl NQR
#define tuple_detail NQS
#define generator_range_output_detail NQT
#define debug_output_adl NQU
#define placeholders_detail NQV
#define hash_append_adl NQW
#define enumset_adl NQX
#define make_lazy_adl NQY
#define static_auto_constexpr_no_adl NQZ
#define invoke_detail NQa
#define SNamedPropT_adl NQb
#define _fill_adl NQc
#define integral_as_padded_dec_adl NQd
#define str_param_adl NQe
#define restricted_enum_adl NQf
#define _linestyle_adl NQg
#define index_iterator_adl NQh
#define SGridline_adl NQi
#define void_generator_type_check_no_adl NQj
#define EnterReportSection_no_adl NQk
#define optional_adl NQl
#define inplace_vector_adl NQm
#define com_ptr_adl NQn
#define EDateFormatType_adl NQo
#define value_epsilon_adl NQp
#define generator_range_adl NQq
#define find_first_if_detail NQr
#define convert_enc_impl NQs
#define iterator_facade_adl NQt
#define unique_adaptor_adl NQu
#define strong_typedef_adl NQv
#define make_std_array_detail NQw
#define array_from_range_detail NQx
#define assert_impl NQy
#define replace_detail NQz
#define select_range_detail NQ00
#define select_range_no_adl NQ01
#define convert_enc_detail NQ02
#define SelectionMenuItems_no_adl NQ03
#define SMatchFinder_no_adl NQ04
#define lexicographical_compare_three_way_detail NQ05
#define SStringEscaper_detail NQ06
#define RunsInTextFrame_detail NQ07
#define split_into_bits_impl NQ08
#define CFileDialogRadioButtons_detail NQ09
#define normalize_impl NQ0A
#define SFormatStringParseHelper_detail NQ0B
#define SearchCodePattern_no_adl NQ0C
#define SearchCodePatternDetail NQ0D
#define SWidthHeightConstraint_detail NQ0E
#define shared_allocator_adl NQ0F
#define assert_no_overlap_impl NQ0G
#define assign_detail NQ0H
#define append_detail NQ0I
#define append_default NQ0J
#define append_single_default NQ0K
#define append_reserve_adl NQ0L
#define append_single_adl NQ0M
#define append_adl NQ0N
#define append_stream_pos_table_default NQ0O
#define append_stream_pos_table_adl NQ0P
#define empty_chain_impl NQ0Q
#define temporary_adl NQ0R
#define index_range_adaptor_detail NQ0S
#define transform_detail NQ0T
#define ERegister_adl NQ0U
#define framed_adaptor_adl NQ0V
#define invoke_with_constant_detail NQ0W
#define interval_map_adl NQ0X
#define break_or_continue_adl NQ0Y
#define adjacent_adaptor_detail NQ0Z
#define windows_module_version_adl NQ10
#define zip_detail NQ11
#define restricted_enum NQ12
#define tc_memoized NQ13
#define tc_index_range_interface_params NQ14
#define tc_index_range_adaptor_params NQ15
#define tc_sorted_index_range_adaptor_params NQ16
#define tc_enumset_index_range_adaptor_params NQ17
#define tc_filter_index_range_adaptor_params NQ18
#define tc_slice_index_range_adaptor_params NQ19
#define tc_take_index_range_adaptor_params NQ1A
#define tc_drop_index_range_adaptor_params NQ1B
#define tc_take_while_index_range_adaptor_params NQ1C
#define tc_transform_index_range_adaptor_params NQ1D
#define tc_unique_index_range_adaptor_params NQ1E
#define tc_SStringConversionRange32_index_range_adaptor_params NQ1F
#define tc_product_index_range_interface_params NQ1G
#define tc_join_tuple_index_range_interface_params NQ1H
#define tc_transform_dense_map_view_adaptor_params NQ1I
#define atomic_no_default_order_adl NQ1J
#define compare_detail NQ1K
#define equal_to_default NQ1L
#define equal_to_between_arithmetics_detail NQ1M
#endif


#ifndef TC_USE_EXPLICIT_THIS_PARAMATER
#if defined(__cpp_explicit_this_parameter) || defined(_MSC_VER)
#define TC_USE_EXPLICIT_THIS_PARAMATER 1
#endif
#endif


#if __cpp_deleted_function < 202403L || (defined(__clang__) && !defined(TC_PRIVATE)) // AppleClang 17 warns about c++-2c extension
#define TC_DELETE_WITH_REASON(xx) delete
#else
#define TC_DELETE_WITH_REASON delete
#endif
