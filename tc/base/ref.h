// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "assert_defs.h"
#include "as_lvalue.h"
#include "this_type.h"
#include "../algorithm/for_each.h"
#include "../range/iota_range.h"

#define TC_DELETE_ASSIGNMENT_OF_DANGLING_TEMPORARY(type) \
	template<typename Rhs> requires (!std::is_lvalue_reference<Rhs>::value && !tc::reference_derived_from<Rhs, type>) \
	void operator=(Rhs&&) = TC_DELETE_WITH_REASON("Assignment of dangling temporary");

namespace tc {
	namespace no_adl {
		///////////////////////////////////////////////////
		// tc::function_ref

		union any_ref {
			// Any pointer to function can be converted to a pointer to a different function type. Calling the
			// function through a pointer to a different function type is undefined, but converting such pointer
			// back to pointer to the original function type yields the pointer to the original function.
			// https://en.cppreference.com/w/cpp/language/reinterpret_cast

			template <typename RefT>
			explicit any_ref(RefT& ref) noexcept
				: m_pvRef(std::addressof(ref))
			{}

			template <typename RefT> requires std::is_function<RefT>::value
			explicit any_ref(RefT& ref) noexcept
				: m_fpvRef(reinterpret_cast<void(*)()>(std::addressof(ref)))
			{}

			template <typename RefT> // may be const and/or volatile
			TC_DEBUGINLINE RefT& get_ref() const& noexcept {
				static_assert(!std::is_reference<RefT>::value); 
				if constexpr (std::is_function<RefT>::value) {
					return *reinterpret_cast<RefT*>(m_fpvRef);
				} else {
					return *tc::void_cast<RefT>(tc::as_mutable_ptr(m_pvRef));
				}
			}

			void const* m_pvRef;
			void (*m_fpvRef)();
		};

		template <bool bNoExcept, typename Ret, typename... Args>
		using type_erased_function_ptr = Ret(*)(tc::no_adl::any_ref, Args...) noexcept(bNoExcept);

		template <bool bNoExcept, typename Func, typename Ret, typename... Args>
		struct make_type_erased_function_ptr final {
			TC_DEBUGINLINE tc::no_adl::type_erased_function_ptr<bNoExcept, Ret, Args...> operator()() const& noexcept {
				return [](tc::no_adl::any_ref anyref, Args... args) noexcept(bNoExcept) -> Ret { // implicit cast of stateless lambda to function pointer
					return tc_invoke_pack(anyref.get_ref<Func>(), tc_move_if_owned(args)); // MAYTHROW unless bNoExcept
				};
			}
		};

		template <bool bNoExcept, typename Func, typename... Args>
		struct make_type_erased_function_ptr<bNoExcept, Func, void, Args...> final {
			TC_DEBUGINLINE tc::no_adl::type_erased_function_ptr<bNoExcept, void, Args...> operator()() const& noexcept {
				return [](tc::no_adl::any_ref anyref, Args... args) noexcept(bNoExcept) { // implicit cast of stateless lambda to function pointer
					tc_invoke_pack(anyref.get_ref<Func>(), tc_move_if_owned(args)); // MAYTHROW unless bNoExcept
				};
			}
		};

		template <bool bNoExcept, typename Func, typename... Args>
		struct make_type_erased_function_ptr<bNoExcept, Func, tc::break_or_continue, Args...> final {
			TC_DEBUGINLINE tc::no_adl::type_erased_function_ptr<bNoExcept, tc::break_or_continue, Args...> operator()() const& noexcept {
				return [](tc::no_adl::any_ref anyref, Args... args) noexcept(bNoExcept) -> tc::break_or_continue { // implicit cast of stateless lambda to function pointer
					// Not tc::continue_if_not_break because it casts sink to const&.
					return tc_internal_continue_if_not_break(tc_invoke_pack(anyref.get_ref<Func>(), tc_move_if_owned(args))); // MAYTHROW unless bNoExcept
				};
			}
		};

		template <bool bNoExcept, typename Ret, typename... Args>
		struct function_ref_base {
			TC_DEBUGINLINE Ret operator()(Args... args) const& noexcept(bNoExcept) {
				return m_pfuncTypeErased(m_anyref, tc_move_if_owned(args)...); // MAYTHROW unless bNoExcept
			}
				
			template <typename Func> requires
				(!tc::reference_derived_from<Func, function_ref_base>)
				&& tc::invocable<std::remove_reference_t<Func>&, Args...>
				&& (
					tc::safely_convertible_to<decltype(tc_invoke_pack(std::declval<std::remove_reference_t<Func>&>(), std::declval<Args>())), Ret>
					|| std::same_as<Ret, tc::break_or_continue>
					|| std::is_void<Ret>::value
				)
			TC_DEBUGINLINE function_ref_base(Func&& func) noexcept
				: m_pfuncTypeErased(tc::no_adl::make_type_erased_function_ptr<bNoExcept, std::remove_reference_t<Func>, Ret, Args...>{}())
				, m_anyref(func)
			{
				static_assert(!std::is_member_function_pointer<Func>::value, "Raw member functions are not supported (how would you call them?).  Pass in a lambda or use std::mem_fn/tc_mem_fn instead.");
				static_assert(!std::is_pointer<Func>::value, "Pass in functions rather than function pointers.");

				static_assert(!bNoExcept || noexcept(tc_invoke_pack(std::declval<std::remove_reference_t<Func>&>(), std::declval<Args>())));
			}

		private:
			tc::no_adl::type_erased_function_ptr<bNoExcept, Ret, Args...> m_pfuncTypeErased;
			tc::no_adl::any_ref m_anyref;
		};

		template <typename Sig>
		struct function_ref;

		template <typename Ret, typename... Args>
		struct function_ref<Ret(Args...)> : tc::no_adl::function_ref_base</*bNoExcept*/false, Ret, Args...> {
			using base_ = typename function_ref::function_ref_base;
			using base_::base_;
			TC_DELETE_ASSIGNMENT_OF_DANGLING_TEMPORARY(function_ref)
		};

		template <typename Ret, typename... Args>
		struct function_ref<Ret(Args...) noexcept> : tc::no_adl::function_ref_base</*bNoExcept*/true, Ret, Args...> {
			using base_ = typename function_ref::function_ref_base;
			using base_::base_;
			TC_DELETE_ASSIGNMENT_OF_DANGLING_TEMPORARY(function_ref)
		};

		template <typename T>
		struct any_range_ref {
			// It used to be just `any_range_ref const&`, but due to the unconstrained generic constructor, this could pick up all sort of ranges as soon as `any_range_ref` is an associated type.
			template<tc::reference_derived_from<any_range_ref> Self>
			friend auto range_output_t_impl(Self&&) TC_UNEVALUATED -> boost::mp11::mp_list<T> {}

			template <typename Rng>
			TC_DEBUGINLINE any_range_ref(Rng&& rng) noexcept
				: m_pfuncTypeErased(
					[](tc::no_adl::any_ref anyrefRng, tc::no_adl::function_ref<tc::break_or_continue (T) noexcept> fn) noexcept -> tc::break_or_continue { // implicit cast of stateless lambda to function pointer
						return tc::for_each(anyrefRng.get_ref<std::remove_reference_t<Rng>>(), fn);
					}
				)
				, m_anyrefRng(rng)
			{}
			TC_DELETE_ASSIGNMENT_OF_DANGLING_TEMPORARY(any_range_ref)
		
			TC_DEBUGINLINE tc::break_or_continue operator()(tc::no_adl::function_ref<tc::break_or_continue (T) noexcept> fn) const& noexcept {
				return m_pfuncTypeErased(m_anyrefRng, fn);
			}

		protected:
			tc::no_adl::type_erased_function_ptr</*bNoExcept*/true, tc::break_or_continue, tc::no_adl::function_ref<tc::break_or_continue (T) noexcept>> m_pfuncTypeErased;
			tc::no_adl::any_ref m_anyrefRng;
		};

		template <typename T>
		struct any_random_access_range_ref : any_range_ref<T>, tc::iota_range_adaptor<any_random_access_range_ref<T>, std::size_t> {
		public:
			using typename any_random_access_range_ref::iota_range_adaptor::tc_index;

			template <tc::random_access_range Rng>
			any_random_access_range_ref(Rng&& rng) noexcept
				: any_range_ref<T>(rng)
				, m_pfuncAt([](tc::no_adl::any_ref anyrefRng, std::size_t idx) noexcept -> T {
					static_assert(!std::is_reference<T>::value || !tc::has_stashing_index<Rng>::value, "resulting reference would dangle");
					return tc::at(anyrefRng.get_ref<std::remove_reference_t<Rng>>(), idx);
				})
				, m_nSize(tc::size(rng))
			{}
			TC_DELETE_ASSIGNMENT_OF_DANGLING_TEMPORARY(any_random_access_range_ref)

		private:
			TC_DEFINE_THIS_TYPE;

			TC_STATIC_FINAL(begin_index)() const& noexcept -> tc_index {
				return 0;
			}

			TC_STATIC_FINAL(end_index)() const& noexcept -> tc_index {
				return m_nSize;
			}

			TC_STATIC_FINAL(dereference_index)(tc_index idx) const& noexcept -> T {
				return m_pfuncAt(this->m_anyrefRng, *idx);
			}

		private:
			tc::no_adl::type_erased_function_ptr</*bNoExcept*/true, T, std::size_t> m_pfuncAt;
			std::size_t m_nSize;
		};
	}
	using no_adl::function_ref;
	using no_adl::any_ref;
	using no_adl::any_range_ref;
	using no_adl::any_random_access_range_ref;
}

// ((type)(...)(name)) --> auot&& ... name
// ((type)(name)) --> auto&& name
#define TC_PP_GENERIC_PARAM(seq) \
	auto&& TC_PP_PARAM_PACK(seq) TC_PP_PARAM_NAME(seq)

#define TC_PP_PARAM_MAKE_REFERENCE_OR_VALUE(seq) \
	TC_PP_PARAM_NAME(seq) = tc::make_reference_or_value(tc_move_if_owned(TC_PP_PARAM_NAME(seq)))

#define TC_PP_PARAM_DEREFERENCE(seq) \
	*TC_PP_PARAM_NAME(seq)

#define TC_DECLARE_VIRTUAL_GENERATOR(type, name, cvref, except, /*optional parameter seq*/...) \
	using name ## _sink_t = tc::function_ref<tc::break_or_continue(type) MAYTHROW>; \
	void name ## _helper() const& except; \
	auto name(__VA_OPT__(TC_PP_ENUM_TRANSFORMED_SEQ(TC_PP_APPLY_MACRO, TC_PP_GENERIC_PARAM, __VA_ARGS__))) cvref noexcept { \
		using TOutput = type; /*If inlined, MSVC gets confused about types*/ \
		return tc::generator_range_output<std::add_rvalue_reference_t<TOutput>>([__VA_OPT__(TC_PP_ENUM_TRANSFORMED_SEQ(TC_PP_APPLY_MACRO, TC_PP_PARAM_MAKE_REFERENCE_OR_VALUE, __VA_ARGS__),) this](auto&& sink) noexcept(noexcept(name ## _helper()) && noexcept(sink(std::declval<TOutput>()))) { \
			return name ## _for_each(__VA_OPT__(TC_PP_ENUM_TRANSFORMED_SEQ(TC_PP_APPLY_MACRO, TC_PP_PARAM_DEREFERENCE, __VA_ARGS__),) tc_move_if_owned(sink)); \
		}); \
	} \
	virtual tc::break_or_continue name ## _for_each(__VA_OPT__(TC_PP_PARAMS_ENUM(__VA_ARGS__),) name ## _sink_t sink) cvref MAYTHROW
