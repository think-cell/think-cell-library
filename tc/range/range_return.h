// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "subrange.h"

namespace tc {
	namespace return_detail {
		template<typename Rng>
		constexpr decltype(auto) empty_slice(Rng&& rng) noexcept {
			auto it = tc::begin(rng);
			auto it2 = it;
			return tc::slice(tc_move_if_owned(rng), tc_move(it), tc_move(it2));
		}

		namespace no_adl {
			// Pack border as subrange

			struct return_take_base {
				template<typename It, typename Rng>
				static constexpr auto pack_border(It&& it, Rng&& rng) return_decltype_allow_xvalue_noexcept(
					tc::take(tc_move_if_owned(rng), tc_move_if_owned(it))
				)
			};

			struct return_drop_base {
				template<typename It, typename Rng>
				static constexpr auto pack_border(It&& it, Rng&& rng) return_decltype_allow_xvalue_noexcept(
					tc::drop(tc_move_if_owned(rng), tc_move_if_owned(it))
				)
			};

			template<typename ReturnSubrange>
			struct return_subrange_or_assert : ReturnSubrange {
				static constexpr bool allowed_if_always_has_border = true;

				template<typename... Args>
				static decltype(auto) pack_no_border(Args&&... args) noexcept {
					_ASSERTFALSE;
					return ReturnSubrange::pack_no_border(tc_move_if_owned(args)...);
				}
			};

			template<typename ReturnSubrange>
			struct return_subrange_or_none final {
				static constexpr bool allowed_if_always_has_border = false;

				template<typename It, typename Rng>
				static constexpr auto pack_border(It&& it, Rng&& rng) noexcept {
					return std::optional(ReturnSubrange::pack_border(tc_move_if_owned(it), tc_move_if_owned(rng)));
				}

				template<typename Rng, typename... OptEndIt>
				static constexpr decltype(std::optional(ReturnSubrange::pack_border(tc::begin(std::declval<Rng&>()), std::declval<Rng>()))) pack_no_border(Rng&&, OptEndIt&&...) noexcept {
					return std::nullopt;
				}
			};

			template<typename ReturnSubrange>
			struct return_subrange_or_all final : ReturnSubrange {
				static constexpr bool allowed_if_always_has_border = false;

				template<typename Rng, typename... OptEndIt>
				static constexpr decltype(ReturnSubrange::pack_border(tc::begin(std::declval<Rng&>()), std::declval<Rng>())) pack_no_border(Rng&& rng, OptEndIt&&...) noexcept {
					return tc_move_if_owned(rng);
				}
			};

			// Pack element as border before/after

			template<typename ReturnBorder, bool bSupportsNoElement>
			struct pack_as_border_base {
				static_assert( !ReturnBorder::allowed_if_always_has_border, "Specify what to return in the no_element case. Use bSupportsNoElement=false to _ASSERT it does not occur." );
				static constexpr bool requires_iterator = true;
				static constexpr bool supports_no_element = bSupportsNoElement;

				template<typename Rng, typename... OptEndIt>
				static constexpr auto pack_no_element(Rng&& rng, OptEndIt&&... itEnd) noexcept code_return_decltype_allow_xvalue(
					if constexpr( !bSupportsNoElement ) _ASSERTFALSE;,
					ReturnBorder::pack_no_border(tc_move_if_owned(rng), tc_move_if_owned(itEnd)...)
				)
			};

			template<typename ReturnBorder, bool bSupportsNoElement>
			struct pack_as_border_before : pack_as_border_base<ReturnBorder, bSupportsNoElement> {
				static constexpr bool allowed_if_always_has_border = true;
				template<typename It, typename Rng>
				static constexpr auto pack_element(It&& it, Rng&& rng, tc::unused /*ref*/={}) return_decltype_allow_xvalue_noexcept(
					ReturnBorder::pack_border(tc_move_if_owned(it), tc_move_if_owned(rng))
				)
				template<typename It, typename Rng>
				static constexpr decltype(auto) pack_border(It it, Rng&& rng) noexcept(noexcept(--it)) {
					if( tc::begin(rng) != it ) {
						--it;
						return ReturnBorder::pack_border(tc_move(it), tc_move_if_owned(rng));
					} else {
						return ReturnBorder::pack_no_border(tc_move_if_owned(rng));
					}
				}
				template<typename Rng, typename Begin, typename End>
				static constexpr auto pack_view(Rng&& rng, Begin&& begin, End&& end) return_decltype_allow_xvalue_noexcept(
					ReturnBorder::pack_border(tc_move_if_owned(begin), tc_move_if_owned(rng))
				)
			};

			template<typename ReturnBorder, bool bSupportsNoElement>
			struct pack_as_border_after : pack_as_border_base<ReturnBorder, bSupportsNoElement> {
				static constexpr bool allowed_if_always_has_border = true;
				template<typename It, typename Rng>
				static constexpr auto pack_element(It it, Rng&& rng, tc::unused /*ref*/={}) return_decltype_allow_xvalue_MAYTHROW(
					++it, // MAYTHROW
					ReturnBorder::pack_border(tc_move(it), tc_move_if_owned(rng))
				)
				template<typename It, typename Rng>
				static constexpr decltype(auto) pack_border(It it, Rng&& rng) noexcept(noexcept(--it)) {
					if( tc::end(rng) != it ) {
						++it;
						return ReturnBorder::pack_border(tc_move(it), tc_move_if_owned(rng));
					} else {
						return ReturnBorder::pack_no_border(tc_move_if_owned(rng));
					}
				}
				template<typename Rng, typename Begin, typename End>
				static constexpr auto pack_view(Rng&& rng, Begin&&, End&& end) return_decltype_allow_xvalue_noexcept(
					ReturnBorder::pack_border(tc_move_if_owned(end), tc_move_if_owned(rng))
				)
			};

			// Pack border as element before/after

			template<typename ReturnElement, bool c_bAmbiguousIfAlgorithmsMayProduceNoBorder = !std::same_as<ReturnElement, tc::return_element>>
			struct pack_as_element_base {
				static constexpr bool allowed_if_always_has_border = true; // element before/after may not exist, even if we have a border.
				static_assert( ReturnElement::requires_iterator );

				static constexpr auto pack_no_border(auto&& rng, auto&&... itEnd) noexcept(noexcept(ReturnElement::pack_no_element(tc_move_if_owned(rng), tc_move_if_owned(itEnd)...))) -> decltype(auto) {
					static_assert(!c_bAmbiguousIfAlgorithmsMayProduceNoBorder);
					return ReturnElement::pack_no_element(tc_move_if_owned(rng), tc_move_if_owned(itEnd)...);
				}
			};

			template<typename ReturnElement>
			struct pack_as_element_before_may_be_outside final : pack_as_element_base<ReturnElement, /*c_bAmbiguousIfAlgorithmsMayProduceNoBorder*/false> {
				template<typename It, typename Rng>
				static constexpr auto pack_border(It&& it, Rng&& rng) return_decltype_MAYTHROW(
					ReturnElement::pack_element((tc::discard(--it), tc_move_if_owned(it)), tc_move_if_owned(rng))
				)
			};

			template<typename ReturnElement>
			struct pack_as_element_after_may_be_outside final : pack_as_element_base<ReturnElement, /*c_bAmbiguousIfAlgorithmsMayProduceNoBorder*/false> {
				template<typename It, typename Rng>
				static constexpr auto pack_border(It&& it, Rng&& rng) return_decltype_allow_xvalue_MAYTHROW(
					ReturnElement::pack_element(tc_move_if_owned(it), tc_move_if_owned(rng))
				)
			};

			template<typename ReturnElement>
			struct pack_as_element_before_must_be_inside final : pack_as_element_base<ReturnElement> {
				template<typename It, typename Rng>
				static constexpr decltype(auto) pack_border(It&& it, Rng&& rng) noexcept(noexcept(--it)) {
					if( tc::begin(rng) != it ) {
						--it;
						return ReturnElement::pack_element(tc_move_if_owned(it), tc_move_if_owned(rng));
					} else {
						return ReturnElement::pack_no_element(tc_move_if_owned(rng));
					}
				}
			};

			template<typename ReturnElement>
			struct pack_as_element_after_must_be_inside final : pack_as_element_base<ReturnElement> {
				template<typename It, typename Rng>
				static constexpr decltype(auto) pack_border(It&& it, Rng&& rng) noexcept {
					if( tc::end(rng) != it ) {
						return ReturnElement::pack_element(tc_move_if_owned(it), tc_move_if_owned(rng));
					} else {
						return ReturnElement::pack_no_element(tc_move_if_owned(rng), tc_move_if_owned(it));
					}
				}
			};
		}
	}

	namespace no_adl {
		/////////////////////////////////////
		// return void

		struct return_void final {
			static constexpr bool requires_iterator = false;
			static constexpr bool allowed_if_always_has_border = true;

			static constexpr void pack_border(tc::unused /*it*/, tc::unused /*rng*/) noexcept {}
			static constexpr void pack_no_border(tc::unused /*rng*/) noexcept {}
			static constexpr void pack_no_border(tc::unused /*rng*/, tc::unused /*itEnd*/) noexcept {}
			static constexpr void pack_element(tc::unused /*it*/, tc::unused /*rng*/) noexcept {}
			static constexpr void pack_element(tc::unused /*it*/, tc::unused /*rng*/, tc::unused /*ref*/) noexcept {}
			template<typename Rng>
			static constexpr void pack_element(tc::unused /*ref*/) noexcept {}
			static constexpr void pack_no_element(tc::unused) noexcept {}
			static constexpr void pack_no_element(tc::unused, tc::unused /*itEnd*/) noexcept {}
			template<typename Rng>
			static constexpr void pack_no_element() noexcept {}
			static constexpr void pack_view(tc::unused /*rng*/, tc::unused /*itBegin*/, tc::unused /*itEnd*/) noexcept {}
		};

		/////////////////////////////////////
		// return bool

		struct return_bool {
			static constexpr bool requires_iterator = false;
			static constexpr bool allowed_if_always_has_border = false;

			static constexpr bool pack_border(tc::unused /*it*/, tc::unused /*rng*/) noexcept {
				return true;
			}
			static constexpr bool pack_no_border(tc::unused /*rng*/) noexcept {
				return false;
			}
			static constexpr bool pack_no_border(tc::unused /*rng*/, tc::unused /*itEnd*/) noexcept {
				return false;
			}

			static constexpr bool pack_element(tc::unused /*it*/, tc::unused /*rng*/) noexcept {
				return true;
			}
			static constexpr bool pack_element(tc::unused /*it*/, tc::unused /*rng*/, tc::unused /*ref*/) noexcept {
				return true;
			}
			template<typename Rng>
			static constexpr bool pack_element(tc::unused /*ref*/) noexcept {
				return true;
			}
			static constexpr bool pack_no_element(tc::unused) noexcept {
				return false;
			}
			static constexpr bool pack_no_element(tc::unused, tc::unused /*itEnd*/) noexcept {
				return false;
			}
			template<typename Rng>
			static constexpr bool pack_no_element() noexcept {
				return false;
			}

			static constexpr bool pack_view(tc::unused /*rng*/, tc::unused /*itBegin*/, tc::unused /*itEnd*/) noexcept {
				return true;
			}
		};

		/////////////////////////////////////
		// controlling bound return

		// returning bound

		struct return_border {
			static constexpr bool allowed_if_always_has_border = true;

			template<typename It>
			static constexpr tc::decay_t<It> pack_border(It&& it, tc::unused /*rng*/) noexcept {
				return tc_move_if_owned(it);
			}

			template<typename Rng, typename... OptEndIt>
			static auto pack_no_border(Rng&& rng, OptEndIt&&...) noexcept {
				_ASSERTFALSE;
				return tc::begin(rng);
			}
		};

		struct return_border_or_begin final : return_border {
			static constexpr bool allowed_if_always_has_border = false;

			template<typename Rng, typename... OptEndIt>
			static constexpr auto pack_no_border(Rng&& rng, OptEndIt&&...) noexcept {
				return tc::begin(rng);
			}
		};

		struct return_border_or_end final : return_border {
			static constexpr bool allowed_if_always_has_border = false;

			template<typename Rng>
			static constexpr tc::iterator_t<Rng> pack_no_border(Rng&& rng) noexcept {
				static_assert(tc::common_range<Rng>, "return_border_or_end requires the algorithm to compute the end iterator for non-common_range's");
				return tc::end(rng);
			}

			template<typename Rng>
			static constexpr auto pack_no_border(Rng&& rng, tc::iterator_t<Rng>&& itEnd) noexcept {
				return itEnd;
			}
		};

		struct return_border_or_null final {
			static constexpr bool allowed_if_always_has_border = false;

			template<typename It, typename Rng>
			static constexpr auto pack_border(It&& it, Rng&&) noexcept {
				return tc::border_t<tc::decay_t<It>>(tc_move_if_owned(it));
			}

			template<typename Rng, typename... OptEndIt>
			static constexpr auto pack_no_border(Rng&&, OptEndIt&&...) noexcept {
				return tc::border_t<tc::decay_t<decltype(tc::begin(std::declval<Rng&>()))>>{};
			}
		};

		struct return_border_index final {
			static constexpr bool allowed_if_always_has_border = true;

			template<typename It, typename Rng>
			static constexpr auto pack_border(It&& it, Rng&& rng) noexcept {
				return tc::make_size_proxy(it - tc::begin(rng));
			}

			template<typename Rng, typename... OptEndIt>
			static auto pack_no_border(Rng&&, OptEndIt&&...) noexcept {
				_ASSERTFALSE;
				return decltype(tc::make_size_proxy(tc::begin(std::declval<Rng&>()) - tc::begin(std::declval<Rng&>())))(0);
			}
		};

		// returning range

		struct return_take_or_empty : return_detail::no_adl::return_take_base {
			static constexpr bool allowed_if_always_has_border = false;

			template<typename Rng, typename... OptEndIt>
			static constexpr auto pack_no_border(Rng&& rng, OptEndIt&&...) return_decltype_allow_xvalue_MAYTHROW(
				tc::take(tc_move_if_owned(rng), tc::begin(rng))
			)
		};

		struct return_drop_or_empty : return_detail::no_adl::return_drop_base {
			static constexpr bool allowed_if_always_has_border = false;

			template<typename Rng>
			static constexpr auto pack_no_border(Rng&& rng) return_decltype_allow_xvalue_MAYTHROW(
				tc::drop(tc_move_if_owned(rng), tc::end(rng))
			)

			template<typename Rng>
			static constexpr auto pack_no_border(Rng&& rng, tc::iterator_t<Rng>&& itEnd) return_decltype_allow_xvalue_MAYTHROW(
				tc::drop(tc_move_if_owned(rng), tc_move(itEnd))
			)
		};

		/////////////////////////////////////
		// controlling element return

		// returning element

		struct return_element {
			static constexpr bool requires_iterator = true;
			static constexpr bool supports_no_element = false;

			template<typename It>
			static constexpr tc::decay_t<It> pack_element(It&& it, tc::unused /*rng*/, tc::unused /*ref*/={}) noexcept {
				return tc_move_if_owned(it);
			}

			template<typename Rng>
			static auto pack_no_element(Rng&& rng, auto&&... /*itEnd*/) noexcept {
				_ASSERTFALSE;
				return tc::begin(rng);
			}
		};

		struct return_element_or_null final {
			static constexpr bool requires_iterator = true;
			static constexpr bool supports_no_element = true;

			template<typename It>
			static constexpr auto pack_element(It&& it, tc::unused /*rng*/, tc::unused /*ref*/={}) noexcept {
				return tc::make_element(tc_move_if_owned(it));
			}

			template<typename Rng>
			static constexpr auto pack_no_element(Rng&&, auto&&... /*itEnd*/) noexcept {
				return tc::element_t<tc::decay_t<decltype(tc::begin(std::declval<Rng&>()))>>{}; // value initialization to initialize pointers to nullptr
			}
		};

		struct return_element_or_front final : return_element {
			static constexpr bool supports_no_element = true;

			template<typename Rng>
			static constexpr auto pack_no_element(Rng&& rng, auto&&... /*itEnd*/) noexcept {
				return tc::begin(rng);
			}
		};

		struct return_element_or_back final : return_element {
			static constexpr bool supports_no_element = true;

			template<typename Rng>
			static constexpr auto pack_no_element(Rng&& rng) noexcept {
				return tc::end_prev<tc::return_border>(tc_move_if_owned(rng));
			}

			template<typename Rng>
			static constexpr auto pack_no_element(Rng&& rng, auto&& itEnd) noexcept {
				_ASSERTE(tc::begin(rng) != itEnd);
				return tc::prev(tc_move_if_owned(itEnd));
			}
		};

		struct return_value {
			static constexpr bool requires_iterator = false;
			static constexpr bool supports_no_element = false;

			// Don't take it by value, or ref may be invalidated
			template<typename Rng, typename Ref>
			static constexpr tc::range_value_t<Rng> pack_element(tc::unused /*it*/, Rng&&, Ref&& ref) noexcept {
				return tc_move_if_owned(ref);
			}
			template<typename It, typename Rng>
			static constexpr tc::range_value_t<Rng> pack_element(It&& it, Rng&&) noexcept(
				tc::nothrow_dereferenceable<It> &&
				tc::nothrow_constructible_from<tc::range_value_t<Rng>, decltype(*tc_move_if_owned(it))>
			) {
				return *tc_move_if_owned(it);
			}
			template<typename Rng, typename Ref>
			static constexpr tc::range_value_t<Rng> pack_element(Ref&& ref) noexcept {
				return tc_move_if_owned(ref);
			}
			template<typename Rng>
			static auto pack_no_element(Rng&&, auto&&... /*itEnd*/) noexcept {
				_ASSERTFALSE;
				return tc::construct_default_or_terminate<tc::range_value_t<Rng>>();
			}
			template<typename Rng>
			static auto pack_no_element() noexcept {
				_ASSERTFALSE;
				return tc::construct_default_or_terminate<tc::range_value_t<Rng>>();
			}
		};

		struct return_value_or_default final : return_value {
			static constexpr bool supports_no_element = true;

			template<typename Rng>
			static constexpr tc::range_value_t<Rng> pack_no_element(Rng&&, auto&&... /*itEnd*/) noexcept {
				return {};
			}
			template<typename Rng>
			static constexpr tc::range_value_t<Rng> pack_no_element() noexcept {
				return {};
			}
		};

		struct return_value_or_none final {
			static constexpr bool requires_iterator = false;
			static constexpr bool supports_no_element = true;

			// Don't take it by value, or ref may be invalidated
			template<typename Rng, typename Ref>
			static constexpr std::optional<tc::range_value_t<Rng>> pack_element(tc::unused /*it*/, Rng&&, Ref&& ref) noexcept {
				return tc_move_if_owned(ref);
			}
			template<typename It, typename Rng>
			static constexpr std::optional<tc::range_value_t<Rng>> pack_element(It&& it, Rng&&) noexcept(
				tc::nothrow_dereferenceable<It> &&
				tc::nothrow_constructible_from<tc::range_value_t<Rng>, decltype(*tc_move_if_owned(it))>
			) {
				return *tc_move_if_owned(it);
			}
			template<typename Rng, typename Ref>
			static constexpr std::optional<tc::range_value_t<Rng>> pack_element(Ref&& ref) noexcept {
				return tc_move_if_owned(ref);
			}
			template<typename Rng>
			static constexpr std::optional<tc::range_value_t<Rng>> pack_no_element(Rng&&, auto&&... /*itEnd*/) noexcept {
				return std::nullopt;
			}
			template<typename Rng>
			static constexpr std::optional<tc::range_value_t<Rng>> pack_no_element() noexcept {
				return std::nullopt;
			}
		};

		struct return_reference_does_not_allow_stashing_iterators {
			return_reference_does_not_allow_stashing_iterators() noexcept; // no definition to cause linker error
			return_reference_does_not_allow_stashing_iterators(auto&&) noexcept : return_reference_does_not_allow_stashing_iterators() {}
			~return_reference_does_not_allow_stashing_iterators(); // no definition to cause linker error
		};

		struct return_reference {
			static constexpr bool requires_iterator = true;
			static constexpr bool supports_no_element = false;

			template<typename Rng>
			using reference_t = std::conditional_t<tc::has_stashing_index<std::remove_cvref_t<Rng>>::value,
				return_reference_does_not_allow_stashing_iterators,
				tc::range_element_reference_t<Rng>
			>;

			template<typename It, typename Rng, typename Ref>
			static constexpr reference_t<Rng> pack_element(It&& it, Rng&& rng, Ref&& ref) noexcept(
				tc_conditional_noexcept(
					TC_FWD(tc::safely_convertible_to<Ref&&, tc::range_element_reference_t<Rng>>),
					TC_FWD(tc::nothrow_constructible_from<reference_t<Rng>, decltype(std::forward<tc::range_element_reference_t<Rng>>(tc_move_if_owned(ref)))>),
					noexcept(tc::dereference_index(tc_move_if_owned(rng), tc::iterator_to_index<Rng>(tc_move_if_owned(it))))
				)
			) {
#ifdef TC_DEBUG
				if constexpr(std::is_reference<tc::range_element_reference_t<Rng>>::value) {
					_ASSERTE(std::addressof(*tc::decay_copy(it))==std::addressof(ref)); // specialize is_stashing_element<Element>
				}
#endif
				if constexpr(tc::safely_convertible_to<Ref&&, tc::range_element_reference_t<Rng>>) {
					return std::forward<tc::range_element_reference_t<Rng>>(tc_move_if_owned(ref));
				} else {
					return tc::dereference_index(tc_move_if_owned(rng), tc::iterator_to_index<Rng>(tc_move_if_owned(it)));
				}
			}
			template<typename It, typename Rng>
			static constexpr reference_t<Rng> pack_element(It&& it, Rng&& rng) noexcept(
				noexcept(tc::dereference_index(tc_move_if_owned(rng), tc::iterator_to_index<Rng>(tc_move_if_owned(it))))
			) {
#ifdef TC_DEBUG
				if constexpr(std::is_reference<tc::range_element_reference_t<Rng>>::value) {
					_ASSERTE(std::addressof(*tc::decay_copy(it))==std::addressof(*it)); // specialize is_stashing_element<Element>
				}
#endif
				return tc::dereference_index(tc_move_if_owned(rng), tc::iterator_to_index<Rng>(tc_move_if_owned(it)));
			}
			template<typename Rng>
			static decltype(auto) pack_no_element(Rng&& rng, auto&&... /*itEnd*/) noexcept {
				_ASSERTFALSE;
				return pack_element(tc::begin(rng), tc_move_if_owned(rng));
			}
		};

		struct return_reference_or_none final {
			static constexpr bool requires_iterator = true;
			static constexpr bool supports_no_element = true;

			template<typename Rng>
			using optional_t = tc::optional<tc::range_element_reference_t<Rng>>; // may be optional value

			template<typename It, typename Rng, typename Ref>
			static constexpr auto pack_element(It&& it, Rng&& rng, Ref&& ref) return_ctor_MAYTHROW(
				optional_t<Rng>, { return_reference::pack_element(tc_move_if_owned(it), tc_move_if_owned(rng), tc_move_if_owned(ref)) }
			)
			template<typename It, typename Rng>
			static constexpr auto pack_element(It&& it, Rng&& rng) return_ctor_MAYTHROW(
				optional_t<Rng>, { return_reference::pack_element(tc_move_if_owned(it), tc_move_if_owned(rng)) }
			)
			template<typename Rng>
			static constexpr optional_t<Rng> pack_no_element(Rng&&, auto&&... /*itEnd*/) noexcept {
				return std::nullopt;
			}
		};

		struct return_ptr {
			static constexpr bool requires_iterator = true;
			static constexpr bool supports_no_element = false;
			
			template<typename Rng> requires tc::static_verify<std::is_lvalue_reference<return_reference::reference_t<Rng>>::value>
			using ptr_t = tc::ptr<std::remove_reference_t<return_reference::reference_t<Rng>>>;

			template<typename It, typename Rng, typename Ref>
			static constexpr auto pack_element(It&& it, Rng&& rng, Ref&& ref) return_ctor_MAYTHROW(
				ptr_t<Rng>, { return_reference::pack_element(tc_move_if_owned(it), tc_move_if_owned(rng), tc_move_if_owned(ref)) }
			)
			template<typename It, typename Rng>
			static constexpr auto pack_element(It&& it, Rng&& rng) return_ctor_MAYTHROW(
				ptr_t<Rng>, { return_reference::pack_element(tc_move_if_owned(it), tc_move_if_owned(rng)) }
			)

			template<typename Rng>
			static decltype(auto) pack_no_element(Rng&& rng, auto&&... /*itEnd*/) noexcept {
				_ASSERTFALSE;
				return pack_element(tc::begin(rng), tc_move_if_owned(rng));
			}
		};

		struct return_ptr_or_null final : return_ptr {
			static constexpr bool supports_no_element = true;

			template<typename Rng>
			static constexpr ptr_t<Rng> pack_no_element(Rng&&, auto&&... /*itEnd*/) noexcept {
				return std::nullopt;
			}
		};

		struct return_element_index {
			static constexpr bool requires_iterator = true;
			static constexpr bool supports_no_element = false;

			template<typename It, typename Rng>
			static constexpr auto pack_element(It&& it, Rng&& rng, tc::unused /*ref*/={}) noexcept {
				return tc::make_size_proxy(it - tc::begin(rng));
			}

			template<typename Rng>
			static auto pack_no_element(Rng&&, auto&&... /*itEnd*/) noexcept {
				_ASSERTFALSE;
				return decltype(tc::make_size_proxy(tc::begin(std::declval<Rng&>()) - tc::begin(std::declval<Rng&>())))(0);
			}
		};

		struct return_element_index_or_none final {
			static constexpr bool requires_iterator = true;
			static constexpr bool supports_no_element = true;

			template<typename It, typename Rng>
			static constexpr auto pack_element(It&& it, Rng&& rng, tc::unused /*ref*/={}) noexcept {
				return std::optional(tc::make_size_proxy(it - tc::begin(rng)));
			}

			template<typename Rng>
			static constexpr decltype(std::optional(tc::make_size_proxy(tc::begin(std::declval<Rng&>()) - tc::begin(std::declval<Rng&>())))) pack_no_element(Rng&&, auto&&... /*itEnd*/) noexcept {
				return std::nullopt;
			}
		};

		struct return_element_index_or_size final : return_element_index {
			static constexpr bool supports_no_element = true;

			template<typename Rng>
			static constexpr auto pack_no_element(Rng&& rng) noexcept {
				return decltype(tc::make_size_proxy(tc::begin(std::declval<Rng&>()) - tc::begin(std::declval<Rng&>())))(tc::size(rng));
			}

			template<typename Rng>
			static constexpr auto pack_no_element(Rng&& rng, auto&& itEnd) noexcept {
				if constexpr(tc::has_constexpr_size<Rng> || tc::has_mem_fn_size<Rng>) {
					return pack_no_element(tc_move_if_owned(rng));
				} else {
					return tc::make_size_proxy(tc::as_unsigned(itEnd - tc::begin(rng)));
				}
			}
		};

		struct return_singleton_range {
			static constexpr bool requires_iterator = true;
			static constexpr bool supports_no_element = false;

			template<typename It, typename Rng>
			static constexpr decltype(auto) pack_element(It&& it, Rng&& rng, tc::unused /*ref*/={}) noexcept(tc::nothrow_incrementable<It&>) {
				return tc::slice(tc_move_if_owned(rng), it, tc::next(it));
			}
			template<typename Rng>
			static decltype(auto) pack_no_element(Rng&& rng, auto&&... /*itEnd*/) noexcept {
				// safe choice is empty because result may be empty
				_ASSERTFALSE;
				return tc::return_detail::empty_slice(tc_move_if_owned(rng));
			}
		};

		struct return_singleton_range_or_empty final : return_singleton_range {
			static constexpr bool supports_no_element = true;

			template<typename Rng>
			static constexpr auto pack_no_element(Rng&& rng, auto&&... /*itEnd*/) return_decltype_noexcept(
				tc::return_detail::empty_slice(tc_move_if_owned(rng))
			)
		};

		/////////////////////////////////////
		// controlling view return

		struct return_view {
			template<typename Rng, typename Begin, typename End>
			static constexpr auto pack_view(Rng&& rng, Begin&& begin, End&& end) return_decltype_noexcept(
				tc::slice(tc_move_if_owned(rng), tc_move_if_owned(begin), tc_move_if_owned(end))
			)

			template<typename Rng>
			static decltype(auto) pack_no_element(Rng&& rng, auto&&... /*itEnd*/) noexcept {
				_ASSERTFALSE;
				return tc::sliceable(tc_move_if_owned(rng));
			}
		};

		struct return_view_or_none final {
			template<typename Rng, typename Begin, typename End>
			static constexpr auto pack_view(Rng&& rng, Begin&& begin, End&& end) noexcept {
				return std::optional(return_view::pack_view(tc_move_if_owned(rng), tc_move_if_owned(begin), tc_move_if_owned(end)));
			}

			template<typename Rng>
			static decltype(std::optional(return_view::pack_no_element(std::declval<Rng>()))) pack_no_element(Rng&&, auto&&... /*itEnd*/) noexcept {
				return std::nullopt;
			}
		};

		struct return_view_or_empty final : return_view {
			template<typename Rng>
			static constexpr auto pack_no_element(Rng&& rng, auto&&... /*itEnd*/) return_decltype_noexcept(
				tc::return_detail::empty_slice(tc_move_if_owned(rng))
			)
		};

		struct return_begin_index final {
			template<typename Rng, typename Begin, typename End>
			static constexpr decltype(auto) pack_view(Rng&& rng, Begin&& begin, End&& end) noexcept {
				return tc::make_size_proxy(begin - tc::begin(rng));
			}

			template<typename Rng>
			static decltype(auto) pack_no_element(Rng&& rng, auto&&... /*itEnd*/) noexcept {
				_ASSERTFALSE;
				return decltype(tc::make_size_proxy(tc::begin(std::declval<Rng&>()) - tc::begin(std::declval<Rng&>())))(0);
			}
		};

		struct return_end_index final {
			template<typename Rng, typename Begin, typename End>
			static constexpr decltype(auto) pack_view(Rng&& rng, Begin&& begin, End&& end) noexcept {
				return tc::make_size_proxy(end - tc::begin(rng));
			}

			template<typename Rng>
			static decltype(auto) pack_no_element(Rng&& rng, auto&&... /*itEnd*/) noexcept {
				_ASSERTFALSE;
				return decltype(tc::make_size_proxy(tc::begin(std::declval<Rng&>()) - tc::begin(std::declval<Rng&>())))(0);
			}
		};
	} // namespace no_adl

	namespace return_detail::no_adl {
		struct return_drop_or_assert_base : tc::no_adl::return_drop_or_empty {
			using return_drop_or_empty::pack_no_border;

			template<typename CharPtr> requires tc::actual_char_ptr<std::remove_reference_t<CharPtr>>
			static constexpr CharPtr&& pack_no_border(CharPtr&& pch) noexcept {
				return tc_move_if_owned(pch);
			}
		};
	}
}
