// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/assert_defs.h"
#include "../base/type_traits_fwd.h"
#include "../base/functors.h"
#include "../base/tag_type.h"
#include "../base/casts.h"
#include "../container/string.h"

#include <type_traits>
#include <iterator>
#include <ranges>

namespace tc {
	namespace begin_end_detail {
		enum class EOverload { eoverloadMEMFN, eoverloadADLTAG };
		using EOverload::eoverloadMEMFN, EOverload::eoverloadADLTAG;

		TC_SELECT_OVERLOAD(
			((typename)(Rng)),
			// Prefer member function over adl-tag to avoid potential instantiation of template parameters which may require completeness.
			((0, eoverloadMEMFN, requires {
				std::declval<Rng&&>().begin();
				std::declval<Rng&&>().end();
			}))
			((1, eoverloadADLTAG))
		)
	}

	namespace begin_end_adl {
		TC_DEFINE_ADL_TAG_TYPE(begin_end_tag);
	}

	template <typename Rng>
	concept borrowed_range_impl = (std::is_lvalue_reference<Rng>::value || std::ranges::enable_borrowed_range<std::remove_cvref_t<Rng>>);

	template<tc::borrowed_range_impl Rng> requires (tc::begin_end_detail::eoverloadMEMFN == tc::begin_end_detail::select_overload<Rng>::value)
	[[nodiscard]] TC_DEBUGINLINE constexpr auto begin(Rng&& rng) return_decltype_MAYTHROW(
		rng.begin()
	)

	template<tc::borrowed_range_impl Rng TC_REQUIRES_CWG2369_WORKAROUND(tc::begin_end_detail::eoverloadADLTAG == tc::begin_end_detail::select_overload<Rng>::value)
	[[nodiscard]] TC_DEBUGINLINE constexpr auto begin(Rng&& rng) return_decltype_MAYTHROW(
		// Rng has free begin found by tag
		begin(begin_end_adl::begin_end_tag, rng)
	)

	template<tc::borrowed_range_impl Rng> requires (tc::begin_end_detail::eoverloadMEMFN == tc::begin_end_detail::select_overload<Rng>::value)
	[[nodiscard]] TC_DEBUGINLINE constexpr auto end(Rng&& rng) return_decltype_MAYTHROW(
		rng.end()
	)

	template<tc::borrowed_range_impl Rng TC_REQUIRES_CWG2369_WORKAROUND(tc::begin_end_detail::eoverloadADLTAG == tc::begin_end_detail::select_overload<Rng>::value)
	[[nodiscard]] TC_DEBUGINLINE constexpr auto end(Rng&& rng) return_decltype_MAYTHROW(
		// Rng has free end found by tag
		end(begin_end_adl::begin_end_tag, rng)
	)

	template<typename Rng>
	using iterator_t = decltype(tc::begin(std::declval<Rng&>()));
	template<typename Rng>
	using sentinel_t = decltype(tc::end(std::declval<Rng&>()));

	// True if it `T` is always equal to the result of `tc::end(rng)`.
	template<typename T, typename Rng>
	concept end_sentinel_of = std::same_as<T, tc::sentinel_t<Rng>> && tc::empty_type<T>;

	template<typename Rng>
	concept range_with_iterators = requires {
		typename tc::iterator_t<Rng>;
		typename tc::sentinel_t<Rng>;
	};

	template<typename Rng>
	concept common_range = tc::range_with_iterators<Rng> && std::same_as<tc::iterator_t<Rng>, tc::sentinel_t<Rng>>;

	// `Rng` models `tc::borrowed_range` iff the validity of iterators of `Rng` is not tied to the lifetime of the `Rng` object:
	// * references to containers (not containers themselves)
	// * tc::span
	// * ...
	template<typename Rng>
	concept borrowed_range = tc::range_with_iterators<Rng> && tc::borrowed_range_impl<Rng>;

	// For convenience, you can specialize `tc::enable_borrowed_range` instead of `std::ranges::enable_borrowed_range` which doesn't require opening up a separate namespace.
	// (There is a specialization of `std::ranges::enable_borrowed_range` at the end of the file.)
	template<typename Rng>
	auto constexpr enable_borrowed_range = nullptr; // primary is "disabled"

	template<typename Rng>
	concept input_range = tc::range_with_iterators<Rng> && std::input_iterator<tc::iterator_t<Rng>>;
	template<typename Rng>
	concept forward_range = tc::input_range<Rng> && std::forward_iterator<tc::iterator_t<Rng>>;
	template<typename Rng>
	concept bidirectional_range = tc::forward_range<Rng> && std::bidirectional_iterator<tc::iterator_t<Rng>>;
	template<typename Rng>
	concept random_access_range = tc::bidirectional_range<Rng> && std::random_access_iterator<tc::iterator_t<Rng>>;
	template <typename Rng>
	concept contiguous_range = tc::range_with_iterators<Rng> && std::contiguous_iterator<tc::iterator_t<Rng>>;

	namespace make_adl {
		template<typename T, typename It> requires
			std::is_pointer<T>::value &&
			tc::safely_convertible_to<decltype(std::addressof(*std::declval<It>())), T> &&
			std::contiguous_iterator<It>
		constexpr T make_impl(adl_tag_t, std::type_identity<T>, It&& it) noexcept {
			return std::to_address(it);
		}
	}

	namespace no_adl {
		// By standard, the lifetime of a reference may be limited to the lifetime of the iterator ("stashing iterators").
		// Stashing is forbidden for C++17 iterators that fulfill the ForwardIterator/BidirectionalIterator concept.
		// This essentially follows from the multipass guarantee: a==b <--> *a points to the same object as *b.
		// The C++17 STL still comes with some stashing iterators (LegacyForwardIterator/LegacyBidirectionalIterator concept).
		// A notable example is std::filesystem::path::iterator. Unfortunately, neither std:: nor boost::iterator_traits allows
		// us to tell apart legacy from non-stashing iterators.
		// tc::counting_iterator are stashing, as well as the iterators of all ranges adapted from a counting range.
		template <typename Element>
		struct is_stashing_element : tc::constant<false> {};

		template <typename Element> requires (Element::c_bHasStashingElement())
		struct is_stashing_element<Element> : tc::constant<Element::c_bHasStashingElement()> {};
	}
	using no_adl::is_stashing_element;

	namespace prefers_for_each_adl {
		TC_DEFINE_ADL_TAG_TYPE(adl_tag)
	}
	template <typename Rng>
	concept prefers_for_each = !tc::range_with_iterators<Rng> ||
		tc::is_constant_true<decltype(/*adl*/prefers_for_each_impl(std::declval<Rng>()))> ||
		!requires { /*adl*/prefers_for_each_impl(std::declval<Rng>()); }
			&& tc::is_constant_true<decltype(/*adl*/prefers_for_each_impl(prefers_for_each_adl::adl_tag, std::declval<Rng>()))>;

#if defined(__clang__) || defined(__GNUC__)
		// workaround Xcode14 clang segmentation fault
		// gcc 15.1 has problem with TRAITFROMCONCEPT
		template<typename T>
		using TC_IS_RANGE_WITH_ITERATORS_WORKAROUND = tc::constant<tc::range_with_iterators<T>>;
		template<typename T>
		using TC_PREFERS_FOR_EACH_WORKAROUND = tc::constant<tc::prefers_for_each<T>>;
#else
#define TC_IS_RANGE_WITH_ITERATORS_WORKAROUND TRAITFROMCONCEPT(tc::range_with_iterators)
#define TC_PREFERS_FOR_EACH_WORKAROUND TRAITFROMCONCEPT(tc::prefers_for_each)
#endif

	template<typename... Rng>
	consteval std::size_t select_generator_index() noexcept {
		using PureGenerator = tc::mp_find_unique_if<
			boost::mp11::mp_list<Rng...>,
			boost::mp11::mp_not_fn<TC_IS_RANGE_WITH_ITERATORS_WORKAROUND>::template fn
		>;
		if constexpr(PureGenerator::found) {
			return PureGenerator::index;
		} else {
			// Heuristically select generator of range with complex iterators.
			return boost::mp11::mp_find_if<
				boost::mp11::mp_list<Rng...>,
				TC_PREFERS_FOR_EACH_WORKAROUND
			>::value % sizeof...(Rng); // mp_find_if returns sizeof...(Rng) in case no type satisfies the predicate.
		}
	}

	template <typename ... Rng>
	concept ranges_with_common_reference
		= (... && tc::range_with_iterators<Rng>) && requires { typename tc::common_reference_t<std::iter_reference_t<tc::iterator_t<Rng>>...>; };

	namespace range_output_t_adl {
		TC_DEFINE_ADL_TAG_TYPE(adl_tag);

		template<typename T, T... t>
		auto range_output_t_impl(adl_tag_t, std::integer_sequence<T, t...> const&) TC_UNEVALUATED -> boost::mp11::mp_list<tc::constant<t>...>;
	}

	namespace range_output_no_adl {
		template<typename Rng>
		struct from_iter_reference {};

		template<typename Rng> requires (!std::is_void<std::iter_reference_t<tc::iterator_t<Rng>>>::value)
		struct from_iter_reference<Rng> {
			using type = boost::mp11::mp_list<tc::remove_rvalue_reference_t<std::iter_reference_t<tc::iterator_t<Rng>>>>;
		};

		template<typename Rng>
		struct from_adl_with_tag : from_iter_reference<Rng> {};

		template<typename Rng> requires requires { /*adl*/range_output_t_impl(tc::range_output_t_adl::adl_tag, std::declval<Rng>()); }
		struct from_adl_with_tag<Rng> {
			using type = decltype(/*adl*/range_output_t_impl(tc::range_output_t_adl::adl_tag, std::declval<Rng>()));
			static_assert(tc::decayed<type> && tc::instance<type, boost::mp11::mp_list>);
			static_assert(!boost::mp11::mp_any_of<type, std::is_rvalue_reference>::value);
		};

		template<typename Rng>
		struct from_adl final : from_adl_with_tag<Rng> {};

		template<typename Rng> requires requires { /*adl*/range_output_t_impl(std::declval<Rng>()); }
		struct from_adl<Rng> {
			using type = decltype(/*adl*/range_output_t_impl(std::declval<Rng>()));
			static_assert(tc::decayed<type> && tc::instance<type, boost::mp11::mp_list>);
			static_assert(!boost::mp11::mp_any_of<type, std::is_rvalue_reference>::value);
		};
	}
	template<typename Rng>
	using range_output_t = typename range_output_no_adl::from_adl<Rng>::type;

	template<typename Rng>
	using iterator_range_output_t = typename range_output_no_adl::from_iter_reference<Rng&>::type;

	namespace make_lazy_adl {
		template<typename Func>
		auto range_output_t_impl(make_lazy<Func> const&) TC_UNEVALUATED -> tc::range_output_t<decltype(std::declval<Func const&>()())>;
	}

	namespace no_adl {
		// The standard library concepts require that a range has a value type, but we don't want to encourage slicing of polymorphic types or decay of arrays.
		struct no_range_value_type {
			// There must be a common reference between `std::iter_reference_t` and `std::iter_value_t&`, so we need to be able to construct from the reference type.
			consteval no_range_value_type(auto&&) TC_UNEVALUATED {
				static_assert(false, "slicing or array decay detected");
			}
		};
	}
	using no_adl::no_range_value_type;

	template<typename T>
	using make_range_value_type = std::conditional_t<std::same_as<tc::decay_t<T>, no_adl::do_not_decay_arrays_or_slice_polymorphic_types>, no_range_value_type, tc::decay_t<T>>;

	namespace range_value_no_adl {
		template<typename Rng>
		struct from_range_output final { using type = no_adl::no_range_value_type; };

		template<typename Rng> requires requires { typename boost::mp11::mp_apply<tc::common_type_t, tc::mp_transform<tc::make_range_value_type, tc::range_output_t<Rng>>>; }
		struct from_range_output<Rng> final {
			using type = boost::mp11::mp_apply<tc::common_type_t, tc::mp_transform<tc::make_range_value_type, tc::range_output_t<Rng>>>;
		};

		template<typename Rng>
		struct from_cont final { using type = no_adl::no_range_value_type; };

		template<typename Cont> requires
			requires { typename std::remove_reference_t<Cont>::value_type; } &&
			(!requires { typename std::remove_reference_t<Cont>::iterator_category; }) // Cont is an iterator, not a container.
		struct from_cont<Cont> final {
			using type = tc::make_range_value_type<typename std::remove_reference_t<Cont>::value_type>;
		};

		template<typename Rng, typename ValueTypeFromOutput = typename from_range_output<Rng>::type, typename ValueTypeFromCont = typename from_cont<Rng>::type>
		struct range_value final {
			// static_assert(std::same_as<ValueTypeFromOutput, ValueTypeFromCont); fires for Rng=std::array<tc::tuple<int&>, 1> (tuple<int> or tuple<int&>) or Rng=boost::filesystem::path (path or wchar_t?>).
			// In both cases, not having a range_value_t is sensible.
			using type = no_adl::no_range_value_type;
		};

		template<typename Rng, typename ValueType>
		struct range_value<Rng, ValueType, ValueType> final {
			using type = ValueType;
		};

		template<typename Rng, typename ValueTypeFromOutput>
		struct range_value<Rng, ValueTypeFromOutput, no_adl::no_range_value_type> final {
			using type = ValueTypeFromOutput;
		};

		template<typename Rng, typename ValueTypeFromCont>
		struct range_value<Rng, no_adl::no_range_value_type, ValueTypeFromCont> final {
			using type = ValueTypeFromCont;
		};

		template<typename Rng>
		struct range_value<Rng, no_adl::no_range_value_type, no_adl::no_range_value_type> final {
			using type = no_adl::no_range_value_type;
		};
	}
	template<typename Rng>
	concept has_range_value = (!std::same_as<typename tc::range_value_no_adl::range_value<Rng>::type, no_adl::no_range_value_type>);

	// Use tc::range_value_t to get value(s) from a range to do something else, e.g. create a vector from the values, or tc::return_value.
	// Use typename Cont::value_type to construct value(s) into the container, e.g. emplace/insert/append/emplace_back
	template<tc::has_range_value Rng>
	using range_value_t = typename tc::range_value_no_adl::range_value<Rng>::type;

	////////////////////////////////
	// tc::constexpr_size
	namespace structured_bindings_adl {
		struct enable_structured_bindings;
	}
	using structured_bindings_adl::enable_structured_bindings;

	namespace no_adl {
		template<typename Tuple> requires (!std::derived_from<Tuple, tc::enable_structured_bindings>) && tc::actual_integer<decltype(std::tuple_size<std::remove_reference_t<Tuple>>::value)>
		struct constexpr_size_impl<Tuple> : tc::least_uint_constant<std::tuple_size<Tuple>::value> {};

		// Rng has a size function that returns an integral_constant.
		template <typename Rng> requires requires { decltype(std::declval<Rng&>().size())::value; }
		struct constexpr_size_impl<Rng> : decltype(std::declval<Rng&>().size()) {};

		template<typename T, std::size_t N>
		struct constexpr_size_impl<T[N]> : tc::least_uint_constant<N - (tc::actual_char<T> ? 1 : 0)> {};

		template<typename T, T... t>
		struct constexpr_size_impl<std::integer_sequence<T, t...>> : tc::least_uint_constant<sizeof...(t)> {};
	}

	// tc::has_constexpr_size defined in invoke.h due to header dependency

	namespace constexpr_size_detail {
		template<typename Rng>
		consteval auto get_constexpr_size() noexcept { // MSVC workaround: not a lambda for shorter symbol names
			using type = no_adl::constexpr_size_impl<std::remove_cvref_t<Rng>>;
			static_assert(std::derived_from<type, tc::least_uint_constant<type::value>>);
			return tc::least_uint_constant<type::value>{};
		}
	}

	template<typename Rng> requires has_constexpr_size<Rng>
	auto constexpr constexpr_size = constexpr_size_detail::get_constexpr_size<Rng>();

	template <typename Map, typename T>
	concept indexed_by = dense_map_like<Map> && std::same_as<typename std::remove_reference_t<Map>::dense_map_key_type, T>;

	////////////////////////////////
	// tc::size

	template<typename T>
	[[nodiscard]] constexpr std::size_t strlen( T const* pt ) noexcept {
		_ASSERTNORETURN(pt);
		return std::char_traits<T>::length(pt);
	}

	namespace size_detail {
		// if the return type of member function size is not unsigned, change it to unsigned or rename the function if possible. Otherwise comment out the unsigned requirement.
		template<typename TSize>
		concept size_type = tc::actual_integer_like<TSize> && (!tc::is_signed<TSize>::value); // static_assert doesn't compile with VS17.10
	}

	template<typename Cont>
	concept has_mem_fn_size = tc::size_detail::size_type<decltype(std::declval<Cont>().size())>;

	// tc::size() requires a range with either:
	//  - a constexpr_size_impl specialization which provide size as a compile time constant
	//  - a size member function, which is assumed to run in O(1)
	//  - sized sentinels, which are assumed to be able to calculate size in O(1)
	template<typename Rng>
	concept has_size = tc::has_constexpr_size<Rng> || tc::has_mem_fn_size<Rng> || std::sized_sentinel_for<tc::sentinel_t<Rng>, tc::iterator_t<Rng>>;

	namespace size_raw_internal {
		inline auto constexpr fn_size_raw_via_constexpr_size = []<typename Rng>(Rng&& rng) noexcept {
			if constexpr (tc::has_constexpr_size<Rng>) {
				if constexpr (std::is_bounded_array<std::remove_reference_t<Rng>>::value && tc::actual_char<std::remove_extent_t<std::remove_reference_t<Rng>>>) {
					_ASSERTEQUAL(tc::strlen(rng), constexpr_size<Rng>());
				}
				return constexpr_size<Rng>();
			}
		};
		inline auto constexpr fn_size_raw_via_mem_fn_size = [](auto&& rng) return_MAYTHROW(tc_move_if_owned(rng).size());
		inline auto constexpr fn_size_raw_via_iterator = [](auto&& rng) return_MAYTHROW(tc::as_unsigned(tc::end(rng) - tc::begin(rng)));

		template <typename Rng>
		[[nodiscard]] consteval auto fn_size_raw() noexcept {
			if constexpr (tc::has_constexpr_size<Rng>) {
				return fn_size_raw_via_constexpr_size;
			} else if constexpr (tc::has_mem_fn_size<Rng>) {
				return fn_size_raw_via_mem_fn_size;
			} else {
				return fn_size_raw_via_iterator;
			}
		}
	}

	template <tc::has_size Rng>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto size_raw(Rng&& rng) return_MAYTHROW(
		size_raw_internal::fn_size_raw<Rng>()(tc_move_if_owned(rng))
	);

	// forward definitions
	namespace size_proxy_adl {
		template< typename T > struct size_proxy;
	}
	using size_proxy_adl::size_proxy;

	template< typename T >
	[[nodiscard]] TC_DEBUGINLINE constexpr auto make_size_proxy(T t) noexcept {
		if constexpr( tc::actual_integer<T> ) {
			return size_proxy<T>(t);
		} else {
			static_assert( tc::instance<T, size_proxy> );
			return t;
		}
	}

	template<tc::has_size Rng>
	[[nodiscard]] TC_DEBUGINLINE constexpr auto size(Rng&& rng) return_MAYTHROW(
		tc::make_size_proxy(tc::size_raw(tc_move_if_owned(rng)))
	)

	namespace zero_termination_sentinel_adl {
		struct zero_termination_sentinel final {};

		template<typename T>
		constexpr bool operator==(zero_termination_sentinel, T* p) noexcept {
			return !*VERIFY(p);
		}
	}
	using zero_termination_sentinel_adl::zero_termination_sentinel;

	namespace nullptr_or_zero_termination_sentinel_adl {
		struct nullptr_or_zero_termination_sentinel final {};

		template<typename T>
		constexpr bool operator==(nullptr_or_zero_termination_sentinel, T* p) noexcept {
			return !p || !*p;
		}
	}
	using nullptr_or_zero_termination_sentinel_adl::nullptr_or_zero_termination_sentinel;

	namespace begin_end_adl {
		template<typename T, std::size_t N>
		TC_DEBUGINLINE constexpr T* begin(begin_end_tag_t, T (&at)[N]) noexcept {
			return at;
		}
		template<typename T, std::size_t N>
		TC_DEBUGINLINE constexpr T const* begin(begin_end_tag_t, T const (&at)[N]) noexcept {
			return at;
		}
		template<typename T, std::size_t N>
		constexpr T* end_array_impl(T (&at)[N]) noexcept {
			if constexpr (tc::actual_char<T>) {
				_ASSERTE( tc::strlen(at) == N - 1 );
				return at + N - 1;
			} else {
				return at + N;
			}
		}
		template<typename T, std::size_t N>
		TC_DEBUGINLINE constexpr T* end(begin_end_tag_t, T (&at)[N]) noexcept {
			return end_array_impl(at);
		}
		template<typename T, std::size_t N>
		TC_DEBUGINLINE constexpr T const* end(begin_end_tag_t, T const (&at)[N]) noexcept {
			return end_array_impl(at);
		}
	}
}


#pragma push_macro("CHAR_RANGE")
#define CHAR_RANGE( xchar ) \
namespace tc { \
	namespace begin_end_adl { \
		/* Note: We cannot use overloading to differentiate xchar* and xchar(&)[N]. */ \
		template<typename CharPtrConvertible> requires \
			tc::safely_convertible_to<CharPtrConvertible, xchar*> \
				&& (!tc::has_constexpr_size<CharPtrConvertible>) \
		TC_DEBUGINLINE constexpr xchar* begin(begin_end_tag_t, CharPtrConvertible& pchc) noexcept { \
			return pchc; \
		} \
		template<typename CharPtrConvertible> requires \
			tc::safely_convertible_to<CharPtrConvertible, xchar const*> \
				&& (!tc::safely_convertible_to<CharPtrConvertible, xchar*>) \
				&& (!tc::has_constexpr_size<CharPtrConvertible>) \
		TC_DEBUGINLINE constexpr xchar const* begin(begin_end_tag_t, CharPtrConvertible& pchc) noexcept { \
			return pchc; \
		} \
		template<typename CharPtrConvertible> requires \
			tc::safely_convertible_to<CharPtrConvertible, xchar const*> \
				&& (!tc::has_constexpr_size<CharPtrConvertible>) \
		TC_DEBUGINLINE constexpr tc::zero_termination_sentinel end(begin_end_tag_t, CharPtrConvertible& pchc) noexcept { \
			_ASSERT( tc::implicit_cast<xchar const*>(pchc) ); \
			return {}; \
		} \
	} \
	template <> \
	inline constexpr auto enable_borrowed_range<xchar*> = true; \
	template <> \
	inline constexpr auto enable_borrowed_range<xchar const*> = true; \
}

CHAR_RANGE(char)
CHAR_RANGE(wchar_t)
CHAR_RANGE(char8_t)
CHAR_RANGE(char16_t)
CHAR_RANGE(char32_t)

#pragma pop_macro("CHAR_RANGE")

namespace tc {
	namespace no_adl {
		template<typename TTarget>
		struct curried_safely_convertible_to {
			template<typename TSource>
			using fn = tc::constant<tc::safely_convertible_to<TSource, TTarget>>;
		};
	}

	template<typename Rng, typename T>
	concept range_of = boost::mp11::mp_all_of<tc::range_output_t<Rng>, no_adl::curried_safely_convertible_to<T>::template fn>::value;

	namespace nothrow_range_detail {
		template<typename Iterator>
		inline bool constexpr nothrow_incrementable_impl = noexcept(++std::declval<Iterator>()); // customizable

		template<typename Iterator>
		inline bool constexpr nothrow_dereferenceable_impl = noexcept(*std::declval<Iterator>()); // customizable
	}

	template<typename Iterator>
	concept nothrow_incrementable = nothrow_range_detail::nothrow_incrementable_impl<Iterator>;

	template<typename Rng>
	concept nothrow_traversable = noexcept(tc::begin(std::declval<Rng&>())) && noexcept(tc::end(std::declval<Rng&>())) && tc::nothrow_incrementable<tc::iterator_t<Rng>&>;

	template<typename Iterator>
	concept nothrow_dereferenceable = tc::nothrow_range_detail::nothrow_dereferenceable_impl<Iterator>;

	template<typename Rng, typename T>
	concept nothrow_range_of = tc::range_of<Rng, T> && tc::nothrow_traversable<Rng> && tc::nothrow_dereferenceable<tc::iterator_t<Rng>&>
		&& nothrow_constructible_from<T, decltype(*tc::as_lvalue(tc::begin(std::declval<Rng&>())))>;

	template<typename Rng>
	concept extractable_range = !std::is_lvalue_reference<Rng>::value && tc::range_with_iterators<Rng> && requires(Rng& rng) { rng.extract(tc::begin(rng)).value(); };
}

namespace tc_begin_end_no_adl {
	template< typename Rng >
	TC_DEBUGINLINE auto adl_begin(Rng& rng) return_decltype_MAYTHROW(
		// Rng has free begin found by ADL
		begin( rng )
	)

	template< typename Rng >
	TC_DEBUGINLINE auto adl_end(Rng& rng) return_decltype_MAYTHROW(
		// Rng has free end found by ADL
		end( rng )
	)
}

namespace tc {
	template <typename Rng>
	[[nodiscard]] constexpr auto cyclic_next(tc::iterator_t<Rng> it, Rng& rng) noexcept {
		_ASSERTDEBUG(tc::end(rng) != it);
		++it;
		return tc::end(rng) == it ? tc::begin(rng) : it;
	}
}

//////////////////////////////////////////////
// std.range compatiblity
namespace std::ranges {
	template <typename Rng> requires (std::same_as<decltype(tc::enable_borrowed_range<Rng>), const bool>)
	constexpr bool enable_borrowed_range<Rng> = tc::enable_borrowed_range<Rng>;
}

namespace tc {
	//////////////////////////////////////////////
	// range customizations for boost::mp11::mp_list

	namespace no_adl {
		template<bool HasIterator, typename... Rng>
		struct zip_adaptor;
	}
	using no_adl::zip_adaptor;

	namespace no_adl {
		template<typename ... T>
		struct constexpr_size_impl<boost::mp11::mp_list<T...>>: tc::least_uint_constant<sizeof...(T)> {};
	}

	template<typename... Rng>
	constexpr tc::zip_adaptor</*HasIterator*/(... && tc::range_with_iterators<Rng>), Rng...> zip(Rng&&... rng) noexcept;

	// Returns an mp_list<mp_list<...>, ...>, tc::for_each turns it into a range of tc::tuple<std::type_identity<...>, ...>.
	template<typename ... Lists> requires (tc::instance<std::remove_reference_t<Lists>, boost::mp11::mp_list> && ...)
	[[nodiscard]] consteval auto zip(Lists&&...) noexcept {
		return tc::mp_zip<Lists...>{};
	}

	// Returns an mp_list<mp_list<tc::constant<0>, ...>, ...>, tc::for_each turns it into a range of tc::tuple<tc::constant<N>, std::type_identity<...>>.
	template<typename List> requires tc::instance<std::remove_reference_t<List>, boost::mp11::mp_list>
	[[nodiscard]] consteval auto enumerate(List&&) noexcept {
		return tc::mp_enumerate<List>{};
	}
}
