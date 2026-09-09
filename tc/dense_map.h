// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once
#include "array.h"
#include "base/enum.h"
#include "base/tag_type.h"
#include "base/as_lvalue.h"
#include "base/this_type.h"
#include "algorithm/algorithm.h"
#include "algorithm/compare.h"
#include "algorithm/round.h"
#include "container/cont_algorithm.h"
#include "range/iota_range.h"
#include "range/zip_range.h"
#include "range/cartesian_product_adaptor.h"

#ifdef TC_PRIVATE
#include "Library/Persistence/types.h"
#endif

namespace tc {
	TC_DEFINE_TAG_TYPE(ref_or_val_tag)
	TC_DEFINE_TAG_TYPE(transform_ref_or_val_tag)

	namespace no_adl {
		template<>
		struct [[nodiscard]] all_values<bool> final : tc::all_values_base<bool> {
			static auto constexpr c_rngsete = tc::transform(tc::iota_range_constant<0, 2>(), tc::fn_static_cast<bool>());

		public:
			static constexpr auto begin() noexcept {
				return tc::begin(c_rngsete);
			}
			static constexpr auto end() noexcept {
				return tc::end(c_rngsete);
			}

			static constexpr auto size() noexcept {
				return tc::constexpr_size<decltype(c_rngsete)>;
			}

			static constexpr auto index_of(bool const b) noexcept {
				return tc::to_underlying(VERIFYINITIALIZED(b));
			}
#ifdef _MSC_VER
		private:
			static auto constexpr _natvis_begin = false; // natvis visualizations cannot call functions even if they are constexpr.
#endif
		};

		template<>
		struct [[nodiscard]] all_values<std::weak_ordering> final : tc::all_values_base<std::weak_ordering> {
			static auto constexpr c_rngsetorders = tc::make_array(tc::aggregate_tag, std::weak_ordering::less, std::weak_ordering::equivalent, std::weak_ordering::greater);

		public:
			TC_DEBUGINLINE static constexpr auto begin() noexcept {
				return tc::begin(c_rngsetorders);
			}
			TC_DEBUGINLINE static constexpr auto end() noexcept {
				return tc::end(c_rngsetorders);
			}

			TC_DEBUGINLINE static constexpr auto size() noexcept {
				return tc::constexpr_size<decltype(c_rngsetorders)>;
			}

			static constexpr auto index_of(std::weak_ordering const order) noexcept {
				return VERIFYDEBUGEQUAL(
					tc::to_underlying(order) - tc::to_underlying(std::weak_ordering::less),
					tc::find_unique<tc::return_element_index>(c_rngsetorders, order)
				);
			}
		};

		template<>
		struct [[nodiscard]] all_values<std::partial_ordering> final : tc::all_values_base<std::partial_ordering> {
			static auto constexpr c_rngsetorders = tc::make_array(tc::aggregate_tag, std::partial_ordering::less, std::partial_ordering::equivalent, std::partial_ordering::greater, std::partial_ordering::unordered);

		public:
			TC_DEBUGINLINE static constexpr auto begin() noexcept {
				return tc::begin(c_rngsetorders);
			}
			TC_DEBUGINLINE static constexpr auto end() noexcept {
				return tc::end(c_rngsetorders);
			}

			TC_DEBUGINLINE static constexpr auto size() noexcept {
				return tc::constexpr_size<decltype(c_rngsetorders)>;
			}

			TC_DEBUGINLINE static constexpr auto index_of(std::partial_ordering order) noexcept {
				return tc::find_unique<tc::return_element_index>(c_rngsetorders, order);
			}
		};
		
		template<tc::all_values_type... Ts>
		struct [[nodiscard]] all_values<tc::tuple<Ts...>> final : decltype(tc::cartesian_product(tc::all_values<Ts>()...)), tc::all_values_base<tc::tuple<Ts...>> {
			TC_DEBUGINLINE constexpr auto index_of(tc::tuple<Ts...> const& tpl) const& noexcept {
				return tc::find_unique<tc::return_element_index>(tc::cartesian_product(tc::all_values<Ts>()...), tpl);
			}
		};

		template <auto key, typename Tie>
		struct [[nodiscard]] tie_for_t final {
			static constexpr auto c_key = key;

			Tie m_tpl;
		};
	}
	using no_adl::tie_for_t;

	template <auto key, typename... Args>
	[[nodiscard]] constexpr auto tie_for(Args&&... args) noexcept {
		return no_adl::tie_for_t<key, decltype(tc::tie(tc_move_if_owned(args)...))>{tc::tie(tc_move_if_owned(args)...)};
	}

	// all_values are views
	namespace dense_map_adl {
#ifdef TC_PRIVATE
		template< typename Key, typename T >
		struct dense_map;

		template< typename Key, typename T >
		void LoadType_impl( dense_map<Key, T>& dm, CVersionedLoadHandler& loadhandler ) THROW(ExLoadFail);
#endif
		template< typename Key, typename T >
		struct dense_map {
			static constexpr tc::all_values<Key> c_rngkey{};
		private:
			template<typename KeyOther, typename U>
			friend struct dense_map;

			template<typename U>
			using other_dense_map = dense_map<Key, U>;
			TC_DEFINE_THIS_TYPE;

			static_assert(std::is_reference<T>::value ? std::is_lvalue_reference<T>::value : !std::is_const<T>::value && !std::is_volatile<T>::value);

			using Array = std::conditional_t<
				std::is_reference<T>::value,
				tc::array<T, tc::size(c_rngkey)>,
				std::array<T, tc::size(c_rngkey)>
			>;

			Array m_a;
		public:
			using dense_map_key_type = Key;
			using dense_map_mapped_type = T;

			template<tc::derived_from<dense_map> Self>
			friend consteval auto use_iter_move_on_xvalue_dereference_index_impl(Self const&&) noexcept {
				return tc::constant<tc::use_iter_move_on_xvalue_dereference_index<Array>>();
			}

			// We cannot tell if *this is constructed using value-initialization syntax or default-initialization syntax. Therefore, we must value-initialize here.
			constexpr dense_map() noexcept(std::is_nothrow_default_constructible<T>::value) requires std::is_default_constructible<Array>::value: m_a{} {}

			// std::is_default_constructible checks for value-initialization, instead of default-initialization. However, T cannot be const, so there should be no observable difference
			explicit dense_map(boost::container::default_init_t) noexcept(tc::nothrow_constructible_from<T>) requires std::is_default_constructible<T>::value {}

			template<typename... Args> requires (0 < sizeof...(Args)) // dense_map(fill_tag) could exist, but it should be explicit
			constexpr dense_map( tc::fill_tag_t, Args&&... val ) noexcept
			: tc_member_init(m_a, tc::fill_tag, tc_move_if_owned(val)...) {}

			template<typename Rng>
			constexpr dense_map(tc::range_tag_t, Rng&& rng) noexcept : tc_member_init( m_a, tc_move_if_owned(rng) ) {}

			// aggregate construction of tc::dense_map does not require tc::aggregate_tag because
			//   1. number of arguments must be the same as the size of dense_map,
			//   2. it's very inconvenient for derived types, e.g. geo types.
			// make sure forwarding ctor has at least two parameters, so no ambiguity with filling ctor and implicit copy/move ctors
			template< typename First, typename Second, typename... Args>
				requires
					(!tc::tag<std::remove_reference_t<First>>)
					&& (!tc::instance_a<std::remove_reference_t<First>, tc::tie_for_t>)
					&& (sizeof...(Args) + 2 == tc::size(c_rngkey))
					&& tc::makeable_from<T, First&&>
					&& tc::makeable_from<T, Second&&>
					&& (... && tc::makeable_from<T, Args&&>)
			constexpr dense_map(First&& first, Second&& second, Args&&... args) noexcept(noexcept(tc::make<Array>(tc::aggregate_tag, tc_move_if_owned(first), tc_move_if_owned(second), tc_move_if_owned(args)...)))
				: tc_member_init( m_a, tc::aggregate_tag, tc_move_if_owned(first), tc_move_if_owned(second), tc_move_if_owned(args)... )
			{}

			template< std::same_as<tc::ref_or_val_tag_t> TTag, typename First, typename Second, typename... Args >
			constexpr dense_map(TTag, First&& first, Second&& second, Args&&... args)
				noexcept(noexcept(dense_map(tc_move_if_owned(first), tc_move_if_owned(second), tc_move_if_owned(args)...)))
				requires requires { dense_map(tc_move_if_owned(first), tc_move_if_owned(second), tc_move_if_owned(args)...); }
				: dense_map(tc_move_if_owned(first), tc_move_if_owned(second), tc_move_if_owned(args)...)
			{}

			template< std::same_as<tc::func_tag_t> TTag, typename Func > requires tc::invocable<Func&, Key>
			constexpr dense_map(TTag, Func func) noexcept(
				noexcept(tc_invoke(func, std::declval<Key>())) &&
				(
					std::same_as<T, decltype(tc_invoke(func, std::declval<Key>()))> || // guaranteed copy elision
					tc::nothrow_constructible_from<T, decltype(tc_invoke(func, std::declval<Key>()))>
				)
			)
				: dense_map(tc::transform_tag, tc::all_values<Key>(), func)
			{
				static_assert(
					std::same_as<T, decltype(tc_invoke(func, std::declval<Key>()))> || // guaranteed copy elision, T does not need to be copy/move constructible
					tc::safely_constructible_from<T, decltype(tc_invoke(func, std::declval<Key>()))>
				);
			}

			template< std::same_as<tc::func_tag_t> TTag, typename Func > requires (!tc::invocable<Func&, Key>)
			constexpr dense_map(TTag, Func func) MAYTHROW
				: dense_map(tc::func_tag, [&](auto const key) MAYTHROW -> T {
					return {tc::func_tag, [&](auto const... keys) return_decltype_MAYTHROW( tc_invoke_pack(func, key, keys) )};
				})
			{}

			template<tc::indexed_by<Key> OtherDenseMap>
			explicit dense_map(Key keyPri, OtherDenseMap&& mapOther) noexcept(tc::nothrow_constructible_from<dense_map, decltype(tc_move_if_owned(mapOther)[keyPri]), decltype(tc_move_if_owned(mapOther)[keyPri])>)
				: dense_map(tc_move_if_owned(mapOther)[keyPri], tc_move_if_owned(mapOther)[~keyPri])
			{}

			template<std::same_as<tc::transform_tag_t> TTag, typename Func, tc::indexed_by<Key> OtherDenseMap>
			constexpr dense_map(TTag, OtherDenseMap&& mapOther, Func&& func) noexcept(noexcept(tc::make<Array>(tc::transform(tc_move_if_owned(mapOther), tc_move_if_owned(func)))))
				: tc_member_init(m_a, tc::transform(tc_move_if_owned(mapOther), tc_move_if_owned(func)))
			{}

			template<std::same_as<tc::transform_ref_or_val_tag_t> TTag, typename Func, tc::indexed_by<Key> OtherDenseMap>
			constexpr dense_map(TTag, OtherDenseMap&& mapOther, Func&& func) noexcept(noexcept(dense_map(tc::transform_tag, tc_move_if_owned(mapOther), tc_move_if_owned(func))))
				: dense_map(tc::transform_tag, tc_move_if_owned(mapOther), tc_move_if_owned(func))
			{}

			TC_DEFINE_MEMBER_TRANSFORM(other_dense_map, tc::mp_identity, T)

			template< typename Pri, typename Sec > requires (2 == tc::size(c_rngkey))
			constexpr dense_map(Key const keyPri, Pri&& pri, Sec&& sec) noexcept(noexcept(tc::make<T>(std::declval<Pri&&>())) && noexcept(tc::make<T>(std::declval<Sec&&>()))) :
				dense_map(tc::func_tag, [&](auto const key) MAYTHROW -> T {
					if(key == keyPri) {
						if constexpr(tc::safely_convertible_to<Pri&&, T>) {
							return tc_move_if_owned(pri);
						} else {
							return tc::make<T>(tc_move_if_owned(pri));
						}
					} else if constexpr(tc::safely_convertible_to<Sec&&, T>) {
						return tc_move_if_owned(sec);
					} else {
						return tc::make<T>(tc_move_if_owned(sec));
					}
				})
			{}

			template <typename... TieFors> requires (0 < sizeof...(TieFors) && (tc::instance_a<std::remove_reference_t<TieFors>, tc::tie_for_t> || ...))
			constexpr dense_map(TieFors&&... tiefor) noexcept(noexcept(dense_map(tc_move_if_owned(tiefor).m_tpl...)))
				: dense_map(tc_move_if_owned(tiefor).m_tpl...)
			{
				static_assert((tc::instance_a<std::remove_reference_t<TieFors>, tc::tie_for_t> && ...));
				static_assert(tc::equal(tc::all_values<Key>(), tc::make_array(tc::aggregate_tag, TieFors::c_key...)));
			}

			template <tc::indexed_by<Key> OtherDenseMap>
				requires (!tc::derived_from<std::remove_reference_t<OtherDenseMap>, dense_map>) // prefer default copy/move constructors
					&& tc::makeable_from<Array, OtherDenseMap> && (!tc::actual_integer<T> || !std::floating_point<tc::range_value_t<OtherDenseMap>>)
			explicit(!tc::implicit_constructible_from<T, tc::mp_only<tc::range_output_t<OtherDenseMap>>>)
			constexpr dense_map(OtherDenseMap&& mapOther) noexcept(noexcept(tc::make<Array>(tc_move_if_owned(mapOther))))
				: tc_member_init( m_a, tc_move_if_owned(mapOther) )
			{}

			// TODO: get rid of this overload as soon as geometry no longer relies on it
			template <tc::indexed_by<Key> OtherDenseMap>
				requires tc::actual_integer<T> && std::floating_point<tc::range_value_t<OtherDenseMap>>
			explicit constexpr dense_map(OtherDenseMap&& mapOther) noexcept(noexcept(tc::make<Array>(tc_move_if_owned(mapOther))))
				: dense_map(transform_tag, tc_move_if_owned(mapOther), [](auto const f) noexcept { return tc::make<T>(f, tc::roundNEAREST); })
			{}

			template <typename U>
				requires (tc::safely_assignable_from<T&, U const&>)
			dense_map& operator=(other_dense_map<U> const& rhs) & noexcept(std::is_nothrow_assignable<Array, typename other_dense_map<U>::Array const&>::value) {
				tc::range_assign(m_a, rhs.m_a);
				return *this;
			}

			template <typename U>
				requires (tc::safely_assignable_from<T&, U&&>)
			dense_map& operator=(other_dense_map<U>&& rhs) & noexcept(std::is_nothrow_assignable<Array, typename other_dense_map<U>::Array&&>::value) {
				tc::range_assign(m_a, tc_move(rhs).m_a);
				return *this;
			}

			// access
			[[nodiscard]] constexpr T& operator[](Key const key) & noexcept {
				static_assert(!tc::has_stashing_index<Array>::value);
				return tc_at_nodebug(m_a, c_rngkey.index_of(key));
			}
			[[nodiscard]] constexpr T const& operator[](Key const key) const& noexcept {
				static_assert(!tc::has_stashing_index<Array>::value);
				return tc_at_nodebug(m_a, c_rngkey.index_of(key));
			}
			[[nodiscard]] constexpr T&& operator[](Key const key) && noexcept {
				return static_cast<T&&>((*this)[key]);
			}
			[[nodiscard]] constexpr T const&& operator[](Key const key) const&& noexcept {
				return static_cast<T const&&>((*this)[key]);
			}

			// comparison
			template<typename Key_, typename LHS, typename RHS>
			friend constexpr bool operator==( dense_map<Key_, LHS> const& lhs, dense_map<Key_, RHS> const& rhs ) noexcept;

			// iterators
			TC_DEBUGINLINE constexpr auto begin() const& noexcept {
				return tc::begin(m_a);
			}
			TC_DEBUGINLINE constexpr auto end() const& noexcept {
				return tc::end(m_a);
			}
			TC_DEBUGINLINE constexpr auto begin() & noexcept {
				return tc::begin(m_a);
			}
			TC_DEBUGINLINE constexpr auto end() & noexcept {
				return tc::end(m_a);
			}

			TC_DEBUGINLINE static constexpr auto size() noexcept {
				return tc::constexpr_size<tc::all_values<Key>>;
			}
			
#ifdef TC_DEBUG
			TC_DEBUGINLINE friend void uninitialize_impl(dense_map& dm) noexcept {
				UNINITIALIZED(dm.m_a);
			}
#endif

#ifdef TC_PRIVATE
			// persistence
			friend void LoadType_impl<>( dense_map<Key, T>& dm, CVersionedLoadHandler& loadhandler ) THROW(ExLoadFail);
			void DoSave(CSaveHandler& savehandler) const& MAYTHROW;

		private:
			void hash_append_impl(auto& h) const& noexcept;

			TC_DEBUGINLINE friend void hash_append_impl(auto& h, dense_map const& dm) noexcept {
				dm.hash_append_impl(h);
			}
#endif
		};

		template<tc::dense_map_like DenseMapLike>
		dense_map(DenseMapLike&& dm) -> dense_map<typename std::remove_reference_t<DenseMapLike>::dense_map_key_type, tc::range_value_t<DenseMapLike>>;

		template<tc::dense_map_like DenseMapLike, typename Func>
		dense_map(tc::transform_tag_t, DenseMapLike&& dm, Func&&) -> dense_map<typename std::remove_reference_t<DenseMapLike>::dense_map_key_type, tc::decay_t<std::invoke_result_t<Func, tc::mp_only<tc::range_output_t<DenseMapLike>>>>>;

		template<tc::dense_map_like DenseMapLike>
		dense_map(typename std::remove_reference_t<DenseMapLike>::dense_map_key_type key, DenseMapLike&& dm) -> dense_map<typename std::remove_reference_t<DenseMapLike>::dense_map_key_type, tc::range_value_t<DenseMapLike>>;

		template< typename Key, typename Pri, typename Sec >
		dense_map(Key, Pri&&, Sec&&) -> dense_map<Key, tc::common_type_t<Pri, Sec>>;

		template<typename Key_, typename LHS, typename RHS>
		[[nodiscard]] TC_DEBUGINLINE constexpr bool operator==(dense_map<Key_, LHS> const& lhs, dense_map<Key_, RHS> const& rhs) noexcept {
			return tc::equal(lhs.m_a, rhs.m_a);
		}

	} // namespace dense_map_adl
	using dense_map_adl::dense_map;

	////////////////////
	// special RangeReturns for dense_maps

	struct return_element_key final {
		static constexpr bool requires_iterator = true;

		template<typename It, typename DenseMap>
		static constexpr typename std::remove_reference_t<DenseMap>::dense_map_key_type pack_element(It&& it, DenseMap&& rng, tc::unused /*ref*/={}) noexcept {
			return tc_at_nodebug(tc::all_values<typename std::remove_reference_t<DenseMap>::dense_map_key_type>(), it - tc::begin(rng));
		}
		template<typename DenseMap>
		static typename std::remove_reference_t<DenseMap>::dense_map_key_type pack_no_element(DenseMap&& rng, auto&&... /*itEnd*/) noexcept {
			_ASSERTFALSE;
			return tc_front_nodebug(tc::all_values<typename std::remove_reference_t<DenseMap>::dense_map_key_type>());
		}
	};

	struct return_element_key_or_none final {
		static constexpr bool requires_iterator = true;

		template<typename It, typename DenseMap>
		static constexpr std::optional<typename std::remove_reference_t<DenseMap>::dense_map_key_type> pack_element(It&& it, DenseMap&& rng, tc::unused /*ref*/={}) noexcept {
			return tc_at_nodebug(tc::all_values<typename std::remove_reference_t<DenseMap>::dense_map_key_type>(), it - tc::begin(rng));
		}
		template<typename DenseMap>
		static constexpr std::optional<typename std::remove_reference_t<DenseMap>::dense_map_key_type> pack_no_element(DenseMap&&, auto&&... /*itEnd*/) noexcept {
			return std::nullopt;
		}
	};

	template <typename Key, typename Func>
	[[nodiscard]] constexpr auto make_dense_map(tc::func_tag_t, Func&& func) return_ctor_MAYTHROW(
		TC_FWD(tc::dense_map<Key, tc::decay_t<decltype(tc_invoke(tc::as_lvalue(tc::decay_copy(func)), tc_front_nodebug(tc::all_values<Key>())))>>),
		(tc::func_tag, tc_move_if_owned(func))
	)

	template <typename Key, /*always deduce Ts, otherwise use dense_map<Key, T>*/int = 0, typename... Ts>
	[[nodiscard]] constexpr auto make_dense_map(tc::fill_tag_t, Ts&&... ts) noexcept {
		return tc::dense_map<Key, tc::common_type_t<Ts...>>(tc::fill_tag, tc_move_if_owned(ts)...);
	}

	template <typename Key, typename Rng>
	[[nodiscard]] constexpr auto make_dense_map(tc::range_tag_t, Rng&& rng) noexcept {
		return tc::dense_map<Key, tc::range_value_t<Rng>>(tc::range_tag, tc_move_if_owned(rng));
	}

	template <typename Key, /*always deduce Ts, otherwise use dense_map<Key, T>*/int = 0, typename... Ts>
	[[nodiscard]] constexpr auto make_dense_map(Ts&&... ts) return_decltype_MAYTHROW(
		tc::dense_map<Key, tc::common_type_t<Ts...>>(tc_move_if_owned(ts)...)
	)

		namespace no_adl {
			///////////////////
			// all_values specialization dense_maps
		template< typename Key, typename T >
		struct [[nodiscard]] all_values<tc::dense_map<Key, T>> final : tc::all_values_base<tc::dense_map<Key, T>> {
		private:
			using baserng = tc::all_values<boost::mp11::mp_repeat_c<tc::tuple<T>, tc::size(tc::all_values<Key>())>>;
			static constexpr baserng c_baserng{};
			static auto constexpr c_rngmapkv = tc::transform(c_baserng, tc_fn_raw(tc::dense_map<Key, T>));

		public:
			TC_DEBUGINLINE static constexpr auto begin() noexcept {
				return tc::begin(c_rngmapkv);
			}
			TC_DEBUGINLINE static constexpr auto end() noexcept {
				return tc::end(c_rngmapkv);
			}

			TC_DEBUGINLINE static constexpr auto size() noexcept {
				return tc::constexpr_size<baserng>;
			}

			static constexpr std::size_t index_of(tc::dense_map<Key, T> const& mapkv) noexcept {
				return c_baserng.index_of(tc_apply([&](auto... key) { return tc::make_tuple(mapkv[key]...); }, tc::all_constants<Key>));
			}
#ifdef _MSC_VER
		private:
			static auto constexpr _natvis_begin = false; // natvis visualizations cannot call functions even if they are constexpr.
#endif
		};
	}

	namespace dense_map_internal {
		template<typename Key, typename T, typename U, template<typename> typename TQual, template<typename> typename UQual>
		using dense_map_dense_map_common_reference_t = tc::dense_map<Key, std::remove_cv_t<tc::remove_rvalue_reference_t<tc::common_reference_t<TQual<T>, UQual<U>>>>>;

		template<typename Key, typename T, typename U, template<typename> typename TQual, template<typename> typename UQual>
		using dense_map_dense_map_like_rng_common_reference_t = tc::dense_map<Key, std::remove_cv_t<tc::remove_rvalue_reference_t<boost::mp11::mp_apply<tc::common_reference_t, boost::mp11::mp_append<boost::mp11::mp_list<TQual<T>>, tc::range_output_t<UQual<U>>>>>>>;
	}

	namespace no_adl {
		template<typename Key, typename T, typename U, template<typename> typename TQual, template<typename> typename UQual> requires
			tc::safely_convertible_to<TQual<tc::dense_map<Key, T>>, tc::dense_map_internal::dense_map_dense_map_common_reference_t<Key, T, U, TQual, UQual>> &&
			tc::safely_convertible_to<UQual<tc::dense_map<Key, U>>, tc::dense_map_internal::dense_map_dense_map_common_reference_t<Key, T, U, TQual, UQual>>
		struct common_reference_impl<tc::dense_map<Key, T>, tc::dense_map<Key, U>, TQual, UQual> {
			using type = tc::dense_map_internal::dense_map_dense_map_common_reference_t<Key, T, U, TQual, UQual>;
		};

		template<typename Key, typename T, typename U, template<typename> typename TQual, template<typename> typename UQual> requires
			tc::indexed_by<U, Key> &&
			(!tc::instance_or_derived<U, tc::dense_map>) &&
			tc::safely_convertible_to<TQual<tc::dense_map<Key, T>>, tc::dense_map_internal::dense_map_dense_map_like_rng_common_reference_t<Key, T, U, TQual, UQual>> &&
			tc::safely_convertible_to<UQual<U>, tc::dense_map_internal::dense_map_dense_map_like_rng_common_reference_t<Key, T, U, TQual, UQual>>
		struct common_reference_impl<tc::dense_map<Key, T>, U, TQual, UQual> {
			using type = tc::dense_map_internal::dense_map_dense_map_like_rng_common_reference_t<Key, T, U, TQual, UQual>;
		};
	}

	namespace less_key_adl {
		template<typename Key, typename Lhs, typename Rhs>
		TC_DEBUGINLINE constexpr bool less_key_helper(less_key_tag_t, tc::dense_map<Key, Lhs> const& lhs, tc::dense_map<Key, Rhs> const& rhs) noexcept {
			return std::is_lt(tc::lexicographical_compare_three_way(lhs, rhs));
		}
	}

	template<typename RangeReturn, typename Rng> requires tc::all_values_type<tc::range_value_t<Rng>>
	[[nodiscard]] constexpr auto plurality_element(Rng&& rng) noexcept {
		static_assert(!RangeReturn::requires_iterator, "always return by value for tc::all_values_type");
		tc::dense_map<tc::range_value_t<Rng>, std::size_t> dm(tc::fill_tag, 0);
		tc::for_each(rng, [&](auto const& k) noexcept {
			++dm[k];
		});
		if(auto k=tc::max_element<tc::return_element_key>(dm); 0<dm[k]) {
			return RangeReturn::template pack_element<Rng>(tc_move(k));
		} else {
			return RangeReturn::template pack_no_element<Rng>();
		}
	}
}

#define TC_DENSE_MAP_SUPPORT_3(class_name, value_template, template_prefix) \
	TC_DEBUGINLINE constexpr class_name() noexcept(std::is_nothrow_default_constructible<base_>::value) requires std::is_default_constructible<base_>::value \
		: base_() {} \
	\
	TC_DEBUGINLINE explicit constexpr class_name(boost::container::default_init_t) noexcept(tc::nothrow_constructible_from<base_, boost::container::default_init_t>) requires std::is_constructible<base_, boost::container::default_init_t>::value \
		: base_(boost::container::default_init) {} \
	\
	/* inherit default ctor and constructors with at least two arguments from dense_map*/ \
	template <typename A0, typename A1, typename... Args> \
		requires (tc::safely_constructible_from<base_, A0&&, A1&&, Args&&...>) \
	TC_DEBUGINLINE constexpr explicit(!tc::implicit_constructible_from<base_, A0&&, A1&&, Args&&...>) class_name(A0&& a0, A1&& a1, Args&& ... args) noexcept(tc::nothrow_constructible_from<base_, A0, A1, Args...>) \
		: base_(tc_move_if_owned(a0), tc_move_if_owned(a1), tc_move_if_owned(args)...) \
	{} \
	/* inherit implicit and explicit copy and move constructors from dense_map (only if argument is indexed_by<base_::dense_map_key_type>)*/ \
	template <tc::indexed_by<typename base_::dense_map_key_type> OtherDenseMap> \
		requires (!tc::derived_from<std::remove_reference_t<OtherDenseMap>, class_name>) \
			&& std::is_constructible<base_, OtherDenseMap&&>::value /* Not safely_constructible_from because we allow slicing for this explicit constructor. */ \
	TC_DEBUGINLINE constexpr \
	explicit( \
		!tc::instance_or_derived<std::remove_reference_t<OtherDenseMap>, class_name> || \
		!tc::implicit_constructible_from<base_, OtherDenseMap&&> \
	) class_name(OtherDenseMap&& other) noexcept(tc::nothrow_constructible_from<base_, OtherDenseMap&&>) \
		: base_(tc_move_if_owned(other)) \
	{} \
	\
	/* inherit assignment */ \
	template <typename T2> \
		requires tc::safely_assignable_from<base_&, typename class_name<TC_PP_SEQ_ENUM(template_prefix(T2))>::base_ const&> \
	TC_DEBUGINLINE constexpr class_name& operator=(class_name<TC_PP_SEQ_ENUM(template_prefix(T2))> const& rhs) & noexcept(std::is_nothrow_assignable<base_, typename class_name<TC_PP_SEQ_ENUM(template_prefix(T2))>::base_ const&>::value) { \
		tc::base_cast<base_>(*this)=tc::base_cast<typename class_name<TC_PP_SEQ_ENUM(template_prefix(T2))>::base_>(rhs); \
		return *this; \
	} \
	\
	template <typename T2> \
		requires tc::safely_assignable_from<base_&, typename class_name<TC_PP_SEQ_ENUM(template_prefix(T2))>::base_&&> \
	TC_DEBUGINLINE constexpr class_name& operator=(class_name<TC_PP_SEQ_ENUM(template_prefix(T2))>&& rhs) & noexcept(std::is_nothrow_assignable<base_, typename class_name<TC_PP_SEQ_ENUM(template_prefix(T2))>::base_&&>::value) { \
		tc::base_cast<base_>(*this)=tc::base_cast<typename class_name<TC_PP_SEQ_ENUM(template_prefix(T2))>::base_>(tc_move(rhs)); \
		return *this; \
	} \
private: \
	/* inherit transform */ \
	TC_DEFINE_THIS_TYPE; \
public: \
	TC_DEFINE_MEMBER_TRANSFORM(class_name, value_template, T, template_prefix) \
	\
	template <typename Derived> \
	using uses_dense_map_serialization = std::is_same<Derived, class_name>;

#define TC_DENSE_MAP_SUPPORT_2(class_name, value_template) \
	TC_DENSE_MAP_SUPPORT_3(class_name, value_template, BOOST_PP_EMPTY())

#define TC_DENSE_MAP_SUPPORT_1(class_name) \
	TC_DENSE_MAP_SUPPORT_2(class_name, tc::mp_identity)

#define TC_DENSE_MAP_SUPPORT(...) \
	BOOST_PP_OVERLOAD(TC_DENSE_MAP_SUPPORT_, __VA_ARGS__)(__VA_ARGS__)

#define TC_DENSE_MAP_DEDUCTION_GUIDES_1(template_name) \
	TC_DENSE_MAP_DEDUCTION_GUIDES_2(template_name, 0)

namespace tc::dense_map_like_deduced_type_detail {
	template< typename T, int nNested, typename... Keys >
	struct dense_map_expect_keys : std::false_type {};

	template< typename T>
	struct dense_map_expect_keys<T, 0> : std::true_type {};
	
	template< typename T, int nNested >
	struct dense_map_expect_keys<T, nNested> : dense_map_expect_keys<tc::range_value_t<T>, nNested - 1> {};

	template< typename T, int nNested, typename... Keys >
	struct dense_map_expect_keys<T, nNested, typename T::dense_map_key_type, Keys...> : dense_map_expect_keys<tc::range_value_t<T>, nNested, Keys...> {};

	struct SDummyType final {};

	template< int nNested, typename T >
	struct result_to_inner_type : result_to_inner_type<nNested - 1, tc::range_value_t<T>> {};

	template< typename T >
	struct result_to_inner_type<0, T> : std::type_identity<T> {};

	template< int nNested, typename T >
	struct ref_or_val_result_to_inner_type;

	template< typename T >
	struct ref_or_val_result_to_inner_type<0, T>: std::type_identity<T> {};

	template< template<typename> typename Tmpl, int nNested, typename Func, typename DummyImpl = Tmpl<SDummyType>, typename... KeysPrev>
	consteval auto dense_map_like_deduced_type() TC_UNEVALUATED {
		using Key = typename DummyImpl::dense_map_key_type;
		if constexpr (tc::invocable<Func&, KeysPrev..., Key>) {
			using TResult = result_to_inner_type< nNested, tc::invoke_result_t<Func&, KeysPrev..., Key > >;
			if constexpr (dense_map_expect_keys<Tmpl<typename TResult::type>, nNested, KeysPrev..., Key>::value) {
				return TResult{};
			}
		} else if constexpr (tc::dense_map_like<tc::range_value_t<DummyImpl>> && 0 < nNested) {
			return dense_map_like_deduced_type<Tmpl, nNested-1, Func, tc::range_value_t<DummyImpl>, KeysPrev..., Key>();
		}
	}
}

#define TC_DENSE_MAP_DEDUCTION_GUIDES_2(template_name, nested_maps) \
	template< typename Arg > \
	template_name(tc::fill_tag_t, Arg&&) -> template_name< typename tc::dense_map_like_deduced_type_detail::result_to_inner_type< nested_maps, tc::decay_t<Arg> >::type >; \
	template< typename A0, typename A1, typename... Args> \
	template_name(A0&&, A1&&, Args&&...) -> template_name<typename tc::dense_map_like_deduced_type_detail::result_to_inner_type<nested_maps, tc::common_type_t<A0, A1, Args...>>::type>; \
	template< typename A0, typename A1, typename... Args> \
	template_name(tc::ref_or_val_tag_t, A0&&, A1&&, Args&&...) -> template_name<typename tc::dense_map_like_deduced_type_detail::ref_or_val_result_to_inner_type<nested_maps, tc::remove_rvalue_reference_t<tc::common_reference_t<A0, A1, Args...>>>::type>; \
	template< typename Rng > \
	template_name(tc::range_tag_t, Rng&&) -> template_name< typename tc::dense_map_like_deduced_type_detail::result_to_inner_type< nested_maps, tc::range_value_t<Rng> >::type >; \
	template< typename DenseMap, typename Func > \
	template_name(tc::transform_tag_t, DenseMap&&, Func&&) -> template_name< typename tc::dense_map_like_deduced_type_detail::result_to_inner_type< nested_maps, tc::range_value_t<decltype(tc::transform(std::declval<DenseMap>(), std::declval<Func>()))> >::type >; \
	template< typename DenseMap, typename Func > \
	template_name(tc::transform_ref_or_val_tag_t, DenseMap&&, Func&&) -> template_name< typename tc::dense_map_like_deduced_type_detail::ref_or_val_result_to_inner_type< nested_maps, tc::remove_rvalue_reference_t<boost::mp11::mp_apply<tc::common_reference_t, tc::range_output_t<decltype(tc::transform(std::declval<DenseMap>(), std::declval<Func>()))>>> >::type >; \
	template< typename Func > \
	template_name(tc::func_tag_t, Func&&) -> template_name<typename decltype(tc::dense_map_like_deduced_type_detail::dense_map_like_deduced_type<template_name, nested_maps, Func>())::type>; \
	template< typename Key, typename Pri, typename Sec > requires std::same_as<Key, typename template_name<typename tc::dense_map_like_deduced_type_detail::result_to_inner_type<nested_maps, tc::common_type_t<Pri, Sec>>::type>::dense_map_key_type> \
	template_name(Key, Pri&&, Sec&&) -> template_name<typename tc::dense_map_like_deduced_type_detail::result_to_inner_type<nested_maps, tc::common_type_t<Pri, Sec>>::type>; \
	template< typename DenseMap > requires tc::indexed_by<std::remove_reference_t<DenseMap>, typename template_name<typename tc::dense_map_like_deduced_type_detail::result_to_inner_type<nested_maps, tc::range_value_t<DenseMap>>::type>::dense_map_key_type> \
	template_name(DenseMap&& dm) -> template_name<typename tc::dense_map_like_deduced_type_detail::result_to_inner_type<nested_maps, tc::range_value_t<DenseMap>>::type>; \
	template<template<typename> typename TQual, template<typename> typename UQual, typename T, typename U> \
	auto compute_common_reference_impl(std::type_identity<template_name<T>>, std::type_identity<template_name<U>>) TC_UNEVALUATED \
		-> template_name<std::remove_cv_t<tc::remove_rvalue_reference_t<tc::common_reference_t<TQual<T>, UQual<U>>>>>;

#define TC_DENSE_MAP_DEDUCTION_GUIDES(...) \
	BOOST_PP_OVERLOAD(TC_DENSE_MAP_DEDUCTION_GUIDES_, __VA_ARGS__)(__VA_ARGS__)
