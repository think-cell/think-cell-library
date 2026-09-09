// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "base/accessors.h"
#include "base/bitfield.h"
#include "base/enum.h"
#include "base/integer.h"
#include "base/tag_type.h"
#include "base/this_type.h"
#include "algorithm/binary_operators.h"
#include "algorithm/compare.h"
#include "algorithm/element.h"
#include "algorithm/equal.h"
#include "algorithm/size.h"
#include "range/iota_range.h"
#include "range/transform.h"
#include "range/empty_range.h"
#include "interval_types.h"

namespace tc {
	namespace enumset_adl {
		template< typename Enum >
		struct enumset;
	}
	using enumset_adl::enumset;
}

template<typename Enum>
struct tc_enumset_index_range_adaptor_params final : tc_index_range_adaptor_params<
	/*Derived*/tc::enumset<Enum>,
	/*Rng*/tc::all_values<Enum>,
	/*Flags*/tc::index_range_adaptor_flags::inherit_dereference|tc::index_range_adaptor_flags::inherit_end
> {};

namespace tc {
	TC_DEFINE_TAG_TYPE(enumset_from_bitset_tag)
	TC_DEFINE_TAG_TYPE(union_tag)
	TC_DEFINE_TAG_TYPE(filter_tag)

	namespace make_adl {
		template<typename EnumSuper, typename EnumSub> requires tc::is_sub_enum_of<EnumSub, EnumSuper>::value
		constexpr tc::enumset<EnumSuper> make_impl(adl_tag_t, std::type_identity<tc::enumset<EnumSuper>>, tc::enumset<EnumSub> const setesub) noexcept;

		template<typename EnumSub, typename EnumSuper> requires tc::is_sub_enum_of<EnumSub, EnumSuper>::value
		constexpr tc::enumset<EnumSub> make_impl(adl_tag_t, std::type_identity<tc::enumset<EnumSub>>, tc::enumset<EnumSuper> const setesuper) noexcept;
	}

	namespace enumset_adl {
#ifdef TC_PRIVATE
		template<typename Enum>
		void LoadType_impl(enumset<Enum>& sete, CVersionedLoadHandler& loadhandler) THROW(ExLoadFail);
#endif

		template< typename Enum >
		struct enumset /*final*/
			: tc::setlike<tc::no_adl::index_range_adaptor<
				tc_enumset_index_range_adaptor_params<Enum>
			>>
		{
		private:
			TC_DEFINE_THIS_TYPE;
			static constexpr tc::all_values<Enum> c_rnge{};
		public:
			using typename this_type::index_range_adaptor::tc_index;
			static consteval bool c_bHasStashingIndex() noexcept { return tc::has_stashing_index<tc::all_values<Enum>>::value; }

			friend tc::counting_iterator<enumset<Enum>>;
			template< typename OtherEnum > friend struct enumset;

			template<typename EnumSuper, typename EnumSub> requires tc::is_sub_enum_of<EnumSub, EnumSuper>::value
			friend constexpr tc::enumset<EnumSuper> tc::make_adl::make_impl(tc::make_adl::adl_tag_t, std::type_identity<tc::enumset<EnumSuper>>, tc::enumset<EnumSub> const setesub) noexcept;

			template<typename EnumSub, typename EnumSuper> requires tc::is_sub_enum_of<EnumSub, EnumSuper>::value
			friend constexpr tc::enumset<EnumSub> tc::make_adl::make_impl(tc::make_adl::adl_tag_t, std::type_identity<tc::enumset<EnumSub>>, tc::enumset<EnumSuper> const setesuper) noexcept;

#ifdef TC_PRIVATE
			void DoSave(CSaveHandler& savehandler) const& MAYTHROW;
			friend void LoadType_impl<>(enumset& sete, CVersionedLoadHandler& loadhandler) THROW(ExLoadFail);
#endif

			using bitset_type = tc::uint_least_t<tc::size(c_rnge)>;
			TC_PUBLIC_MEMBER_PUBLIC_ACCESSOR(bitset_type, m_bitset); // Necessarily public so enumset can be used as a template parameter.
		private:

			template<typename N>
			static constexpr bitset_type lsb_mask(N const nDigits) noexcept {
				if (0 == nDigits) {
					return 0;
				} else {
					_ASSERTE(0 < nDigits);
					return static_cast<bitset_type>(-1)>>(std::numeric_limits<bitset_type>::digits - nDigits);
				}
			}
			
			static constexpr tc_index make_index(int nIndex) noexcept {
				return tc_modified(tc::begin_index(c_rnge), tc::advance_index(c_rnge, _, nIndex));
			}

			static constexpr auto enum_mask(Enum e) noexcept {
				return tc::make<bitset_type>(1) << c_rnge.index_of(e);
			}

		public:
			TC_CLANG_WORKAROUND_CONSTEVAL static bitset_type mask() noexcept {
				return lsb_mask(tc::size(c_rnge));
			}
			
			TC_DEBUGINLINE constexpr enumset() noexcept : m_bitset(0) {} // makes all bits 0
			TC_DEBUGINLINE constexpr enumset(tc::empty_range) noexcept: enumset() {}
			TC_DEBUGINLINE constexpr enumset(tc::all_values<Enum>) noexcept : m_bitset(mask()) {}
			template<typename U>
			constexpr enumset(enumset_from_bitset_tag_t, U bitset) noexcept : tc_member_init( m_bitset, bitset ) {
				_ASSERTE( !(m_bitset&~mask()) );
			}
			constexpr enumset(Enum e) noexcept : enumset(enumset_from_bitset_tag, enum_mask(e)) {}
			template<TC_ENABLE_SFINAE>
			constexpr enumset(tc::interval<TC_SFINAE_TYPE(Enum)> const& intvle) noexcept
				: enumset(enumset_from_bitset_tag, lsb_mask(intvle.length()) << c_rnge.index_of(intvle[tc::lo]))
			{
				_ASSERTE( !intvle.empty_inclusive() );
			}

			template<typename Rng>
			constexpr enumset(tc::union_tag_t, Rng&& rng) noexcept(noexcept(tc::for_each(tc_move_if_owned(rng), tc::noop{}))) : m_bitset(0)
			{
				tc::for_each(tc_move_if_owned(rng), [&](enumset const& sete) noexcept { // MAYTHROW
					*this |= sete;
				});
			}
			template<typename Func>
			constexpr enumset(tc::func_tag_t, Func func) noexcept(noexcept(tc::make<bool>(func(std::declval<Enum const&>())))) : m_bitset(0) {
				// Could be implemented in terms of union_tag constructor and filter, but it wasn't to avoid dependency on filter.
				tc::for_each(c_rnge, [&](auto e) noexcept(noexcept(tc::make<bool>(func(tc::as_const(e))))) {
					if (tc::make<bool>(func(tc::as_const(e)))) { // MAYTHROW
						*this |= e;
					}
				});
			}
			template<tc::optional_like T>
			constexpr
			explicit(tc::econstructionEXPLICIT==tc::construction_restrictiveness<Enum, decltype(*std::declval<T>())>())
			enumset(T&& t) noexcept requires (tc::econstructionEXPLICIT<=tc::construction_restrictiveness<Enum, decltype(*std::declval<T>())>())
				: enumset(enumset_from_bitset_tag, tc::and_then(tc_move_if_owned(t), tc_fn(enum_mask)))
			{}
			constexpr void bitwise_not() & noexcept {
				m_bitset^=mask();
			}
			// operators
			TC_DEBUGINLINE constexpr enumset operator~() const& noexcept {
				enumset copy=*this;
				copy.bitwise_not();
				return copy;
			}
			TC_DEBUGINLINE constexpr enumset& operator&=( enumset const& sete ) & noexcept {
				m_bitset&=sete.m_bitset;
				return *this;
			}
			TC_DEBUGINLINE constexpr enumset& operator|=( enumset const& sete ) & noexcept {
				m_bitset|=sete.m_bitset;
				return *this;
			}
			TC_DEBUGINLINE constexpr enumset& operator^=( enumset const& sete ) & noexcept {
				m_bitset^=sete.m_bitset;
				return *this;
			}

			TC_DEBUGINLINE constexpr enumset& operator-=( enumset const& sete ) & noexcept {
				m_bitset&=~sete.m_bitset;
				return *this;
			}

			TC_DEBUGINLINE friend constexpr bool operator==( enumset const& lhs, enumset const& rhs ) noexcept {
				return tc_equal_members(m_bitset);
			}
			TC_DEBUGINLINE friend constexpr bool operator==( enumset const& lhs, Enum rhs ) noexcept {
				return lhs==enumset(rhs);
			}

			[[nodiscard]] constexpr bool is_singleton() const& noexcept {
				return std::has_single_bit(m_bitset);
			}

			[[nodiscard]] constexpr std::size_t size() const& noexcept {
				return std::popcount(m_bitset);
			}

			[[nodiscard]] TC_DEBUGINLINE constexpr explicit operator bool() const& noexcept {
				return 0!=m_bitset;
			}

			TC_STATIC_FINAL_MOD(constexpr, begin_index)() const& noexcept -> tc_index {
				return 0 == m_bitset ? this->end_index() : make_index(tc::index_of_least_significant_bit(m_bitset));
			}

			TC_STATIC_FINAL_MOD(constexpr, increment_index)(tc_index& idx) const& noexcept -> void {
				_ASSERT( idx != this->end_index() );
				bitset_type const bitsetRemaining = m_bitset & ~lsb_mask(tc::distance_to_index(c_rnge, tc::begin_index(c_rnge), idx) + 1);
				idx = 0 == bitsetRemaining ? this->end_index() : make_index(tc::index_of_least_significant_bit(bitsetRemaining));
			}

			TC_STATIC_FINAL_MOD(constexpr, decrement_index)(tc_index& idx) const& noexcept -> void {
				_ASSERT( idx != this->begin_index() );
				idx = make_index(tc::index_of_most_significant_bit(tc::make<unsigned long>(m_bitset & lsb_mask(tc::distance_to_index(c_rnge, tc::begin_index(c_rnge), idx)))));
			}
		};

		template<typename Enum> enumset(Enum) -> enumset<Enum>;
		template<typename Enum> enumset(all_values<Enum>) -> enumset<Enum>;
		template<typename Enum> enumset(interval<Enum>) -> enumset<Enum>;
	} // enumset_adl


	template<typename EnumSub, typename EnumSuper> requires (tc::is_sub_enum_of<EnumSub, EnumSuper>::value || std::same_as<EnumSub, EnumSuper>)
	[[nodiscard]] constexpr bool is_subset(tc::enumset<EnumSub> const& seteSub, tc::enumset<EnumSuper> const& seteSuper) noexcept {
		return !(tc::reluctant_make<tc::enumset<EnumSuper>>(seteSub) & ~seteSuper);
	}

	template<typename EnumSub, typename EnumSuper> requires (tc::is_sub_enum_of<EnumSub, EnumSuper>::value || std::same_as<EnumSub, EnumSuper>)
	[[nodiscard]] constexpr bool is_subset(EnumSub const eSub, tc::enumset<EnumSuper> const& seteSuper) noexcept {
		return tc::is_subset(tc::enumset<EnumSuper>(tc::reluctant_make<EnumSuper>(eSub)), seteSuper);
	}

	template<typename EnumSub, typename EnumSuper> requires (tc::is_sub_enum_of<EnumSub, EnumSuper>::value || std::same_as<EnumSub, EnumSuper>)
	[[nodiscard]] constexpr bool is_subset(tc::enumset<EnumSub> const& seteSub, EnumSuper const eSuper) noexcept {
		return tc::is_subset(tc::reluctant_make<tc::enumset<EnumSuper>>(seteSub), tc::enumset<EnumSuper>(eSuper));
	}

	namespace no_adl {
		template<typename Enum>
		struct [[nodiscard]] all_values<tc::enumset<Enum>> final : tc::all_values_base<tc::enumset<Enum>> {
		public:
			static constexpr auto size() noexcept {
				auto constexpr size_all_values_enum = tc::constexpr_size<tc::all_values<Enum>>();
				static_assert(size_all_values_enum < std::size_t(std::numeric_limits<std::size_t>::digits));
				return tc::least_uint_constant<std::size_t(1) << size_all_values_enum>{};
			}

		private:
			static auto constexpr c_rngsete = tc::transform(tc::iota_range_constant<static_cast<decltype(size().value)>(0), size().value>(), [](auto const n) noexcept {
				return tc::enumset<Enum>(tc::enumset_from_bitset_tag, n);
			});

		public:
			TC_DEBUGINLINE static constexpr auto begin() noexcept {
				return tc::begin(c_rngsete);
			}
			TC_DEBUGINLINE static constexpr auto end() noexcept {
				return tc::end(c_rngsete);
			}

			TC_DEBUGINLINE static constexpr auto index_of(tc::enumset<Enum> const& sete) noexcept {
				return sete.m_bitset_();
			}
		};
	}

	namespace make_adl {
		template<typename EnumSuper, typename EnumSub> requires tc::is_sub_enum_of<EnumSub, EnumSuper>::value
		constexpr tc::enumset<EnumSuper> make_impl(adl_tag_t, std::type_identity<tc::enumset<EnumSuper>>, tc::enumset<EnumSub> const setesub) noexcept {
			return tc::enumset<EnumSuper>(
				tc::enumset_from_bitset_tag,
				tc::make<typename tc::enumset<EnumSuper>::bitset_type>(setesub.m_bitset_()) << tc::all_values<EnumSuper>::index_of(tc::make<EnumSuper>(tc::contiguous_enum<EnumSub>::begin()))
			);
		}

		template<typename EnumSub, typename EnumSuper> requires tc::is_sub_enum_of<EnumSub, EnumSuper>::value
		constexpr tc::enumset<EnumSub> make_impl(adl_tag_t, std::type_identity<tc::enumset<EnumSub>>, tc::enumset<EnumSuper> const setesuper) noexcept {
			_ASSERTE(tc::is_subset(setesuper, tc::make<tc::enumset<EnumSuper>>(tc::enumset(tc::all_values<EnumSub>()))));
			return tc::enumset<EnumSub>(
				tc::enumset_from_bitset_tag,
				setesuper.m_bitset_() >> tc::all_values<EnumSuper>::index_of(tc::make<EnumSuper>(tc::contiguous_enum<EnumSub>::begin()))
			);
		}

	}

	namespace no_adl {
		template<tc::contiguous_enum_type Enum, template<typename> typename TQual, template<typename> typename UQual>
		struct common_reference_impl<Enum, tc::empty_range, TQual, UQual> {
			using type = tc::enumset<Enum>;
		};
	}
}
