#pragma once
#include "zip_range.h"
#include "concat_adaptor.h"
#include "repeat_n.h"
#include "meta.h"
#include "../array.h"
#include "../base/utility.h"
#include "../base/change.h"

namespace tc {
	namespace no_adl {
		template<typename Sink>
		struct zip_with_is_first_sink {
			Sink& sink;
			bool& m_bFirst;

			TC_DEBUGINLINE constexpr auto operator()(auto&& t) const& return_MAYTHROW(
				tc::change(m_bFirst, false)
					? tc::yield(sink, tc::tuple<tc::constant<true>, decltype(t)>{{{}, tc_move_if_owned(t)}})
					: tc::yield(sink, tc::tuple<tc::constant<false>, decltype(t)>{{{}, tc_move_if_owned(t)}})
			)
		};
	}

	namespace zip_with_is_first_adl {
		template<typename Rng>
		struct zip_with_is_first_generator_adaptor : private tc::range_adaptor_base_range<Rng> {
		private:
			using base_ = tc::range_adaptor_base_range<Rng>;

			template<typename Self, bool b>
			using range_output_with_constant = tc::mp_transform<
				tc::mp_chained<
					boost::mp11::mp_bind_front<tc::tuple, tc::constant<b>>::template fn,
					std::add_rvalue_reference_t
				>::template fn,
				tc::range_output_t<tc::no_adl::apply_cvref_to_base_range_t<Rng, Self>>
			>;
		public:
			constexpr zip_with_is_first_generator_adaptor() = default;
			using base_::base_;

			template<tc::reference_derived_from<zip_with_is_first_generator_adaptor> Self, typename Sink>
			friend constexpr auto for_each_impl(Self&& self, Sink&& sink) noexcept(noexcept(tc::for_each(tc_move_if_owned(self).base_range(), no_adl::zip_with_is_first_sink<tc::decay_t<Sink>>{sink, std::declval<bool&>()}))) {
				bool bFirst = true;
				return tc::for_each(tc_move_if_owned(self).base_range(), no_adl::zip_with_is_first_sink<tc::decay_t<Sink>>{sink, bFirst});
			}

			template<typename Self, std::enable_if_t<tc::reference_derived_from<Self, zip_with_is_first_generator_adaptor>>* = nullptr> // accept any cvref qualifiers. use terse syntax when Xcode supports https://cplusplus.github.io/CWG/issues/2369.html
			friend auto range_output_t_impl(Self&&) TC_UNEVALUATED -> boost::mp11::mp_flatten<range_output_with_constant<Self, true>, range_output_with_constant<Self, false>> {}
		};
	}

	// Transform [t0, t1, ..., tn] to [(constant<true>, t0), (constant<false>, t1), ..., (constant<false>, tn)]
	template <typename Rng>
	[[nodiscard]] constexpr auto zip_with_is_first(Rng&& rng) return_ctor_noexcept(
		zip_with_is_first_adl::zip_with_is_first_generator_adaptor<Rng>, (tc::aggregate_tag, tc_move_if_owned(rng))
	)
}
