// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "../base/reference_or_value.h"
#include "../range/meta.h"
#include "char.h"
#include "ascii.h"
#include "convert_enc.h"

namespace tc {
	namespace no_adl {
		template<typename Derived>
		struct [[nodiscard]] simple_error_handler_base {
			template<typename... Args>
			void semantic_error(auto const& strInput, auto const& itch, Args&&...) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void end_unexpected(auto const& strInput, auto const& itch) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void end_expected(auto const& strInput, auto const& itch) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void char_expected(auto const& strInput, auto const& itch, tc::char_ascii const ch) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void invalid_encoding(auto const& strInput, auto const& itch) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
		};

		// Naming convention for parser functions:
		// * `optional<T> foo()`: Try to consume `foo` and return its value. If `T == void`, return `bool`.
		// * `T expect_foo()`: Consume `foo` and return its value. It is an error if `foo` isn't next.
		// * `void skip_foo()`: Consume `foo`. It is an error if `foo` isn't next.

		template<typename String, typename ErrorHandler>
		struct parser_base {
			using char_type = tc::range_value_t<String&>;
			using iterator = tc::iterator_t<std::remove_reference_t<String> const>;

			decltype(auto) input() const& noexcept {
				return tc::as_const(*m_strInput);
			}

			explicit operator bool() const& noexcept {
				return !m_bError;
			}

			iterator position() const& noexcept {
				_ASSERTDEBUG(*this);
				return m_itchInput;
			}

			template<typename... Args>
			[[noreturn]] void semantic_error(Args&&... args) & MAYTHROW {
				error<tc_mem_fn(.semantic_error)>(tc_move_if_owned(args)...);
			}

		protected:
			tc::reference_or_value<String> m_strInput;
			iterator m_itchInput;
			tc::sentinel_t<std::remove_reference_t<String> const> m_end; // cached for performance
			TC_NO_UNIQUE_ADDRESS ErrorHandler m_errorhandler;
			bool m_bError;

			explicit parser_base(String&& strInput, ErrorHandler errorhandler) noexcept
				: m_strInput(tc::aggregate_tag, tc_move_if_owned(strInput))
				, m_itchInput(tc::begin(*m_strInput))
				, m_end(tc::end(*m_strInput))
				, m_errorhandler(tc_move(errorhandler))
				, m_bError(false)
			{}
			parser_base(const parser_base&) = default;
			parser_base& operator=(const parser_base&) = default;
			~parser_base() = default;

			template<auto memfn, typename... Args>
			void warning_at(iterator it, Args&&... args) & MAYTHROW {
				_ASSERTDEBUG(*this);
				memfn(m_errorhandler, *m_strInput, it, tc_move_if_owned(args)...); 
			}
			template<auto memfn, typename... Args>
			void warning(Args&&... args) & MAYTHROW {
				warning_at<memfn>(m_itchInput, tc_move_if_owned(args)...); 
			}

			template<auto memfn, typename... Args>
			[[noreturn]] void error_at(iterator it, Args&&... args) & MAYTHROW requires requires { memfn(this->m_errorhandler, *this->m_strInput, it, tc_move_if_owned(args)...); } {
				_ASSERTDEBUG(*this);
				m_bError = true;
				memfn(m_errorhandler, *m_strInput, it, tc_move_if_owned(args)...); 
				_ASSERTNORETURNFALSE;
			}
			template<auto memfn, typename... Args>
			[[noreturn]] void error(Args&&... args) & MAYTHROW requires requires { error_at<memfn>(this->m_itchInput, tc_move_if_owned(args)...); } {
				error_at<memfn>(m_itchInput, tc_move_if_owned(args)...); 
			}

			char_type unchecked_peek() & MAYTHROW {
				_ASSERTDEBUG(*this);
				_ASSERTDEBUG(!end());
				return *m_itchInput; 
			}

			void unchecked_increment() & MAYTHROW {
				_ASSERTDEBUG(*this);
				_ASSERTDEBUG(!end());
				++m_itchInput; 
			}

			auto end_position() const& noexcept {
				return m_end;
			}

			void set_position(iterator pos) & noexcept {
				_ASSERTDEBUG(*this);
				if constexpr (std::random_access_iterator<iterator> && tc::common_range<String>) {
					// If pos is outside the range, the comparison is UB, but so is calling set_position() in the first place.
					// So we assert it to hope that it causes a nicer error.	
					_ASSERT(tc::begin(input()) <= pos && pos <= m_end);
				}
				m_itchInput = pos;
			}

			// Informs the underlying range that the contents of [begin, pos) are no longer needed by the parser.
			// A range that reads input on-demand may then re-use their memory to store the next characters.
			void discard_until(iterator pos) & noexcept {
				if constexpr (tc::inplace_modifiable<String> && requires { m_strInput->discard_until(pos); }) {
					m_strInput->discard_until(pos);
				}
			}
			void discard_until_position() & noexcept {
				discard_until(position());
			}

			bool end() const& MAYTHROW {
				_ASSERTDEBUG(*this);
				return m_itchInput == m_end; 
			}
			void expect_end() & MAYTHROW {
				_ASSERTDEBUG(*this);
				if (m_itchInput != m_end) { 
					error<tc_mem_fn(.end_expected)>(); 
				}
			}
			void expect_not_end() & MAYTHROW {
				_ASSERTDEBUG(*this);
				if (m_itchInput == m_end) { 
					error<tc_mem_fn(.end_unexpected)>(); 
				}
			}

			[[nodiscard]] std::optional<char_type> any_char() & MAYTHROW {
				_ASSERTDEBUG(*this);
				if (m_itchInput == m_end) { 
					return std::nullopt;
				}
				return *m_itchInput++; 
			}
			[[nodiscard]] char_type expect_any_char() & MAYTHROW {
				_ASSERTDEBUG(*this);
				expect_not_end(); 
				return *m_itchInput++; 
			}

			template <auto C>
			[[nodiscard]] bool literal(tc::literal_range<tc::char_ascii, C>) & MAYTHROW {
				_ASSERTDEBUG(*this);
				if (m_itchInput == m_end || C != *m_itchInput) { 
					return false;
				}
				++m_itchInput;
				return true;
			}

			template <auto ... Cs>
			[[nodiscard]] bool literal(tc::literal_range<tc::char_ascii, Cs...> str) & MAYTHROW {
				_ASSERTDEBUG(*this);
				auto itchBegin = m_itchInput;
				if ((literal(tc::literal_range<tc::char_ascii, Cs>()) && ...)) {
					return true;
				} else {
					m_itchInput = tc_move(itchBegin);
					return false;
				}
			}

			template <auto C>
			void expect_literal(tc::literal_range<tc::char_ascii, C>) & MAYTHROW {
				_ASSERTDEBUG(*this);
				expect_not_end(); 
				if (C != *m_itchInput) {
					error<tc_mem_fn(.char_expected)>(tc::char_ascii(C)); 
				}
				++m_itchInput;
			}

			template <auto ... Cs>
			void expect_literal(tc::literal_range<tc::char_ascii, Cs...>) & MAYTHROW {
				(expect_literal(tc::literal_range<tc::char_ascii, Cs>()), ...);
			}

			template <typename Fn>
			[[nodiscard]] std::optional<char_type> char_class(Fn const predicate) & MAYTHROW {
				_ASSERTDEBUG(*this);
				if (m_itchInput == m_end || !predicate(*m_itchInput)) {
					return std::nullopt;
				}

				return *m_itchInput++;
			}
			template <auto ... Cs>
			[[nodiscard]] std::optional<char_type> one_of(tc::literal_range<tc::char_ascii, Cs...>) & MAYTHROW {
				_ASSERTDEBUG(*this);
				if (m_itchInput == m_end) return std::nullopt;

				auto ch = *m_itchInput;
				if (((Cs == ch) || ...)) {
					++m_itchInput;
					return ch;
				}

				return std::nullopt;
			}

			void skip_whitespace() & MAYTHROW {
				_ASSERTDEBUG(*this);
				for (;;) {
					expect_not_end(); 
					switch(*m_itchInput) {
					default:
						return;
					case '\t':
					case '\n':
					case '\r':
					case ' ':
						++m_itchInput;
						break;
					}
				}
			}
			void skip_whitespace_maybe_end() & MAYTHROW {
				_ASSERTDEBUG(*this);
				while (m_itchInput != m_end) {
					switch(*m_itchInput) {
					default:
						return;
					case '\t':
					case '\n':
					case '\r':
					case ' ':
						++m_itchInput;
						break;
					}
				}
			}
			void expect_whitespace() & MAYTHROW {
				_ASSERTDEBUG(*this);
				expect_not_end(); // MAYTHROW
				switch(*m_itchInput) {
				default:
					error<tc_mem_fn(.char_expected)>(tc::char_ascii(' ')); // MAYTHROW
				case '\t':
				case '\n':
				case '\r':
				case ' ':
					++m_itchInput;
					break;
				}
				skip_whitespace();
			}

			// Precondition: We've already consumed one character and want to skip the rest of the code point.
			void skip_utf8_code_point(char_type const ch0) & MAYTHROW requires (sizeof(char_type) == 1) {
				_ASSERTDEBUG(*this);
				auto const n0 = tc::to_underlying(ch0); 
				if(0 == (n0 & 0x80)) { // ASCII
					return;
				}

				auto const n1 = tc::to_underlying(expect_any_char()); 
				switch( (n0 >> 4) & 0x7 ) {
					case 0b100:
					case 0b101:
						{	// ([\xC2-\xDF][\x80-\xBF])
							if( (n0 < 0xC2) | (0x80 != (0xC0 & n1)) ) goto InvalidEncoding; // No short-circuit-evaluation
							break;
						}

					case 0b110:
						{	// ((([\xE0][\xA0-\xBF])|([\xE1-\xEC\xEE-\xEF][\x80-\xBF])|([\xED][\x80-\x9F]))[\x80-\xBF])
							auto const n2 = tc::to_underlying(expect_any_char()); 
							if( (0x80 != (0xC0 & (n1 | n2))) | // not continuation bytes
								(0xE0 == n0) & (n1 < 0xA0) | // non-shortest form
								(0xED == n0) & (0xA0 <= n1) // range 0xD800-0xDFFF
							) goto InvalidEncoding; // No short-circuit-evaluation
							break;
						}

					case 0b111:
						{	// ((([\xF0][\x90-\xBF])|([\xF1-\xF3][\x80-\xBF])|([\xF4][\x80-\x8F]))[\x80-\xBF][\x80-\xBF])
							auto const n2 = tc::to_underlying(expect_any_char()); 
							auto const n3 = tc::to_underlying(expect_any_char()); 
							if( (n0 < 0xF5) & // value less than U+10FFFF
								((0xF0 != n0) | (0x90 <= n1)) & // non-shortest form
								((0xF4 != n0) | (n1 < 0x90)) & // value less than U+10FFFF
								(0x80 == (0xC0 & (n1 | n2 | n3))) // continuation bytes
							) {  // No short-circuit-evaluation
								break;
							}
						}
						[[fallthrough]];

					default:
					InvalidEncoding:
						this->template error<tc_mem_fn(.invalid_encoding)>(); 
				}
			}
		};
	}
	using no_adl::simple_error_handler_base;
	using no_adl::parser_base;

	struct SDecodeIgnoreErrors final {
		template <bool bIncrement>
		void ExpectTail(auto const& strTail, auto& rng, auto& idx) const& MAYTHROW {
			if constexpr (bIncrement) {
				tc::for_each(tc::iota(0, tc::size(strTail)), [&](tc::unused) {
					if(tc::at_end_index(rng, idx)) return tc::break_;
					tc::increment_index(rng, idx);
					return tc::continue_;
				});
			}
		}
		void OnError() const& noexcept {}
	};

	namespace no_adl {
		template<typename Index>
		struct index_without_subindex final {
			Index m_baseidx;

			friend bool operator==(index_without_subindex const&, index_without_subindex const&) = default;
		};

		template<typename Index>
		struct index_with_subindex final {
			Index m_baseidx;
			int m_nCodeUnitIndex;

			friend bool operator==(index_with_subindex const&, index_with_subindex const&) = default;
		};

		template< typename Rng, typename Trait, typename ErrorHandler = SDecodeIgnoreErrors >
		struct [[nodiscard]] decode_adaptor
			: tc::range_iterator_from_index<
				decode_adaptor<Rng, Trait, ErrorHandler>,
				std::conditional_t<(Trait::template NeedSubindex<tc::range_value_t<Rng&>>())
					, index_with_subindex<tc::index_t<std::remove_reference_t<Rng>>>
					, index_without_subindex<tc::index_t<std::remove_reference_t<Rng>>>
				>
			>
			, tc::range_adaptor_base_range<Rng>
		{
			constexpr decode_adaptor() = default;
			template<typename Rhs>
			constexpr decode_adaptor(tc::aggregate_tag_t, Rhs&& rhs) noexcept
				: tc::range_adaptor_base_range<Rng>(tc::aggregate_tag, tc_move_if_owned(rhs))
			{}
			template<typename Rhs>
			constexpr decode_adaptor(Rhs&& rhs, auto&& errorhandler) noexcept
				: tc::range_adaptor_base_range<Rng>(tc::aggregate_tag, tc_move_if_owned(rhs))
				, m_errorhandler(tc_move_if_owned(errorhandler))
			{}
			using typename decode_adaptor::range_iterator_from_index::tc_index;

			static consteval bool c_bHasStashingIndex() noexcept { return tc::has_stashing_index<std::remove_reference_t<Rng>>::value; }
			friend auto prefers_for_each_impl(decode_adaptor const&) TC_UNEVALUATED -> tc::constant<true>;

		private:
			TC_NO_UNIQUE_ADDRESS ErrorHandler m_errorhandler;
			TC_DEFINE_THIS_TYPE;
			using Char=tc::range_value_t<Rng&>;

			TC_STATIC_FINAL(begin_index)() const& return_MAYTHROW(
				tc_index{this->base_begin_index()} // m_nCodeUnitIndex zero-initialized, if present
			)

			TC_STATIC_FINAL(end_index)() const& return_specifier_MAYTHROW(
				requires tc::has_end_index<Rng>,
				tc_index{this->base_end_index()} // m_nCodeUnitIndex zero-initialized, if present
			)

			TC_STATIC_FINAL(at_end_index)(tc_index const& idx) const& return_MAYTHROW(
				tc::at_end_index(this->base_range(), idx.m_baseidx)
			)

			template< typename OArg >
			static decltype(auto) ProcessEscapedArg(OArg&& oarg) noexcept {
				if constexpr (tc::optional_like<OArg>) {
					return *tc_move_if_owned(oarg);
				} else {
					return tc::unused();
				}
			}

			TC_STATIC_FINAL(dereference_index)(tc_index const& idx) const& noexcept(
				noexcept(tc::dereference_index(this->base_range(), idx.m_baseidx)) &&
				noexcept(Trait::template ProcessEscaped<false>(
					ProcessEscapedArg(Trait::Escaped(std::declval<Char const&>())),
					this->base_range(),
					tc::as_lvalue(tc::decay_copy(idx.m_baseidx)),
					[](auto const) noexcept { return Char(); },
					m_errorhandler
				))
			) {
				auto& base=this->base_range();
				auto ch=tc::dereference_index(base, idx.m_baseidx); // we return characters, which we can always return by value
				if(auto oarg = Trait::Escaped(tc::as_const(ch))) [[unlikely]] {
					return Trait::template ProcessEscaped<false>(
						ProcessEscapedArg(tc_move(oarg)),
						this->base_range(),
						tc::as_lvalue(tc::decay_copy(idx.m_baseidx)),
						[&]<typename CharSink, TC_ENABLE_SFINAE>(CharSink const ch) noexcept {
							if constexpr(std::same_as<CharSink, Char>) {
								return ch;
							} else {
								static_assert(std::same_as<CharSink, char32_t>);
								return tc::codepoint_codeunit_at<Char>(static_cast<unsigned int>(ch), TC_SFINAE_VALUE(idx).m_nCodeUnitIndex);
							};
						},
						m_errorhandler
					);
				} else {
					return ch;
				}
			}

			TC_STATIC_FINAL(increment_index)(tc_index& idx) const& noexcept(
				noexcept(tc::dereference_index(this->base_range(), idx.m_baseidx)) &&
				noexcept(Trait::template ProcessEscaped<true>(
					ProcessEscapedArg(Trait::Escaped(std::declval<Char const&>())),
					this->base_range(),
					idx.m_baseidx,
					tc::noop(),
					m_errorhandler
				)) &&
				noexcept(tc::increment_index(this->base_range(), idx.m_baseidx))
			) -> void {
				auto& base=this->base_range();
				tc_auto_cref(ch, tc::dereference_index(base, idx.m_baseidx));
				if(auto oarg = Trait::Escaped(ch)) [[unlikely]] {
					auto baseidxOriginal = idx.m_baseidx;
					Trait::template ProcessEscaped<true>(
						ProcessEscapedArg(tc_move(oarg)),
						this->base_range(),
						idx.m_baseidx,
						[&]<typename CharSink, TC_ENABLE_SFINAE>(CharSink const ch) noexcept {
							if constexpr(!std::same_as<CharSink, Char>) {
								static_assert(std::same_as<CharSink, char32_t>);
								if(++TC_SFINAE_VALUE(idx).m_nCodeUnitIndex == tc::codepoint_codeunit_count<Char>(static_cast<unsigned int>(ch))) {
									TC_SFINAE_VALUE(idx).m_nCodeUnitIndex = 0;
								} else {
									idx.m_baseidx = tc_move_always(baseidxOriginal); // tc_move_always to workaround gcc13 bug
								}
							};
						},
						m_errorhandler
					);
				} else {
					tc::increment_index(base, idx.m_baseidx);
					if constexpr( Trait::template NeedSubindex<Char>() ) {
						_ASSERTDEBUGEQUAL(idx.m_nCodeUnitIndex, 0);
					}
				}
			}

		public:
			static constexpr auto border_base_index(tc_index const& idx) noexcept {
				if constexpr( Trait::template NeedSubindex<Char>() ) {
					_ASSERTEQUAL(idx.m_nCodeUnitIndex, 0);
				}
				return idx.m_baseidx;
			}

			template<typename Sink>
			auto operator()(Sink const sink) const& noexcept(
				noexcept(tc::at_end_index(this->base_range(), this->base_begin_index())) &&
				noexcept(tc::increment_index(this->base_range(), tc::as_lvalue(this->base_begin_index()))) &&
				noexcept(tc::for_each(std::declval<tc::slice_t<decltype(this->base_range())>>(), sink)) &&
				noexcept(Trait::template ProcessEscaped<true>(
					ProcessEscapedArg(Trait::Escaped(tc::as_const(tc::dereference_index(this->base_range(), this->base_begin_index())))),
					this->base_range(),
					tc::as_lvalue(this->base_begin_index()),
					[](auto const) noexcept(noexcept(tc::yield(sink, std::declval<Char>()))) { return tc::continue_; },
					m_errorhandler
				))
			) -> tc::common_type_t<
				decltype(tc::yield(sink, std::declval<Char const&>())),
				tc::constant<tc::continue_>
			> {
				auto& base=this->base_range();
				auto idx=this->base_begin_index();
				for(;;) {
					if(tc::at_end_index(base, idx)) return tc::constant<tc::continue_>();
					auto oarg = Trait::Escaped(tc::as_const(tc::dereference_index(base, idx)));
					if (!oarg) {
						auto idxBegin=idx;
						do {
							tc::increment_index(base, idx);
							if(tc::at_end_index(base, idx)) {
								return tc::for_each(tc::slice(base, idxBegin, idx), sink);
							}
							tc::renew(oarg, Trait::Escaped(tc::as_const(tc::dereference_index(base, idx))));
						} while (!oarg);
						[[unlikely]];
						tc_return_if_break( tc::for_each(tc::slice(base, idxBegin, idx), sink) );
					} else [[unlikely]] {}
					tc_return_if_break( Trait::template ProcessEscaped<true>(
						ProcessEscapedArg(tc_move(oarg)),
						this->base_range(),
						idx, // Gets incremented by ProcessEscaped
						[&]<typename CharSink>(CharSink const ch) noexcept(noexcept(tc::yield(sink, std::declval<Char>()))) {
							// for easy implementation of ProcessEscaped, ensure same return value of sink for all usages.
							using Result=tc::common_type_t<
								decltype(tc::yield(sink, std::declval<Char const&>())),
								decltype(tc::for_each(tc::convert_enc<Char>(tc::single(tc::decay_copy(std::declval<char32_t const&>()))), sink))
							>;
							if constexpr(std::same_as<CharSink, Char>) {
								return tc::implicit_cast<Result>(tc::yield(sink, ch));
							} else {
								static_assert(std::same_as<CharSink, char32_t>);
								return tc::implicit_cast<Result>(tc::for_each(tc::convert_enc<Char>(tc::single(tc::decay_copy(ch))), sink));
							};
						},
						m_errorhandler
					) );
				}
			}
		};
	}
	using no_adl::decode_adaptor;

	template<typename Rng, typename Trait>
	constexpr auto enable_stable_index_on_move<tc::no_adl::decode_adaptor<Rng, Trait>> = tc::stable_index_on_move<Rng>;
}
