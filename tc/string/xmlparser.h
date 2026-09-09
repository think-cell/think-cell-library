// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "parserbase.h"
#include "named.h"
#include "spirit.h"
#include "../container/container.h"
#include "../container/cont_algorithm.h"
#include "../range/join_framed_adaptor.h"

namespace tc::xml {
	namespace no_adl {
		struct parse_error final {};
	}
	using no_adl::parse_error;

	namespace no_adl {
		template<typename Derived>
		struct [[nodiscard]] simple_error_handler : tc::simple_error_handler_base<Derived> {
			void attribute_does_not_parse(auto const& strInput, tc::unused /*itch*/) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void characters_do_not_parse(auto const& strInput, tc::unused /*itch*/) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void root_expected(auto const& strInput, tc::unused /*itch*/) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void name_expected(auto const& strInput, tc::unused /*itch*/) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void invalid_namespace_prefix(auto const& strInput, tc::unused /*itch*/) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void attribute_name_expected(auto const& strInput, tc::unused /*itch*/) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void child_expected(auto const& strInput, tc::unused /*itch*/, tc::unused /*ons*/, tc::unused /*strName*/) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void choice_expected(auto const& strInput, tc::unused /*itch*/, tc::unused /*ons*/, tc::unused /*astrNames*/) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void char_expected(auto const& strInput, tc::unused /*itch*/, tc::unused /*ch*/) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void characters_expected(auto const& strInput, tc::unused /*itch*/) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void characters_unexpected(auto const& strInput, tc::unused /*itch*/) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void attribute_expected(auto const& strInput, tc::unused /*itch*/, tc::unused /*ons*/, tc::unused /*strAttributeName*/) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void element_end_expected(auto const& strInput, tc::unused /*itch*/) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void quotation_marks_expected(auto const& strInput, tc::unused /*itch*/) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void unsupported_declaration_found(auto const& strInput, tc::unused /*itch*/) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			void unsupported_encoding_found(auto const& strInput, tc::unused /*itch*/) const& MAYTHROW {
				tc::derived_cast<Derived>(*this)(strInput);
			}
			static auto constexpr c_bCheckEncoding = true;
			static auto constexpr c_bStrictDecode = false;
		};
	}
	using no_adl::simple_error_handler;

	namespace no_adl {
		template<typename T>
		struct Throw final : tc::xml::simple_error_handler<Throw<T>> {
			void operator()(tc::unused) const& THROW(T) {
				throw T();
			}
		};
	}
	template <typename T>
	inline auto constexpr throw_ = no_adl::Throw<T>();

	namespace no_adl {
		template<typename T>
		struct TraceAndThrow final : tc::xml::simple_error_handler<TraceAndThrow<T>> {
			void operator()(tc::unused) const& THROW(T) {
				_ASSERTTRACEFALSE; throw T();
			}
		};
	}
	template <typename T>
	inline auto constexpr trace_and_throw = no_adl::TraceAndThrow<T>();

	namespace no_adl {
		template<typename T>
		struct AssertAndThrow final : tc::xml::simple_error_handler<AssertAndThrow<T>> {
			void operator()(tc::unused) const& THROW(T) {
				_ASSERTNOTIFYFALSE; throw T();
			}
		};
	}
	template <typename T>
	inline auto constexpr assert_and_throw = no_adl::AssertAndThrow<T>();

	namespace no_adl {
		struct AssertNoError /*not final*/ : tc::xml::simple_error_handler<AssertNoError> {
			[[noreturn]] void operator()(tc::unused) const& noexcept {
				_ASSERTNORETURNFALSE;
			}
		};
	}
	inline auto constexpr assert_no_error = no_adl::AssertNoError();

	namespace no_adl {
		template<bool c_bAttribute>
		struct xml_decode_adaptor_trait final {
			template<typename Char>
			static constexpr std::optional<Char> Escaped(Char const ch) noexcept {
				switch(ch) {
				case tc::make<Char>('\t'):
				case tc::make<Char>('\n'):
					if (c_bAttribute) {
						[[fallthrough]];
				case tc::make<Char>('&'):
				case tc::make<Char>('\r'):
						return ch;
					}
					[[fallthrough]];
				default:
					return std::nullopt;
				}
			}

			template<typename T>
			static consteval bool NeedSubindex() noexcept {
				return !std::same_as<T, char32_t>;
			}

			template<bool bIncrement, typename Char, typename Rng>
			static constexpr auto ProcessEscaped(Char const ch, Rng& rng, auto& idx, auto sink, auto& errorhandler) noexcept(
				noexcept(tc::increment_index(rng, idx)) &&
				noexcept(tc::at_end_index(rng, idx)) &&
				noexcept(tc::dereference_index(rng, idx)) &&
				noexcept(sink(std::declval<Char>())) &&
				noexcept(sink(std::declval<char32_t>())) &&
				noexcept(errorhandler.OnError())
			) {
				if(tc::make<Char>('\r')==ch) {
					if constexpr(bIncrement) {
						tc::increment_index(rng, idx);
						if(!tc::at_end_index(rng, idx) && tc::char_ascii('\n')==tc::dereference_index(rng, idx)) {
							tc::increment_index(rng, idx);
						}
					}
					if(c_bAttribute) {
						return sink(tc::make<Char>(' '));
					} else {
						return sink(tc::make<Char>('\n'));
					}
				}
				if constexpr(c_bAttribute) {
					if(tc::make<Char>('&')!=ch) {
						if constexpr(bIncrement) {
							tc::increment_index(rng, idx);
						}
						return sink(tc::make<Char>(' '));
					}
				}
				tc::increment_index(rng, idx);
				auto const HandleError = [&]() MAYTHROW {
					errorhandler.OnError(); // MAYTHROW
					return sink(U'\uFFFD'); // REPLACEMENT CHARACTER
				};
				if(!tc::at_end_index(rng, idx)) {
					auto const ExpectTail = [&](auto const& strTail) MAYTHROW {
						tc::increment_index(rng, idx);
						errorhandler.template ExpectTail<bIncrement>(strTail, rng, idx);
					};
					switch(tc::dereference_index(rng, idx)) {
					case tc::make<Char>('a'):
						tc::increment_index(rng, idx);
						if(!tc::at_end_index(rng, idx)) {
							switch(tc::dereference_index(rng, idx)) {
							case tc::make<Char>('m'): // amp
								ExpectTail("p;"_tc);
								return sink(tc::make<Char>('&'));
							case tc::make<Char>('p'): // apos
								ExpectTail("os;"_tc);
								return sink(tc::make<Char>('\''));
							default:
								if constexpr(bIncrement) tc::increment_index(rng, idx);
								break;
							}
						}
						break;
					case tc::make<Char>('l'): // lt
						ExpectTail("t;"_tc);
						return sink(tc::make<Char>('<'));
					case tc::make<Char>('g'): // gt
						ExpectTail("t;"_tc);
						return sink(tc::make<Char>('>'));
					case tc::make<Char>('q'): // quot
						ExpectTail("uot;"_tc);
						return sink(tc::make<Char>('"'));
					case tc::make<Char>('#'): // numeric character reference
						tc::increment_index(rng, idx);
						if(!tc::at_end_index(rng, idx)) {
							auto const NumericCharacterReference=[&](auto N) MAYTHROW {
								int n;
								auto str=tc::drop(rng, idx);
								if(tc::parse_consume( str, x3::uint_parser<decltype(n), decltype(N)::value>(), n )) { // MAYTHROW
									idx=tc::begin_index(str);
									if(!tc::at_end_index(rng, idx)) {
										if(tc::char_ascii(';')==tc::dereference_index(rng, idx)) {
											if constexpr(bIncrement) tc::increment_index(rng, idx);
											return sink(static_cast<char32_t>(n));
										}
									}
								}
								return HandleError(); // MAYTHROW
							};
							if(tc::char_ascii('x')==tc::dereference_index(rng, idx)) {
								tc::increment_index(rng, idx);
								if(!tc::at_end_index(rng, idx)) {
									return NumericCharacterReference(tc::constant<16>());
								}
							} else {
								return NumericCharacterReference(tc::constant<10>());
							}
						}
						break;
					default:
						if constexpr(bIncrement) tc::increment_index(rng, idx);
						break;
					}
				}
				return HandleError(); // MAYTHROW
			};
		};
	}

	namespace no_adl {
		template<typename WithString>
		struct with_iterator_range /* not final */ {
			WithString m_withstring;

			template<tc::range_with_iterators String>
			auto chunk(String&& str) const& MAYTHROW {
				m_withstring(tc_move_if_owned(str)); // MAYTHROW
				return tc::constant<tc::continue_>();
			}
		};
		template<typename WithString>
		with_iterator_range(WithString) -> with_iterator_range<WithString>; // CTAD not working for aggregates (clang)
	}

	namespace no_adl {
#pragma push_macro("case_whitespace")
#define case_whitespace case tc::make<char_type>('\t'): case tc::make<char_type>('\n'): case tc::make<char_type>('\r'): case tc::make<char_type>(' ')

		TC_DEFINE_ENUM(EXmlEntity, exmlentity, (START)(EMPTYELEMENT)(EMPTYELEMENTCLOSING)(OPENINGTAG)(CLOSINGTAG)(CHARACTERS)(CDATA));

		template<typename Char>
		struct namespace_info : tc::noncopyable {
		protected:
			using SetNamespace = tc::unordered_set_range<tc::string<Char>>;
			SetNamespace m_setstrns;
			
		public:
			// Namespace is a nullable type
			// Passing a nullptr as a namespace to any parser method implies
			// that the matched element has no namespace, i.e., it belongs to the default namespace
			// and the default namespace has no value because either
			// - there is no xmlns="..." declaration in scope
			// - or there is a xmlns="" declaration in scope
			//
			// Using a namespace prefix in the scope of a declaration xmlns:prefix="" is explicitly forbidden
			// and causes an invalid_namespace_prefix parser error.
			// https://www.w3.org/TR/2006/REC-xml-names11-20060816/#nsc-NSDeclared
			using Namespace = tc::string<Char> const*; // pointer is stable, iterator is not
			
			template<typename Rng>
			Namespace register_namespace(Rng const& strURI) & noexcept {
				// An empty string is a valid URI but has special semantics in the XML namespace 1.1 spec.
				// It undefines a previously defined namespace prefix for its scope.
				// https://www.w3.org/TR/2006/REC-xml-names11-20060816/#scoping
				_ASSERT(!tc::empty(strURI));
				return std::addressof(*tc::cont_try_emplace(m_setstrns, strURI).first);
			}
		};
	}
	using no_adl::namespace_info;

	// Xcode14 does not support constexpr std::basic_string, MSVC does not allow it when debug iterators are used
	namespace parser_detail {
		template<typename Char>
		inline tc::string<Char> const c_strDummy{};

		template<typename T>
		concept named = tc::is_named<T>::value;
	}

	template<typename Char>
	inline typename namespace_info<Char>::Namespace TC_IF_CLANG_ELSE(const, constexpr) c_nsStackSeparator=std::addressof(parser_detail::c_strDummy<Char>);

	namespace no_adl {
		template<typename String, typename ErrorHandler, typename DerivedOrVoid = void>
		struct [[nodiscard]] parser : parser_base<String, ErrorHandler>, namespace_info<tc::range_value_t<String&>> {
		private:
			TC_DEFINE_THIS_TYPE;
			using Derived = std::conditional_t<std::same_as<DerivedOrVoid, void>, parser, DerivedOrVoid>;
			using base_ = parser_base<String, ErrorHandler>;
			using slice_type = tc::slice_t<decltype(std::declval<base_&>().input())>;

			struct SDecodeErrorHandler final {
				parser& m_parser;
				base_::iterator m_it;

				template <bool bIncrement>
				void ExpectTail(auto const& strTail, auto& rng, auto& idx) const& MAYTHROW {
					tc::for_each(strTail, [&](auto ch) {
						if(tc::at_end_index(rng, idx)) {
							static auto constexpr mem_fn_end_unexpected =tc_mem_fn(.end_unexpected);
							m_parser.template error<mem_fn_end_unexpected >();
							return tc::break_;
						}
						if (ch!=tc::dereference_index(rng, idx)) {
							OnError();
						}
						tc::increment_index(rng, idx);
						return tc::continue_;
					});
				}
				void OnError() const& MAYTHROW {
					static auto constexpr mem_fn_characters_do_not_parse = tc_mem_fn(.characters_do_not_parse); // not inlining to workaround llvm16 / Xcode16 compiler bug: https://github.com/llvm/llvm-project/issues/114245
					m_parser.template error_at<mem_fn_characters_do_not_parse>(m_it); // MAYTHROW
				}
			};

			template<bool c_bAttribute, typename Rng>
			constexpr auto decode(Rng&& rng) noexcept {
				if constexpr (ErrorHandler::c_bStrictDecode) {
					auto it = tc::end(rng);
					return tc::decode_adaptor<Rng, no_adl::xml_decode_adaptor_trait<c_bAttribute>, SDecodeErrorHandler>(tc_move_if_owned(rng), SDecodeErrorHandler{*this, tc_move(it)});
				} else {
					return tc::decode_adaptor<Rng, no_adl::xml_decode_adaptor_trait<c_bAttribute>>(tc::aggregate_tag, tc_move_if_owned(rng));
				}
			}

		public:
			using typename base_::char_type;
			using typename base_::iterator;

			using SetNamespace=typename namespace_info<char_type>::SetNamespace;
			using Namespace=typename namespace_info<char_type>::Namespace;
			
			explicit parser(String&& strInput, ErrorHandler errorhandler) MAYTHROW
				: base_(tc_move_if_owned(strInput), tc_move(errorhandler))
				, m_strMain(tc::slice(this->input(), this->m_itchInput, this->m_itchInput))
				, m_bConsumed(false)
				, m_nsXSI(this->register_namespace("http://www.w3.org/2001/XMLSchema-instance"))
			{
				if constexpr (!std::same_as<char_type, char32_t>) {
					tc::for_each(
						tc::convert_enc<char_type>("\uFEFF"),
						[this](char_type ch) MAYTHROW {
							this->expect_not_end(); // MAYTHROW

							if(ch == *this->m_itchInput) {
								++this->m_itchInput;
								return tc::continue_;
							} else {
								return tc::break_;
							}
						}
					);
				}

				// Consume the XML declaration (if present) and fail if it has an unsupported encoding
				if (this->literal("<?xml"_tc)) { // MAYTHROW
					this->expect_whitespace(); // MAYTHROW
					this->expect_literal("version"_tc); // MAYTHROW
					auto const ExpectQuoted = [&]() MAYTHROW {
						this->skip_whitespace(); // MAYTHROW
						this->expect_literal("="_tc); // MAYTHROW
						this->skip_whitespace(); // MAYTHROW
						switch (auto const ch = *this->m_itchInput) {
							default:
								this->template error<tc_mem_fn(.quotation_marks_expected)>(); // MAYTHROW
							case tc::make<char_type>('"'):
							case tc::make<char_type>('\''):
								++this->m_itchInput;
								auto itchBegin = this->m_itchInput;
								SkipUntil(ch); // MAYTHROW
								tc_scope_exit { ++this->m_itchInput; };
								return tc::slice(this->input(), tc_move(itchBegin), this->m_itchInput);
						}
					};
					ExpectQuoted(); // MAYTHROW
					this->skip_whitespace(); // MAYTHROW
					if (this->literal("encoding"_tc)) {
						auto const strEncoding = ExpectQuoted(); // MAYTHROW
						if (ErrorHandler::c_bCheckEncoding && !tc::equal(
							strEncoding,
							[]() noexcept {
								if constexpr (std::same_as<char_type, char>) {
									return tc::asciinocase("UTF-8"); // we don't support ISO-8859-1
								} else {
									static_assert(std::same_as<char_type, tc::char16>);
									return tc::asciinocase("UTF-16");
								}
							}()
						)) {
							this->template error<tc_mem_fn(.unsupported_encoding_found)>(); // MAYTHROW
						}
					}
					// Skip over SDDecl? and S? as well:
					SkipOver(tc::char_ascii('?'), tc::char_ascii('>')); // MAYTHROW
				}

			restart:
				this->expect_not_end(); // MAYTHROW
				this->discard_until_position();

				m_itchEntityBegin=this->m_itchInput;
				switch(*this->m_itchInput) {
				case tc::make<char_type>('<'):
					++this->m_itchInput;
					this->expect_not_end(); // MAYTHROW
					switch(*this->m_itchInput) {
					case tc::make<char_type>('>'):
						this->template error<tc_mem_fn(.name_expected)>(); // MAYTHROW
					case tc::make<char_type>('?'): // processing instruction
						++this->m_itchInput;
						SkipOver(tc::char_ascii('?'), tc::char_ascii('>')); // MAYTHROW
						goto restart;
					case tc::make<char_type>('/'): // closing tag
						this->template error_at<tc_mem_fn(.root_expected)>(m_itchEntityBegin); // MAYTHROW
					case tc::make<char_type>('!'):
						++this->m_itchInput;
						this->expect_not_end(); // MAYTHROW
						switch(*this->m_itchInput) {
						case tc::make<char_type>('-'): // comment
							++this->m_itchInput;
							SkipRestOfComment(); // MAYTHROW
							goto restart;
						case tc::make<char_type>('D'): // DOCTYPE
							++this->m_itchInput;
							this->expect_literal("OCTYPE"_tc);
							this->expect_whitespace();
							for(;;) {
								switch(auto const ch=*this->m_itchInput) {
								case tc::make<char_type>('['):
									for (;;) {
										++this->m_itchInput;
										this->expect_not_end(); // MAYTHROW
										auto const ch2 = *this->m_itchInput;
										if (tc::make<char_type>(']') == ch2) {
											++this->m_itchInput;
											break;
										}
										if (tc::make<char_type>('"') == ch2 || tc::make<char_type>('\'') == ch2) {
											++this->m_itchInput;
											SkipUntil(ch2); // MAYTHROW
										}
									}
									SkipUntil(tc::char_ascii('>')); // MAYTHROW
									[[fallthrough]];
								case tc::make<char_type>('>'):
									++this->m_itchInput;
									goto restart;
								case tc::make<char_type>('"'):
								case tc::make<char_type>('\''):
									++this->m_itchInput;
									SkipUntil(ch); // MAYTHROW
									[[fallthrough]];
								default:
									++this->m_itchInput;
									this->expect_not_end(); // MAYTHROW
								}
							}
						default: // CDATA, ENTITY, etc.
							this->template error_at<tc_mem_fn(.unsupported_declaration_found)>(m_itchEntityBegin); // MAYTHROW
						}
					default: // opening tag or empty element
						ParseStartOrEmptyElement(); // MAYTHROW
						return;
					}
				case_whitespace:
					++this->m_itchInput;
					goto restart;
				default:
					this->template error<tc_mem_fn(.char_expected)>(tc::char_ascii(' ')); // MAYTHROW
				}
				_ASSERTFALSE;
			}

			auto position() const& noexcept {
				return m_bConsumed ? base_::position() : m_itchEntityBegin;
			}

			using base_::expect_end;

			[[nodiscard]] auto characters() & MAYTHROW {
				EnsureFresh(); // MAYTHROW
				switch(m_exmlentity) {
				case exmlentityCDATA:
				case exmlentityCHARACTERS:
					m_bConsumed=true;
					break;
				default:
					m_bConsumed=false;
					break;
				}
				return tc::generator_range_output<char_type>([this](auto sink) noexcept(
					noexcept(tc::for_each(tc::as_const(m_strMain), tc_move(sink))) &&
					noexcept(tc::for_each(decode<false>(tc::as_const(m_strMain)), tc_move(sink)))
				) -> tc::common_type_t<
					decltype(tc::for_each(tc::as_const(m_strMain), tc_move(sink))),
					decltype(tc::for_each(decode<false>(tc::as_const(m_strMain)), tc_move(sink))),
					tc::constant<tc::continue_>
				> {
					switch(m_exmlentity) {
					case exmlentityCDATA:
						return tc::for_each(tc::as_const(m_strMain), tc_move(sink)); // MAYTHROW
					case exmlentityCHARACTERS:
						return tc::for_each(decode<false>(tc::as_const(m_strMain)), tc_move(sink)); // MAYTHROW
					default:
						return tc::constant<tc::continue_>();
					}
				});
			}

			[[nodiscard]] slice_type characters_as_xml() & MAYTHROW {
				EnsureFresh(); // MAYTHROW
				switch(m_exmlentity) {
				case exmlentityCDATA:
				case exmlentityCHARACTERS:
					m_bConsumed=true;
					return tc::slice(this->input(), this->m_itchEntityBegin, this->m_itchInput);
				default:
					m_bConsumed=false;
					return tc::slice(this->input(), this->m_itchEntityBegin, this->m_itchEntityBegin);
				}
			}

			template <typename Str>
			[[nodiscard]] auto child_characters(Namespace const ons, auto const& strName) & MAYTHROW {
				this->expect_child(ons, strName);
				auto str = tc::make<Str>(this->characters());
				this->expect_element_end();
				return str;
			}

			template <typename Str>
			[[nodiscard]] auto child_characters(auto const& strName) & MAYTHROW {
				return child_characters<Str>(element_namespace_if_no_namespace_is_specified(), strName);
			}

			[[nodiscard]] auto with_characters(auto func) & MAYTHROW {
				tc::optional<tc::auto_cref_return_t<decltype(tc_move(func)(tc::as_const(m_strMain)))>> ot;
				with_characters([&](auto const& strCharacters) MAYTHROW {
					ot.emplace(tc_move(func)(strCharacters)); // MAYTHROW
				}); // MAYTHROW
				return ot;
			}

			bool with_characters(auto func) & MAYTHROW requires (std::is_void<decltype(tc_move(func)(tc::as_const(/*m_strMain*/std::declval<slice_type&>())))>::value) {
				bool bCalled = false;
				tc::for_each(
					characters(), // MAYTHROW
					no_adl::with_iterator_range{
						[&](auto const& strCharacters) MAYTHROW {
							VERIFYPRED(bCalled, !_) = true;
							tc_move(func)(strCharacters); // MAYTHROW
						}
					}
				);
				return bCalled;
			}

			[[nodiscard]] auto expect_parse_characters(auto const& parser) & MAYTHROW {
				static auto constexpr mem_fn_characters_expected = tc_mem_fn(.characters_expected); // not inlining to workaround llvm16 / Xcode16 compiler bug: https://github.com/llvm/llvm-project/issues/114245
				auto oot = with_characters([&](auto const& strCharacters) MAYTHROW {
					if (tc::empty(strCharacters)) {
						this->template error_at<mem_fn_characters_expected>(m_itchEntityBegin); // MAYTHROW
					}
					if (auto ot = parser(strCharacters)) {
						return *tc_move(ot);
					} else {
						static auto constexpr mem_fn_characters_do_not_parse = tc_mem_fn(.characters_do_not_parse); // not inlining to workaround llvm16 / Xcode16 compiler bug: https://github.com/llvm/llvm-project/issues/114245
						this->template error_at<mem_fn_characters_do_not_parse>(m_itchEntityBegin); // MAYTHROW
					}
				}); // MAYTHROW
				if (!oot) {
					this->template error_at<mem_fn_characters_expected>(m_itchEntityBegin); // MAYTHROW
				}
				return *tc_move(oot);
			}

			template<typename T>
			void assign_expect_parse_characters(T& t, auto const& parser) & MAYTHROW {
				t = expect_parse_characters(parser); // MAYTHROW
			}

			template<typename T, template<typename> typename Parser>
			void assign_expect_parse_characters(T& t, Parser<tc::deduce_tag> const&) & MAYTHROW {
				t = expect_parse_characters(Parser<T>()); // MAYTHROW
			}

			bool child_optionally_expected(Namespace const ons, auto const& strName, auto const bExpected) & MAYTHROW {
				EnsureFreshSkipWhitespaceCharacters(); // MAYTHROW
				switch_no_default(m_exmlentity) {
				case exmlentityEMPTYELEMENT:
				case exmlentityOPENINGTAG:
					if(match_element(qualified_element_name(), ons, strName)) {
						m_bConsumed=true;
						return true;
					}
					[[fallthrough]];
				case exmlentityEMPTYELEMENTCLOSING:
				case exmlentityCLOSINGTAG:
					m_bConsumed=false;
					if(bExpected) {
						this->template error_at<tc_mem_fn(.child_expected)>(m_itchEntityBegin, ons, strName); // MAYTHROW
					}
					return false;
				}
			}

			bool child_optionally_expected(auto const& strName, auto const bExpected) & MAYTHROW {
				return child_optionally_expected(element_namespace_if_no_namespace_is_specified(), strName, bExpected);
			}

			bool child(Namespace const ons, auto const& strName) & MAYTHROW {
				return child_optionally_expected(ons, strName, tc::constant<false>());
			}

			bool child(auto const& strName) & MAYTHROW {
				return child(element_namespace_if_no_namespace_is_specified(), strName);
			}

			void expect_child(Namespace const ons, auto const& strName) & MAYTHROW {
				child_optionally_expected(ons, strName, tc::constant<true>());
			}

			void expect_child(auto const& strName) & MAYTHROW {
				expect_child(element_namespace_if_no_namespace_is_specified(), strName);
			}

			// For <mso:control id="..."> return a std::pair<Namespace, String>
			// with the namespace for prefix 'mso' and local name 'control'.
			// Namespace may be nullptr if the current tag has no namespace or if the prefix is not declared.
			// This behavior is geared towards the idQ semantics of OOXML.
			// https://www.w3.org/TR/2006/REC-xml-names11-20060816/#concepts
			auto idq_expanded_name(auto const& str) & noexcept {
				if(auto const ostrColon = tc::search_first<tc::return_view_or_none>(str, tc_ascii(":"))) {
					return std::make_pair(
						internal_namespace_for_prefix(tc::take(str, tc::begin(*ostrColon))),
						tc::drop(str, tc::end(*ostrColon))
					);
				} else {
					return std::make_pair(
						default_namespace(),
						tc::drop(str, tc::begin(str))
					);
				}
			}

			auto expanded_element_name() & MAYTHROW {
				_ASSERTANYOF(m_exmlentity, (exmlentityEMPTYELEMENT)(exmlentityEMPTYELEMENTCLOSING)(exmlentityOPENINGTAG)(exmlentityCLOSINGTAG));
				if(auto const ostrColon = tc::search_first<tc::return_view_or_none>(m_strMain, tc_ascii(":"))) {
					return std::make_pair(
						namespace_for_prefix(tc::take(m_strMain, tc::begin(*ostrColon))), // MAYTHROW
						tc::drop(m_strMain, tc::end(*ostrColon))
					);
				} else {
					return std::make_pair(
						default_namespace(),
						tc::drop(m_strMain, tc::begin(m_strMain))
					);
				}
			}

			// Do not use in typical parsing code. Instead use more specific child(ns, "...").
			[[nodiscard]] bool child() & MAYTHROW {
				EnsureFreshSkipWhitespaceCharacters(); // MAYTHROW
				switch_no_default(m_exmlentity) {
				case exmlentityEMPTYELEMENT:
				case exmlentityOPENINGTAG:
					m_bConsumed=true;
					return true;
				case exmlentityEMPTYELEMENTCLOSING:
				case exmlentityCLOSINGTAG:
					m_bConsumed=false;
					return false;
				}
			}

			template<parser_detail::named Element0, parser_detail::named... Elements>
			auto choice_optionally_expected(auto const bExpected, Namespace const ons, Element0 const& elem0, Elements const&... elems) & MAYTHROW {
				if(child(ons, elem0.c_strName) && (elem0.m_t(), true) || (
					(child(ons, elems.c_strName) && (elems.m_t(), true)) || ...
				)) { // MAYTHROW
					return true;
				} else {
					if(bExpected) {
						if constexpr(0<sizeof...(elems)) {
							static constexpr tc::span<tc::char_ascii const> c_astrKeys[]= { Element0::c_strName, Elements::c_strName... };
							this->template error_at<tc_mem_fn(.choice_expected)>(m_itchEntityBegin, ons, c_astrKeys); // MAYTHROW
						} else {
							this->template error_at<tc_mem_fn(.child_expected)>(m_itchEntityBegin, ons, Element0::c_strName); // MAYTHROW
						}
					}
					return false;
				}
			}

			auto choice_optionally_expected(auto const bExpected, parser_detail::named auto const&... elems) & MAYTHROW {
				return choice_optionally_expected(bExpected, element_namespace_if_no_namespace_is_specified(), elems...); // MAYTHROW
			}

			void expect_choice(Namespace const ons, parser_detail::named auto const&... elems) & MAYTHROW {
				choice_optionally_expected(tc::constant<true>(), ons, elems...); // MAYTHROW
			}

			void expect_choice(parser_detail::named auto const&... elems) & MAYTHROW {
				expect_choice(element_namespace_if_no_namespace_is_specified(), elems...); // MAYTHROW
			}

			bool skip_child(Namespace const ons, auto const& strName) & MAYTHROW {
				if (child(ons, strName)) { // MAYTHROW
					skip_rest_of_element(); // MAYTHROW
					return true;
				}
				return false;
			}

			bool skip_child(auto const& strName) & MAYTHROW {
				return skip_child(element_namespace_if_no_namespace_is_specified(), strName); // MAYTHROW
			}
	
			void skip_children(Namespace const ons, auto const& rngstrName) & MAYTHROW {
				tc::for_each(rngstrName, [&](auto const& strName) MAYTHROW {
					skip_child(ons, strName); // MAYTHROW
				});
			};

			void skip_rest_of_element() & MAYTHROW {
				EnsureFresh(); // MAYTHROW
				m_bConsumed=true;
				SkipRestOfElementInternal(); // MAYTHROW
			}

			// We deliberately do not offer bool element_end() because we want our code to be like the XML schema syntax.
			// Match whatever comes before the end, and if it does not match, expect_element_end().
			void expect_element_end() & MAYTHROW {
				EnsureFreshSkipWhitespaceCharacters(); // MAYTHROW
				m_bConsumed=true;
				switch_no_default(m_exmlentity) {
				case exmlentityEMPTYELEMENT:
				case exmlentityOPENINGTAG:
					this->template error_at<tc_mem_fn(.element_end_expected)>(m_itchEntityBegin); // MAYTHROW
				case exmlentityEMPTYELEMENTCLOSING:
				case exmlentityCLOSINGTAG: ;
				}
			}

			void expect_element_end(auto const& strName) & MAYTHROW {
				expect_element_end(element_namespace_if_no_namespace_is_specified(), strName);
			}

			void expect_element_end(Namespace const ons, auto const& strName) & MAYTHROW {
				expect_element_end(); // MAYTHROW
				_ASSERTANYOF(m_exmlentity, (exmlentityEMPTYELEMENTCLOSING)(exmlentityCLOSINGTAG));
				if( !match_element(qualified_element_name(), ons, strName) ) {
					this->template error_at<tc_mem_fn(.element_end_expected)>(m_itchEntityBegin); // MAYTHROW
				}
			}

			void expect_xml_end() & MAYTHROW {
				_ASSERTANYOF(m_exmlentity, (exmlentityCLOSINGTAG)(exmlentityEMPTYELEMENTCLOSING));
				_ASSERT(m_bConsumed);
			restart:
				if( this->m_itchInput == this->m_end ) {
					return;
				}
				switch (*this->m_itchInput) {
				case tc::make<char_type>('<'):
					++this->m_itchInput;
					this->expect_not_end(); // MAYTHROW
					switch(*this->m_itchInput) {
					case tc::make<char_type>('?'): // processing instruction
						++this->m_itchInput;
						SkipOver(tc::char_ascii('?'), tc::char_ascii('>')); // MAYTHROW
						goto restart;
					case tc::make<char_type>('!'):
						++this->m_itchInput;
						this->expect_literal("-"_tc); // MAYTHROW
						SkipRestOfComment();
						goto restart;
					}
					this->template error_at<tc_mem_fn(.unsupported_declaration_found)>(m_itchEntityBegin); // MAYTHROW
				case_whitespace:
					++this->m_itchInput;
					goto restart;
				default:
					this->template error<tc_mem_fn(.char_expected)>(tc::char_ascii(' ')); // MAYTHROW
				}
			}

			[[nodiscard]] bool find_child(Namespace const ons, auto const& strName) & MAYTHROW {
				EnsureFresh(); // MAYTHROW
				m_bConsumed=true;
				for(;;) {
					switch_no_default(m_exmlentity) {
					case exmlentityEMPTYELEMENTCLOSING:
					case exmlentityCLOSINGTAG:
						return false;
					case exmlentityEMPTYELEMENT:
					case exmlentityOPENINGTAG:
						if(match_element(qualified_element_name(), ons, strName)) return true;
						Next(); // MAYTHROW
						SkipRestOfElementInternal(); // MAYTHROW
						break;
					case exmlentityCDATA:
					case exmlentityCHARACTERS:
						break;
					}
					Next(); // MAYTHROW
				}
			}

			[[nodiscard]] bool find_child(auto const& strName) & MAYTHROW {
				return find_child(element_namespace_if_no_namespace_is_specified(), strName); // MAYTHROW
			}

			void expect_find_child(Namespace const ons, auto const& strName) & MAYTHROW {
				if(!find_child(ons, strName)) {
					this->template error_at<tc_mem_fn(.child_expected)>(m_itchEntityBegin, ons, strName); // MAYTHROW
				}
			}

			void expect_find_child(auto const& strName) & MAYTHROW {
				expect_find_child(element_namespace_if_no_namespace_is_specified(), strName); // MAYTHROW
			}

			[[nodiscard]] auto attribute(Namespace const ons, auto const& strName) & MAYTHROW {
				// An attribute with unqualified name always has no namespace value, not the default namespace.
				// See https://www.w3.org/TR/2006/REC-xml-names11-20060816/#scoping-defaulting
				_ASSERTANYOF(m_exmlentity, (exmlentityEMPTYELEMENT)(exmlentityOPENINGTAG));
				return tc::and_then(
					tc::find_first_if<tc::return_element_or_null>(m_vecattr, [&](auto const& attr) MAYTHROW {
						// Attributes can have qualified names but the default namespace does not apply to unqualified attributes.
						// An attribute with unqualified name always has no namespace value, not the default namespace.
						// See https://www.w3.org/TR/2006/REC-xml-names11-20060816/#scoping-defaulting
						if(!ons) {
							// strQualifiedName may have a namespace prefix, but then it won't match m_strName, which is assumed to have no prefix.
							return tc::equal(strName, attr.m_pairstr.first);
						} else {
							return match_element(attr.m_pairstr.first, ons, strName); // MAYTHROW
						}
					}),
					[&](auto& attr) noexcept {
						attr.m_bConsumed = true;
						return std::optional(decode<true>(tc_move_always_even_const(tc::as_const(attr)).m_pairstr.second));
					}
				);
			}

			[[nodiscard]] auto attribute(auto const& strName) & noexcept {
				return attribute(nullptr, strName); // noexcept if !ons
			}

			[[nodiscard]] auto expect_attribute(Namespace const ons, auto const& strName) & MAYTHROW {
				auto ostr = attribute(ons, strName);
				if (!ostr) {
					this->template error_at<tc_mem_fn(.attribute_expected)>(m_itchEntityBegin, ons, strName); // MAYTHROW
				}
				return *tc_move(ostr);
			}

			[[nodiscard]] auto expect_attribute(auto const& strName) & MAYTHROW {
				return expect_attribute(nullptr, strName);
			}

			bool assign_attribute(auto& str, Namespace const ons, auto const& strName) & MAYTHROW {
				if(tc_auto_cref(ostr, attribute(ons, strName))) {
					tc::assign(str, *ostr);
					return true;
				} else {
					return false;
				}
			}

			bool assign_attribute(auto& str, auto const& strName) & MAYTHROW {
				return assign_attribute(str, nullptr, strName);
			}

			void assign_expect_attribute(auto& str, Namespace const ons, auto const& strName) & MAYTHROW {
				if(!assign_attribute(str, ons, strName)) {
					this->template error_at<tc_mem_fn(.attribute_expected)>(m_itchEntityBegin, ons, strName); // MAYTHROW
				}
			}

			void assign_expect_attribute(auto& str, auto const& strName) & MAYTHROW {
				assign_expect_attribute(str, nullptr, strName); // MAYTHROW
			}

			[[nodiscard]] auto parse_attribute_lenient(auto const& parser, Namespace const ons, auto const& strName) & MAYTHROW {
				return tc::and_then(attribute(ons, strName), [&](auto const& strAttribute) MAYTHROW {
					return parser(strAttribute);
				});
			}

			[[nodiscard]] auto parse_attribute_lenient(auto const& parser, auto const& strName) & MAYTHROW {
				return parse_attribute_lenient(parser, nullptr, strName);
			}

			[[nodiscard]] auto parse_attribute(auto const& parser, Namespace const ons, auto const& strName) & MAYTHROW {
				return tc::and_then(attribute(ons, strName), [&](auto const& strAttribute) MAYTHROW {
					auto ot = parser(strAttribute);
					if (!ot) {
						// TODO: point to the attribute text, not the element begin
						static auto constexpr mem_fn_attribute_does_not_parse=tc_mem_fn(.attribute_does_not_parse); // not inlining to workaround llvm16 / Xcode16 compiler bug: https://github.com/llvm/llvm-project/issues/114245
						this->template error_at<mem_fn_attribute_does_not_parse>(m_itchEntityBegin); // MAYTHROW
					}
					return ot;
				});
			}

			[[nodiscard]] auto parse_attribute(auto const& parser, auto const& strName) & MAYTHROW {
				return parse_attribute(parser, nullptr, strName);
			}

			[[nodiscard]] decltype(auto) expect_parse_attribute(auto const& parser, Namespace const ons, auto const& strName) & MAYTHROW requires requires { parser(expect_attribute(ons, strName)); } {
				if constexpr( requires { !parser(expect_attribute(ons, strName)); } ) {
					auto ot=parser(expect_attribute(ons, strName));
					if (!ot) {
						// TODO: point to the attribute text, not the element begin
						this->template error_at<tc_mem_fn(.attribute_does_not_parse)>(m_itchEntityBegin); // MAYTHROW
					}
					return tc::lvalue_or_decay(*tc_move(ot));
				} else {
					return parser(expect_attribute(ons, strName)); // MAYTHROW, may return reference
				}
			}

			[[nodiscard]] auto expect_parse_attribute(auto const& parser, auto const& strName) & MAYTHROW requires requires { parser(expect_attribute(nullptr, strName)); } {
				return expect_parse_attribute(parser, nullptr, strName);
			}

			template<typename T, template<typename> typename Parser>
			bool assign_parse_attribute(T& t, Parser<tc::deduce_tag> const&, Namespace const ons, auto const& strName) & MAYTHROW {
				if(auto ot = parse_attribute(Parser<T>(), ons, strName)) { // MAYTHROW
					t=*tc_move(ot);
					return true;
				} else {
					return false;
				}
			}

			template<typename T, template<typename> typename Parser>
			bool assign_parse_attribute(T& t, Parser<tc::deduce_tag> const& parser, auto const& strName) & MAYTHROW {
				return assign_parse_attribute(t, parser, nullptr, strName);
			}

			template<typename T, template<typename> typename Parser>
			void assign_expect_parse_attribute(T& t, Parser<tc::deduce_tag> const&, Namespace const ons, auto const& strName) & MAYTHROW {
				t = expect_parse_attribute(Parser<T>(), ons, strName); // MAYTHROW
			}

			template<typename T, template<typename> typename Parser>
			void assign_expect_parse_attribute(T& t, Parser<tc::deduce_tag> const& parser, auto const& strName) & MAYTHROW {
				assign_expect_parse_attribute(t, parser, nullptr, strName); // MAYTHROW
			}

			// Should only be called after a variant of parser::child.
			// Consumes the entire XML element including the end tag.
			// The returned slice covers the entire XML element including the enclosing tags.
			slice_type outer_xml() & MAYTHROW {
				return AsXmlInternal<true>();
			}

			// Should only be called after a variant of parser::child.
			// Consumes the entire XML element including the end tag.
			// The returned slice covers the content of the XML element excluding the enclosing tags.
			slice_type inner_xml() & MAYTHROW {
				return AsXmlInternal<false>();
			}
			
			[[noreturn]] void attribute_does_not_parse() & MAYTHROW {
				this->template error<tc_mem_fn(.attribute_does_not_parse)>();
			}

			[[noreturn]] void characters_do_not_parse() & MAYTHROW {
				this->template error<tc_mem_fn(.attribute_does_not_parse)>();
			}

			TC_STATIC_VIRTUAL_WITH_DEFAULT_IMPL_MOD(static, element_namespace_if_no_namespace_is_specified)() noexcept { return nullptr; }

		protected:
			slice_type m_strMain;
			EXmlEntity m_exmlentity=exmlentitySTART;
		public: // TODO: work-around to allow embedding of style.xml into custom.xml
			bool m_bConsumed;

		protected:
			tc::vector<std::pair<tc::string< char_type >, Namespace>> m_stkpairstrns; // must not store sub_range in case input string is discarded

		public:
			// For <mso:control id="..."> return the range 'mso:control'
			auto qualified_element_name() const& noexcept {
				_ASSERTANYOF(m_exmlentity, (exmlentityEMPTYELEMENT)(exmlentityEMPTYELEMENTCLOSING)(exmlentityOPENINGTAG)(exmlentityCLOSINGTAG));
				return m_strMain;
			}

			tc::string<char_type> prefix_for_namespace(Namespace ons) const& noexcept {
				if(ons) {
					if(auto const opairstrns = tc::find_last_if<tc::return_element_or_null>(
						this->m_stkpairstrns,
						[&](auto const& pairstrns) noexcept {
							return ons==pairstrns.second;
						}
					)) {
						return opairstrns->first;
					} else {
						_ASSERTFALSE; // FIXME: Throw?
						return tc::empty_range();
					}
				} else {
					if(auto const opairstrns = tc::find_last_if<tc::return_element_or_null>(
						this->m_stkpairstrns,
						[&](auto const& pairstrns) noexcept {
							return tc::empty(pairstrns.first)
								&& pairstrns.second
								&& c_nsStackSeparator<char_type> != pairstrns.second;
						}
					)) {
						// Default namespace has been redefined
						_ASSERTFALSE; // FIXME: Throw? 
						return tc::empty_range();
					} else {
						return tc::empty_range();
					}
				}
			}

		private:
			iterator m_itchEntityBegin;
			struct SAttribute final { 
				std::pair<slice_type, slice_type> m_pairstr;
				bool m_bConsumed;
			};
			tc::vector<SAttribute> m_vecattr;
			Namespace m_nsXSI;

		public:
			auto raw_attributes() const& noexcept {
				return tc::transform(m_vecattr, tc_member(.m_pairstr));
			}

		private:
			// Namespace prefixes must be declared
			// https://www.w3.org/TR/2006/REC-xml-names11-20060816/#nsc-NSDeclared
			// so returned nullptr does not mean "no value" but XML error
			// An empty prefix when parsing tag ":b" always returns the error value.
			Namespace internal_namespace_for_prefix(auto const& strNsPrefix) const& noexcept {
				if(!tc::empty(strNsPrefix)) {
					if(auto const opairstrns = tc::find_last_if<tc::return_element_or_null>(
						m_stkpairstrns,
						[&](auto const& pairstrns) noexcept {
							return c_nsStackSeparator<char_type> != pairstrns.second && tc::equal(pairstrns.first, strNsPrefix);
						}
					)) {
						return opairstrns->second;
					}
				}
				return nullptr;
			}

			Namespace namespace_for_prefix(slice_type strNsPrefix) & MAYTHROW {
				if(auto ons=internal_namespace_for_prefix(strNsPrefix)) {
					return ons;
				} else {
					// Namespace prefixes must be declared
					// https://www.w3.org/TR/2006/REC-xml-names11-20060816/#nsc-NSDeclared
					this->template error_at<tc_mem_fn(.invalid_namespace_prefix)>(tc::begin(strNsPrefix)); // MAYTHROW
				}
			}

			Namespace /* may be nullptr */ default_namespace() const& noexcept {
				if(auto const opairstrns = tc::find_last_if<tc::return_element_or_null>(
					m_stkpairstrns,
					[&](auto const& pairstrns) noexcept {
						return c_nsStackSeparator<char_type> != pairstrns.second && tc::empty(pairstrns.first);
					}
				)) {
					return opairstrns->second;
				} else {
					return nullptr;
				}
			}

			[[nodiscard]] bool match_element(auto const& strQualifiedName, Namespace const ons, auto const& strName) & MAYTHROW {
				// An ill-formed XML may have multiple colons, but for efficiency, we consider any erroneous subsequent colons to be part of the local name.
				if (auto const itchColon = tc::find_first<tc::return_border_before_or_null>(strQualifiedName, ':'_tc)) {
					if (tc::equal(strName, tc::drop(strQualifiedName, tc::next(itchColon)))) {
						if (tc_auto_cref(onsPrefix, namespace_for_prefix(tc::take(strQualifiedName, itchColon)))) {
							return ons == onsPrefix;
						} else {
							// Namespace prefixes must be declared
							// https://www.w3.org/TR/2006/REC-xml-names11-20060816/#nsc-NSDeclared
							this->template error_at<tc_mem_fn(.invalid_namespace_prefix)>(tc::begin(strQualifiedName)); // MAYTHROW
						}
					}
					return false;
				} else {
					return tc::equal(strName, strQualifiedName) && ons == default_namespace();
				}
			}

			void SkipUntil(char_type const ch) & MAYTHROW {
				for(;;) {
					this->expect_not_end(); // MAYTHROW
					if(ch==*this->m_itchInput) break;
					++this->m_itchInput;
				}
			}

			void SkipOver(char_type const ch1, char_type const ch2) & MAYTHROW {
				this->expect_not_end(); // MAYTHROW
				for(;;) {
					auto const bHave1 = ch1 == *this->m_itchInput;
					++this->m_itchInput;
					this->expect_not_end(); // MAYTHROW
					if(ch2==*this->m_itchInput && bHave1) break;
				}
				++this->m_itchInput;
			}

			void SkipRestOfElementInternal(bool bDiscard=true) & MAYTHROW {
				int nOpenElements=1;
				for(;;) {
					switch(m_exmlentity) {
					case exmlentityOPENINGTAG:
					case exmlentityEMPTYELEMENT:
						++nOpenElements;
						break;
					case exmlentityCLOSINGTAG:
					case exmlentityEMPTYELEMENTCLOSING:
						--nOpenElements;
						if(0==nOpenElements) return;
						break;
					default: ;
					}
					Next(bDiscard); // MAYTHROW
				}
			}

			void Next(bool bDiscard=true) & MAYTHROW {
				auto const ClearAttributes = [&]() MAYTHROW {
					if constexpr(requires { this->m_errorhandler.attribute_unexpected(*this->m_strInput, tc::begin(m_strMain)); }) {
						tc::for_each(m_vecattr, [&](auto const& attr) MAYTHROW {
							if (!attr.m_bConsumed) { 
								if (match_element(attr.m_pairstr.first, m_nsXSI, tc_ascii("schemaLocation"))) {
									// TODO: well-formed value
								} else {
									this->m_errorhandler.attribute_unexpected(*this->m_strInput, tc::begin(attr.m_pairstr.first));
								}
							}
						});
					}
					tc::assign(m_vecattr);
				};

				switch(m_exmlentity) {
				case exmlentityOPENINGTAG:
					ClearAttributes();
					break;
				case exmlentityEMPTYELEMENT:
					ClearAttributes();
					m_exmlentity=exmlentityEMPTYELEMENTCLOSING;
					return;
				case exmlentityCLOSINGTAG:
				case exmlentityEMPTYELEMENTCLOSING:
					tc::take_inplace(
						m_stkpairstrns,
						tc::find_last_if<tc::return_border_before>(m_stkpairstrns, [&](auto const& pairstrns) noexcept {
							return c_nsStackSeparator<char_type> == pairstrns.second;
						})
					);
					break;
				default: ;
				}

			restart:
				this->expect_not_end(); // MAYTHROW

				if (bDiscard) {
					this->discard_until_position();
				}

				m_itchEntityBegin=this->m_itchInput;
				if(tc::char_ascii('<')==*this->m_itchInput) {
					++this->m_itchInput;
					this->expect_not_end(); // MAYTHROW
					switch(*this->m_itchInput) {
					case tc::make<char_type>('>'):
						this->template error<tc_mem_fn(.name_expected)>(); // MAYTHROW
					case tc::make<char_type>('?'): // processing instruction
						++this->m_itchInput;
						SkipOver(tc::char_ascii('?'), tc::char_ascii('>')); // MAYTHROW
						goto restart;
					case tc::make<char_type>('/'): // closing tag
					{
						++this->m_itchInput;
						auto const itchBegin=this->m_itchInput;
						SkipUntil(tc::char_ascii('>')); // MAYTHROW
						m_exmlentity=exmlentityCLOSINGTAG;
						m_strMain=tc::slice(this->input(), itchBegin, this->m_itchInput);
						++this->m_itchInput;
						return;
					}
					case tc::make<char_type>('!'):
						++this->m_itchInput;
						this->expect_not_end(); // MAYTHROW
						switch(*this->m_itchInput) {
						case tc::make<char_type>('-'): // comment
							++this->m_itchInput;
							SkipRestOfComment(); // MAYTHROW
							goto restart;
						case tc::make<char_type>('['): // CDATA
							++this->m_itchInput;
							this->expect_literal("CDATA["_tc);

							{
								auto const itchBegin=this->m_itchInput;
								int nClosing;
								decltype(this->m_itchInput) aitchEnd[2];
								goto start;

								for(;;) {
									do {
										++this->m_itchInput;
									start:
										this->expect_not_end(); // MAYTHROW
									} while(tc::char_ascii(']')!=*this->m_itchInput);

									nClosing=0;
									do {
										aitchEnd[nClosing&1]=this->m_itchInput;
										++this->m_itchInput;
										this->expect_not_end(); // MAYTHROW
										++nClosing;
									} while(tc::char_ascii(']')==*this->m_itchInput);

									if(2<=nClosing && tc::char_ascii('>')==*this->m_itchInput) break;
								}
								m_strMain=tc::slice(this->input(), itchBegin, aitchEnd[nClosing&1]);
							}
							++this->m_itchInput;
							m_exmlentity=exmlentityCDATA;
							return;
						default: // ENTITY, etc.
							this->template error_at<tc_mem_fn(.unsupported_declaration_found)>(m_itchEntityBegin); // MAYTHROW
						}
					default: // opening tag or empty element
						ParseStartOrEmptyElement(); // MAYTHROW
						return;
					}
				} else {
					++this->m_itchInput;
					SkipUntil(tc::char_ascii('<')); // MAYTHROW
					m_strMain=tc::slice(this->input(), m_itchEntityBegin, this->m_itchInput);
					m_exmlentity=exmlentityCHARACTERS;
				}
			}

			void SkipRestOfComment() & MAYTHROW {
				this->expect_literal("-"_tc);
				SkipOver(tc::char_ascii('-'), tc::char_ascii('-')); // MAYTHROW
				this->expect_literal(">"_tc);
			}

			void ParseStartOrEmptyElement() & MAYTHROW {
				_ASSERT(tc::empty(m_vecattr));
				tc::cont_emplace_back(m_stkpairstrns, tc::empty_range(), c_nsStackSeparator<char_type>);

				auto itchBegin=this->m_itchInput;
				++this->m_itchInput;
				for(;;) {
					this->expect_not_end(); // MAYTHROW
					switch(*this->m_itchInput) {
					default:
						++this->m_itchInput;
						break;
					case tc::make<char_type>('>'):
						m_strMain=tc::slice(this->input(), itchBegin, this->m_itchInput);
						++this->m_itchInput;
						m_exmlentity=exmlentityOPENINGTAG;
						return;
					case tc::make<char_type>('/'):
						m_strMain=tc::slice(this->input(), itchBegin, this->m_itchInput);
						++this->m_itchInput;
						this->expect_literal(">"_tc);
						m_exmlentity=exmlentityEMPTYELEMENT;
						return;
					case_whitespace:
						m_strMain=tc::slice(this->input(), itchBegin, this->m_itchInput);
						++this->m_itchInput;
						for(;;) {
							this->skip_whitespace();
							switch(*this->m_itchInput) {
							case tc::make<char_type>('>'):
								++this->m_itchInput;
								m_exmlentity=exmlentityOPENINGTAG;
								return;
							case tc::make<char_type>('/'):
								++this->m_itchInput;
								this->expect_literal(">"_tc);
								m_exmlentity=exmlentityEMPTYELEMENT;
								return;
							default: ;
							}

							auto strAttribute=[&]() MAYTHROW {
								auto itchBegin = this->m_itchInput;
								for(;;) {
									switch(*this->m_itchInput) {
									case tc::make<char_type>('='):
										{
											auto strAttribute=tc::slice(this->input(), itchBegin, this->m_itchInput);
											if (tc::empty(strAttribute)) {
												this->template error<tc_mem_fn(.attribute_name_expected)>(); // MAYTHROW
											}
											++this->m_itchInput;
											return strAttribute;
										}
									case_whitespace:
										{
											auto strAttribute=tc::slice(this->input(), itchBegin, this->m_itchInput);
											++this->m_itchInput;
											this->skip_whitespace();
											this->expect_literal("="_tc);
											return strAttribute;
										}
									default:
										++this->m_itchInput;
										this->expect_not_end(); // MAYTHROW
									}
								}
							}();
							this->skip_whitespace();

							switch(auto const ch=*this->m_itchInput) {
							default:
								this->template error<tc_mem_fn(.quotation_marks_expected)>(); // MAYTHROW
							case tc::make<char_type>('"'):
							case tc::make<char_type>('\''):
								++this->m_itchInput;
								itchBegin=this->m_itchInput;
								if constexpr (ErrorHandler::c_bStrictDecode) {
									for(;;) {
										this->expect_not_end(); // MAYTHROW
										if(tc::make<char_type>('<')==*this->m_itchInput) {
											this->template error_at<tc_mem_fn(.characters_do_not_parse)>(this->m_itchInput); // MAYTHROW
										} else if(ch==*this->m_itchInput) {
											break;
										}
										++this->m_itchInput;
									}
								} else {
									SkipUntil(ch); // MAYTHROW
								}

								auto strValue = tc::slice(this->input(), itchBegin, this->m_itchInput);
								if(auto ostrPrefix = [&]() MAYTHROW -> std::optional<slice_type> {
									if(auto ostr = tc::starts_with<tc::return_drop_or_none>(strAttribute, tc_ascii("xmlns"))) {
										if(tc::starts_with<tc::return_bool>(*ostr, tc_ascii(":"))) {
											tc::drop_first_inplace(*ostr);
											if(tc::empty(*ostr)) {
												this->template error_at<tc_mem_fn(.invalid_namespace_prefix)>(tc::begin(*ostr)); // MAYTHROW
											}
											return ostr;
										} else if(tc::empty(*ostr)) {
											return ostr;
										}
									}
									return std::nullopt;
								}()) {
									tc::cont_emplace_back(
										m_stkpairstrns,
										tc_move_always(*ostrPrefix),
										tc::empty(strValue) ? nullptr : this->register_namespace(decode<true>(strValue))
									);
								} else {
									tc::cont_emplace_back(m_vecattr, std::make_pair(strAttribute, strValue), false);
								}
								++this->m_itchInput;
							}
						}
					}
				}
			}

			void EnsureFresh() & MAYTHROW {
				if(m_bConsumed) {
					Next();
				}
			}

			void EnsureFreshSkipWhitespaceCharacters() & MAYTHROW {
				EnsureFresh(); // MAYTHROW
				for(;;) {
					switch(m_exmlentity) {
					default:
						return;
					case exmlentityCDATA:
						this->template error_at<tc_mem_fn(.unsupported_declaration_found)>(m_itchEntityBegin); // MAYTHROW
					case exmlentityCHARACTERS:
						if constexpr( requires { this->m_errorhandler.characters_unexpected(*this->m_strInput, tc::begin(m_strMain)); } ) {
							tc_auto_cref(itEnd, tc::end(m_strMain));
							for (auto it = tc::begin(m_strMain); itEnd != it; ++it) {
								switch(*it) {
								default:
									this->m_errorhandler.characters_unexpected(*this->m_strInput, it); // MAYTHROW
									break;
								case_whitespace:
									;
								}
							};
						}
						Next(); // MAYTHROW
					}
				}
			}

			template<bool c_bIncludeEnclosingElement>
			slice_type AsXmlInternal() & MAYTHROW {
				_ASSERTANYOF(m_exmlentity, (exmlentityEMPTYELEMENT)(exmlentityOPENINGTAG));
				_ASSERT(m_bConsumed);
				auto itchBegin = c_bIncludeEnclosingElement ? this->m_itchEntityBegin : this->m_itchInput;
				Next(/*bDiscard*/!c_bIncludeEnclosingElement); // MAYTHROW
				SkipRestOfElementInternal(false); // MAYTHROW
				return tc::slice(
					this->input(),
					tc_move(itchBegin),
					c_bIncludeEnclosingElement || exmlentityEMPTYELEMENTCLOSING == m_exmlentity ? this->m_itchInput : this->m_itchEntityBegin
				);
			}
		};
#pragma pop_macro("case_whitespace")
	}
	using no_adl::parser;

	template<typename String, typename ErrorHandler, typename... Args>
	[[nodiscard]] auto make_parser(String&& str, ErrorHandler&& errorhandler, Args&&... args) MAYTHROW {
		return no_adl::parser<String, tc::decay_t<ErrorHandler>>(tc_move_if_owned(str), tc_move_if_owned(errorhandler), tc_move_if_owned(args)...); // MAYTHROW
	}
	
	void for_each_descendant( auto& parser, auto funcOpen, auto funcClose) MAYTHROW {
		int nOpenElements = 1;
		for(;;) {
			if(parser.child()) { // MAYTHROW
				++nOpenElements;
				funcOpen();
			} else {
				--nOpenElements;
				if(0==nOpenElements) break;

				parser.expect_element_end(); // MAYTHROW
				funcClose();
			}
		}
	}

	namespace no_adl {
		struct BooleanParser {
			[[nodiscard]] std::optional<bool> operator()(auto const& str) const& noexcept {
				if (tc::equal(str, tc_ascii("0")) || tc::equal(str, tc_ascii("false"))) {
					return false;
				} else if (tc::equal(str, tc_ascii("1")) || tc::equal(str, tc_ascii("true"))) {
					return true;
				} else {
					return std::nullopt;
				}
			}
		};

		template<typename T>
		struct IntegerParser final {
			[[nodiscard]] std::optional<T> operator()(auto const& str) const& noexcept requires tc::actual_signed_integer<T> {
				return tc::x3parser(x3::int_parser<T>())(str);
			}
		};

		template<typename T>
		struct NonNegativeIntegerParser final {
			[[nodiscard]] std::optional<T> operator()(auto const& str) const& noexcept requires tc::actual_integer<T> {
				return tc::x3parser(x3::uint_parser<T>())(str);
			}
		};

		template<typename T>
		struct RealParser final {
			[[nodiscard]] std::optional<T> operator()(auto const& str) const& noexcept requires std::floating_point<T> {
				return tc::x3parser(x3::real_parser<T>())(str);
			}
		};

		template<typename T>
		struct HexParser final {
			[[nodiscard]] std::optional<T> operator()(auto const& str) const& noexcept requires tc::actual_unsigned_integer<T> {
				return tc::x3parser(x3::uint_parser<T,16,sizeof(T)*2,sizeof(T)*2>())(str);
			}
		};
	}
	inline constexpr no_adl::BooleanParser boolean;
	template<typename T=tc::deduce_tag>
	constexpr no_adl::IntegerParser<T> integer;
	template<typename T=tc::deduce_tag>
	constexpr no_adl::NonNegativeIntegerParser<T> nonNegativeInteger;
	template<typename T=tc::deduce_tag>
	constexpr no_adl::RealParser<T> real;
	template<typename T=tc::deduce_tag>
	constexpr no_adl::HexParser<T> hexBinary;

}
