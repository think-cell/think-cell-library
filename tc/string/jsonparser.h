// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "jsonparser_fwd.h"
#include "../interval.h"
#include "char.h"
#include "named.h"
#include "spirit_algorithm.h"
#include "parserbase.h"

#include <boost/predef/architecture.h>
#if BOOST_ARCH_X86
#define TC_JSON_SIMD 1
#include <emmintrin.h>
#elif BOOST_ARCH_ARM
#define TC_JSON_SIMD 1
#ifdef TC_WIN
#include <arm64_neon.h> // https://developercommunity.visualstudio.com/t/ARM64EC-should-be-considered-in-arm_neon/1477300
#else
#include <arm_neon.h>
#endif
#else
#define TC_JSON_SIMD 0
#endif

namespace tc::json {
	namespace no_adl {
		template<typename Func>
		struct simple_error_handler : tc::simple_error_handler_base<simple_error_handler<Func>> {
			explicit constexpr simple_error_handler(Func func) noexcept
				: m_func(tc_move(func))
			{}

			void operator()(auto const& strJson) const& MAYTHROW {
				m_func(strJson);
			}

			void null_expected(auto const& strJson, auto const& itch) const& MAYTHROW {
				m_func(strJson);
			}
			void boolean_expected(auto const& strJson, auto const& itch) const& MAYTHROW {
				m_func(strJson);
			}
			void number_expected(auto const& strJson, auto const& itch) const& MAYTHROW {
				m_func(strJson);
			}
			void object_expected(auto const& strJson, auto const& itch) const& MAYTHROW {
				m_func(strJson);
			}
			void key_expected(auto const& strJson, auto const& itch) const& MAYTHROW {
				m_func(strJson);
			}
			void array_expected(auto const& strJson, auto const& itch) const& MAYTHROW {
				m_func(strJson);
			}
			void element_expected(auto const& strJson, auto const& itch) const& MAYTHROW {
				m_func(strJson);
			}
			void value_expected(auto const& strJson, auto const& itch) const& MAYTHROW {
				m_func(strJson);
			}
			void unescaped_control_character(auto const& strJson, auto const& itch) const& MAYTHROW {
				m_func(strJson);
			}
			void invalid_escape(auto const& strJson, auto const& itch) const& MAYTHROW {
				m_func(strJson);
			}
			void nesting_too_deep(auto const& strJson, auto const& itch) const& MAYTHROW {
				m_func(strJson);
			}
			void must_contain_one_of_keys(auto const& strJson, auto const& itch, auto const& astrNames) const& MAYTHROW {
				m_func(strJson);
			}
			void may_contain_only_one_of_keys(auto const& strJson, auto const& itch, auto const& astrNames) const& MAYTHROW {
				m_func(strJson);
			}

		private:
			TC_NO_UNIQUE_ADDRESS Func m_func;
		};

		struct json_decode_adaptor_trait final {
			template<typename Char>
			static constexpr auto Escaped(Char const ch) noexcept {
				return tc::make<Char>('\\')==ch;
			}

			template<typename T>
			static consteval bool NeedSubindex() noexcept {
				return std::same_as<T, char>;
			}

			template<bool bIncrement>
			static constexpr tc::char16 ParseUTF16CodeUnit(auto& rng, auto& idx) noexcept(
				tc::nothrow_traversable<decltype(rng)> &&
				tc::nothrow_dereferenceable<tc::iterator_t<decltype(rng)>&>
			) {
				_ASSERT(!tc::at_end_index(rng, idx));
				int n;
				auto it = tc::make_iterator(rng, idx);
				VERIFY(tc::parse_iterator(it, tc::end(rng), x3::uint_parser<int, 16, 4, 4>(), n ));
				if constexpr(bIncrement) {
					idx = tc::iterator_to_index<decltype(rng)>(it);
				}
				return static_cast<tc::char16>(n);
			}

			template<bool bIncrement, typename Rng>
			static constexpr auto ProcessEscaped(tc::unused, Rng& rng, auto& idx, auto sink, auto& errorhandler) noexcept(
				noexcept(tc::increment_index(rng, idx)) &&
				noexcept(tc::dereference_index(rng, idx)) &&
				noexcept(tc::at_end_index(rng, idx)) &&
				noexcept(sink(std::declval<tc::range_value_t<Rng&> const&>())) &&
				noexcept(sink(std::declval<std::conditional_t<std::same_as<tc::range_value_t<Rng&>, tc::char16>, tc::char16, char32_t> const&>())) &&
				noexcept(errorhandler.OnError())
			) {
				 // read_string should have ensured well-formed escaping, so we can _ASSERT for it.
				using Char=tc::range_value_t<Rng&>;
				tc::increment_index(rng, idx);
				_ASSERT(!tc::at_end_index(rng, idx));
				auto const ch=tc::dereference_index(rng, idx);
				switch_no_default(ch) {
				case tc::make<Char>('"'):
				case tc::make<Char>('\\'):
				case tc::make<Char>('/'):
					if constexpr(bIncrement) tc::increment_index(rng, idx);
					return sink(ch);
				case tc::make<Char>('b'):
					if constexpr(bIncrement) tc::increment_index(rng, idx);
					return sink(tc::make<Char>('\b'));
				case tc::make<Char>('f'):
					if constexpr(bIncrement) tc::increment_index(rng, idx);
					return sink(tc::make<Char>('\f'));
				case tc::make<Char>('n'):
					if constexpr(bIncrement) tc::increment_index(rng, idx);
					return sink(tc::make<Char>('\n'));
				case tc::make<Char>('r'):
					if constexpr(bIncrement) tc::increment_index(rng, idx);
					return sink(tc::make<Char>('\r'));
				case tc::make<Char>('t'):
					if constexpr(bIncrement) tc::increment_index(rng, idx);
					return sink(tc::make<Char>('\t'));
				case tc::make<Char>('u'):
					tc::increment_index(rng, idx);
					{
						if constexpr(std::same_as<Char, tc::char16>) {
							return sink(ParseUTF16CodeUnit<bIncrement>(rng, idx));
						} else {
							tc::char16 const ch0 = ParseUTF16CodeUnit<true>(rng, idx);
							if(tc::is_leading_codeunit(ch0)) {
								if(!tc::at_end_index(rng, idx) && tc::char_ascii('\\') == tc::dereference_index(rng, idx)) {
									std::conditional_t<bIncrement, tc::decay_t<decltype(idx)>, decltype(idx)> idxPeek = idx;
									tc::increment_index(rng, idxPeek);
									_ASSERT(!tc::at_end_index(rng, idxPeek));
									if('u'_tc == tc::dereference_index(rng, idxPeek)) {
										tc::increment_index(rng, idxPeek);
										tc::char16 const ch1 = ParseUTF16CodeUnit<bIncrement>(rng, idxPeek);
										if(tc::is_trailing_codeunit(ch1)) {
											if constexpr(bIncrement) idx = tc_move(idxPeek); // only consume subsequent UTF-16 escape sequence, if a valid UTF-16 code unit sequence is formed.
											return sink(tc::surrogate_pair_value(ch0, ch1));
										}
									}
								}
							} else if(!tc::is_trailing_codeunit(ch0)) {
								return sink(tc::make<char32_t>(ch0));
							}
							errorhandler.OnError(); // MAYTHROW
							return sink(U'\uFFFD'); // REPLACEMENT CHARACTER
						}
					}
				}
			}
		};
	}

	template<typename Rng>
	constexpr auto decode(Rng&& rng)
		return_ctor_noexcept( tc::decode_adaptor<Rng BOOST_PP_COMMA() no_adl::json_decode_adaptor_trait>, (aggregate_tag, tc_move_if_owned(rng)) )

	using no_adl::simple_error_handler;

	// The inline here is necessary to ensure that the type of the lambda is the same in all compilation units.
	template <typename T>
	inline auto constexpr throw_ = tc::json::simple_error_handler([](tc::unused) THROW(T) {
		throw T();
	});
	template <typename T>
	inline auto constexpr assert_and_throw = tc::json::simple_error_handler([](tc::unused) THROW(T) {
		_ASSERTNOTIFYFALSE; throw T();
	});
	inline auto constexpr assert_no_error = tc::json::simple_error_handler([](tc::unused) noexcept {
		_ASSERTNORETURNFALSE;
	});

	namespace group_parse_detail {
		template <typename Fn, typename Parser>
		decltype(auto) invoke_with_parser(Fn const& fn, Parser& parser) MAYTHROW {
			if constexpr (tc::invocable<Fn const&, Parser&>) {
				TC_RETURNS_VOID(tc_invoke(fn, parser));
			} else {
				return fn();
			}
		}
	}

	namespace no_adl {
		template<bool c_bRequired, typename... Keys>
		struct group final {
			using ResultT = tc::common_type_t<boost::mp11::mp_eval_or<void, tc::invoke_result_t, decltype(std::declval<Keys>().m_t)>...>;
			using OptionalResultT = std::conditional_t<std::is_void<ResultT>::value, bool, std::optional<ResultT>>;

			static constexpr tc::span<tc::char_ascii const> c_astrKeys[]= { Keys::c_strName... };
			static auto constexpr c_bHasResult = !std::is_void<ResultT>::value;

		private:
			TC_NO_UNIQUE_ADDRESS tc::tuple<Keys...> m_tplkey;

			OptionalResultT m_oresult = {}; // value initialize: bool to false, optional to nullopt

			template<typename Parser, typename StrParsedName>
			struct fn_parse_pred final { // MSVC workaround: not a lambda for shorter symbol names
				OptionalResultT& m_oresult;
				Parser& m_parser;
				StrParsedName const& m_strParsedName;
				bool operator()(auto const& key) const& MAYTHROW {
					if (!tc::equal(m_strParsedName, key.c_strName)) return false;

					if (m_oresult) {
						m_parser.template may_contain_only_one_of_keys<c_astrKeys>(); // MAYTHROW
					} else if constexpr (c_bHasResult) {
						tc::optional_emplace(m_oresult, group_parse_detail::invoke_with_parser(key.m_t, m_parser)); // MAYTHROW
					} else {
						group_parse_detail::invoke_with_parser(key.m_t, m_parser); // MAYTHROW
						m_oresult = true;
					}
					return true;
				}
			};

		public:
			explicit(1==sizeof...(Keys)) group(Keys... keys) noexcept : m_tplkey{keys...} {}

			bool parse(auto& parser, auto const& strParsedName) & MAYTHROW {
				return tc::any_of(m_tplkey, fn_parse_pred<decltype(parser), decltype(strParsedName)>{m_oresult, parser, strParsedName});
			}

			void finalize(auto& parser) const& MAYTHROW {
				if constexpr (c_bRequired) {
					if (!m_oresult) {
						parser.template must_contain_one_of_keys<c_astrKeys>(); // MAYTHROW
					}
				}
			}

			auto result() && noexcept(std::is_nothrow_move_constructible<ResultT>::value) {
				if constexpr (c_bRequired) {
					if constexpr (!std::is_void<ResultT>::value) {
						return *tc_move(m_oresult); // result is ResultT
					} else {
						return; // result is void
					}
				} else {
					return tc_move(m_oresult); // result is std::optional<ResultT> / bool
				}
			}
		};
	}
	template<typename... Keys>
	constexpr auto required(Keys... keys) noexcept {
		return no_adl::group<true,Keys...>(tc_move(keys)...);
	}
	template<typename... Keys>
	constexpr auto optional(Keys... keys) noexcept {
		return no_adl::group<false,Keys...>(tc_move(keys)...);
	}

	namespace no_adl {

		struct skip_exception {};

		template<typename String, typename ErrorHandler>
		struct [[nodiscard]] parser : parser_base<String, ErrorHandler> {
			using base_ = parser_base<String, ErrorHandler>;
			using typename base_::char_type;
			using slice_type = tc::slice_t<decltype(std::declval<base_&>().input())>;

			explicit parser(String&& strInput, ErrorHandler errorhandler) MAYTHROW
				: base_(tc_move_if_owned(strInput), tc_move(errorhandler))
			{
				this->skip_whitespace(); // guarantees !end()
			}

			//-------------------------------------------------------------------------------------------------------------------------
			// Primitive values
			bool null() & MAYTHROW {
				switch (this->unchecked_peek()) {
				case 'n':
					this->unchecked_increment();
					this->expect_literal("ull"_tc);
					this->skip_whitespace_maybe_end();
					return true;

				default:
					return false;
				}
			}
			void expect_null() & MAYTHROW {
				if (!null()) {
					this->template error<tc_mem_fn(.null_expected)>(); // MAYTHROW
				}
			}

			std::optional<bool> boolean() & MAYTHROW {
				switch (this->unchecked_peek()) {
				case 't':
					this->unchecked_increment();
					this->expect_literal("rue"_tc);
					this->skip_whitespace_maybe_end();
					return true;

				case 'f':
					this->unchecked_increment();
					this->expect_literal("alse"_tc);
					this->skip_whitespace_maybe_end();
					return false;

				default:
					return std::nullopt;
				}
			}
			bool expect_boolean() & MAYTHROW {
				if (auto ob = boolean()) {
					return *ob;
				} else {
					this->template error<tc_mem_fn(.boolean_expected)>(); // MAYTHROW
				}
			}

			template<typename T>
			std::optional<T> number() & MAYTHROW {
				if ( auto const ch = this->unchecked_peek(); '-'_tc != ch && !tc::interval('0'_tc, '9'_tc).contains_inclusive(ch) ) {
					return std::nullopt;
				}

				// TODO: the x3 parsers don't follow the exact same grammar as JSON numbers
				std::optional<T> ot(std::in_place);
				if constexpr( std::floating_point<T> ) {
					auto it = this->position();
					if (!tc::parse_iterator(it, this->end_position(), x3::real_parser<T>(), *ot)) {
						ot=std::nullopt;
					}
					this->set_position(it);
					this->skip_whitespace_maybe_end();
				} else {
					static_assert( tc::actual_integer<T> );
					auto it = this->position();
					if (!tc::parse_iterator(it, this->end_position(), x3::int_parser<T>(), *ot)) {
						ot=std::nullopt;
					}
					this->set_position(it);
					this->skip_whitespace_maybe_end();
				}
				return ot;
			}
			template<typename T>
			T expect_number() & MAYTHROW {
				if (auto ot = number<T>()) {
					return *tc_move(ot);
				} else {
					this->template error<tc_mem_fn(.number_expected)>(); // MAYTHROW
				}
			}
			template<typename T>
			void assign_expect_number(T& t) & MAYTHROW {
				t = expect_number<T>();
			}

			auto number() & MAYTHROW {
				using Result = std::optional<decltype(tc::slice(this->input(), this->position(), this->position()))>;

				static auto constexpr digits = "0123456789"_tc;
				auto const skip_one_or_more_digits = [&]() MAYTHROW {
					if (!this->one_of(digits)) {
						this->template error<tc_mem_fn(.number_expected)>(); // MAYTHROW
					}
					while (this->one_of(digits)) {}
				};

				auto const itchBegin = this->position();
				auto bCommitted = false;

				// Sign and integer.
				integer: switch(this->unchecked_peek()) {
				case '0':
					this->unchecked_increment();
					break;

				case '1': case '2': case '3': case '4': case '5': case '6': case '7': case '8': case '9':
					this->unchecked_increment();
					for (;;) {
						if (this->end()) goto end;
						switch (auto const ch = this->unchecked_peek()) {
						case '0': case '1': case '2': case '3': case '4': case '5': case '6': case '7': case '8': case '9':
							this->unchecked_increment();
							break;
						case '.':
							this->unchecked_increment();
							goto fraction;
						case 'e': case 'E':
							this->unchecked_increment();
							goto exponent;
						default:
							goto end;
						}
					}
					_ASSERTFALSE;

				case '-':
					if (tc::change(bCommitted, true)) {
						this->unchecked_increment();
						this->expect_not_end();
						goto integer;
					}
					// fallthrough
				default:
					if (bCommitted) {
						this->template error<tc_mem_fn(.number_expected)>(); // MAYTHROW
					} else {
						return Result();
					}
				}

				// Fraction and exponent.
				if (!this->end()) {
					switch (this->unchecked_peek()) {
					case '.':
						this->unchecked_increment();
					fraction:
						skip_one_or_more_digits();
						if (this->one_of("eE"_tc)) {
							goto exponent;
						}
						break;

					case 'e': case 'E':
						this->unchecked_increment();
					exponent:
						tc::discard(this->one_of("+-"_tc));
						skip_one_or_more_digits();
						break;
					}
				}

			end:
				auto const itchEnd = this->position();
				this->skip_whitespace_maybe_end();
				return Result(tc::slice(this->input(), itchBegin, itchEnd));
			}
			auto expect_number() & MAYTHROW {
				if (auto on = number()) {
					return *on;
				} else {
					this->template error<tc_mem_fn(.number_expected)>(); // MAYTHROW
				}
			}

			auto string() & MAYTHROW {
				using Result = std::optional<decltype(read_string())>;

				switch (this->unchecked_peek()) {
				case '"': {
					this->unchecked_increment();
					auto result = read_string(); // MAYTHROW
					this->skip_whitespace_maybe_end();
					return Result(result);
				}

				default:
					return Result();
				}
			}
			auto expect_string() & MAYTHROW {
				this->expect_literal("\""_tc);
				auto str = read_string();
				this->skip_whitespace_maybe_end();
				return str;
			}
			auto expect_string_or_null() & MAYTHROW {
				if (null()) {
					return decode(tc::slice(this->input(), this->position(), this->position()));
				} else {
					return expect_string();
				}
			}
			auto expect_non_empty_string() & MAYTHROW {
				auto str = expect_string(); // MAYTHROW
				if (tc::empty(str)) this->semantic_error(); // MAYTHROW
				return str;
			}
			auto expect_enum(auto const& astrNames) & MAYTHROW {
				static_assert(tc::dense_map_like<decltype(astrNames)>);

				tc_auto_cref(strParsedName, expect_string()); // MAYTHROW
				if (auto const oenum = tc::find_unique_if<tc::return_element_key_or_none>(
					astrNames,
					[&](auto const& strName) noexcept {
						return tc::equal(strParsedName, strName);
					}
				)) {
					return oenum.value();
				} else {
					this->semantic_error(); // MAYTHROW
				}
			}

			//-------------------------------------------------------------------------------------------------------------------------
			// Array
			bool array_begin() & MAYTHROW {
				switch (this->unchecked_peek()) {
				case '[':
					this->unchecked_increment();
					VERIFYPRED(this->m_bAtArrayOrObjectStart, !_) = true;
					this->skip_whitespace(); // MAYTHROW
					return true;

				default:
					return false;
				}
			}
			void expect_array_begin() & MAYTHROW {
				if (!array_begin()) {
					this->template error<tc_mem_fn(.array_expected)>(); // MAYTHROW
				}
			}

			bool element() & MAYTHROW {
				if (m_bDiscard) this->discard_until_position();
				// After some value (null/boolean/number/string/array/object) ends, we allow EOI by calling skip_whitespace_maybe_end()
				// because it may be the root value. If it is not, another element() or key() must follow, so there, we must check for EOI.
				this->expect_not_end(); // MAYTHROW

				auto const ch = this->unchecked_peek();
				if (']' == ch) {
					this->unchecked_increment();
					this->m_bAtArrayOrObjectStart = false;
					this->skip_whitespace_maybe_end(); // MAYTHROW
					return false;
				} else {
					if (!tc::change(this->m_bAtArrayOrObjectStart, false)) {
						if (',' == ch) {
							this->unchecked_increment();
							this->skip_whitespace();
						} else {
							this->template error<tc_mem_fn(.char_expected)>(tc::char_ascii(',')); // MAYTHROW
						}
					}
					return true;
				}
			}
			void expect_element() & MAYTHROW {
				if(!element()) {
					this->template error<tc_mem_fn(.element_expected)>(); // MAYTHROW
				}
			}

			auto elements_as_range() & MAYTHROW {
				return tc::generator_range_output<tc::tuple<>>([this](auto sink) MAYTHROW {
					try {
						if constexpr (std::same_as<decltype(tc::yield(sink, tc::tie())), tc::constant<tc::break_>>) {
							if (element()) {
								tc::discard(tc::yield(sink, tc::tie()));
								while (element()) skip_value();
								return tc::break_;
							} else {
								return tc::continue_;
							}
						} else if constexpr (std::same_as<decltype(tc::yield(sink, tc::tie())), tc::constant<tc::continue_>>) {
							while (element()) {
								tc::discard(tc::yield(sink, tc::tie()));
							}
							return tc::constant<tc::continue_>{};
						} else {
							while (element()) {
								if (tc::break_ == tc::yield(sink, tc::tie())) {
									while (element()) skip_value();
									return tc::break_;
								}
							}
							return tc::continue_;
						}
					} catch (skip_exception const&) {
						while (element()) skip_value();
						throw;
					}
				});
			}
			auto expect_array_as_range() & MAYTHROW {
				expect_array_begin();
				return elements_as_range();
			}

			void expect_array_end() & MAYTHROW {
				this->expect_literal("]"_tc);
				this->skip_whitespace_maybe_end();
			}

			auto for_each_element(auto&& sink) & MAYTHROW {
				return tc::for_each(elements_as_range(), tc_move_if_owned(sink));
			}

			auto expect_array(auto&& sink) & MAYTHROW {
				expect_array_begin();
				return for_each_element(tc_move_if_owned(sink));
			}

			template<typename Func>
			auto expect_single_element_or_empty_array(Func func) & MAYTHROW {
				expect_array_begin();
				using T = decltype(func());
				using OptT = std::conditional_t<std::is_void<T>::value, bool, std::optional<T>>;
				OptT ot{}; // if bool, value-initialize to false, otherwise to std::nullopt
				if (element()) {
					try {
						if constexpr (std::is_void<T>::value) {
							func();
							ot = true;
						} else {
							tc::optional_emplace(ot, func());
						}
					} catch (skip_exception const&) {
						while (element()) skip_value();
						throw;
					}
					expect_array_end();
				}
				return ot;
			}
			template<typename Func>
			auto expect_single_element(Func func) & MAYTHROW {
				expect_array_begin();
				expect_element();
				try {
					if constexpr (std::is_void<decltype(func())>::value) {
						func(); // MAYTHROW
						expect_array_end();
					} else {
						auto t = func(); // MAYTHROW
						expect_array_end();
						return t;
					}
				} catch (skip_exception const&) {
					while(element()) skip_value();
					throw;
				}
			}

			//-------------------------------------------------------------------------------------------------------------------------
			// Object
			bool object_begin() & MAYTHROW {
				switch (this->unchecked_peek()) {
				case '{':
					this->unchecked_increment();
					VERIFYPRED(this->m_bAtArrayOrObjectStart, !_) = true;
					this->skip_whitespace(); // MAYTHROW
					return true;

				default:
					return false;
				}
			}
			void expect_object_begin() & MAYTHROW {
				if (!object_begin()) {
					this->template error<tc_mem_fn(.object_expected)>(); // MAYTHROW
				}
			}

			auto key() & MAYTHROW {
				if (m_bDiscard) this->discard_until_position();
				// After some value (object/array/number/boolean/...) ends, we allow EOI by calling skip_whitespace_maybe_end()
				// because it may be the root value. If it is not, another element() or key() must follow, so there, we must check for EOI.
				this->expect_not_end();

				using Result = std::optional<decltype(read_string())>;
				auto const ch = this->unchecked_peek();
				if ('}' == ch) {
					this->unchecked_increment();
					this->m_bAtArrayOrObjectStart = false;
					this->skip_whitespace_maybe_end();
					return Result{};
				} else {
					if (!tc::change(this->m_bAtArrayOrObjectStart, false)) {
						if (',' == ch) {
							this->unchecked_increment();
							this->skip_whitespace();
						} else {
							this->template error<tc_mem_fn(.char_expected)>(tc::char_ascii(',')); // MAYTHROW
						}
					}

					if (!this->literal("\""_tc)) {
						this->template error<tc_mem_fn(.key_expected)>(); // MAYTHROW
					}
					auto strKey = read_string();

					this->skip_whitespace();
					this->expect_literal(":"_tc);
					this->skip_whitespace();

					return tc::make<Result>(tc_move(strKey));
				}
			}

			template <typename... Groups> requires( 0<sizeof...(Groups) )
			void members(Groups&&... group) & MAYTHROW {
				static_assert(((std::is_lvalue_reference<Groups>::value || !std::remove_reference_t<Groups>::c_bHasResult) && ...),
					"at least one member returns a value that we're discarding");

				while (tc_auto_cref(ostr, key())) {
					try {
						if (!(group.parse(*this, *ostr) || ...)) {
							skip_value();
						}
					} catch (skip_exception const&) {
						while(key()) skip_value();
						throw;
					}
				}
				(group.finalize(*this), ...);
			}
			template <typename... Groups> requires( 0<sizeof...(Groups) )
			void expect_object(Groups&&... group) & MAYTHROW {
				expect_object_begin();
				members(tc_move_if_owned(group)...);
			}

			template <typename Group> requires std::is_rvalue_reference<Group&&>::value
			[[nodiscard]] auto expect_single_member_object(Group&& group) & MAYTHROW {
				tc_scoped_assign(m_bDiscard, false); // value returned needs to survive
				expect_object(group);
				return tc_move(group).result();
			}

			template<auto const& c_astrNames>
			[[noreturn]] void must_contain_one_of_keys() & MAYTHROW {
				this->template error<[](auto& error, auto const& rng, auto const& it) MAYTHROW {
					error.must_contain_one_of_keys(rng, it, c_astrNames);
				}>(); // MAYTHROW
			}
			template<auto const& c_astrNames>
			[[noreturn]] void may_contain_only_one_of_keys() & MAYTHROW {
				this->template error<[](auto& error, auto const& rng, auto const& it) MAYTHROW {
					error.may_contain_only_one_of_keys(rng, it, c_astrNames);
				}>(); // MAYTHROW
			}

			//-------------------------------------------------------------------------------------------------------------------------
			// Any value.
			void skip_value() & MAYTHROW {
				std::bitset<256> bitsetIsArray; // (unnecessarily) zero-initialized.
				std::size_t nNestingLevel = 0;
				for(;;) {
					// Optimization: we do one switch here to dispatch to the appropriate member function, instead of individual branches in each member function.
					// After inlining of trivial functions like null or boolean, this is faster.
					switch (this->unchecked_peek()) {
					case 'n':
						VERIFY(null()); // MAYTHROW
						break;
					case 't':
					case 'f':
						VERIFY(boolean()); // MAYTHROW
						break;
					case '-':
					case '0': case '1': case '2': case '3': case '4': case '5': case '6': case '7': case '8': case '9':
						VERIFY(number()); // MAYTHROW
						break;
					case '"':
						VERIFY(string()); // MAYTHROW
						break;

					case '[':
						if (bitsetIsArray.size() <= nNestingLevel) {
							this->template error<tc_mem_fn(.nesting_too_deep)>(); // MAYTHROW
						}
						VERIFY(array_begin()); // MAYTHROW
						bitsetIsArray.set(nNestingLevel++);
						break;
					case '{':
						if (bitsetIsArray.size() <= nNestingLevel) {
							this->template error<tc_mem_fn(.nesting_too_deep)>(); // MAYTHROW
						}
						VERIFY(object_begin()); // MAYTHROW
						bitsetIsArray.reset(nNestingLevel++);
						break;

					default:
						this->template error<tc_mem_fn(.value_expected)>(); // MAYTHROW
						break;
					}
					for(;;) {
						if(0==nNestingLevel) return;
						if(bitsetIsArray.test(nNestingLevel - 1) ? element() : tc::make<bool>(key())) break;
						--nNestingLevel;
					}
				}
			}

			slice_type as_json() & MAYTHROW {
				auto const itchBegin = this->position();
				skip_value();
				return tc::slice(this->input(), itchBegin, this->position());
			}

			using base_::expect_end;

		private:
			// Precondition: We have just consumed the opening '"'.
			auto read_string() & MAYTHROW {
				auto itchBegin = this->position();

				#if TC_JSON_SIMD
				if constexpr (sizeof(char_type) == 1 && tc::has_contiguous_slice<decltype(itchBegin), decltype(this->end_position())>) {
					// Quickly fast forward to first occurrence of byte values 0-0x1F (control characters), 0x22 ("), 0x5C (\) or 0x80-0xFF (non-ascii).
					auto const rngchSlice = tc::contiguous_slice(itchBegin, this->end_position());
					auto it = tc::begin(rngchSlice);
					auto const end = tc::end(rngchSlice);
					for(;;) {
						if (16 <= end - it) {
						#if BOOST_ARCH_X86
							auto const m128Chunk = _mm_loadu_si128(reinterpret_cast<__m128i const*>(std::to_address(it)));
							auto const nSpecialCaseMask = static_cast<std::uint16_t>(_mm_movemask_epi8( // get 16 most significant bits as bitmask
								_mm_or_si128(
									_mm_or_si128(
										_mm_cmpeq_epi8(m128Chunk, _mm_set1_epi8('"')), // sets lane to 0xFF, if quote
										_mm_cmpeq_epi8(m128Chunk, _mm_set1_epi8('\\')) // sets lane to 0xFF, if backslash
									),
									_mm_cmplt_epi8(m128Chunk, _mm_set1_epi8(0x20)) // sets lane to 0xFF, if control character or non-ascii
								)
							));
						#else
							auto const s8x16Chunk = vld1q_s8(reinterpret_cast<std::int8_t const*>(std::to_address(it)));
							// https://community.arm.com/arm-community-blogs/b/infrastructure-solutions-blog/posts/porting-x86-vector-bitmask-optimizations-to-arm-neon
							auto const nSpecialCaseMask = vget_lane_u64(
								vreinterpret_u64_u8( // treat 8 bytes as 64 bit word
									vshrn_n_u16( // shift 16bit word right by 4, s.t., the low byte in each word contain a nibble of the original low byte and the original high byte, and return the 8 resulting low bytes
										vreinterpretq_u16_u8(vorrq_u8(
											vorrq_u8(
												vceqq_s8(s8x16Chunk, vdupq_n_s8('"')), // sets lane to 0xFF, if quote
												vceqq_s8(s8x16Chunk, vdupq_n_s8('\\')) // sets lane to 0xFF, if backslash
											),
											vcltq_s8(s8x16Chunk, vdupq_n_s8(0x20)) // sets lane to 0xFF, if control character or non-ascii
										)),
										4
									)
								),
								0
							);
						#endif
							if(0 != nSpecialCaseMask) {
								it += tc::index_of_least_significant_bit(nSpecialCaseMask) / (BOOST_ARCH_ARM ? 4 : 1);
								break;
							} else {
								it += 16;
							}
						} else /*not near EOI most of the time*/[[unlikely]] {
							break;
						}
					}
					this->set_position(tc::make<decltype(itchBegin)>(it));
				}
				#endif

				for (;;) {
					this->expect_not_end();
					switch (auto const ch = this->unchecked_peek()) {
					case '"': {
						auto itchEnd = this->position();
						this->unchecked_increment();

						return decode(tc::slice(this->input(), itchBegin, itchEnd));
					}

					case '\\':
						this->unchecked_increment();
						this->expect_not_end();
						switch (this->unchecked_peek()) {
						case '"':
						case '\\':
						case '/':
						case 'b':
						case 'f':
						case 'n':
						case 'r':
						case 't':
							this->unchecked_increment();
							break;

						case 'u':
							this->unchecked_increment();
							for (auto i = 0; i < 4; ++i) {
								if (!this->char_class(tc_fn(tc::is_ascii_xdigit))) {
									this->template error<tc_mem_fn(.invalid_escape)>(); // MAYTHROW
								}
							}
							break;

						default:
							this->template error<tc_mem_fn(.invalid_escape)>(); // MAYTHROW
						}
						break;

					default:
						if (tc::interval(0x00, 0x1F).contains_inclusive(ch)) {
							// The control characters (U+0000 through U+001F) must be escaped (RFC 8259). U+007F is fine.
							this->template error<tc_mem_fn(.unescaped_control_character)>(); // MAYTHROW
						} else {
							this->unchecked_increment();
							if constexpr (sizeof(char_type) == 1) {
								this->skip_utf8_code_point(ch);
							}
						}
						break;
					}
				}
			}

			bool m_bAtArrayOrObjectStart = false;
			bool m_bDiscard = true;
		};

		template<typename String, typename ErrorHandler>
		parser(String&&, ErrorHandler) -> parser<String, ErrorHandler>;
	}
	using no_adl::parser;
	using no_adl::skip_exception;

	inline auto constexpr c_abyteUTF8BOM = tc::make_array<unsigned char>(tc::aggregate_tag, 0xEF, 0xBB, 0xBF);

	// Json uses only UTF-8 encoding: https://tools.ietf.org/html/rfc8259#section-8.1
	// ' JSON text exchanged between systems that are not part of a closed ecosystem MUST be encoded using UTF-8 [RFC3629].'
	[[nodiscard]] decltype(auto) remove_bom(auto&& rngbyte) MAYTHROW {
		return tc::starts_with<tc::return_drop_or_all>(tc_move_if_owned(rngbyte), c_abyteUTF8BOM);
	}
}
