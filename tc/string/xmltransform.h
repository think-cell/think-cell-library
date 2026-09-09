// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt

#pragma once

#include "char.h"
#include "xmlparser.h"
#include "../range/conditional_range.h"

namespace tc::xml {
	[[nodiscard]] auto format_attributes(auto&& rngattr) noexcept {
		return tc::join_with_separator(
			tc_ascii(" "),
			tc::transform(
				tc_move_if_owned(rngattr),
				[&](auto const& strKey, auto const& strValue) noexcept {
					return tc::concat(strKey, tc_ascii("=\""), strValue, tc_ascii("\""));
				}
			) 
		);
	}

	[[nodiscard]] constexpr auto opening_element(auto&& strPrefix, auto&& strElement, auto&& strAttributes) noexcept {
		auto const bEmptyPrefix = tc::empty(strPrefix);
		return tc::concat(
			tc_ascii("<"),
			tc_move_if_owned(strPrefix),
			tc_conditional_range(!bEmptyPrefix, tc_ascii(":")),
			tc_move_if_owned(strElement),
			tc_move_if_owned(strAttributes),
			tc_ascii(">")
		);
	}

	[[nodiscard]] constexpr auto opening_element(auto&& strPrefix, auto&& strElement) noexcept {
		return opening_element(tc_move_if_owned(strPrefix), tc_move_if_owned(strElement), tc::empty_range());
	}

	[[nodiscard]] constexpr auto opening_element(auto&& strElement) noexcept {
		return opening_element(tc::empty_range(), tc_move_if_owned(strElement), tc::empty_range());
	}

	[[nodiscard]] constexpr auto closing_element(auto&& strPrefix, auto&& strElement) noexcept {
		auto const bEmptyPrefix = tc::empty(strPrefix);
		return tc::concat(
			tc_ascii("</"),
			tc_move_if_owned(strPrefix),
			tc_conditional_range(!bEmptyPrefix, tc_ascii(":")),
			tc_move_if_owned(strElement),
			tc_ascii(">")
		);
	}

	[[nodiscard]] constexpr auto closing_element(auto&& strElement) noexcept {
		return closing_element(tc::empty_range(), tc_move_if_owned(strElement));
	}

	[[nodiscard]] constexpr auto empty_element(auto&& strPrefix, auto&& strElement, auto&& strAttributes) noexcept {
		auto const bEmptyPrefix = tc::empty(strPrefix);
		return tc::concat(
			tc_ascii("<"),
			tc_move_if_owned(strPrefix),
			tc_conditional_range(!bEmptyPrefix, tc_ascii(":")),
			tc_move_if_owned(strElement),
			tc_move_if_owned(strAttributes),
			tc_ascii("/>")
		);
	}

	namespace no_adl {
		template<typename String, typename ErrorHandler, typename Output>
		struct [[nodiscard]] transform : protected parser<String, ErrorHandler>, private tc::inside_unwinding {
		private:
			using base_ = parser<String, ErrorHandler>;			
		public:
			using typename base_::char_type;
			using typename base_::iterator;
			
			using SetNamespace=typename base_::SetNamespace;
			using Namespace=typename base_::Namespace;

			static_assert(!requires(String& strInput, tc::iterator_t<String> it) { strInput.discard_until(it); });

			explicit transform(String&& strInput, ErrorHandler errorhandler, Output& output) MAYTHROW
				: base_(tc_move_if_owned(strInput), tc_move(errorhandler)), m_output(output)
				, m_itchOut(tc::begin(this->input()))
			{}
			
			~transform() {
				if(!inside_stack_unwinding()) {
					OutputEmptyElementCloseTag([&]() MAYTHROW {
						if(exmlentityEMPTYELEMENT==this->m_exmlentity || !this->m_bConsumed) { 
							base_::expect_element_end(); // MAYTHROW
						}
					});
					tc::append(
						m_output,
						tc::slice(this->input(), m_itchOut, this->end_position())
					); // MAYTHROW
				}
			}
			
			template<typename ...Attributes>
			void replace_element_attributes(Attributes&& ...attr) & MAYTHROW {
				_ASSERT(this->m_bConsumed);
				_ASSERTANYOF(this->m_exmlentity, (exmlentityEMPTYELEMENT)(exmlentityOPENINGTAG));
				OutputBeforeElement(); // MAYTHROW

				tc::append(
					m_output,
					tc_ascii("<"), this->qualified_element_name(),
					tc_ascii(" "),
					tc_move_if_owned(attr)...,
					tc_conditional_range(
						exmlentityOPENINGTAG==this->m_exmlentity,
						tc_ascii(">")
						// Most of the time, m_output contains only complete tags, and m_itchOut points to the end of a tag. In the EMPTYELEMENT
						// case here, however, we temporarily omit the end of the tag, in case we need to split the element.
					)
				); // MAYTHROW

				m_itchOut = exmlentityOPENINGTAG==this->m_exmlentity
					? this->m_itchInput
					// haven't written /> to output yet
					: this->m_itchInput - 2; // MAYTHROW
			}

			[[nodiscard]] Output& insert_before() & noexcept {
				if(exmlentityEMPTYELEMENTCLOSING==this->m_exmlentity) {
					SplitEmptyElement(); // MAYTHROW
				} else {
					m_itchOut = OutputBeforeElement(); // MAYTHROW
				}
				return m_output;
			}

		private:
			// just call tc::append(transform, ...) 
			[[nodiscard]] Output& insert_after() & MAYTHROW {
				_ASSERT(this->m_bConsumed);
				_ASSERTANYOF(this->m_exmlentity, (exmlentityEMPTYELEMENT)(exmlentityEMPTYELEMENTCLOSING)(exmlentityOPENINGTAG)(exmlentityCLOSINGTAG));
				if(exmlentityEMPTYELEMENT==this->m_exmlentity) {
					SplitEmptyElement(); // MAYTHROW
				} else {
					tc::append(m_output, tc::slice(this->input(), m_itchOut, this->m_itchInput)); // MAYTHROW
					m_itchOut = this->m_itchInput;
				}
				return m_output;
			}

		public:
			friend auto append_impl(transform& self, auto&& rng) noexcept {
				tc::append(
					self.m_bConsumed
						? self.insert_after()
						: self.insert_before(),
					tc_move_if_owned(rng)
				);
			}

			[[nodiscard]] auto insert_elements_before(auto&& strOpen, auto&& strClose) MAYTHROW {
				// If inserting before a closing tag: What do you need the RAII return value for?
				_ASSERTANYOF(this->m_exmlentity, (exmlentityEMPTYELEMENT)(exmlentityOPENINGTAG));
				tc::append(insert_before(), tc_move_if_owned(strOpen)); // MAYTHROW
				return tc::make_append_on_dtor(*this, tc_move_if_owned(strClose));
			}

			// insert_elements_after allows parsing and outputting further elements after
			// appending strOpen and before appending strClose
			[[nodiscard]] auto insert_elements_after(auto&& strOpen, auto&& strClose) MAYTHROW {
				tc::append(insert_after(), tc_move_if_owned(strOpen)); // MAYTHROW
				return tc::make_append_on_dtor(*this, tc_move_if_owned(strClose));
			}

		private:
			[[nodiscard]] auto closing_element_on_dtor(auto&& strPrefix, auto&& strTag) noexcept {
				return tc::make_append_on_dtor(
					*this,
					tc::xml::closing_element(tc_move_if_owned(strPrefix),tc_move_if_owned(strTag))
				);
			}

		public:
			template<typename Str>
			[[nodiscard]] auto match_or_insert_child(Namespace ons, Str&& strTag) & MAYTHROW
				-> std::optional<decltype(
				closing_element_on_dtor(std::declval<tc::string<char_type>&&>(), tc_move_if_owned(strTag))
			)> {
				auto strPrefix = prefix_for_namespace(ons);
				if(this->child(ons, strTag)) { // MAYTHROW
					return std::nullopt;
				} else {
					_ASSERT(!this->m_bConsumed);
					tc::append(
						insert_before(),
						tc::xml::opening_element(strPrefix, strTag)
					);
					return closing_element_on_dtor(tc_move(strPrefix), tc_move_if_owned(strTag));
				}
			}

			[[nodiscard]] auto match_or_insert_child(auto&& strTag) & MAYTHROW {
				return match_or_insert_child(/*namespace*/ nullptr, tc_move_if_owned(strTag));
			}

		protected:
			void drop_opening_tag() & MAYTHROW {
				_ASSERT(this->m_bConsumed);
				_ASSERTANYOF(this->m_exmlentity, (exmlentityEMPTYELEMENT)(exmlentityOPENINGTAG));
				OutputBeforeElement(); // MAYTHROW
				m_itchOut = this->m_itchInput;
			}

		public:
			[[nodiscard]] auto drop_element_parse_children() & MAYTHROW {
				drop_opening_tag();

				struct drop_closing_tag final : tc::noncopyable, private tc::inside_unwinding {
					explicit drop_closing_tag(transform& transform) noexcept : m_transform(transform) {}
					drop_closing_tag(drop_closing_tag&&)=default;
					~drop_closing_tag() MAYTHROW {
						if(!inside_stack_unwinding()) {
							m_transform.expect_element_end(); // MAYTHROW
							if(exmlentityCLOSINGTAG==m_transform.m_exmlentity) {
								m_transform.OutputBeforeElement(); // MAYTHROW
								m_transform.m_itchOut = m_transform.m_itchInput;
							} else {
								_ASSERTEQUAL(m_transform.m_exmlentity, exmlentityEMPTYELEMENTCLOSING);
								_ASSERTEQUAL(m_transform.m_itchOut, m_transform.m_itchInput);
							}
						}
					}
				private:
					transform& m_transform;
				};
				return drop_closing_tag(*this);
			}

			void drop_element() & MAYTHROW {
				_ASSERT(this->m_bConsumed);
				_ASSERTANYOF(this->m_exmlentity, (exmlentityEMPTYELEMENT)(exmlentityOPENINGTAG));
				OutputBeforeElement(); // MAYTHROW
				this->skip_rest_of_element(); // MAYTHROW
				m_itchOut = this->m_itchInput;
			}
			
			// Methods inherited unchanged from tc::xml::parser
			using base_::input;
			using base_::position;

			using base_::register_namespace;

			auto namespace_declarations() const& noexcept {
				return tc::find_last_if<tc::return_drop_after>(
					this->m_stkpairstrns,
					[&](auto const& pairstrns) noexcept {
						return c_nsStackSeparator<char_type> == pairstrns.second;
					}
				);
			}

			using base_::prefix_for_namespace;

			using base_::semantic_error;

			using base_::attribute;
			using base_::raw_attributes;
			using base_::expect_attribute;
			using base_::parse_attribute;
			using base_::expect_parse_attribute;

			using base_::idq_expanded_name;
			using base_::qualified_element_name;
			using base_::expanded_element_name;

			using base_::child_optionally_expected;
			using base_::child;
			using base_::expect_child;

			using base_::choice_optionally_expected;
			using base_::expect_choice;

			using base_::skip_child;
			using base_::skip_children;

			void drop_children(auto const ons, auto const& rngstrName) & MAYTHROW {
				tc::for_each(rngstrName, [&](auto const& strName) noexcept {
					if (child(ons, strName)) { // MAYTHROW
						drop_element(); // MAYTHROW
					}
				});
			}

			using base_::expect_end;

			// Output the injected close tag for an empty element when the empty element close tag is parsed
			void skip_rest_of_element() & MAYTHROW {
				if (!OutputEmptyElementCloseTag([&]() MAYTHROW { base_::skip_rest_of_element(); })) {
					base_::skip_rest_of_element(); // MAYTHROW
				}
			}
			// We deliberately do not offer bool element_end() because we want our code to be like the XML schema syntax.
			// Match whatever comes before the end, and if it does not match, expect_element_end().
			template< typename... Args >
			void expect_element_end(Args&&... args) & MAYTHROW {
				if (!OutputEmptyElementCloseTag([&]() MAYTHROW { base_::expect_element_end(tc_move_if_owned(args)...); })) {
					base_::expect_element_end(tc_move_if_owned(args)...); // MAYTHROW
				}
			}

		private:
			Output& m_output;
			static_assert(tc::appendable<tc::span<char_type const>, Output>);
			
			iterator m_itchOut;
			tc::string<char_type> m_strCloseTag;

			auto OutputBeforeElement(bool const bAllowElementPartiallyOutput = false) & MAYTHROW {
				if (auto const itchStartOfCurrentElem = [this]() MAYTHROW {
						switch_no_default(this->m_exmlentity) {
							case exmlentityCLOSINGTAG: // </
								return tc::begin(this->m_strMain) - 2; // MAYTHROW
							case exmlentityOPENINGTAG: // <
							case exmlentityEMPTYELEMENT:
							case exmlentityEMPTYELEMENTCLOSING:
								return tc::begin(this->m_strMain) - 1; // MAYTHROW
						}
					}();
					m_itchOut <= itchStartOfCurrentElem
				) {
					tc::append(m_output, tc::slice(this->input(), m_itchOut, itchStartOfCurrentElem)); // MAYTHROW
					return itchStartOfCurrentElem;
				} else {
					// This case is only possible when a partial empty element tag has been output as part of
					// replace_element_attributes, and we are now trying to split the empty element.
					_ASSERT(bAllowElementPartiallyOutput);
					_ASSERTANYOF(this->m_exmlentity, (exmlentityEMPTYELEMENT)(exmlentityEMPTYELEMENTCLOSING));
					return m_itchOut;
				}
			}

			void SplitEmptyElement() & MAYTHROW {
				_ASSERTANYOF(this->m_exmlentity, (exmlentityEMPTYELEMENT)(exmlentityEMPTYELEMENTCLOSING));
				if(tc::empty(m_strCloseTag)) {
					m_itchOut = OutputBeforeElement(/*bAllowElementPartiallyOutput*/true); // MAYTHROW
					auto const str = tc::slice(this->input(), m_itchOut, this->m_itchInput);
					tc::append(
						m_output,
						tc::ends_with<tc::return_take>(str, tc_ascii("/>")),
						tc_ascii(">")
					); // MAYTHROW
					
					tc::assign(m_strCloseTag, this->qualified_element_name());
				} else {
					_ASSERT(tc::equal(m_strCloseTag, this->qualified_element_name()));
				}
			}

			bool OutputEmptyElementCloseTag(tc::move_only_function<void()> fnParseOriginalElemEnd) & MAYTHROW {
				if(!tc::empty(m_strCloseTag)) {
					_ASSERTANYOF(this->m_exmlentity, (exmlentityEMPTYELEMENT)(exmlentityEMPTYELEMENTCLOSING));
					tc::append(m_output, tc_ascii("</"), m_strCloseTag, tc_ascii(">")); // MAYTHROW
					tc::assign(m_strCloseTag);
					
					// Skip the original end "/>" of the empty element tag
					_ASSERT(exmlentityEMPTYELEMENTCLOSING==this->m_exmlentity || this->m_bConsumed);
					fnParseOriginalElemEnd();
					_ASSERTEQUAL(this->m_exmlentity, exmlentityEMPTYELEMENTCLOSING);
					_ASSERT(this->m_bConsumed);
					m_itchOut = this->m_itchInput;

					return true;
				} else {
					return false;
				}
			}
		};
	}
	using no_adl::transform;
	
	template<typename String, typename ErrorHandler, typename Output, typename... Args> requires tc::appendable<tc::span<tc::range_value_t<String&>>, Output>
	[[nodiscard]] auto make_transform(String&& str, ErrorHandler&& errorhandler, Output& output, Args&&... args) MAYTHROW {
		return no_adl::transform<String, tc::decay_t<ErrorHandler>, Output>(tc_move_if_owned(str), tc_move_if_owned(errorhandler), output, tc_move_if_owned(args)...); // MAYTHROW
	}
}
