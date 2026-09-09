// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt


#include "xmlparser.h"
#include "../range/cartesian_product_adaptor.h"
#include "../range/conditional_range.h"
#include "../unittest.h"

struct [[nodiscard]] ExErrorHandled final {};

TC_UNIT_TEST_DEFINE(xmlparser_error_handling) {
	{
		struct SErrorHandler final : decltype(tc::xml::assert_no_error) {
			void child_expected(tc::span<char const> strInput, char const* itch, void const* ons, tc::span<char const> strName) const& THROW(ExErrorHandled) {
				_ASSERT(tc::equal(strInput, "<a></a>"));
				_ASSERT(tc::equal(tc::drop(strInput, itch), "</a>"));
				_ASSERT(!ons);
				_ASSERT(tc::equal(strName, "b"));
				throw ExErrorHandled();
			}
		};
		auto parser = tc::xml::make_parser("<a></a>", SErrorHandler());
		parser.expect_child("a");
		try {
			parser.expect_child("b");
			_ASSERTFALSE;
		} catch (ExErrorHandled const&) {
		}
	}
	{
		struct SErrorHandler final : decltype(tc::xml::assert_no_error) {
			void attribute_expected(tc::span<char const> strInput, char const* itch, void const* ons, tc::span<char const> strName) const& THROW(ExErrorHandled) {
				_ASSERT(tc::equal(tc::drop(strInput, itch), strInput));
				_ASSERT(!ons);
				_ASSERT(tc::equal(strName, "missing"));
				throw ExErrorHandled();
			}
		};
		auto parser = tc::xml::make_parser("<tag name=\"value\"></tag>", SErrorHandler());
		parser.expect_child("tag");
		try {
			tc::discard(parser.expect_attribute("missing"));
			_ASSERTFALSE;
		} catch (ExErrorHandled const&) {
		}
	}
	{
		struct SErrorHandler final : decltype(tc::xml::assert_no_error) {
			void characters_do_not_parse(tc::unused, tc::unused) const& THROW(ExErrorHandled) {
				throw ExErrorHandled();
			}
		};
		auto parser = tc::xml::make_parser("<a>one</a>", SErrorHandler());
		parser.expect_child("a");
		try {
			tc::discard(parser.expect_parse_characters(tc::xml::integer<int>));
			_ASSERTFALSE;
		} catch (ExErrorHandled const&) {
		}
	}
	{
		struct SErrorHandler final : decltype(tc::xml::assert_no_error) {
			void attribute_does_not_parse(tc::unused, tc::unused) const& THROW(ExErrorHandled) {
				throw ExErrorHandled();
			}
		};
		auto parser = tc::xml::make_parser("<a number=\"one\"></a>", SErrorHandler());
		parser.expect_child("a");
		try {
			tc::discard(parser.expect_parse_attribute(tc::xml::integer<int>, "number"));
			_ASSERTFALSE;
		} catch (ExErrorHandled const&) {
		}
	}
}

namespace {
	tc_define_str_literal(c_strMsoNamespace, "http://schemas.microsoft.com/office/2009/07/customui");
}

TC_UNIT_TEST_DEFINE(xml_escaping) {
	static tc_define_str_literal(asz, "<a\n>\n<b c='d\te'>&amp;</b></a>")
	auto parser=tc::xml::make_parser(asz, tc::xml::assert_no_error);
	parser.expect_child("a");
		parser.expect_child("b");
			_ASSERT(tc::equal(*VERIFY(parser.attribute("c")), "d e"));
			_ASSERT(tc::equal(parser.characters(), "&"));
}

TC_UNIT_TEST_DEFINE(xml_utf8_bom) {
	static tc_define_str_literal(asz, "\xEF\xBB\xBF<a\n>\n<b c='d\te'>&amp;</b></a>");
	auto parser=tc::xml::make_parser(asz, tc::xml::assert_no_error);
	parser.expect_child("a");
		parser.expect_child("b");
			_ASSERT(tc::equal(*VERIFY(parser.attribute("c")), "d e"));
			_ASSERT(tc::equal(parser.characters(), "&"));
}

TC_UNIT_TEST_DEFINE(xml_utf16_bom) {
	static tc_define_str_literal(asz, tc_utf16("\uFEFF<a\n>\n<b c='d\te'>&amp;</b></a>"));
	auto parser=tc::xml::make_parser(asz, tc::xml::assert_no_error);
	parser.expect_child(tc_utf16("a"));
		parser.expect_child(tc_utf16("b"));
			_ASSERT(tc::equal(*VERIFY(parser.attribute(tc_utf16("c"))), tc_utf16("d e")));
			_ASSERT(tc::equal(parser.characters(), tc_utf16("&")));
}


TC_UNIT_TEST_DEFINE(namespace_) {
	static tc_define_str_literal(asz, R"(
<mso:customUI xmlns:mso="http://schemas.microsoft.com/office/2009/07/customui">
	<mso:ribbon>
		<mso:qat/>
		<mso:tabs/>
	</mso:ribbon>
</mso:customUI>
)");
	auto parser=tc::xml::make_parser(asz, tc::xml::assert_no_error);
	auto const nsMSO = parser.register_namespace(c_strMsoNamespace);
	_ASSERT(parser.register_namespace("http://schemas.microsoft.com/office/2009/07/CustomUI") != nsMSO);
	parser.expect_child(nsMSO, "customUI");
		parser.expect_child(nsMSO, "ribbon");
			_ASSERT(!parser.child("qat"));
			parser.expect_child(nsMSO, "qat");
			parser.skip_rest_of_element();
			parser.expect_child(nsMSO, "tabs");
}

TC_UNIT_TEST_DEFINE(default_namespace) {
	static tc_define_str_literal(asz, R"(
<customUI xmlns="http://schemas.microsoft.com/office/2009/&#x30;&#x37;/customui">
	<ribbon>
		<qat/>
		<tabs/>
	</ribbon>
</customUI>
)");

	auto parser=tc::xml::make_parser(asz, tc::xml::assert_no_error);
	auto const nsMSO = parser.register_namespace(c_strMsoNamespace);
	parser.expect_child(nsMSO, "customUI");
		parser.expect_child(nsMSO, "ribbon");
			_ASSERT(!parser.child("qat")); // default namespace has a namespace value, so it must match
			parser.expect_child(nsMSO, "qat");
			parser.skip_rest_of_element();
			parser.expect_child(nsMSO, "tabs");
}

TC_UNIT_TEST_DEFINE(namespace_prefix_undeclared) {
	static tc_define_str_literal(asz, R"(
<customUI xmlns:mso="">
	<ribbon>
		<mso:qat/>
		<mso:tabs xmlns:mso="test"/>
		<mso:tabs/>
	</ribbon>
</customUI>
)");

	struct SErrorHandler final : tc::xml::no_adl::AssertNoError {
		[[noreturn]] void invalid_namespace_prefix(tc::unused, tc::unused) const& THROW(ExErrorHandled) {
			throw ExErrorHandled();
		}
	};

	auto parser=tc::xml::make_parser(asz, SErrorHandler());
	try {
		NOEXCEPT(parser.expect_child("customUI")); // default namespace has no value
		NOEXCEPT(parser.expect_child("ribbon"));
		parser.expect_child("qat"); // Prefixes must be declared and not have empty value: https://www.w3.org/TR/2006/REC-xml-names11-20060816/#nsc-NSDeclared
		_ASSERTFALSE;
	} catch(ExErrorHandled const&) {
	}
}

TC_UNIT_TEST_DEFINE(namespace_override) {
	static tc_define_str_literal(asz, R"(
<customUI xmlns:mso="">
	<ribbon>
		<qat/>
		<mso:tabs xmlns:mso="test"/>
		<mso:tabs/>
	</ribbon>
</customUI>
)");

	auto parser=tc::xml::make_parser(asz, tc::xml::assert_no_error);
	auto const nsTEST = parser.register_namespace("test");

	parser.expect_child("customUI"); // default namespace has no value
	parser.expect_child("ribbon");
	parser.expect_child("qat");
	parser.skip_rest_of_element();
	parser.expect_child(nsTEST, "tabs");
}

TC_UNIT_TEST_DEFINE(default_namespace_override) {
	static tc_define_str_literal(asz, R"(
<customUI xmlns="test">
	<ribbon>
		<qat/>
		<tabs xmlns=""/>
		<tabs/>
	</ribbon>
</customUI>
)");

	auto parser=tc::xml::make_parser(asz, tc::xml::assert_no_error);
	auto const nsTEST = parser.register_namespace("test");

	parser.expect_child(nsTEST, "customUI"); // default namespace has a value
	parser.expect_child(nsTEST, "ribbon");
	_ASSERT(!parser.child("qat"));
	parser.expect_child(nsTEST, "qat");
	parser.skip_rest_of_element();
	_ASSERT(!parser.child(nsTEST, "tabs"));
	parser.expect_child("tabs");
}


#ifdef TC_UNIT_TESTS // Avoids parse errors

TC_UNIT_TEST_DEFINE(xml_parser_namespace_handling) {
	struct STestParserBase : tc::xml::parser<tc::span<char const>, tc::xml::no_adl::AssertNoError> {
		STestParserBase() noexcept
			: parser(R"(
				<root xmlns:abc="https://example.com/abc">
					<abc:a xmlns:xyz="https://example.com/xyz" />
					<abc:a xmlns:xyz="https://example.com/xyz">
						<xyz:x><abc:a/></xyz:x>
						<xyz:x />
					</abc:a>
					<abc:a/>
				</root>
				<EOF/>
			)", tc::xml::assert_no_error)
			, m_nInitialNsStackSize(tc::size(m_stkpairstrns))
		{}

		~STestParserBase() {
			_ASSERTEQUAL(tc::size(m_stkpairstrns), m_nInitialNsStackSize);
			tc::discard(characters()); // To "pop" root element.
			_ASSERT(tc::empty(m_stkpairstrns));
		}

		int m_nInitialNsStackSize;
	};
	struct SExpectParser final : STestParserBase {
		SExpectParser() noexcept {
			tc_auto_cref(nsAbc, register_namespace("https://example.com/abc"));
			tc_auto_cref(nsXyz, register_namespace("https://example.com/xyz"));
			expect_child("root");
				expect_child(nsAbc, "a");
				expect_element_end();
				expect_child(nsAbc, "a");
					expect_child(nsXyz, "x");
						expect_child(nsAbc, "a");
						expect_element_end();
					expect_element_end();
					expect_child(nsXyz, "x");
					expect_element_end();
				expect_element_end();
				expect_child(nsAbc, "a");
				expect_element_end();
			expect_element_end();
		}
	} parser;
	struct SLoadHandlerLikeParser final : STestParserBase {
		SLoadHandlerLikeParser() noexcept {
			VERIFY(child());
				VERIFY(child());
					skip_rest_of_element();
				VERIFY(child());
					skip_rest_of_element();
				VERIFY(child());
					skip_rest_of_element();
				VERIFY(!child());
				skip_rest_of_element();
		}
	} loadhandlerparser;
}

#endif

TC_UNIT_TEST_DEFINE(xml_declaration) {
	static auto constexpr c_strInkscapeSquare = R"(
<!-- Created with Inkscape (http://www.inkscape.org/) -->

<svg
   width="128mm"
   height="128mm"
   viewBox="0 0 128 128"
   version="1.1"
   id="svg1"
   xmlns="http://www.w3.org/2000/svg"
   xmlns:svg="http://www.w3.org/2000/svg">
   <defs
      id="defs1" />
   <g
      id="layer1">
      <rect
         style="fill:#000000;stroke-width:0.264583"
         id="rect1"
         width="64"
         height="64"
         x="32"
         y="32" />
   </g>
</svg>)";
	auto const Parses = [&](auto const& strInput) noexcept {
		try {
			auto parser = tc::xml::make_parser(strInput, tc::xml::trace_and_throw<tc::xml::parse_error>); // THROW(tc::xml::parse_error)
			parser.expect_child(parser.register_namespace("http://www.w3.org/2000/svg"), "svg"); // THROW(tc::xml::parse_error)
			parser.skip_rest_of_element(); // THROW(tc::xml::parse_error)
			return true;
		} catch (tc::xml::parse_error const&) {
			return false;
		}
	};
	auto const AllVariationsWithEncodingParse = [&](auto const& strEncoding) noexcept {
		return tc::all_same_element<tc::return_value>(tc::transform(
			tc::cartesian_product(
				tc::make_array<tc::span<char const>>(tc::aggregate_tag, "'", "\""),
				tc::make_array<tc::span<char const>>(tc::aggregate_tag, "", "no", "yes")
			),
			[&](auto const& strQuote, auto const& strStandalone) noexcept {
				return Parses(tc::make<tc::string>(tc::concat(
					"<?xml version=", strQuote, "1.0", strQuote,
					tc_conditional_range(!tc::empty(strEncoding), tc::concat("encoding=", strQuote, strEncoding, strQuote)),
					tc_conditional_range(!tc::empty(strStandalone), tc::concat("standalone=", strQuote, strStandalone, strQuote)),
					"?>\n",
					c_strInkscapeSquare
				)));
			}
		));
	};
	_ASSERTEQUAL(Parses(c_strInkscapeSquare), true);
	_ASSERTEQUAL(AllVariationsWithEncodingParse(""), true);
	_ASSERTEQUAL(AllVariationsWithEncodingParse("utf-8"), true);
	_ASSERTEQUAL(AllVariationsWithEncodingParse("UTF-8"), true);
	_ASSERTEQUAL(AllVariationsWithEncodingParse("iso-8859-1"), false);
	_ASSERTEQUAL(AllVariationsWithEncodingParse("ISO-8859-1"), false);
}

TC_UNIT_TEST_DEFINE(xml_with_characters) {
	auto parser = tc::xml::make_parser("<a></a><a>!</a><a>0</a>", tc::xml::assert_no_error);
	tc::for_each(
		tc::make_array<std::optional<std::optional<double>>>(tc::aggregate_tag, std::nullopt, tc::tie(std::in_place, std::nullopt), 0),
		[&](auto const& oof) noexcept {
			parser.expect_child("a");
			_ASSERTEQUAL(parser.with_characters(tc::xml::real<double>), oof);
			parser.expect_element_end();
		}
	);
	parser.expect_xml_end();
}

TC_UNIT_TEST_DEFINE(xml_characters_as_xml) {
	auto parser = tc::xml::make_parser("<a>inner text &amp;</a><b><![CDATA[raw characters &]]></b>", tc::xml::assert_no_error);
	auto xml = tc::make<tc::string>(parser.characters_as_xml());
	_ASSERTEQUAL(xml, "");

	parser.expect_child("a");
	xml = tc::make<tc::string>(parser.characters_as_xml());
	_ASSERTEQUAL(xml, "inner text &amp;");
	xml = tc::make<tc::string>(parser.characters_as_xml());
	_ASSERTEQUAL(xml, "");
	parser.expect_element_end();

	parser.expect_child("b");
	xml = tc::make<tc::string>(parser.characters_as_xml());
	_ASSERTEQUAL(xml, "<![CDATA[raw characters &]]>");
	xml = tc::make<tc::string>(parser.characters_as_xml());
	_ASSERTEQUAL(xml, "");
	parser.expect_element_end();

	parser.expect_xml_end();
}

TC_UNIT_TEST_DEFINE(xml_outer_xml) {
	auto parser = tc::xml::make_parser("<a></a> <b attr=\"value\">inner text</b> <c/> <d><e><f></f></e><g/></d>", tc::xml::assert_no_error);
	parser.expect_child("a");
	auto xml = tc::make<tc::string>(parser.outer_xml());
	_ASSERTEQUAL(xml, "<a></a>");

	parser.expect_child("b");
	xml = tc::make<tc::string>(parser.outer_xml());
	_ASSERTEQUAL(xml, "<b attr=\"value\">inner text</b>");

	parser.expect_child("c");
	xml = tc::make<tc::string>(parser.outer_xml());
	_ASSERTEQUAL(xml, "<c/>");

	parser.expect_child("d");
	xml = tc::make<tc::string>(parser.outer_xml());
	_ASSERTEQUAL(xml, "<d><e><f></f></e><g/></d>");

	parser.expect_xml_end();
}

TC_UNIT_TEST_DEFINE(xml_inner_xml) {
	auto parser = tc::xml::make_parser("<a></a> <b attr=\"value\">inner text</b> <c/> <d><e><f></f></e><g/></d>", tc::xml::assert_no_error);
	parser.expect_child("a");
	auto xml = tc::make<tc::string>(parser.inner_xml());
	_ASSERTEQUAL(xml, "");

	parser.expect_child("b");
	xml = tc::make<tc::string>(parser.inner_xml());
	_ASSERTEQUAL(xml, "inner text");

	parser.expect_child("c");
	xml = tc::make<tc::string>(parser.inner_xml());
	_ASSERTEQUAL(xml, "");

	parser.expect_child("d");
	xml = tc::make<tc::string>(parser.inner_xml());
	_ASSERTEQUAL(xml, "<e><f></f></e><g/>");

	parser.expect_xml_end();
}
