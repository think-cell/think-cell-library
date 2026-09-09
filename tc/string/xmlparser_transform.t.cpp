// think-cell public library
//
// Copyright (C) think-cell Software GmbH
//
// Distributed under the Boost Software License, Version 1.0.
// See accompanying file LICENSE_1_0.txt or copy at http://www.boost.org/LICENSE_1_0.txt


#include "xmltransform.h"
#include "../unittest.h"

TC_UNIT_TEST_DEFINE(xml_transform_append) {
	static tc_define_str_literal(asz, R"(
<customUI xmlns:mso="">
	<ribbon>
		<qat></qat>
		<mso:tabs xmlns:mso="test"/>
		<tabs/>
	</ribbon>
</customUI>
)");
	tc::string<char> strOutput;
	{
		auto transform=tc::xml::make_transform(asz, tc::xml::assert_no_error, strOutput);
		auto const nsTEST = transform.register_namespace("test");

		transform.expect_child("customUI");
		transform.expect_child("ribbon");
		transform.expect_child("qat");

		tc::append(
			transform,
			tc::xml::opening_element("test"),
			tc::xml::closing_element("test")
		);

		transform.skip_rest_of_element();
		transform.expect_child(nsTEST, "tabs");

		auto const strPrefix = transform.prefix_for_namespace(nsTEST);
		tc::append(
			transform,
			tc::xml::opening_element(strPrefix, "test"),
			tc::xml::closing_element(strPrefix, "test"),
			tc::xml::opening_element(strPrefix, "test2"),
			tc::xml::closing_element(strPrefix, "test2")
		);
		transform.expect_element_end();
		transform.expect_child("tabs");
	}

	{
		auto parser=tc::xml::make_parser(strOutput, tc::xml::assert_no_error);
		auto const nsTEST = parser.register_namespace("test");

		parser.expect_child("customUI");
			parser.expect_child("ribbon");
			parser.expect_child("qat");
			parser.expect_child("test");
				parser.expect_element_end();
			parser.expect_element_end();

		parser.expect_child(nsTEST, "tabs");
			parser.expect_child(nsTEST, "test");
			parser.expect_element_end();
			parser.expect_child(nsTEST, "test2");
			parser.expect_element_end();
		parser.expect_element_end();
	}
}


TC_UNIT_TEST_DEFINE(xml_transform_insert_and_parse) {
	static tc_define_str_literal(asz, R"(
<customUI xmlns:mso="">
	<ribbon>
		<qat></qat>
		<mso:tabs xmlns:mso="test"/>
		<tabs/>
	</ribbon>
</customUI>
)");
	tc::string<char> strOutput;
	{
		auto transform=tc::xml::make_transform(asz, tc::xml::assert_no_error, strOutput);
		auto const nsTEST = transform.register_namespace("test");

		transform.expect_child("customUI");
		transform.expect_child("ribbon");
		{
			auto const e = transform.insert_elements_after(
				tc::concat(
					tc::xml::opening_element("test"),
					tc::xml::opening_element("test2")
				),
				tc::concat(
					tc::xml::closing_element("test2"),
					tc::xml::closing_element("test")
				)
			);

			transform.expect_child("qat");
			transform.skip_rest_of_element();
		}

		transform.expect_child(nsTEST, "tabs");

		{
			auto const e = transform.insert_elements_before(
				tc::concat(
					tc::xml::opening_element("test"),
					tc::xml::opening_element("test2")
				),
				tc::concat(
					tc::xml::closing_element("test2"),
					tc::xml::closing_element("test")
				)
			);
			transform.expect_element_end();
			transform.expect_child("tabs");
			transform.drop_element();
		}
	}

	{
		auto parser=tc::xml::make_parser(strOutput, tc::xml::assert_no_error);
		auto const nsTEST = parser.register_namespace("test");

		parser.expect_child("customUI");
			parser.expect_child("ribbon");
				parser.expect_child("test");
					parser.expect_child("test2");
						parser.expect_child("qat");
						parser.expect_element_end();
					parser.expect_element_end();
				parser.expect_element_end();


				parser.expect_child("test");
					parser.expect_child("test2");
						parser.expect_child(nsTEST, "tabs");
						parser.expect_element_end();
					parser.expect_element_end();
				parser.expect_element_end();
			parser.expect_element_end();
		parser.expect_element_end();
	}
}

TC_UNIT_TEST_DEFINE(xml_transform_modify_attributes) {
	static tc_define_str_literal(asz, R"(
<customUI>
	<ribbon foo="1" bar="some&amp;thing"/>
</customUI>
)");
	tc::string<char> strOutput;
	{
		auto transform=tc::xml::make_transform(asz, tc::xml::assert_no_error, strOutput);
		transform.expect_child("customUI");
		transform.expect_child("ribbon");
		transform.replace_element_attributes(
			tc::xml::format_attributes(
				tc::filter(
					transform.raw_attributes(),
					[](auto const& strKey, auto const& strValue) noexcept {
						return !tc::equal(strKey, "foo");
					}
				)
			),
			" foo=\"2\""
		);
	}

	{
		auto parser=tc::xml::make_parser(strOutput, tc::xml::assert_no_error);

		parser.expect_child("customUI");
		parser.expect_child("ribbon");
		_ASSERT(tc::equal(*parser.attribute("bar"), "some&thing"));
		_ASSERT(tc::equal(*parser.attribute("foo"), "2"));
	}
}

namespace {
	void test_modify_attributes_and_append(tc::span<char const> strInput, bool bAppendUsingInsertBefore) noexcept {
		tc::string<char> strOutput;
		{
			auto transform=tc::xml::make_transform(strInput, tc::xml::assert_no_error, strOutput);
			transform.expect_child("p");
			transform.expect_child("pPr");
			transform.replace_element_attributes(
				tc::xml::format_attributes(
					tc::filter(
						transform.raw_attributes(),
						[](auto const& strKey, auto const& strValue) noexcept {
							return !tc::equal(strKey, "lvl");
						}
					)
				),
				" lvl=\"1\""
			);
			if (bAppendUsingInsertBefore) {
				transform.skip_child("optional_elem_to_keep");
			}
			tc::append(transform, "<buChar/>");
		}

		{
			auto parser=tc::xml::make_parser(strOutput, tc::xml::assert_no_error);

			parser.expect_child("p");
				parser.expect_child("pPr");
				_ASSERT(tc::equal(*parser.attribute("lvl"), "1"));
					parser.expect_child("buChar");
					parser.expect_element_end();
				parser.expect_element_end();
			parser.expect_element_end();
		}
	}
}

TC_UNIT_TEST_DEFINE(xml_transform_modify_attributes_and_append_to_nonempty) {
	static tc_define_str_literal(asz, R"(
<p>
	<pPr lvl="0"></pPr>
</p>
)");
	test_modify_attributes_and_append(asz, true);
	test_modify_attributes_and_append(asz, false);
}

TC_UNIT_TEST_DEFINE(xml_transform_modify_attributes_and_append_to_empty) {
	static tc_define_str_literal(asz, R"(
<p>
	<pPr lvl="0"/>
</p>
)");
	test_modify_attributes_and_append(asz, true);
	test_modify_attributes_and_append(asz, false);
}

TC_UNIT_TEST_DEFINE(xml_transform_insert_empty_child_before) {
	static tc_define_str_literal(asz, R"(
<customUI xmlns:mso="test">
	<ribbon/>
</customUI>
)");
	tc::string<char> strOutput;
	{
		auto transform=tc::xml::make_transform(asz, tc::xml::assert_no_error, strOutput);
		auto const nsTEST = transform.register_namespace("test");

		transform.expect_child("customUI");
		// lookup strPrefix here because we are doing insert_before()!
		// <ribbon> may change the prefix of namespace test
		auto const strPrefix = transform.prefix_for_namespace(nsTEST);

		transform.expect_child("ribbon");
		tc::append(
			transform.insert_before(),
			tc::xml::empty_element(
				strPrefix,
				"element",
				" foo=\"bar\""
			)
		);
	}

	{
		auto parser=tc::xml::make_parser(strOutput, tc::xml::assert_no_error);
		auto const nsTEST = parser.register_namespace("test");
		parser.expect_child("customUI");
			parser.expect_child(nsTEST, "element");
			_ASSERT(tc::equal(*parser.attribute("foo"), "bar"));
			parser.expect_element_end();

			parser.expect_child("ribbon");
			parser.expect_element_end();
		parser.expect_element_end();
	}
}


TC_UNIT_TEST_DEFINE(xml_transform_insert_before2) {
	static tc_define_str_literal(asz, R"(
<customUI xmlns:mso="test">
	<ribbon/>
</customUI>
)");
	tc::string<char> strOutput;
	{
		auto transform=tc::xml::make_transform(asz, tc::xml::assert_no_error, strOutput);
		auto ons = transform.register_namespace("test");
		transform.expect_child("customUI");
		transform.expect_child("ribbon");
		transform.expect_element_end();

		auto const strPrefix = transform.prefix_for_namespace(ons);
		tc::append(
			transform.insert_before(),
			tc::xml::opening_element(strPrefix, "element", " foo=\"bar\""),
			tc::xml::opening_element(strPrefix, "element2", " foo=\"bar\""),
			tc::xml::closing_element(strPrefix, "element2"),
			tc::xml::closing_element(strPrefix, "element")
		);
	}

	{
		auto parser=tc::xml::make_parser(strOutput, tc::xml::assert_no_error);
		auto ons = parser.register_namespace("test");
		parser.expect_child("customUI");
			parser.expect_child("ribbon");
				parser.expect_child(ons, "element");
					parser.expect_child(ons, "element2");
					parser.expect_element_end();
				parser.expect_element_end();
			parser.expect_element_end();
		parser.expect_element_end();
	}
}


TC_UNIT_TEST_DEFINE(xml_transform_insert_before_end_of_empty) {
	static tc_define_str_literal(asz, R"(
<customUI xmlns:mso="test">
	<ribbon/>
</customUI>
)");
	tc::string<char> strOutput;
	{
		auto transform=tc::xml::make_transform(asz, tc::xml::assert_no_error, strOutput);
		auto ons = transform.register_namespace("test");
		transform.expect_child("customUI");
		transform.expect_child("ribbon");
		transform.skip_child("optional"); // moves parser to exmlentityEMPTYELEMENTCLOSING state

		auto const strPrefix = transform.prefix_for_namespace(ons);
		tc::append(
			transform.insert_before(),
			tc::xml::opening_element(strPrefix, "element", " foo=\"bar\""),
			tc::xml::closing_element(strPrefix, "element")
		);

		transform.expect_element_end();
	}

	{
		auto parser=tc::xml::make_parser(strOutput, tc::xml::assert_no_error);
		auto ons = parser.register_namespace("test");
		parser.expect_child("customUI");
			parser.expect_child("ribbon");
				parser.expect_child(ons, "element");
				parser.expect_element_end();
			parser.expect_element_end();
		parser.expect_element_end();
	}
}

TC_UNIT_TEST_DEFINE(xml_transform_insert_elements_before) {
	static tc_define_str_literal(asz, R"(
<customUI xmlns:mso="test">
	<ribbon/>
</customUI>
)");
	tc::string<char> strOutput;
	{
		auto transform=tc::xml::make_transform(asz, tc::xml::assert_no_error, strOutput);
		auto ons = transform.register_namespace("test");
		transform.expect_child("customUI");

		auto const strPrefix = transform.prefix_for_namespace(ons);
		transform.expect_child("ribbon");

		auto b = transform.insert_elements_before(
			tc::concat(
				tc::xml::opening_element(strPrefix, "element", " foo=\"bar\""),
				tc::xml::opening_element(strPrefix, "element2", " foo=\"bar\"")
			),
			tc::concat(
				tc::xml::closing_element(strPrefix, "element2"),
				tc::xml::closing_element(strPrefix, "element")
			)
		);

		transform.expect_element_end();
	}

	{
		auto parser=tc::xml::make_parser(strOutput, tc::xml::assert_no_error);
		auto ons = parser.register_namespace("test");
		parser.expect_child("customUI");
			parser.expect_child(ons, "element");
				parser.expect_child(ons, "element2");
					parser.expect_child("ribbon");
					parser.expect_element_end();
				parser.expect_element_end();
			parser.expect_element_end();
		parser.expect_element_end();
	}
}


TC_UNIT_TEST_DEFINE(xml_transform_insert_child_before3) {
	static tc_define_str_literal(asz, R"(
<customUI xmlns:mso="test">
	<ribbon/>
</customUI>
)");
	tc::string<char> strOutput;
	{
		auto transform=tc::xml::make_transform(asz, tc::xml::assert_no_error, strOutput);
		auto ons = transform.register_namespace("test");
		transform.expect_child("customUI");
		transform.expect_child("ribbon");

		auto const strPrefix = transform.prefix_for_namespace(ons);
		if(!transform.child("element")) {
			tc::append(
				transform.insert_before(),
				tc::xml::opening_element(strPrefix, "element", " foo=\"bar\""),
				tc::xml::opening_element(strPrefix, "element2", " foo=\"bar\""),
				tc::xml::closing_element(strPrefix, "element2"),
				tc::xml::closing_element(strPrefix, "element")
			);
		}

		transform.expect_element_end();
		transform.expect_element_end();
	}

	{
		auto parser=tc::xml::make_parser(strOutput, tc::xml::assert_no_error);
		auto ons = parser.register_namespace("test");
		parser.expect_child("customUI");
			parser.expect_child("ribbon");
				parser.expect_child(ons, "element");
					parser.expect_child(ons, "element2");
					parser.expect_element_end();
				parser.expect_element_end();
			parser.expect_element_end();
	}
}

TC_UNIT_TEST_DEFINE(xml_transform_drop_element) {
	static tc_define_str_literal(asz, R"(
<customUI>
	<ribbon>
		<qat></qat>
		<mso:tabs xmlns:mso="test"/>
		<mso:tabs/>
	</ribbon>
</customUI>
)");
	tc::string<char> strOutput;
	{
		auto transform=tc::xml::make_transform(asz, tc::xml::assert_no_error, strOutput);
		transform.expect_child("customUI");
		transform.expect_child("ribbon");
		transform.drop_element();
	}

	{
		auto parser=tc::xml::make_parser(strOutput, tc::xml::assert_no_error);
		parser.expect_child("customUI");
		parser.expect_element_end();
	}
}

namespace
{
	// MSVC doesn't like it at function scope for some reason.
	auto constexpr MatchOrInsertTest = [](tc::span<char const> strXml) noexcept {
		tc::string<char> strOutput;
		{
			auto transform=tc::xml::make_transform(strXml, tc::xml::assert_no_error, strOutput);
			transform.expect_child("customUI");
			auto on1 = transform.match_or_insert_child("ribbon");
			auto on2 = transform.match_or_insert_child("tabs");
		}

		{
			auto parser=tc::xml::make_parser(strOutput, tc::xml::assert_no_error);
			parser.expect_child("customUI");
				parser.expect_child("ribbon");
					parser.expect_child("tabs");
					parser.expect_element_end();
				parser.expect_element_end();
			parser.expect_element_end();
		}
	};
}

TC_UNIT_TEST_DEFINE(xml_transform_match_or_insert_child) {
	MatchOrInsertTest(R"(
		<customUI>
		</customUI>
	)");

	MatchOrInsertTest(R"(
		<customUI>
			<ribbon/>
		</customUI>
	)");

	MatchOrInsertTest(R"(
		<customUI>
			<ribbon></ribbon>
		</customUI>
	)");

	MatchOrInsertTest(R"(
		<customUI>
			<ribbon>
				<tabs/>
			</ribbon>
		</customUI>
	)");

	MatchOrInsertTest(R"(
		<customUI>
			<ribbon>
				<tabs>
				</tabs>
			</ribbon>
		</customUI>
	)");
}
