#include <gtest/gtest.h>
#include <format>
#include <sstream>
#include <stdexcept>
#include <string>
#include <utility>

#include "ini/IniData.h"
#include "ini/IniParser.h"
#include "ini/IniOptions.h"
#include "ini/IniProperty.h"
#include "ini/IniSection.h"

namespace ini::test
{

    // -------------------------------------------------------------------------
    // Parse - empty input
    // -------------------------------------------------------------------------

    TEST(IniParserTest, Parse_EmptyString_ReturnsIniDataWithoutSections)
    {
        const IniData ini_data = parse("");

        EXPECT_TRUE(ini_data.getSections().empty());
    }

    TEST(IniParserTest, Parse_EmptyLinesString_ReturnsIniDataWithoutSections)
    {
        const IniData ini_data = parse("\n\n");

        EXPECT_TRUE(ini_data.getSections().empty());
    }

    // -------------------------------------------------------------------------
    // Parse - sections
    // -------------------------------------------------------------------------

    class IniParserValidSectionFormatTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserValidSectionFormatTest, Parse_ValidSectionFormat_IniDataHasSection)
    {
        const IniData ini_data = parse(GetParam());

        EXPECT_TRUE(ini_data.hasSection("section"));
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserValidSectionFormatTest,
                             ::testing::Values("[section]", " [section] ", "\t[section]\t"));

    TEST(IniParserTest, Parse_SectionWithNullChar_IniDataHasSection)
    {
        using namespace std::string_literals;
        const std::string ini = "[section\0]"s;

        const IniData ini_data = parse(ini);

        EXPECT_TRUE(ini_data.hasSection("section"));
    }

    class IniParserSpecialCharactersSectionNameTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserSpecialCharactersSectionNameTest, Parse_SpecialCharactersInSectionName_IniDataHasSection)
    {
        const std::string section_name = GetParam();

        const IniData ini_data = parse("[" + section_name + "]");

        EXPECT_TRUE(ini_data.hasSection(section_name));
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserSpecialCharactersSectionNameTest,
                             ::testing::Values("section-1", "section²", "section\\subsection", "section~subsection",
                                               "section*subsection", "section \" xyz", "https://example.com/page",
                                               "{C3BA7795-F319-4CC0-B091-783DDEBCCDF1}"));

    class IniParserInvalidSectionFormatTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserInvalidSectionFormatTest, Parse_InvalidSectionFormat_ThrowsFormatError)
    {
        EXPECT_THROW(
            {
                try
                {
                    parse(GetParam());
                }
                catch (const std::runtime_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 1: invalid INI-formatted text.");
                    throw;
                }
            },
            std::runtime_error);
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserInvalidSectionFormatTest,
                             ::testing::Values("[section", "[section[", "]section[", "a[section]", "[section]a",
                                               "[[section]", "[section]]"));

    class IniParserEmptySectionNameTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserEmptySectionNameTest, Parse_EmptySectionName_ThrowsFormatError)
    {
        EXPECT_THROW(
            {
                try
                {
                    parse(GetParam());
                }
                catch (const std::runtime_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 1: section name cannot be empty.");
                    throw;
                }
            },
            std::runtime_error);
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserEmptySectionNameTest, ::testing::Values("[]", "[ ]", "[\t\t]"));

    class IniParserDuplicateSectionNamesTest : public ::testing::TestWithParam<std::pair<std::string, std::string>>
    {
    };

    TEST_P(IniParserDuplicateSectionNamesTest,
           Parse_DuplicateSectionNamesAndAllowDuplicateSectionsIsFalse_ThrowsFormatError)
    {
        IniParserOptions options;
        options.allow_duplicate_sections = false;

        const auto& [first_name, second_name] = GetParam();
        const std::string ini = std::format("[{}]\n[{}]", first_name, second_name);
        const std::string expected_error =
            std::format("Error on line 2: duplicate section with name '{}'.", second_name);

        EXPECT_THROW(
            {
                try
                {
                    parse(ini, {}, options);
                }
                catch (const std::runtime_error& ex)
                {
                    EXPECT_STREQ(ex.what(), expected_error.c_str());
                    throw;
                }
            },
            std::runtime_error);
    }

    TEST_P(IniParserDuplicateSectionNamesTest,
           Parse_DuplicateSectionNamesAndAllowDuplicateSectionsIsTrue_IniDataHasMultipleSections)
    {
        IniParserOptions options;
        options.allow_duplicate_sections = true;

        const auto& [first_name, second_name] = GetParam();
        const std::string ini = std::format("[{}]\n[{}]", first_name, second_name);

        const IniData ini_data = parse(ini, {}, options);

        EXPECT_EQ(ini_data.getSections().size(), 2);
        ASSERT_TRUE(ini_data.hasSection(first_name));
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserDuplicateSectionNamesTest,
                             ::testing::Values(std::make_pair("section", "section"),
                                               std::make_pair("Section", "SECTION")));

    TEST(IniParserTest, Parse_MultipleSections_SectionsHaveLineNumbers)
    {
        const std::string ini = "[section1]\n[section2]";

        const IniData ini_data = parse(ini);

        ASSERT_TRUE(ini_data.hasSection("section1"));
        ASSERT_TRUE(ini_data.hasSection("section2"));

        const IniSection& section1 = ini_data.getSection("section1");
        const IniSection& section2 = ini_data.getSection("section2");

        EXPECT_EQ(section1.getLineNumber(), 1);
        EXPECT_EQ(section2.getLineNumber(), 2);
    }

    // -------------------------------------------------------------------------
    // Parse - section comments
    // -------------------------------------------------------------------------

    class IniParserSectionWithCommentFormatTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserSectionWithCommentFormatTest, Parse_SectionWithCommentFormat_IniDataHasSection)
    {
        const IniData ini_data = parse(GetParam());

        EXPECT_TRUE(ini_data.hasSection("section"));
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserSectionWithCommentFormatTest,
                             ::testing::Values("[section] # inline comment", "[section]# inline comment",
                                               "[section] #inline comment", "[section]\t#\tinline comment",
                                               "[section] #[old_name]", "[section] # [a] [b]",
                                               "# block comment\n[section]", "# [old_name]\n[section]"));

    class IniParserInvalidCommentDelimiterTest : public ::testing::TestWithParam<char>
    {
    };

    TEST_P(IniParserInvalidCommentDelimiterTest, Parse_SectionWithInvalidCommentDelimiter_ThrowsFormatError)
    {
        const std::string ini = std::string(1, GetParam()) + " section comment\n[section]";

        EXPECT_THROW(
            {
                try
                {
                    parse(ini);
                }
                catch (const std::runtime_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 1: invalid INI-formatted text.");
                    throw;
                }
            },
            std::runtime_error);
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserInvalidCommentDelimiterTest,
                             ::testing::Values('!', '*', ';', ':', '-'));

    class IniParserSectionCommentLineTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserSectionCommentLineTest, Parse_SectionWithCommentLine_SectionHasComment)
    {
        const std::string ini = GetParam() + "\n[section]";

        const IniData ini_data = parse(ini);
        const IniSection& section = ini_data.getSection("section");

        ASSERT_EQ(section.getComments().size(), 1);
        EXPECT_EQ(section.getComments()[0], "section comment");
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserSectionCommentLineTest,
                             ::testing::Values("# section comment", " #section comment ", " # section comment  ",
                                               "\t\t#section comment\t"));

    class IniParserEmptySectionCommentTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserEmptySectionCommentTest, Parse_SectionWithEmptyCommentLine_SectionHasEmptyComment)
    {
        const std::string ini = "#" + GetParam() + "\n[section]";

        const IniData ini_data = parse(ini);
        const IniSection& section = ini_data.getSection("section");

        ASSERT_EQ(section.getComments().size(), 1);
        EXPECT_EQ(section.getComments()[0], "");
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserEmptySectionCommentTest, ::testing::Values("", " ", "\t"));

    TEST(IniParserTest, Parse_SectionWithCommentLineAndParseCommentsIsFalse_SectionCommentsIsEmpty)
    {
        IniParserOptions options;
        options.parse_comments = false;

        const std::string ini = "# section comment\n[section]";

        const IniData ini_data = parse(ini, {}, options);
        const IniSection& section = ini_data.getSection("section");

        EXPECT_TRUE(section.getComments().empty());
    }

    TEST(IniParserTest, Parse_SectionWithInlineComment_SectionCommentsIsEmpty)
    {
        const IniData ini_data = parse("[section] # inline comment");
        const IniSection& section = ini_data.getSection("section");

        EXPECT_TRUE(section.getComments().empty());
    }

    TEST(IniParserTest, Parse_MultipleSectionsWithCommentLines_EachSectionHasOwnComments)
    {
        const std::string ini = "# comment 1\n[section1]\n# comment 2\n# comment 3\n[section2]\n[section3]";

        const IniData ini_data = parse(ini);
        const IniSection& section1 = ini_data.getSection("section1");
        const IniSection& section2 = ini_data.getSection("section2");
        const IniSection& section3 = ini_data.getSection("section3");

        EXPECT_EQ(section1.getComments(), std::vector<std::string>{"comment 1"});
        EXPECT_EQ(section2.getComments(), (std::vector<std::string>{"comment 2", "comment 3"}));
        EXPECT_TRUE(section3.getComments().empty());
    }

    // -------------------------------------------------------------------------
    // Parse - properties
    // -------------------------------------------------------------------------

    class IniParserValidPropertyFormatTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserValidPropertyFormatTest, Parse_ValidPropertyFormat_SectionHasProperty)
    {
        const std::string ini = "[section]\n" + GetParam();

        const IniData ini_data = parse(ini);
        const IniSection& section = ini_data.getSection("section");

        ASSERT_TRUE(section.hasProperty("property"));
        const IniProperty& property = section.getProperty("property");

        EXPECT_EQ(property.getValue(), "value");
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserValidPropertyFormatTest,
                             ::testing::Values("property=value", " property = value", "\tproperty\t=\tvalue"));

    class IniParserSpecialCharactersPropertyKeyTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserSpecialCharactersPropertyKeyTest, Parse_SpecialCharactersInPropertyKey_SectionHasProperty)
    {
        const std::string property_key = GetParam();
        const std::string ini = "[section]\n" + property_key + "=value";

        const IniData ini_data = parse(ini);
        const IniSection& section = ini_data.getSection("section");

        ASSERT_TRUE(section.hasProperty(property_key));
        const IniProperty& property = section.getProperty(property_key);

        EXPECT_EQ(property.getValue(), "value");
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserSpecialCharactersPropertyKeyTest,
                             ::testing::Values("_property_1", ".property_1", "-property_1", "property_1", "property-1",
                                               "property~1", "property*1", "property.1", "property\\1", "property²",
                                               "p][r[o]p][e[]rt[y"));

    TEST(IniParserTest, Parse_PropertyWithNullChar_SectionHasProperty)
    {
        using namespace std::string_literals;
        const std::string ini = "[section]\nprop\0erty=val\0ue"s;

        const IniData ini_data = parse(ini);
        const IniSection& section = ini_data.getSection("section");

        ASSERT_TRUE(section.hasProperty("property"));
        const IniProperty& property = section.getProperty("property");

        EXPECT_EQ(property.getValue(), "value");
    }

    TEST(IniParserTest, Parse_PropertyWithoutSection_ThrowsFormatError)
    {
        EXPECT_THROW(
            {
                try
                {
                    parse("property = value");
                }
                catch (const std::runtime_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 1: properties must be defined within a section.");
                    throw;
                }
            },
            std::runtime_error);
    }

    class IniParserPropertyWithoutKeyTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserPropertyWithoutKeyTest, Parse_PropertyWithoutKey_ThrowsFormatError)
    {
        const std::string ini = "[section]\n" + GetParam();

        EXPECT_THROW(
            {
                try
                {
                    parse(ini);
                }
                catch (const std::runtime_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 2: property key cannot be empty.");
                    throw;
                }
            },
            std::runtime_error);
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserPropertyWithoutKeyTest,
                             ::testing::Values("=value", " = value", "\t=value"));

    class IniParserPropertyKeyWithSpacesTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserPropertyKeyWithSpacesTest, Parse_PropertyKeyWithSpaces_ThrowsFormatError)
    {
        const std::string ini = "[section]\n" + GetParam();

        EXPECT_THROW(
            {
                try
                {
                    parse(ini);
                }
                catch (const std::runtime_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 2: property key cannot contain spaces.");
                    throw;
                }
            },
            std::runtime_error);
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserPropertyKeyWithSpacesTest,
                             ::testing::Values("property with spaces = value", "property\twith\ttabs=value"));

    class IniParserPropertyKeyWithSpacesAllowedTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserPropertyKeyWithSpacesAllowedTest,
           Parse_PropertyKeyWithSpacesAndAllowPropertyKeysWithSpacesIsTrue_SectionHasProperty)
    {
        IniParserOptions options;
        options.allow_property_keys_with_spaces = true;

        const std::string property_key = GetParam();
        const std::string ini = "[section]\n" + property_key + "=value";

        std::string normalized_key = property_key;
        std::replace(normalized_key.begin(), normalized_key.end(), '\t', ' ');

        const IniData ini_data = parse(ini, {}, options);
        const IniSection& section = ini_data.getSection("section");

        ASSERT_TRUE(section.hasProperty(normalized_key));
        const IniProperty& property = section.getProperty(normalized_key);

        EXPECT_EQ(property.getValue(), "value");
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserPropertyKeyWithSpacesAllowedTest,
                             ::testing::Values("property with spaces", "property\twith\ttabs"));

    class IniParserDuplicatePropertyKeysTest : public ::testing::TestWithParam<std::pair<std::string, std::string>>
    {
    };

    TEST_P(IniParserDuplicatePropertyKeysTest,
           Parse_DuplicatePropertyKeysAndAllowDuplicatePropertiesIsFalse_ThrowsFormatError)
    {
        IniParserOptions options;
        options.allow_duplicate_properties = false;

        const auto& [first_key, second_key] = GetParam();
        const std::string ini = std::format("[section]\n{}=value1\n{}=value2", first_key, second_key);
        const std::string expected_error =
            std::format("Error on line 3: duplicate property with key '{}'.", second_key);

        EXPECT_THROW(
            {
                try
                {
                    parse(ini, {}, options);
                }
                catch (const std::runtime_error& ex)
                {
                    EXPECT_STREQ(ex.what(), expected_error.c_str());
                    throw;
                }
            },
            std::runtime_error);
    }

    TEST_P(IniParserDuplicatePropertyKeysTest,
           Parse_DuplicatePropertyKeysAndAllowDuplicatePropertiesIsTrue_SectionHasProperties)
    {
        IniParserOptions options;
        options.allow_duplicate_properties = true;

        const auto& [first_key, second_key] = GetParam();
        const std::string ini = std::format("[section]\n{}=value1\n{}=value2", first_key, second_key);

        const IniData ini_data = parse(ini, {}, options);
        const IniSection& section = ini_data.getSection("section");

        EXPECT_EQ(section.getProperties().size(), 2);
        ASSERT_TRUE(section.hasProperty(first_key));
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserDuplicatePropertyKeysTest,
                             ::testing::Values(std::make_pair("property", "property"),
                                               std::make_pair("Property", "PROPERTY")));

    TEST(IniParserTest, Parse_MultipleProperties_PropertiesHaveLineNumbers)
    {
        const std::string ini = "[section]\nproperty1=value1\nproperty2=value2";

        const IniData ini_data = parse(ini);
        const IniSection& section = ini_data.getSection("section");

        ASSERT_TRUE(section.hasProperty("property1"));
        ASSERT_TRUE(section.hasProperty("property2"));

        const IniProperty& property1 = section.getProperty("property1");
        const IniProperty& property2 = section.getProperty("property2");

        EXPECT_EQ(property1.getLineNumber(), 2);
        EXPECT_EQ(property2.getLineNumber(), 3);
    }

    TEST(IniParserTest, Parse_PropertyWithoutValue_PropertyHasEmptyValue)
    {
        const std::string ini = "[section]\nproperty=";

        const IniData ini_data = parse(ini);
        const IniSection& section = ini_data.getSection("section");

        ASSERT_TRUE(section.hasProperty("property"));
        const IniProperty& property = section.getProperty("property");

        EXPECT_TRUE(property.getValue().empty());
    }

    class IniParserSpecialCharactersPropertyValueTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserSpecialCharactersPropertyValueTest, Parse_SpecialCharactersInPropertyValue_SectionHasProperty)
    {
        const std::string property_value = GetParam();
        const std::string ini = "[section]\nproperty=" + property_value;

        const IniData ini_data = parse(ini);
        const IniSection& section = ini_data.getSection("section");

        ASSERT_TRUE(section.hasProperty("property"));

        const IniProperty& property = section.getProperty("property");

        EXPECT_EQ(property.getValue(), property_value);
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserSpecialCharactersPropertyValueTest,
                             ::testing::Values("value-1", "value ¹²³", "value\\1", "value \" xyz", "v][a[l]u][e[",
                                               "https://example.com/page", "{C3BA7795-F319-4CC0-B091-783DDEBCCDF1}"));

    // -------------------------------------------------------------------------
    // Parse - property comments
    // -------------------------------------------------------------------------

    class IniParserPropertyWithCommentFormatTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserPropertyWithCommentFormatTest, Parse_PropertyWithCommentFormat_SectionHasProperty)
    {
        const std::string ini = "[section]\n" + GetParam();

        const IniData ini_data = parse(ini);
        const IniSection& section = ini_data.getSection("section");

        ASSERT_TRUE(section.hasProperty("property"));
        const IniProperty& property = section.getProperty("property");

        EXPECT_EQ(property.getValue(), "value");
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserPropertyWithCommentFormatTest,
                             ::testing::Values("property=value # inline comment", "property=value\t#\tinline comment",
                                               "property=value # a = b", "# block comment\nproperty=value",
                                               "# a = b\nproperty=value"));

    TEST(IniParserTest, Parse_AssignmentOnlyInInlineComment_ThrowsFormatError)
    {
        EXPECT_THROW(parse("[section]\nproperty#note=value"), std::runtime_error);
    }

    TEST(IniParserTest, Parse_PropertyWithCommentLines_CommentLinesAreIgnored)
    {
        const std::string ini = "[section]\n# property comment 1\n# property comment 2\nkey=value";

        const IniData ini_data = parse(ini);
        const IniSection& section = ini_data.getSection("section");
        const IniProperty& property = section.getProperty("key");

        EXPECT_TRUE(section.getComments().empty());
        EXPECT_TRUE(property.getComment().empty());
    }

    class IniParserPropertyInvalidCommentDelimiterTest : public ::testing::TestWithParam<char>
    {
    };

    TEST_P(IniParserPropertyInvalidCommentDelimiterTest, Parse_PropertyWithInvalidCommentDelimiter_ThrowsFormatError)
    {
        const std::string ini =
            "[section]\nproperty1=value1\n" + std::string(1, GetParam()) + " property comment\nproperty2=value2";

        EXPECT_THROW(
            {
                try
                {
                    parse(ini);
                }
                catch (const std::runtime_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 3: invalid INI-formatted text.");
                    throw;
                }
            },
            std::runtime_error);
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserPropertyInvalidCommentDelimiterTest,
                             ::testing::Values('!', '*', ';', ':'));

    TEST(IniParserTest, Parse_PropertyWithInlineComment_PropertyHasComment)
    {
        const std::string ini = "[section]\nproperty=value # inline comment";

        const IniData ini_data = parse(ini);
        const IniSection& section = ini_data.getSection("section");
        const IniProperty& property = section.getProperty("property");

        EXPECT_EQ(property.getComment(), "inline comment");
    }

    TEST(IniParserTest, Parse_PropertyWithInlineCommentAndParseCommentsIsFalse_PropertyCommentIsEmpty)
    {
        IniParserOptions options;
        options.parse_comments = false;

        const std::string ini = "[section]\nproperty=value # inline comment";

        const IniData ini_data = parse(ini, {}, options);
        const IniSection& section = ini_data.getSection("section");
        const IniProperty& property = section.getProperty("property");

        EXPECT_TRUE(property.getComment().empty());
    }

    class IniParserPropertyEmptyValueAndCommentTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserPropertyEmptyValueAndCommentTest,
           Parse_PropertyWithEmptyValueAndComment_PropertyValueAndCommentIsEmpty)
    {
        const std::string ini = "[section]\nproperty=#" + GetParam();

        const IniData ini_data = parse(ini);
        const IniSection& section = ini_data.getSection("section");
        const IniProperty& property = section.getProperty("property");

        EXPECT_TRUE(property.getValue().empty());
        EXPECT_TRUE(property.getComment().empty());
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserPropertyEmptyValueAndCommentTest,
                             ::testing::Values("", " ", "\t"));

    // -------------------------------------------------------------------------
    // Parse - multi-line values
    // -------------------------------------------------------------------------

    class IniParserMultiLineValueTest : public ::testing::TestWithParam<char>
    {
    };

    TEST_P(IniParserMultiLineValueTest, Parse_PropertyWithMultiLineValue_PropertyHasMultiLineValue)
    {
        IniParserOptions options;
        options.allow_multi_line_values = true;

        IniScheme scheme;
        const char delimiter = GetParam();
        scheme.multi_line_value_delimiter = delimiter;

        const std::string ini = "[section]\nproperty=value1 " + std::string(1, delimiter) + "\nvalue2 " +
                                std::string(1, delimiter) + "\nvalue3";

        const IniData ini_data = parse(ini, scheme, options);
        const IniSection& section = ini_data.getSection("section");
        const IniProperty& property = section.getProperty("property");

        EXPECT_EQ(property.getValue(), "value1\nvalue2\nvalue3");
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserMultiLineValueTest, ::testing::Values('-', '^', '$', '&', '\\'));

    TEST(IniParserTest, Parse_PropertyWithMultiLineValueWithoutDelimiter_PropertyHasMultiLineValue)
    {
        IniParserOptions options;
        options.allow_multi_line_values = true;

        IniScheme scheme;
        scheme.multi_line_value_delimiter = std::nullopt;

        const std::string ini = "[section]\nproperty=value1\nvalue2\nvalue3";

        const IniData ini_data = parse(ini, scheme, options);
        const IniSection& section = ini_data.getSection("section");
        const IniProperty& property = section.getProperty("property");

        EXPECT_EQ(property.getValue(), "value1\nvalue2\nvalue3");
    }

    TEST(IniParserTest, Parse_PropertyMultiLineValueWithoutDelimiterAndDelimiterConfigured_ThrowsFormatError)
    {
        IniParserOptions options;
        options.allow_multi_line_values = true;

        const std::string ini = "[section]\nproperty=value1\nvalue2";

        EXPECT_THROW(
            {
                try
                {
                    parse(ini, {}, options);
                }
                catch (const std::runtime_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 3: invalid INI-formatted text.");
                    throw;
                }
            },
            std::runtime_error);
    }

    TEST(IniParserTest, Parse_MultiLineValueWithoutProperty_ThrowsFormatError)
    {
        IniParserOptions options;
        options.allow_multi_line_values = true;

        const std::string ini = "[section]\nvalue1 \\\nvalue2 \\\nvalue3";

        EXPECT_THROW(
            {
                try
                {
                    parse(ini, {}, options);
                }
                catch (const std::runtime_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 2: invalid INI-formatted text.");
                    throw;
                }
            },
            std::runtime_error);
    }

    TEST(IniParserTest, Parse_PropertyWithMultiLineValueAndAllowMultiLineValuesIsFalse_ThrowsFormatError)
    {
        IniParserOptions options;
        options.allow_multi_line_values = false;

        const std::string ini = "[section]\nproperty=value1 \\\nvalue2 \\\nvalue3";

        EXPECT_THROW(
            {
                try
                {
                    parse(ini, {}, options);
                }
                catch (const std::runtime_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 2: multi-line values are not allowed.");
                    throw;
                }
            },
            std::runtime_error);
    }

    TEST(IniParserTest, Parse_PropertyWithMultiLineValueAndContinuationAfterSection_ThrowsFormatError)
    {
        IniParserOptions options;
        options.allow_multi_line_values = true;

        const std::string ini = "[section]\nproperty=value1 \\\n[section2]\nvalue2";

        EXPECT_THROW(
            {
                try
                {
                    parse(ini, {}, options);
                }
                catch (const std::runtime_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 4: invalid INI-formatted text.");
                    throw;
                }
            },
            std::runtime_error);
    }

    TEST(IniParserTest, Parse_PropertyWithMultiLineValueAndCommentLines_CommentLinesAreIgnored)
    {
        IniParserOptions options;
        options.allow_multi_line_values = true;

        const std::string ini =
            "[section]\nproperty=value1 \\\n# value comment 1\nvalue2 \\\n# value comment 2\nvalue3";

        const IniData ini_data = parse(ini, {}, options);
        const IniSection& section = ini_data.getSection("section");
        const IniProperty& property = section.getProperty("property");

        EXPECT_TRUE(section.getComments().empty());
        EXPECT_TRUE(property.getComment().empty());
        EXPECT_EQ(property.getValue(), "value1\nvalue2\nvalue3");
    }

    TEST(IniParserTest, Parse_PropertyWithMultiLineValueAndInlineComment_PropertyHasComment)
    {
        IniParserOptions options;
        options.allow_multi_line_values = true;

        const std::string ini = "[section]\nproperty=value1 \\ # comment1\nvalue2 \\ # comment2\nvalue3 # comment3";

        const IniData ini_data = parse(ini, {}, options);
        const IniSection& section = ini_data.getSection("section");
        const IniProperty& property = section.getProperty("property");

        EXPECT_EQ(property.getComment(), "comment1\ncomment2\ncomment3");
        EXPECT_EQ(property.getValue(), "value1\nvalue2\nvalue3");
    }

    TEST(IniParserTest, Parse_PropertyWithMultiLineValueAndAssignmentInContinuationComment_PropertyHasComment)
    {
        IniParserOptions options;
        options.allow_multi_line_values = true;

        const std::string ini = "[section]\nproperty=value1 \\\nvalue2 # note = text\nnext=value3";
        const IniData ini_data = parse(ini, {}, options);
        const IniSection& section = ini_data.getSection("section");
        const IniProperty& property = section.getProperty("property");

        EXPECT_EQ(property.getValue(), "value1\nvalue2");
        EXPECT_EQ(property.getComment(), "note = text");
        EXPECT_EQ(section.getProperty("next").getValue(), "value3");
    }

    TEST(IniParserTest, Parse_PropertyWithMultiLineValueAndInlineCommentAndParseCommentsIsFalse_PropertyCommentIsEmpty)
    {
        IniParserOptions options;
        options.allow_multi_line_values = true;
        options.parse_comments = false;

        const std::string ini = "[section]\nproperty=value1 \\ # comment1\nvalue2 \\ # comment2\nvalue3 # comment3";

        const IniData ini_data = parse(ini, {}, options);
        const IniSection& section = ini_data.getSection("section");
        const IniProperty& property = section.getProperty("property");

        EXPECT_TRUE(property.getComment().empty());
    }

    // -------------------------------------------------------------------------
    // Parse - custom scheme
    // -------------------------------------------------------------------------

    TEST(IniParserTest, Parse_WithIniSchemeConfigured_ReturnsExpectedIniData)
    {
        IniParserOptions options;
        options.allow_multi_line_values = true;

        IniScheme scheme;
        scheme.section_start_delimiter = '<';
        scheme.section_end_delimiter = '>';
        scheme.property_assignment_delimiter = ':';
        scheme.comment_delimiter = ';';
        scheme.multi_line_value_delimiter = '-';

        const std::string ini = "<section>\nproperty1:value1 - ; comment1\nvalue2 ; comment2";

        const IniData ini_data = parse(ini, scheme, options);

        IniData expected;
        IniSection section("section");
        section.setLineNumber(1);
        IniProperty property("property1", "value1\nvalue2", "comment1\ncomment2");
        property.setLineNumber(2);
        section.addProperty(property);
        expected.addSection(std::move(section));

        EXPECT_EQ(ini_data, expected);
    }

    TEST(IniParserTest, Parse_AssignmentInContinuationCommentWithCustomScheme_ContinuesProperty)
    {
        IniParserOptions options;
        options.allow_multi_line_values = true;

        IniScheme scheme;
        scheme.property_assignment_delimiter = ':';
        scheme.comment_delimiter = ';';

        const std::string ini = "[section]\nproperty:value1 \\\nvalue2 ; note: text\nnext:value3";
        const IniData ini_data = parse(ini, scheme, options);
        const IniSection& section = ini_data.getSection("section");
        const IniProperty& property = section.getProperty("property");

        EXPECT_EQ(property.getValue(), "value1\nvalue2");
        EXPECT_EQ(property.getComment(), "note: text");
        EXPECT_EQ(section.getProperty("next").getValue(), "value3");
    }

    // -------------------------------------------------------------------------
    // Parse - stream
    // -------------------------------------------------------------------------

    TEST(IniParserTest, Parse_ValidStream_KeepsStreamOpen)
    {
        std::istringstream stream("");
        parse(stream);

        EXPECT_FALSE(stream.bad());
    }

    TEST(IniParserTest, Parse_AnsiEncodedTextWithUnicodeCharacters_ReadsFromStream)
    {
        const std::string ini = "[section]\nproperty1=value¹²³";
        std::istringstream stream(ini);

        const IniData ini_data = parse(stream);
        const IniSection& section = ini_data.getSection("section");
        const IniProperty& property = section.getProperty("property1");

        EXPECT_EQ(property.getValue(), "value¹²³");
    }

    TEST(IniParserTest, Parse_Utf8BomEncodedTextWithUnicodeCharacters_ReadsFromStream)
    {
        const std::string ini = "\xEF\xBB\xBF[section]\nproperty=value¹²³";
        std::istringstream stream(ini);

        const IniData ini_data = parse(stream);
        const IniSection& section = ini_data.getSection("section");
        const IniProperty& property = section.getProperty("property");

        EXPECT_EQ(property.getValue(), "value¹²³");
    }

} // namespace ini::test
