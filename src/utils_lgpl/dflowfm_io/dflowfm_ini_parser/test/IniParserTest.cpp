#include <gtest/gtest.h>
#include <format>
#include <sstream>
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
        const IniData iniData = Parse("");

        EXPECT_TRUE(iniData.GetSections().empty());
    }

    TEST(IniParserTest, Parse_EmptyLinesString_ReturnsIniDataWithoutSections)
    {
        const IniData iniData = Parse("\n\n");

        EXPECT_TRUE(iniData.GetSections().empty());
    }

    // -------------------------------------------------------------------------
    // Parse - sections
    // -------------------------------------------------------------------------

    class IniParserValidSectionFormatTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserValidSectionFormatTest, Parse_ValidSectionFormat_IniDataHasSection)
    {
        const IniData iniData = Parse(GetParam());

        EXPECT_TRUE(iniData.HasSection("section"));
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserValidSectionFormatTest,
                             ::testing::Values("[section]", " [section] ", "\t[section]\t"));

    TEST(IniParserTest, Parse_SectionWithNullChar_IniDataHasSection)
    {
        using namespace std::string_literals;
        const std::string ini = "[section\0]"s;

        const IniData iniData = Parse(ini);

        EXPECT_TRUE(iniData.HasSection("section"));
    }

    class IniParserSpecialCharactersSectionNameTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserSpecialCharactersSectionNameTest, Parse_SpecialCharactersInSectionName_IniDataHasSection)
    {
        const std::string sectionName = GetParam();

        const IniData iniData = Parse("[" + sectionName + "]");

        EXPECT_TRUE(iniData.HasSection(sectionName));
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
                    Parse(GetParam());
                }
                catch (const std::format_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 1: invalid INI-formatted text.");
                    throw;
                }
            },
            std::format_error);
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
                    Parse(GetParam());
                }
                catch (const std::format_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 1: section name cannot be empty.");
                    throw;
                }
            },
            std::format_error);
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserEmptySectionNameTest, ::testing::Values("[]", "[ ]", "[\t\t]"));

    class IniParserDuplicateSectionNamesTest : public ::testing::TestWithParam<std::pair<std::string, std::string>>
    {
    };

    TEST_P(IniParserDuplicateSectionNamesTest,
           Parse_DuplicateSectionNamesAndAllowDuplicateSectionsIsFalse_ThrowsFormatError)
    {
        IniParserOptions options;
        options.allowDuplicateSections = false;

        const auto& [firstName, secondName] = GetParam();
        const std::string ini = std::format("[{}]\n[{}]", firstName, secondName);
        const std::string expectedError = std::format("Error on line 2: duplicate section with name '{}'.", secondName);

        EXPECT_THROW(
            {
                try
                {
                    Parse(ini, {}, options);
                }
                catch (const std::format_error& ex)
                {
                    EXPECT_STREQ(ex.what(), expectedError.c_str());
                    throw;
                }
            },
            std::format_error);
    }

    TEST_P(IniParserDuplicateSectionNamesTest,
           Parse_DuplicateSectionNamesAndAllowDuplicateSectionsIsTrue_IniDataHasMultipleSections)
    {
        IniParserOptions options;
        options.allowDuplicateSections = true;

        const auto& [firstName, secondName] = GetParam();
        const std::string ini = std::format("[{}]\n[{}]", firstName, secondName);

        const IniData iniData = Parse(ini, {}, options);

        EXPECT_EQ(iniData.GetSections().size(), 2);
        ASSERT_TRUE(iniData.HasSection(firstName));
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserDuplicateSectionNamesTest,
                             ::testing::Values(std::make_pair("section", "section"),
                                               std::make_pair("Section", "SECTION")));

    TEST(IniParserTest, Parse_MultipleSections_SectionsHaveLineNumbers)
    {
        const std::string ini = "[section1]\n[section2]";

        const IniData iniData = Parse(ini);

        ASSERT_TRUE(iniData.HasSection("section1"));
        ASSERT_TRUE(iniData.HasSection("section2"));

        const IniSection& section1 = iniData.GetSection("section1");
        const IniSection& section2 = iniData.GetSection("section2");

        EXPECT_EQ(section1.GetLineNumber(), 1);
        EXPECT_EQ(section2.GetLineNumber(), 2);
    }

    // -------------------------------------------------------------------------
    // Parse - section comments
    // -------------------------------------------------------------------------

    class IniParserSectionWithCommentFormatTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserSectionWithCommentFormatTest, Parse_SectionWithCommentFormat_IniDataHasSection)
    {
        const IniData iniData = Parse(GetParam());

        EXPECT_TRUE(iniData.HasSection("section"));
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
                    Parse(ini);
                }
                catch (const std::format_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 1: invalid INI-formatted text.");
                    throw;
                }
            },
            std::format_error);
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserInvalidCommentDelimiterTest,
                             ::testing::Values('!', '*', ';', ':', '-'));

    class IniParserSectionCommentLineTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserSectionCommentLineTest, Parse_SectionWithCommentLine_SectionHasComment)
    {
        const std::string ini = GetParam() + "\n[section]";

        const IniData iniData = Parse(ini);
        const IniSection& section = iniData.GetSection("section");

        ASSERT_EQ(section.GetComments().size(), 1);
        EXPECT_EQ(section.GetComments()[0], "section comment");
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

        const IniData iniData = Parse(ini);
        const IniSection& section = iniData.GetSection("section");

        ASSERT_EQ(section.GetComments().size(), 1);
        EXPECT_EQ(section.GetComments()[0], "");
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserEmptySectionCommentTest, ::testing::Values("", " ", "\t"));

    TEST(IniParserTest, Parse_SectionWithCommentLineAndParseCommentsIsFalse_SectionCommentsIsEmpty)
    {
        IniParserOptions options;
        options.parseComments = false;

        const std::string ini = "# section comment\n[section]";

        const IniData iniData = Parse(ini, {}, options);
        const IniSection& section = iniData.GetSection("section");

        EXPECT_TRUE(section.GetComments().empty());
    }

    TEST(IniParserTest, Parse_SectionWithInlineComment_SectionCommentsIsEmpty)
    {
        const IniData iniData = Parse("[section] # inline comment");
        const IniSection& section = iniData.GetSection("section");

        EXPECT_TRUE(section.GetComments().empty());
    }

    TEST(IniParserTest, Parse_MultipleSectionsWithCommentLines_EachSectionHasOwnComments)
    {
        const std::string ini = "# comment 1\n[section1]\n# comment 2\n# comment 3\n[section2]\n[section3]";

        const IniData iniData = Parse(ini);
        const IniSection& section1 = iniData.GetSection("section1");
        const IniSection& section2 = iniData.GetSection("section2");
        const IniSection& section3 = iniData.GetSection("section3");

        EXPECT_EQ(section1.GetComments(), std::vector<std::string>{"comment 1"});
        EXPECT_EQ(section2.GetComments(), (std::vector<std::string>{"comment 2", "comment 3"}));
        EXPECT_TRUE(section3.GetComments().empty());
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

        const IniData iniData = Parse(ini);
        const IniSection& section = iniData.GetSection("section");

        ASSERT_TRUE(section.HasProperty("property"));
        const IniProperty& property = section.GetProperty("property");

        EXPECT_EQ(property.GetValue(), "value");
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserValidPropertyFormatTest,
                             ::testing::Values("property=value", " property = value", "\tproperty\t=\tvalue"));

    class IniParserSpecialCharactersPropertyKeyTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserSpecialCharactersPropertyKeyTest, Parse_SpecialCharactersInPropertyKey_SectionHasProperty)
    {
        const std::string propertyKey = GetParam();
        const std::string ini = "[section]\n" + propertyKey + "=value";

        const IniData iniData = Parse(ini);
        const IniSection& section = iniData.GetSection("section");

        ASSERT_TRUE(section.HasProperty(propertyKey));
        const IniProperty& property = section.GetProperty(propertyKey);

        EXPECT_EQ(property.GetValue(), "value");
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserSpecialCharactersPropertyKeyTest,
                             ::testing::Values("_property_1", ".property_1", "-property_1", "property_1", "property-1",
                                               "property~1", "property*1", "property.1", "property\\1",
                                               "property²", "p][r[o]p][e[]rt[y"));

    TEST(IniParserTest, Parse_PropertyWithNullChar_SectionHasProperty)
    {
        using namespace std::string_literals;
        const std::string ini = "[section]\nprop\0erty=val\0ue"s;

        const IniData iniData = Parse(ini);
        const IniSection& section = iniData.GetSection("section");

        ASSERT_TRUE(section.HasProperty("property"));
        const IniProperty& property = section.GetProperty("property");

        EXPECT_EQ(property.GetValue(), "value");
    }

    TEST(IniParserTest, Parse_PropertyWithoutSection_ThrowsFormatError)
    {
        EXPECT_THROW(
            {
                try
                {
                    Parse("property = value");
                }
                catch (const std::format_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 1: properties must be defined within a section.");
                    throw;
                }
            },
            std::format_error);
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
                    Parse(ini);
                }
                catch (const std::format_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 2: property key cannot be empty.");
                    throw;
                }
            },
            std::format_error);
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
                    Parse(ini);
                }
                catch (const std::format_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 2: property key cannot contain spaces.");
                    throw;
                }
            },
            std::format_error);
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
        options.allowPropertyKeysWithSpaces = true;

        const std::string propertyKey = GetParam();
        const std::string ini = "[section]\n" + propertyKey + "=value";

        std::string normalizedKey = propertyKey;
        std::replace(normalizedKey.begin(), normalizedKey.end(), '\t', ' ');

        const IniData iniData = Parse(ini, {}, options);
        const IniSection& section = iniData.GetSection("section");

        ASSERT_TRUE(section.HasProperty(normalizedKey));
        const IniProperty& property = section.GetProperty(normalizedKey);

        EXPECT_EQ(property.GetValue(), "value");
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
        options.allowDuplicateProperties = false;

        const auto& [firstKey, secondKey] = GetParam();
        const std::string ini = std::format("[section]\n{}=value1\n{}=value2", firstKey, secondKey);
        const std::string expectedError = std::format("Error on line 3: duplicate property with key '{}'.", secondKey);

        EXPECT_THROW(
            {
                try
                {
                    Parse(ini, {}, options);
                }
                catch (const std::format_error& ex)
                {
                    EXPECT_STREQ(ex.what(), expectedError.c_str());
                    throw;
                }
            },
            std::format_error);
    }

    TEST_P(IniParserDuplicatePropertyKeysTest,
           Parse_DuplicatePropertyKeysAndAllowDuplicatePropertiesIsTrue_SectionHasProperties)
    {
        IniParserOptions options;
        options.allowDuplicateProperties = true;

        const auto& [firstKey, secondKey] = GetParam();
        const std::string ini = std::format("[section]\n{}=value1\n{}=value2", firstKey, secondKey);

        const IniData iniData = Parse(ini, {}, options);
        const IniSection& section = iniData.GetSection("section");

        EXPECT_EQ(section.GetProperties().size(), 2);
        ASSERT_TRUE(section.HasProperty(firstKey));
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserDuplicatePropertyKeysTest,
                             ::testing::Values(std::make_pair("property", "property"),
                                               std::make_pair("Property", "PROPERTY")));

    TEST(IniParserTest, Parse_MultipleProperties_PropertiesHaveLineNumbers)
    {
        const std::string ini = "[section]\nproperty1=value1\nproperty2=value2";

        const IniData iniData = Parse(ini);
        const IniSection& section = iniData.GetSection("section");

        ASSERT_TRUE(section.HasProperty("property1"));
        ASSERT_TRUE(section.HasProperty("property2"));

        const IniProperty& property1 = section.GetProperty("property1");
        const IniProperty& property2 = section.GetProperty("property2");

        EXPECT_EQ(property1.GetLineNumber(), 2);
        EXPECT_EQ(property2.GetLineNumber(), 3);
    }

    TEST(IniParserTest, Parse_PropertyWithoutValue_PropertyHasEmptyValue)
    {
        const std::string ini = "[section]\nproperty=";

        const IniData iniData = Parse(ini);
        const IniSection& section = iniData.GetSection("section");

        ASSERT_TRUE(section.HasProperty("property"));
        const IniProperty& property = section.GetProperty("property");

        EXPECT_TRUE(property.GetValue().empty());
    }

    class IniParserSpecialCharactersPropertyValueTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserSpecialCharactersPropertyValueTest, Parse_SpecialCharactersInPropertyValue_SectionHasProperty)
    {
        const std::string propertyValue = GetParam();
        const std::string ini = "[section]\nproperty=" + propertyValue;

        const IniData iniData = Parse(ini);
        const IniSection& section = iniData.GetSection("section");

        ASSERT_TRUE(section.HasProperty("property"));

        const IniProperty& property = section.GetProperty("property");

        EXPECT_EQ(property.GetValue(), propertyValue);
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

        const IniData iniData = Parse(ini);
        const IniSection& section = iniData.GetSection("section");

        ASSERT_TRUE(section.HasProperty("property"));
        const IniProperty& property = section.GetProperty("property");

        EXPECT_EQ(property.GetValue(), "value");
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserPropertyWithCommentFormatTest,
                             ::testing::Values("property=value # inline comment", "property=value\t#\tinline comment",
                                               "property=value # a = b", "# block comment\nproperty=value",
                                               "# a = b\nproperty=value"));

    TEST(IniParserTest, Parse_AssignmentOnlyInInlineComment_ThrowsFormatError)
    {
        EXPECT_THROW(Parse("[section]\nproperty#note=value"), std::format_error);
    }

    TEST(IniParserTest, Parse_PropertyWithCommentLines_CommentLinesAreIgnored)
    {
        const std::string ini = "[section]\n# property comment 1\n# property comment 2\nkey=value";

        const IniData iniData = Parse(ini);
        const IniSection& section = iniData.GetSection("section");
        const IniProperty& property = section.GetProperty("key");

        EXPECT_TRUE(section.GetComments().empty());
        EXPECT_TRUE(property.GetComment().empty());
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
                    Parse(ini);
                }
                catch (const std::format_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 3: invalid INI-formatted text.");
                    throw;
                }
            },
            std::format_error);
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserPropertyInvalidCommentDelimiterTest,
                             ::testing::Values('!', '*', ';', ':'));

    TEST(IniParserTest, Parse_PropertyWithInlineComment_PropertyHasComment)
    {
        const std::string ini = "[section]\nproperty=value # inline comment";

        const IniData iniData = Parse(ini);
        const IniSection& section = iniData.GetSection("section");
        const IniProperty& property = section.GetProperty("property");

        EXPECT_EQ(property.GetComment(), "inline comment");
    }

    TEST(IniParserTest, Parse_PropertyWithInlineCommentAndParseCommentsIsFalse_PropertyCommentIsEmpty)
    {
        IniParserOptions options;
        options.parseComments = false;

        const std::string ini = "[section]\nproperty=value # inline comment";

        const IniData iniData = Parse(ini, {}, options);
        const IniSection& section = iniData.GetSection("section");
        const IniProperty& property = section.GetProperty("property");

        EXPECT_TRUE(property.GetComment().empty());
    }

    class IniParserPropertyEmptyValueAndCommentTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniParserPropertyEmptyValueAndCommentTest,
           Parse_PropertyWithEmptyValueAndComment_PropertyValueAndCommentIsEmpty)
    {
        const std::string ini = "[section]\nproperty=#" + GetParam();

        const IniData iniData = Parse(ini);
        const IniSection& section = iniData.GetSection("section");
        const IniProperty& property = section.GetProperty("property");

        EXPECT_TRUE(property.GetValue().empty());
        EXPECT_TRUE(property.GetComment().empty());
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
        options.allowMultiLineValues = true;

        IniScheme scheme;
        const char delimiter = GetParam();
        scheme.multiLineValueDelimiter = delimiter;

        const std::string ini = "[section]\nproperty=value1 " + std::string(1, delimiter) + "\nvalue2 " +
                                std::string(1, delimiter) + "\nvalue3";

        const IniData iniData = Parse(ini, scheme, options);
        const IniSection& section = iniData.GetSection("section");
        const IniProperty& property = section.GetProperty("property");

        EXPECT_EQ(property.GetValue(), "value1\nvalue2\nvalue3");
    }

    INSTANTIATE_TEST_SUITE_P(IniParserTest, IniParserMultiLineValueTest, ::testing::Values('-', '^', '$', '&', '\\'));

    TEST(IniParserTest, Parse_PropertyWithMultiLineValueWithoutDelimiter_PropertyHasMultiLineValue)
    {
        IniParserOptions options;
        options.allowMultiLineValues = true;

        IniScheme scheme;
        scheme.multiLineValueDelimiter = std::nullopt;

        const std::string ini = "[section]\nproperty=value1\nvalue2\nvalue3";

        const IniData iniData = Parse(ini, scheme, options);
        const IniSection& section = iniData.GetSection("section");
        const IniProperty& property = section.GetProperty("property");

        EXPECT_EQ(property.GetValue(), "value1\nvalue2\nvalue3");
    }

    TEST(IniParserTest, Parse_PropertyMultiLineValueWithoutDelimiterAndDelimiterConfigured_ThrowsFormatError)
    {
        IniParserOptions options;
        options.allowMultiLineValues = true;

        const std::string ini = "[section]\nproperty=value1\nvalue2";

        EXPECT_THROW(
            {
                try
                {
                    Parse(ini, {}, options);
                }
                catch (const std::format_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 3: invalid INI-formatted text.");
                    throw;
                }
            },
            std::format_error);
    }

    TEST(IniParserTest, Parse_MultiLineValueWithoutProperty_ThrowsFormatError)
    {
        IniParserOptions options;
        options.allowMultiLineValues = true;

        const std::string ini = "[section]\nvalue1 \\\nvalue2 \\\nvalue3";

        EXPECT_THROW(
            {
                try
                {
                    Parse(ini, {}, options);
                }
                catch (const std::format_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 2: invalid INI-formatted text.");
                    throw;
                }
            },
            std::format_error);
    }

    TEST(IniParserTest, Parse_PropertyWithMultiLineValueAndAllowMultiLineValuesIsFalse_ThrowsFormatError)
    {
        IniParserOptions options;
        options.allowMultiLineValues = false;

        const std::string ini = "[section]\nproperty=value1 \\\nvalue2 \\\nvalue3";

        EXPECT_THROW(
            {
                try
                {
                    Parse(ini, {}, options);
                }
                catch (const std::format_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 2: multi-line values are not allowed.");
                    throw;
                }
            },
            std::format_error);
    }

    TEST(IniParserTest, Parse_PropertyWithMultiLineValueAndContinuationAfterSection_ThrowsFormatError)
    {
        IniParserOptions options;
        options.allowMultiLineValues = true;

        const std::string ini = "[section]\nproperty=value1 \\\n[section2]\nvalue2";

        EXPECT_THROW(
            {
                try
                {
                    Parse(ini, {}, options);
                }
                catch (const std::format_error& ex)
                {
                    EXPECT_STREQ(ex.what(), "Error on line 4: invalid INI-formatted text.");
                    throw;
                }
            },
            std::format_error);
    }

    TEST(IniParserTest, Parse_PropertyWithMultiLineValueAndCommentLines_CommentLinesAreIgnored)
    {
        IniParserOptions options;
        options.allowMultiLineValues = true;

        const std::string ini =
            "[section]\nproperty=value1 \\\n# value comment 1\nvalue2 \\\n# value comment 2\nvalue3";

        const IniData iniData = Parse(ini, {}, options);
        const IniSection& section = iniData.GetSection("section");
        const IniProperty& property = section.GetProperty("property");

        EXPECT_TRUE(section.GetComments().empty());
        EXPECT_TRUE(property.GetComment().empty());
        EXPECT_EQ(property.GetValue(), "value1\nvalue2\nvalue3");
    }

    TEST(IniParserTest, Parse_PropertyWithMultiLineValueAndInlineComment_PropertyHasComment)
    {
        IniParserOptions options;
        options.allowMultiLineValues = true;

        const std::string ini = "[section]\nproperty=value1 \\ # comment1\nvalue2 \\ # comment2\nvalue3 # comment3";

        const IniData iniData = Parse(ini, {}, options);
        const IniSection& section = iniData.GetSection("section");
        const IniProperty& property = section.GetProperty("property");

        EXPECT_EQ(property.GetComment(), "comment1\ncomment2\ncomment3");
        EXPECT_EQ(property.GetValue(), "value1\nvalue2\nvalue3");
    }

    TEST(IniParserTest, Parse_PropertyWithMultiLineValueAndAssignmentInContinuationComment_PropertyHasComment)
    {
        IniParserOptions options;
        options.allowMultiLineValues = true;

        const std::string ini = "[section]\nproperty=value1 \\\nvalue2 # note = text\nnext=value3";
        const IniData iniData = Parse(ini, {}, options);
        const IniSection& section = iniData.GetSection("section");
        const IniProperty& property = section.GetProperty("property");

        EXPECT_EQ(property.GetValue(), "value1\nvalue2");
        EXPECT_EQ(property.GetComment(), "note = text");
        EXPECT_EQ(section.GetProperty("next").GetValue(), "value3");
    }

    TEST(IniParserTest, Parse_PropertyWithMultiLineValueAndInlineCommentAndParseCommentsIsFalse_PropertyCommentIsEmpty)
    {
        IniParserOptions options;
        options.allowMultiLineValues = true;
        options.parseComments = false;

        const std::string ini = "[section]\nproperty=value1 \\ # comment1\nvalue2 \\ # comment2\nvalue3 # comment3";

        const IniData iniData = Parse(ini, {}, options);
        const IniSection& section = iniData.GetSection("section");
        const IniProperty& property = section.GetProperty("property");

        EXPECT_TRUE(property.GetComment().empty());
    }

    // -------------------------------------------------------------------------
    // Parse - custom scheme
    // -------------------------------------------------------------------------

    TEST(IniParserTest, Parse_WithIniSchemeConfigured_ReturnsExpectedIniData)
    {
        IniParserOptions options;
        options.allowMultiLineValues = true;

        IniScheme scheme;
        scheme.sectionStartDelimiter = '<';
        scheme.sectionEndDelimiter = '>';
        scheme.propertyAssignmentDelimiter = ':';
        scheme.commentDelimiter = ';';
        scheme.multiLineValueDelimiter = '-';

        const std::string ini = "<section>\nproperty1:value1 - ; comment1\nvalue2 ; comment2";

        const IniData iniData = Parse(ini, scheme, options);

        IniData expected;
        IniSection section("section");
        section.SetLineNumber(1);
        IniProperty property("property1", "value1\nvalue2", "comment1\ncomment2");
        property.SetLineNumber(2);
        section.AddProperty(property);
        expected.AddSection(std::move(section));

        EXPECT_EQ(iniData, expected);
    }

    TEST(IniParserTest, Parse_AssignmentInContinuationCommentWithCustomScheme_ContinuesProperty)
    {
        IniParserOptions options;
        options.allowMultiLineValues = true;

        IniScheme scheme;
        scheme.propertyAssignmentDelimiter = ':';
        scheme.commentDelimiter = ';';

        const std::string ini = "[section]\nproperty:value1 \\\nvalue2 ; note: text\nnext:value3";
        const IniData iniData = Parse(ini, scheme, options);
        const IniSection& section = iniData.GetSection("section");
        const IniProperty& property = section.GetProperty("property");

        EXPECT_EQ(property.GetValue(), "value1\nvalue2");
        EXPECT_EQ(property.GetComment(), "note: text");
        EXPECT_EQ(section.GetProperty("next").GetValue(), "value3");
    }

    // -------------------------------------------------------------------------
    // Parse - stream
    // -------------------------------------------------------------------------

    TEST(IniParserTest, Parse_ValidStream_KeepsStreamOpen)
    {
        std::istringstream stream("");
        Parse(stream);

        EXPECT_FALSE(stream.bad());
    }

    TEST(IniParserTest, Parse_AnsiEncodedTextWithUnicodeCharacters_ReadsFromStream)
    {
        const std::string ini = "[section]\nproperty1=value¹²³";
        std::istringstream stream(ini);

        const IniData iniData = Parse(stream);
        const IniSection& section = iniData.GetSection("section");
        const IniProperty& property = section.GetProperty("property1");

        EXPECT_EQ(property.GetValue(), "value¹²³");
    }

    TEST(IniParserTest, Parse_Utf8BomEncodedTextWithUnicodeCharacters_ReadsFromStream)
    {
        const std::string ini = "\xEF\xBB\xBF[section]\nproperty=value¹²³";
        std::istringstream stream(ini);

        const IniData iniData = Parse(stream);
        const IniSection& section = iniData.GetSection("section");
        const IniProperty& property = section.GetProperty("property");

        EXPECT_EQ(property.GetValue(), "value¹²³");
    }

} // namespace ini::test