#include <gtest/gtest.h>
#include <sstream>
#include <string>

#include "ini/IniData.h"
#include "ini/IniFormatter.h"
#include "ini/IniOptions.h"
#include "ini/IniProperty.h"
#include "ini/IniSection.h"

namespace ini::test
{

    // -------------------------------------------------------------------------
    // Fixtures
    // -------------------------------------------------------------------------

    static IniProperty createProperty(const std::string& key = "property", const std::string& value = "value",
                                      const std::string& comment = "comment")
    {
        return IniProperty(key, value, comment);
    }

    static IniSection createEmptySection() { return IniSection("section"); }

    static IniSection createSection(const std::string& name = "section")
    {
        IniSection section(name);
        section.addProperty(createProperty("property1", "value1"));
        section.addProperty(createProperty("property2", "value2"));
        section.addProperty(createProperty("property3", "value3"));
        return section;
    }

    static IniData createEmptyIniData() { return IniData(); }

    static IniData createIniData(const IniSection& section)
    {
        IniData ini_data;
        ini_data.addSection(section);
        return ini_data;
    }

    static IniData createIniDataWithSingleSection() { return createIniData(createSection()); }

    static IniData createIniDataFromProperty(const std::string& key = "property", const std::string& value = "value",
                                             const std::string& comment = "comment")
    {
        IniSection section = createEmptySection();
        section.addProperty(createProperty(key, value, comment));
        return createIniData(section);
    }

    // -------------------------------------------------------------------------
    // Format - empty
    // -------------------------------------------------------------------------

    TEST(IniFormatterTest, Format_EmptyIniData_ReturnsEmptyString)
    {
        IniData ini_data = createEmptyIniData();

        const std::string ini = format(ini_data);

        EXPECT_EQ(ini, "");
    }

    // -------------------------------------------------------------------------
    // Format - sections
    // -------------------------------------------------------------------------

    TEST(IniFormatterTest, Format_EmptySection_ReturnsFormattedString)
    {
        IniData ini_data = createIniData(createEmptySection());

        const std::string ini = format(ini_data);
        const std::string expected = "[section]\n";

        EXPECT_EQ(ini, expected);
    }

    TEST(IniFormatterTest, Format_SectionWithComments_ReturnsFormattedString)
    {
        IniSection section = createEmptySection();
        section.addComment("comment1");
        section.addComment("comment2");

        IniData ini_data = createIniData(section);

        const std::string ini = format(ini_data);
        const std::string expected =
            "# comment1\n"
            "# comment2\n"
            "[section]\n";

        EXPECT_EQ(ini, expected);
    }

    TEST(IniFormatterTest, Format_SectionWithEmptyComment_WritesEmptyLine)
    {
        IniSection section = createEmptySection();
        section.addComment("comment");
        section.addComment("");

        IniData ini_data = createIniData(section);

        const std::string ini = format(ini_data);
        const std::string expected =
            "# comment\n"
            "\n"
            "[section]\n";

        EXPECT_EQ(ini, expected);
    }

    TEST(IniFormatterTest, Format_SectionWithCommentsAndWriteCommentsIsFalse_ReturnsFormattedString)
    {
        IniSection section = createEmptySection();
        section.addComment("comment1");
        section.addComment("comment2");

        IniData ini_data = createIniData(section);
        IniFormatterOptions options;
        options.write_comments = false;

        const std::string ini = format(ini_data, {}, options);
        const std::string expected = "[section]\n";

        EXPECT_EQ(ini, expected);
    }

    // -------------------------------------------------------------------------
    // Format - empty sections
    // -------------------------------------------------------------------------

    TEST(IniFormatterTest, Format_WriteEmptySectionsIsFalse_SkipsEmptySection)
    {
        IniData ini_data = createIniData(createEmptySection());
        IniFormatterOptions options;
        options.write_empty_sections = false;

        const std::string ini = format(ini_data, {}, options);
        const std::string expected = "";

        EXPECT_EQ(ini, expected);
    }

    TEST(IniFormatterTest, Format_WriteEmptySectionsIsTrue_WritesEmptySection)
    {
        IniData ini_data = createIniData(createEmptySection());
        IniFormatterOptions options;
        options.write_empty_sections = true;

        const std::string ini = format(ini_data, {}, options);
        const std::string expected = "[section]\n";

        EXPECT_EQ(ini, expected);
    }

    // -------------------------------------------------------------------------
    // Format - properties
    // -------------------------------------------------------------------------

    TEST(IniFormatterTest, Format_PropertiesAndComments_ReturnsFormattedString)
    {
        IniData ini_data = createIniDataWithSingleSection();

        const std::string ini = format(ini_data);
        const std::string expected =
            "[section]\n"
            "property1             = value1               # comment\n"
            "property2             = value2               # comment\n"
            "property3             = value3               # comment\n"
            "\n";

        EXPECT_EQ(ini, expected);
    }

    TEST(IniFormatterTest, Format_PropertyAndEmptyComment_SkipsComment)
    {
        IniData ini_data = createIniDataFromProperty("property", "value", "");

        const std::string ini = format(ini_data);
        const std::string expected =
            "[section]\n"
            "property              = value               \n"
            "\n";

        EXPECT_EQ(ini, expected);
    }

    TEST(IniFormatterTest, Format_PropertiesAndCommentsAndWriteCommentsIsFalse_ReturnsFormattedString)
    {
        IniData ini_data = createIniDataWithSingleSection();
        IniFormatterOptions options;
        options.write_comments = false;

        const std::string ini = format(ini_data, {}, options);
        const std::string expected =
            "[section]\n"
            "property1             = value1              \n"
            "property2             = value2              \n"
            "property3             = value3              \n"
            "\n";

        EXPECT_EQ(ini, expected);
    }

    // -------------------------------------------------------------------------
    // Format - properties without value
    // -------------------------------------------------------------------------

    TEST(IniFormatterTest, Format_WritePropertyWithoutValueIsFalse_SkipsEmptyValueProperty)
    {
        IniData ini_data = createIniDataFromProperty("property", "", "");
        IniFormatterOptions options;
        options.write_property_without_value = false;

        const std::string ini = format(ini_data, {}, options);
        const std::string expected =
            "[section]\n"
            "\n";

        EXPECT_EQ(ini, expected);
    }

    TEST(IniFormatterTest, Format_WritePropertyWithoutValueIsTrue_WritesEmptyValueProperty)
    {
        IniData ini_data = createIniDataFromProperty("property", "", "");
        IniFormatterOptions options;
        options.write_property_without_value = true;

        const std::string ini = format(ini_data, {}, options);
        const std::string expected =
            "[section]\n"
            "property              =                     \n"
            "\n";

        EXPECT_EQ(ini, expected);
    }

    // -------------------------------------------------------------------------
    // Format - property formatting
    // -------------------------------------------------------------------------

    TEST(IniFormatterTest, Format_WithPropertyFormattingConfigured_ReturnsFormattedString)
    {
        IniData ini_data = createIniDataWithSingleSection();
        IniFormatterOptions options;
        options.property_indentation_level = 4;
        options.property_key_width = 10;
        options.property_value_width = 10;
        options.property_assignment_padding = 1;
        options.property_comment_padding = 1;

        const std::string ini = format(ini_data, {}, options);
        const std::string expected =
            "[section]\n"
            "    property1  = value1     # comment\n"
            "    property2  = value2     # comment\n"
            "    property3  = value3     # comment\n"
            "\n";

        EXPECT_EQ(ini, expected);
    }

    TEST(IniFormatterTest, Format_PropertyKeyExceedsKeyWidth_CompensatesValueWidth)
    {
        IniSection section = createEmptySection();
        section.addProperty(createProperty("short", "value1", "comment1"));
        section.addProperty(createProperty("averylongkey", "value2", "comment2"));
        section.addProperty(createProperty("medium", "value3", "comment3"));

        IniData ini_data = createIniData(section);
        IniFormatterOptions options;
        options.property_key_width = 10;
        options.property_value_width = 10;
        options.property_assignment_padding = 1;
        options.property_comment_padding = 1;

        const std::string ini = format(ini_data, {}, options);
        const std::string expected =
            "[section]\n"
            "short      = value1     # comment1\n"
            "averylongkey = value2   # comment2\n"
            "medium     = value3     # comment3\n"
            "\n";

        EXPECT_EQ(ini, expected);
    }

    TEST(IniFormatterTest, Format_WithEmptySpacePropertyFormattingConfigured_ReturnsFormattedString)
    {
        IniData ini_data = createIniDataWithSingleSection();
        IniFormatterOptions options = IniFormatterOptions::emptySpace();

        const std::string ini = format(ini_data, {}, options);
        const std::string expected =
            "[section]\n"
            "property1=value1#comment\n"
            "property2=value2#comment\n"
            "property3=value3#comment\n"
            "\n";

        EXPECT_EQ(ini, expected);
    }

    // -------------------------------------------------------------------------
    // Format - special characters
    // -------------------------------------------------------------------------

    class IniFormatterSpecialCharactersTest : public ::testing::TestWithParam<std::pair<std::string, std::string>>
    {
    };

    TEST_P(IniFormatterSpecialCharactersTest, Format_PropertyWithSpecialCharacters_ReturnsFormattedString)
    {
        auto [key, value] = GetParam();
        IniData ini_data = createIniDataFromProperty(key, value, "");

        const std::string ini = format(ini_data);

        EXPECT_TRUE(ini.find(key) != std::string::npos) << "Expected key '" << key << "' in:\n" << ini;
        EXPECT_TRUE(ini.find(value) != std::string::npos) << "Expected value '" << value << "' in:\n" << ini;
    }

    INSTANTIATE_TEST_SUITE_P(IniFormatterTest, IniFormatterSpecialCharactersTest,
                             ::testing::Values(std::make_pair("property-1", "value-1"),
                                               std::make_pair("property\\1", "value\\1"),
                                               std::make_pair("property¹²³", "value¹²³"),
                                               std::make_pair("p][r[o]p][e[]rt[y", "v][a[l]u][e[]")));

    // -------------------------------------------------------------------------
    // Format - scheme
    // -------------------------------------------------------------------------

    TEST(IniFormatterTest, Format_WithIniSchemeConfigured_ReturnsFormattedString)
    {
        IniData ini_data = createIniDataWithSingleSection();

        IniScheme scheme;
        scheme.comment_delimiter = ';';
        scheme.section_start_delimiter = '<';
        scheme.section_end_delimiter = '>';
        scheme.property_assignment_delimiter = ':';

        const std::string ini = format(ini_data, scheme);
        const std::string expected =
            "<section>\n"
            "property1             : value1               ; comment\n"
            "property2             : value2               ; comment\n"
            "property3             : value3               ; comment\n"
            "\n";

        EXPECT_EQ(ini, expected);
    }

    // -------------------------------------------------------------------------
    // Format - stream
    // -------------------------------------------------------------------------

    TEST(IniFormatterTest, Format_EmptyIniData_WritesEmptyStringToStream)
    {
        IniData ini_data = createEmptyIniData();

        std::ostringstream oss;
        format(ini_data, oss);

        EXPECT_EQ(oss.str(), "");
    }

    TEST(IniFormatterTest, Format_SectionWithPropertiesAndComments_WritesToStream)
    {
        IniData ini_data = createIniDataWithSingleSection();

        std::ostringstream oss;
        format(ini_data, oss);

        const std::string expected =
            "[section]\n"
            "property1             = value1               # comment\n"
            "property2             = value2               # comment\n"
            "property3             = value3               # comment\n"
            "\n";

        EXPECT_EQ(oss.str(), expected);
    }

    TEST(IniFormatterTest, Format_FormatToStreamAndFormatToString_ReturnSameResult)
    {
        IniData ini_data = createIniDataWithSingleSection();

        const std::string from_string = format(ini_data);

        std::ostringstream oss;
        format(ini_data, oss);

        EXPECT_EQ(from_string, oss.str());
    }

} // namespace ini::test
