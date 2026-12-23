#include <gtest/gtest.h>

#include <sstream>
#include <stdexcept>

#include "ini/IniFile.h"

namespace ini::tests
{

    // ============================================================
    // Load (path)
    // ============================================================

    TEST(IniFileTest, Load_EmptyPath_ThrowsInvalidArgument) { EXPECT_THROW(load(""), std::invalid_argument); }

    TEST(IniFileTest, Load_NonExistentFile_ThrowsFailure)
    {
        EXPECT_THROW(load("/nonexistent/path/test.ini"), std::ios_base::failure);
    }

    // ============================================================
    // Load (stream)
    // ============================================================

    TEST(IniFileTest, Load_FailedStream_ThrowsFailure)
    {
        std::istringstream stream;
        stream.setstate(std::ios::failbit);
        EXPECT_THROW(load(stream), std::ios_base::failure);
    }

    TEST(IniFileTest, Load_EmptyStream_ReturnsEmptyData)
    {
        std::istringstream stream("");
        const IniData data = load(stream);

        EXPECT_TRUE(data.getSections().empty());
    }

    TEST(IniFileTest, Load_ValidStream_PopulatesSection)
    {
        std::istringstream stream("[general]\n");
        const IniData data = load(stream);

        EXPECT_TRUE(data.hasSection("general"));
    }

    TEST(IniFileTest, Load_ValidStream_PopulatesProperty)
    {
        std::istringstream stream("[general]\nkey=value\n");
        const IniData data = load(stream);

        const IniSection& section = data.getSection("general");

        EXPECT_TRUE(section.hasProperty("key"));
        EXPECT_EQ(section.getProperty("key").getValue(), "value");
    }

    TEST(IniFileTest, Load_MultipleSections_PopulatesAllSections)
    {
        std::istringstream stream("[general]\n[physics]\n[numerics]\n");
        const IniData data = load(stream);

        EXPECT_TRUE(data.hasSection("general"));
        EXPECT_TRUE(data.hasSection("physics"));
        EXPECT_TRUE(data.hasSection("numerics"));
    }

    TEST(IniFileTest, Load_CalledTwice_ReturnsIndependentData)
    {
        std::istringstream first("[general]\n");
        std::istringstream second("[physics]\n");
        const IniData first_data = load(first);
        const IniData second_data = load(second);

        EXPECT_TRUE(first_data.hasSection("general"));
        EXPECT_FALSE(first_data.hasSection("physics"));
        EXPECT_FALSE(second_data.hasSection("general"));
        EXPECT_TRUE(second_data.hasSection("physics"));
    }

    TEST(IniFileTest, Load_DuplicateSectionsNotAllowed_ThrowsFailure)
    {
        std::istringstream stream("[general]\n[general]\n");

        IniFileOptions options;
        options.parser_options.allow_duplicate_sections = false;

        EXPECT_THROW(load(stream, options), std::runtime_error);
    }

    // ============================================================
    // Save (path)
    // ============================================================

    TEST(IniFileTest, Save_EmptyPath_ThrowsInvalidArgument)
    {
        EXPECT_THROW(save("", IniData{}), std::invalid_argument);
    }

    TEST(IniFileTest, Save_NonExistentDirectory_ThrowsFailure)
    {
        EXPECT_THROW(save("/nonexistent/path/test.ini", IniData{}), std::ios_base::failure);
    }

    // ============================================================
    // Save (stream)
    // ============================================================

    TEST(IniFileTest, Save_FailedStream_ThrowsFailure)
    {
        std::ostringstream stream;
        stream.setstate(std::ios::failbit);
        EXPECT_THROW(save(stream, IniData{}), std::ios_base::failure);
    }

    TEST(IniFileTest, Save_WithSection_WritesSection)
    {
        std::ostringstream stream;
        IniData data;
        data.addSection("general");

        save(stream, data);

        EXPECT_NE(stream.str().find("[general]"), std::string::npos);
    }

    TEST(IniFileTest, Save_WithSectionAndProperty_WritesSectionAndProperty)
    {
        std::ostringstream stream;
        IniData data;
        auto& section = data.addSection("general");
        section.addProperty("key", "value");

        save(stream, data);

        const std::string content = stream.str();

        EXPECT_NE(content.find("[general]"), std::string::npos);
        EXPECT_NE(content.find("key"), std::string::npos);
        EXPECT_NE(content.find("value"), std::string::npos);
    }

    // ============================================================
    // Round-trip
    // ============================================================

    TEST(IniFileTest, SaveThenLoad_EmptyData_RoundTrips)
    {
        std::stringstream stream;
        save(stream, IniData{});
        const IniData data = load(stream);

        EXPECT_TRUE(data.getSections().empty());
    }

    TEST(IniFileTest, SaveThenLoad_SingleSection_RoundTrips)
    {
        std::stringstream stream;
        IniData original;
        original.addSection("general");
        save(stream, original);

        const IniData data = load(stream);

        EXPECT_TRUE(data.hasSection("general"));
    }

    TEST(IniFileTest, SaveThenLoad_SectionWithProperty_RoundTrips)
    {
        std::stringstream stream;
        IniData original;
        auto& section = original.addSection("general");
        section.addProperty("key", "value");
        save(stream, original);

        const IniData data = load(stream);

        EXPECT_TRUE(data.hasSection("general"));
        EXPECT_TRUE(data.getSection("general").hasProperty("key"));
        EXPECT_EQ(data.getSection("general").getProperty("key").getValue(), "value");
    }

} // namespace ini::tests
