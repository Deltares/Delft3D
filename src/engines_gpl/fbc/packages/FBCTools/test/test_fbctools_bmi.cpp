#include "bmi.h"

#include <boost/filesystem.hpp>
#include <gtest/gtest.h>

#include <fstream>
#include <string>
#include <utility>
#include <vector>

namespace fs = boost::filesystem;

namespace
{
class FbcBmiInitialization : public testing::Test
{
protected:
    void SetUp() override
    {
        const auto candidate = fs::temp_directory_path() / fs::unique_path("fbc-bmi-%%%%-%%%%-%%%%");
        ASSERT_TRUE(fs::create_directory(candidate));
        directory = candidate;
        messages.clear();
        BMI::set_logger(recordMessage);
    }

    void TearDown() override
    {
        BMI::set_logger(nullptr);
        if (!directory.empty())
        {
            boost::system::error_code error;
            fs::remove_all(directory, error);
            EXPECT_FALSE(error) << error.message();
        }
    }

    void writeSettings(const char* content)
    {
        std::ofstream settings((directory / "settings.json").string());
        settings << content;
        settings.close();
        ASSERT_TRUE(settings);
    }

    void expectInitializationError(const fs::path& file, const char* detail)
    {
        EXPECT_NE(BMI::initialize(directory.string().c_str()), 0);
        ASSERT_EQ(messages.size(), 1u);
        EXPECT_EQ(messages.front().first, BMI::ERRORS);
        const auto& text = messages.front().second;
        EXPECT_NE(text.find(file.string()), std::string::npos) << text;
        EXPECT_NE(text.find(detail), std::string::npos) << text;
    }

    fs::path directory;

private:
    static void BMI_CALLCONV recordMessage(BMI::Level level, const char* text) { messages.emplace_back(level, text); }

    inline static std::vector<std::pair<BMI::Level, std::string>> messages;
};

TEST_F(FbcBmiInitialization, MissingSettingsNamesExpectedFile)
{
    expectInitializationError(directory / "settings.json", "Check that the RTC input directory");
}

TEST_F(FbcBmiInitialization, MalformedSettingsReportsParseError)
{
    ASSERT_NO_FATAL_FAILURE(writeSettings("{invalid"));
    expectInitializationError(directory / "settings.json", "expected key string");
}

TEST_F(FbcBmiInitialization, MissingSettingsKeyNamesRequiredKey)
{
    ASSERT_NO_FATAL_FAILURE(writeSettings(R"({"xmlDir":"xml"})"));
    expectInitializationError(directory / "settings.json", "schemaDir");
}

TEST_F(FbcBmiInitialization, MissingSchemaNamesExpectedFile)
{
    ASSERT_NO_FATAL_FAILURE(writeSettings(R"({"schemaDir":"xsd","xmlDir":"xml"})"));
    ASSERT_TRUE(fs::create_directory(directory / "xml"));
    expectInitializationError(directory / "xsd" / "pi_diag.xsd", "file not found");
}

TEST_F(FbcBmiInitialization, InvalidRuntimeXmlIncludesParserDetail)
{
    ASSERT_NO_FATAL_FAILURE(writeSettings(R"({"schemaDir":"xsd","xmlDir":"xml"})"));
    fs::copy(FBC_TEST_SCHEMA_DIR, directory / "xsd", fs::copy_options::recursive);
    ASSERT_TRUE(fs::create_directory(directory / "xml"));
    const auto runtimeConfig = directory / "xml" / "rtcRuntimeConfig.xml";
    std::ofstream xml(runtimeConfig.string());
    xml << "<invalid";
    xml.close();
    ASSERT_TRUE(xml);

    expectInitializationError(runtimeConfig, "rtcRuntimeConfig.xml:1:");
}
} // namespace
