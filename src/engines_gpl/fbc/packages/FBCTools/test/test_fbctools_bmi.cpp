#include "bmi.h"

#include <boost/filesystem.hpp>
#include <gtest/gtest.h>

#include <fstream>
#include <iterator>
#include <string>
#include <utility>
#include <vector>

namespace fs = boost::filesystem;

namespace
{
class FbcBmi : public testing::Test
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
        expectError(file.string(), detail);
    }

    void expectError(const std::string& context, const char* detail)
    {
        ASSERT_EQ(messages.size(), 1u);
        EXPECT_EQ(messages.front().first, BMI::ERRORS);
        const auto& text = messages.front().second;
        EXPECT_NE(text.find(context), std::string::npos) << text;
        EXPECT_NE(text.find(detail), std::string::npos) << text;
    }

    fs::path directory;

private:
    static void BMI_CALLCONV recordMessage(BMI::Level level, const char* text) { messages.emplace_back(level, text); }

    inline static std::vector<std::pair<BMI::Level, std::string>> messages;
};

TEST_F(FbcBmi, MissingSettingsNamesExpectedFile)
{
    expectInitializationError(directory / "settings.json", "Check that the RTC input directory");
}

TEST_F(FbcBmi, MalformedSettingsReportsParseError)
{
    ASSERT_NO_FATAL_FAILURE(writeSettings("{invalid"));
    expectInitializationError(directory / "settings.json", "expected key string");
}

TEST_F(FbcBmi, MissingSettingsKeyNamesRequiredKey)
{
    ASSERT_NO_FATAL_FAILURE(writeSettings(R"({"xmlDir":"xml"})"));
    expectInitializationError(directory / "settings.json", "schemaDir");
}

TEST_F(FbcBmi, MissingSchemaNamesExpectedFile)
{
    ASSERT_NO_FATAL_FAILURE(writeSettings(R"({"schemaDir":"xsd","xmlDir":"xml"})"));
    ASSERT_TRUE(fs::create_directory(directory / "xml"));
    expectInitializationError(directory / "xsd" / "pi_diag.xsd", "file not found");
}

TEST_F(FbcBmi, RetryAfterFailedInitializationStartsFreshDiagnostics)
{
    for (const auto* attempt : {"first", "second"})
    {
        const auto module = directory / attempt;
        ASSERT_TRUE(fs::create_directories(module / "xml"));
        std::ofstream settings((module / "settings.json").string());
        settings << R"({"schemaDir":"xsd","xmlDir":"xml"})";
        settings.close();
        ASSERT_TRUE(settings);

        ASSERT_NE(BMI::initialize(module.string().c_str()), 0);
        std::ifstream diagnostics((module / "xml" / "diag.xml").string());
        ASSERT_TRUE(diagnostics.is_open()) << attempt;
        const std::string contents{std::istreambuf_iterator<char>(diagnostics), {}};
        EXPECT_NE(contents.find((module / "xsd" / "pi_diag.xsd").string()), std::string::npos);
        if (module.filename() == "second")
        {
            EXPECT_EQ(contents.find((directory / "first").string()), std::string::npos);
        }
    }
}

TEST_F(FbcBmi, InvalidRuntimeXmlIncludesParserDetail)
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

TEST_F(FbcBmi, UpdateBeforeInitializationReportsError)
{
    EXPECT_NE(BMI::update(-1.0), 0);
    expectError("RTC update failed:", "not initialized");
}

TEST_F(FbcBmi, FinalizeBeforeInitializationReportsError)
{
    EXPECT_NE(BMI::finalize(), 0);
    expectError("RTC finalization failed:", "not initialized");
}
} // namespace
