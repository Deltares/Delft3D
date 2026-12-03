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

TEST_F(FbcBmi, MissingSettingsReportsExpectedPath)
{
    EXPECT_NE(BMI::initialize(directory.string().c_str()), 0);
    expectError((directory / "settings.json").string(), "Check that the RTC input directory");
}

TEST_F(FbcBmi, MalformedSettingsReportsParseError)
{
    ASSERT_NO_FATAL_FAILURE(writeSettings("{invalid"));
    EXPECT_NE(BMI::initialize(directory.string().c_str()), 0);
    expectError("RTC initialization failed:", "expected key string");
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

TEST_F(FbcBmi, RejectsDoubleInitializationWithoutDisruptingActiveModel)
{
    fs::copy(FBC_TEST_EXAMPLE_DIR, directory, fs::copy_options::recursive);
    ASSERT_EQ(BMI::initialize(directory.string().c_str()), 0);

    EXPECT_NE(BMI::initialize(directory.string().c_str()), 0);
    expectError("RTC initialization failed:", "already initialized");

    const double input = 1.0;
    BMI::set_var("input_ObservationPoint01_water_level", &input);
    BMI::set_var("input_ObservationPoint01_water_level*", &input);
    EXPECT_EQ(BMI::update(-1.0), 0);

    EXPECT_EQ(BMI::finalize(), 0);
}
} // namespace
