#include <gtest/gtest.h>

#include <dflowfm_io/MduDocument.h>
#include "MduSchema.h"

#include "MduTestData.h"

#include <chrono>
#include <filesystem>
#include <ios>
#include <utility>

namespace dflowfm_io::test
{

    // -------------------------------------------------------------------------
    // Fixture
    // -------------------------------------------------------------------------

    class MduDocumentTest : public ::testing::Test
    {
    protected:
        const MduSchema& schema = testSchema();
        MduDocument doc{schema};
        const std::filesystem::path path =
            std::filesystem::temp_directory_path() /
            ("MduDocumentTest_" + std::to_string(std::chrono::steady_clock::now().time_since_epoch().count()) + ".mdu");

        void TearDown() override { std::filesystem::remove(path); }
    };

    // -------------------------------------------------------------------------
    // Constructor
    // -------------------------------------------------------------------------

    TEST_F(MduDocumentTest, Constructor_PopulatesSchemaDefaults)
    {
        EXPECT_EQ(doc.getValue<std::string>("general.fileVersion"), "1.09");
        EXPECT_EQ(doc.getValue<int>("numerics.maxNonLinearIterations"), 100);
        EXPECT_DOUBLE_EQ(doc.getValue<double>("geometry.bedLevUni"), -5.0);
    }

    // -------------------------------------------------------------------------
    // LoadFromString
    // -------------------------------------------------------------------------

    TEST_F(MduDocumentTest, LoadFromString_ValidString_NoErrors)
    {
        const IssueReport report = doc.loadFromString(testMduString());

        EXPECT_FALSE(hasIssue(report, Severity::Error));
    }

    TEST_F(MduDocumentTest, LoadFromString_ValidString_PopulatesValues)
    {
        doc.loadFromString(testMduString());

        EXPECT_EQ(doc.getValue<std::string>("general.fileVersion"), "1.09");
        EXPECT_EQ(doc.getValue<int>("numerics.maxNonLinearIterations"), 100);
        EXPECT_DOUBLE_EQ(doc.getValue<double>("geometry.bedLevUni"), -5.0);
    }

    TEST_F(MduDocumentTest, LoadFromString_EmptyString_ReportsErrorsAndRetainsSchemaDefaults)
    {
        const IssueReport report = doc.loadFromString("");
        EXPECT_TRUE(hasIssue(report, Severity::Error));
        EXPECT_EQ(doc.getValue<int>("numerics.maxNonLinearIterations"), 100);
    }

    TEST_F(MduDocumentTest, LoadFromString_ValidString_OverridesDefaultValues)
    {
        auto ini_data = testIniData();
        ini_data.getSection("general").setPropertyValue("fileVersion", "overriden");
        ini_data.getSection("numerics").setPropertyValue("maxNonLinearIterations", -1212);
        ini_data.getSection("geometry").setPropertyValue("bedLevUni", 32424.22);

        doc.loadFromString(ini::format(ini_data));

        const std::string file_version_key = formatKey("general", "fileVersion");
        const std::string max_iter_key = formatKey("numerics", "maxNonLinearIterations");
        const std::string bed_lev_key = formatKey("geometry", "bedLevUni");

        EXPECT_EQ(doc.getValue<std::string>(file_version_key), "overriden");
        EXPECT_EQ(doc.getValue<int>(max_iter_key), -1212);
        EXPECT_DOUBLE_EQ(doc.getValue<double>(bed_lev_key), 32424.22);
    }

    TEST_F(MduDocumentTest, LoadFromString_ValidString_RetainsDefaultForAbsentProperty)
    {
        auto ini_data = testIniData();
        ini_data.getSection("general").removeAllProperties("fileVersion");
        ini_data.getSection("numerics").removeAllProperties("maxNonLinearIterations");
        ini_data.getSection("geometry").removeAllProperties("bedLevUni");

        doc.loadFromString(ini::format(ini_data));

        const std::string file_version_key = formatKey("general", "fileVersion");
        const std::string max_iter_key = formatKey("numerics", "maxNonLinearIterations");
        const std::string bed_lev_key = formatKey("geometry", "bedLevUni");

        EXPECT_EQ(doc.getValue<std::string>(file_version_key), "1.09");
        EXPECT_EQ(doc.getValue<int>(max_iter_key), 100);
        EXPECT_DOUBLE_EQ(doc.getValue<double>(bed_lev_key), -5.0);
    }

    // -------------------------------------------------------------------------
    // LoadFromFile
    // -------------------------------------------------------------------------

    TEST_F(MduDocumentTest, LoadFromFile_EmptyPath_ThrowsInvalidArgument)
    {
        EXPECT_THROW(doc.loadFromFile(std::filesystem::path{}), std::invalid_argument);
    }

    TEST_F(MduDocumentTest, LoadFromFile_NonExistingPath_ThrowsIosBaseFailure)
    {
        const auto path = std::filesystem::path{"nonexistent_file_xyz.mdu"};

        EXPECT_THROW(doc.loadFromFile(path), std::ios_base::failure);
    }

    // -------------------------------------------------------------------------
    // SaveToString
    // -------------------------------------------------------------------------

    TEST_F(MduDocumentTest, SaveToString_LoadedData_WritesNonEmptyContent)
    {
        doc.loadFromString(testMduString());

        EXPECT_FALSE(doc.saveToString().empty());
    }

    TEST_F(MduDocumentTest, SaveToStringThenLoadFromString_PreservesValues)
    {
        doc.loadFromString(testMduString());
        doc.setValue("numerics.maxNonLinearIterations", 42);
        doc.setValue("geometry.bedLevUni", -12.5);

        MduDocument reader{schema};
        const IssueReport report = reader.loadFromString(doc.saveToString());

        EXPECT_FALSE(hasIssue(report, Severity::Error));
        EXPECT_EQ(reader.getValue<int>("numerics.maxNonLinearIterations"), 42);
        EXPECT_DOUBLE_EQ(reader.getValue<double>("geometry.bedLevUni"), -12.5);
    }

    // -------------------------------------------------------------------------
    // SaveToFile
    // -------------------------------------------------------------------------

    TEST_F(MduDocumentTest, SaveToFile_EmptyPath_ThrowsInvalidArgument)
    {
        EXPECT_THROW(doc.saveToFile(std::filesystem::path{}), std::invalid_argument);
    }

    TEST_F(MduDocumentTest, SaveToFileThenLoadFromFile_FileContent_MatchesStringRoundTrip)
    {
        doc.loadFromString(testMduString());
        doc.setValue("numerics.maxNonLinearIterations", 42);
        doc.saveToFile(path);

        MduDocument reader{schema};
        const IssueReport report = reader.loadFromFile(path);

        EXPECT_FALSE(hasIssue(report, Severity::Error));
        EXPECT_EQ(reader.saveToString(), doc.saveToString());
        EXPECT_EQ(reader.getValue<int>("numerics.maxNonLinearIterations"), 42);
    }

    // -------------------------------------------------------------------------
    // GetValue
    // -------------------------------------------------------------------------

    TEST_F(MduDocumentTest, GetValue_UnknownKey_ThrowsInvalidArgument)
    {
        EXPECT_THROW(doc.getValue<int>("general.nonexistent_xyz"), std::invalid_argument);
    }

    TEST_F(MduDocumentTest, GetValue_ExistingIntProperty_ReturnsDefaultValue)
    {
        const std::string key = formatKey("numerics", "maxNonLinearIterations");

        EXPECT_EQ(doc.getValue<int>(key), 100);
    }

    TEST_F(MduDocumentTest, GetValue_ExistingFloatProperty_ReturnsDefaultValue)
    {
        const std::string key = formatKey("geometry", "bedLevUni");

        EXPECT_DOUBLE_EQ(doc.getValue<double>(key), -5.0);
    }

    TEST_F(MduDocumentTest, GetValue_ExistingStringProperty_ReturnsDefaultValue)
    {
        const std::string key = formatKey("general", "fileVersion");

        EXPECT_EQ(doc.getValue<std::string>(key), "1.09");
    }

    TEST_F(MduDocumentTest, GetValue_ExistingStringEnumProperty_ReturnsDefaultValue)
    {
        const std::string key = formatKey("numerics", "verticalAdvectionType");

        EXPECT_EQ(doc.getValue<StringEnumValue>(key).value, "higherOrderUpwindExplicit");
    }

    TEST_F(MduDocumentTest, GetValue_ExistingIntEnumProperty_ReturnsDefaultValue)
    {
        const std::string key = formatKey("numerics", "vertAdvTypSal");

        EXPECT_EQ(doc.getValue<IntEnumValue>(key).value, 6);
    }

    TEST_F(MduDocumentTest, GetValue_ExistingBoolProperty_ReturnsDefaultValue)
    {
        const std::string key = formatKey("geometry", "useCaching");

        EXPECT_TRUE(doc.getValue<bool>(key));
    }

    TEST_F(MduDocumentTest, GetValue_ExistingPathProperty_ReturnsDefaultValue)
    {
        const std::string key = formatKey("geometry", "netFile");

        EXPECT_EQ(doc.getValue<std::filesystem::path>(key), std::filesystem::path("test_net.nc"));
    }

    TEST_F(MduDocumentTest, GetValue_ExistingPathListProperty_ReturnsDefaultValue)
    {
        const std::string key = formatKey("geometry", "structureFile");

        const auto& value = doc.getValue<std::vector<std::filesystem::path>>(key);

        ASSERT_EQ(value.size(), 1u);
        EXPECT_EQ(value[0], std::filesystem::path("structures.ini"));
    }

    TEST_F(MduDocumentTest, GetValue_ExistingStringListProperty_ReturnsDefaultValue)
    {
        const std::string key = formatKey("geometry", "activeProcesses");

        const auto& value = doc.getValue<std::vector<std::string>>(key);

        ASSERT_EQ(value.size(), 3u);
        EXPECT_EQ(value[0], "Nitrification");
        EXPECT_EQ(value[1], "Denitrification");
        EXPECT_EQ(value[2], "Reaeration");
    }

    TEST_F(MduDocumentTest, GetValue_ExistingFloatListProperty_ReturnsDefaultValue)
    {
        const std::string key = formatKey("geometry", "stretchCoef");

        const auto& value = doc.getValue<std::vector<double>>(key);

        ASSERT_EQ(value.size(), 3u);
        EXPECT_DOUBLE_EQ(value[0], 0.1);
        EXPECT_DOUBLE_EQ(value[1], 0.3);
        EXPECT_DOUBLE_EQ(value[2], 0.6);
    }

    TEST_F(MduDocumentTest, GetValue_ExistingDateTimeProperty_ReturnsDefaultValue)
    {
        const std::string key = formatKey("time", "refDate");

        const auto& value = doc.getValue<std::optional<std::chrono::system_clock::time_point>>(key);

        const auto expected = std::chrono::system_clock::time_point{
            std::chrono::sys_days{std::chrono::year{2000} / std::chrono::month{1} / std::chrono::day{1}}};
        ASSERT_TRUE(value.has_value());
        EXPECT_EQ(value.value(), expected);
    }

    TEST_F(MduDocumentTest, GetValue_DateTimePropertyWithoutDefault_ReturnsNullopt)
    {
        const std::string key = formatKey("time", "startDateTime");

        const auto& value = doc.getValue<std::optional<std::chrono::system_clock::time_point>>(key);

        EXPECT_FALSE(value.has_value());
    }
    // -------------------------------------------------------------------------
    // SetValue
    // -------------------------------------------------------------------------

    TEST_F(MduDocumentTest, SetValue_UnknownKey_ThrowsInvalidArgument)
    {
        EXPECT_THROW(doc.setValue("general.nonexistent_xyz", 42), std::invalid_argument);
    }

    TEST_F(MduDocumentTest, SetValue_StringEnumOutOfRange_ThrowsOutOfRange)
    {
        const std::string key = formatKey("general", "fileType");
        const StringEnumValue out_of_range{"invalid"};

        EXPECT_THROW(doc.setValue(key, out_of_range), std::out_of_range);
    }

    TEST_F(MduDocumentTest, SetValue_IntEnumOutOfRange_ThrowsOutOfRange)
    {
        const std::string key = formatKey("geometry", "layerType");
        const IntEnumValue out_of_range{-1};

        EXPECT_THROW(doc.setValue(key, out_of_range), std::out_of_range);
    }

    TEST_F(MduDocumentTest, SetValue_IntEnumWrappedInValueOutOfRange_ThrowsOutOfRange)
    {
        const std::string key = formatKey("geometry", "layerType");

        EXPECT_THROW(doc.setValue(key, Value{IntEnumValue{-1}}), std::out_of_range);
    }

    TEST_F(MduDocumentTest, SetValue_StringEnumWrappedInValueOutOfRange_ThrowsOutOfRange)
    {
        const std::string key = formatKey("general", "fileType");

        EXPECT_THROW(doc.setValue(key, Value{StringEnumValue{"invalid"}}), std::out_of_range);
    }

    TEST_F(MduDocumentTest, SetValue_ValidIntEnumWrappedInValue_UpdatesData)
    {
        const std::string key = formatKey("geometry", "layerType");

        doc.setValue(key, Value{IntEnumValue{2}});

        EXPECT_EQ(doc.getValue<IntEnumValue>(key).value, 2);
    }

    TEST_F(MduDocumentTest, SetValue_ValidIntValue_UpdatesData)
    {
        const std::string key = formatKey("numerics", "maxNonLinearIterations");

        doc.setValue(key, 99);

        EXPECT_EQ(doc.getValue<int>(key), 99);
    }

    TEST_F(MduDocumentTest, SetValue_ValidFloatValue_UpdatesData)
    {
        const std::string key = formatKey("geometry", "bedLevUni");

        doc.setValue(key, -20.0);

        EXPECT_DOUBLE_EQ(doc.getValue<double>(key), -20.0);
    }

    TEST_F(MduDocumentTest, SetValue_ValidStringValue_UpdatesData)
    {
        const std::string key = formatKey("general", "fileVersion");

        doc.setValue(key, std::string("1.10"));

        EXPECT_EQ(doc.getValue<std::string>(key), "1.10");
    }

    TEST_F(MduDocumentTest, SetValue_ValidStringEnumValue_UpdatesData)
    {
        const std::string key = formatKey("numerics", "verticalAdvectionType");

        doc.setValue(key, StringEnumValue{"centralImplicit"});

        EXPECT_EQ(doc.getValue<StringEnumValue>(key).value, "centralImplicit");
    }

    TEST_F(MduDocumentTest, SetValue_ValidIntEnumValue_UpdatesData)
    {
        const std::string key = formatKey("numerics", "vertAdvTypSal");

        doc.setValue(key, IntEnumValue{4});

        EXPECT_EQ(doc.getValue<IntEnumValue>(key).value, 4);
    }

    TEST_F(MduDocumentTest, SetValue_ValidBoolValue_UpdatesData)
    {
        const std::string key = formatKey("geometry", "useCaching");

        doc.setValue(key, false);

        EXPECT_FALSE(doc.getValue<bool>(key));
    }

    TEST_F(MduDocumentTest, SetValue_ValidPathValue_UpdatesData)
    {
        const std::string key = formatKey("geometry", "netFile");

        doc.setValue(key, std::filesystem::path("other_net.nc"));

        EXPECT_EQ(doc.getValue<std::filesystem::path>(key), std::filesystem::path("other_net.nc"));
    }

    TEST_F(MduDocumentTest, SetValue_ValidPathListValue_UpdatesData)
    {
        const std::string key = formatKey("geometry", "structureFile");
        std::vector<std::filesystem::path> new_value{"a.ini", "b.ini"};

        doc.setValue(key, std::move(new_value));

        const auto& value = doc.getValue<std::vector<std::filesystem::path>>(key);
        ASSERT_EQ(value.size(), 2u);
        EXPECT_EQ(value[0], std::filesystem::path("a.ini"));
        EXPECT_EQ(value[1], std::filesystem::path("b.ini"));
    }

    TEST_F(MduDocumentTest, SetValue_ValidStringListValue_UpdatesData)
    {
        const std::string key = formatKey("geometry", "activeProcesses");
        std::vector<std::string> new_value{"Foo", "Bar"};

        doc.setValue(key, std::move(new_value));

        const auto& value = doc.getValue<std::vector<std::string>>(key);
        ASSERT_EQ(value.size(), 2u);
        EXPECT_EQ(value[0], "Foo");
        EXPECT_EQ(value[1], "Bar");
    }

    TEST_F(MduDocumentTest, SetValue_ValidFloatListValue_UpdatesData)
    {
        const std::string key = formatKey("geometry", "stretchCoef");
        std::vector<double> new_value{0.2, 0.3, 0.5};

        doc.setValue(key, std::move(new_value));

        const auto& value = doc.getValue<std::vector<double>>(key);
        ASSERT_EQ(value.size(), 3u);
        EXPECT_DOUBLE_EQ(value[0], 0.2);
        EXPECT_DOUBLE_EQ(value[1], 0.3);
        EXPECT_DOUBLE_EQ(value[2], 0.5);
    }

    TEST_F(MduDocumentTest, SetValue_ValidDateTimeValue_UpdatesData)
    {
        const std::string key = formatKey("time", "refDate");
        const auto new_value = std::chrono::system_clock::now();

        doc.setValue(key, new_value);

        const auto& actual = doc.getValue<std::optional<std::chrono::system_clock::time_point>>(key);
        ASSERT_TRUE(actual.has_value());
        EXPECT_EQ(actual.value(), new_value);
    }

    TEST_F(MduDocumentTest, SetValue_NulloptDateTimeValue_ClearsData)
    {
        const std::string key = formatKey("time", "refDate");

        doc.setValue(key, std::optional<std::chrono::system_clock::time_point>{std::nullopt});

        const auto& actual = doc.getValue<std::optional<std::chrono::system_clock::time_point>>(key);
        EXPECT_FALSE(actual.has_value());
    }

} // namespace dflowfm_io::test
