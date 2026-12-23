#include <gtest/gtest.h>

#include "MduSchema.h"

#include "MduConversion.h"
#include "MduTestData.h"

namespace dflowfm_io::test
{

    // -------------------------------------------------------------------------
    // Fixture
    // -------------------------------------------------------------------------

    class MduConversionTest : public ::testing::Test
    {
    protected:
        const MduSchema& schema = testSchema();
    };

    // -------------------------------------------------------------------------
    // Convert IniData → MduData — fully compliant input
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ToMduData_FullyCompliantInput_ReportHasNoErrors)
    {
        ini::IniData ini_data = testIniData();

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_FALSE(hasIssue(report, Severity::Error));
    }

    TEST_F(MduConversionTest, ToMduData_FullyCompliantInput_ReportHasNoWarnings)
    {
        ini::IniData ini_data = testIniData();

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_FALSE(hasIssue(report, Severity::Warning));
    }

    TEST_F(MduConversionTest, ToMduData_FullyCompliantInput_MduDataIsNotEmpty)
    {
        ini::IniData ini_data = testIniData();

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_FALSE(mdu_data.empty());
    }

    // -------------------------------------------------------------------------
    // Convert IniData → MduData — validation issues forwarded to report
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ToMduData_MissingRequiredProperty_ReportHasError)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("general").removeAllProperties("fileVersion");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Error));
        const Issue* error = firstIssue(report, Severity::Error);
        ASSERT_NE(error, nullptr);
        EXPECT_NE(error->message.find("general"), std::string::npos);
        EXPECT_NE(error->message.find("fileVersion"), std::string::npos);
    }

    TEST_F(MduConversionTest, ToMduData_UnknownProperty_ReportHasWarning)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("general").addProperty("unknownProperty_XYZ", "value");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Warning));
        const Issue* warning = firstIssue(report, Severity::Warning);
        ASSERT_NE(warning, nullptr);
        EXPECT_NE(warning->message.find("general"), std::string::npos);
        EXPECT_NE(warning->message.find("unknownProperty_XYZ"), std::string::npos);
    }

    TEST_F(MduConversionTest, ToMduData_OptionalPropertyValueIsEmpty_ReportHasInfo)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("geometry").setPropertyValue("useCaching", "");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Info));
        const Issue* info = firstIssue(report, Severity::Info);
        ASSERT_NE(info, nullptr);
        EXPECT_NE(info->message.find("geometry"), std::string::npos);
        EXPECT_NE(info->message.find("useCaching"), std::string::npos);
    }

    TEST_F(MduConversionTest, ToMduData_MissingOptionalProperty_ReportHasDebug)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("geometry").removeAllProperties("useCaching");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Debug));
        const Issue* debug = firstIssue(report, Severity::Debug);
        ASSERT_NE(debug, nullptr);
        EXPECT_NE(debug->message.find("geometry"), std::string::npos);
        EXPECT_NE(debug->message.find("useCaching"), std::string::npos);
    }

    // -------------------------------------------------------------------------
    // Convert IniData → MduData — invalid property value
    // -------------------------------------------------------------------------

    struct InvalidValueTarget
    {
        std::string type;
        std::string section;
        std::string key;
        std::string value = "##invalid##";
    };

    void PrintTo(const InvalidValueTarget& target, std::ostream* os) { *os << target.section << "." << target.key; }

    class MduDataConverterInvalidValueTest : public MduConversionTest,
                                             public ::testing::WithParamInterface<InvalidValueTarget>
    {
    };

    TEST_P(MduDataConverterInvalidValueTest, ToMduData_InvalidValue_ReportHasError)
    {
        const auto& target = GetParam();

        ini::IniData ini_data = testIniData();
        ini_data.getSection(target.section).setPropertyValue(target.key, target.value);

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Error));
        const Issue* error = firstIssue(report, Severity::Error);
        ASSERT_NE(error, nullptr);
        EXPECT_NE(error->message.find(target.type), std::string::npos);
        EXPECT_NE(error->message.find(target.section), std::string::npos);
        EXPECT_NE(error->message.find(target.key), std::string::npos);
    }

    INSTANTIATE_TEST_SUITE_P(
        MduConversionTest, MduDataConverterInvalidValueTest,
        // Note: String and Path types are excluded because any raw string is a valid value for those types.
        ::testing::Values(InvalidValueTarget{"integer", "numerics", "maxNonLinearIterations"},
                          InvalidValueTarget{"float", "geometry", "bedLevUni"},
                          InvalidValueTarget{"integer (0 or 1)", "geometry", "useCaching"},
                          InvalidValueTarget{"Supported values", "general", "fileType"},
                          InvalidValueTarget{"Supported values", "numerics", "timeStepType"},
                          InvalidValueTarget{"datetime", "time", "tStart"},
                          InvalidValueTarget{"list of floats (separated by whitespace)", "geometry", "stretchCoef"},
                          InvalidValueTarget{"list of paths (separated by whitespace or semicolon)", "geometry",
                                             "structureFile", "\"my structures.ini"}),
        [](const ::testing::TestParamInfo<InvalidValueTarget>& info) {
            std::string name = info.param.section + "_" + info.param.key;
            std::replace(name.begin(), name.end(), '.', '_');
            return name;
        });

    struct EnumErrorMessageTarget
    {
        std::string section;
        std::string key;
    };

    void PrintTo(const EnumErrorMessageTarget& target, std::ostream* os) { *os << target.section << "." << target.key; }

    class MduDataConverterEnumErrorMessageTest : public MduConversionTest,
                                                 public ::testing::WithParamInterface<EnumErrorMessageTarget>
    {
    };

    TEST_P(MduDataConverterEnumErrorMessageTest, ToMduData_InvalidEnumValue_ErrorMessageContainsAllEnumValues)
    {
        const auto& target = GetParam();

        const auto* target_property = schema.findProperty(target.section, target.key);
        ASSERT_NE(target_property, nullptr);

        ini::IniData ini_data = testIniData();
        ini_data.getSection(target.section).setPropertyValue(target.key, "##invalid##");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Error));
        const Issue* error = firstIssue(report, Severity::Error);
        ASSERT_NE(error, nullptr);
        for (const auto& ev : target_property->enum_values)
            EXPECT_NE(error->message.find(ev.value), std::string::npos)
                << "Expected enum value \"" << ev.value << "\" in error message";
    }

    INSTANTIATE_TEST_SUITE_P(MduConversionTest, MduDataConverterEnumErrorMessageTest,
                             ::testing::Values(EnumErrorMessageTarget{"numerics", "verticalAdvectionType"},
                                               EnumErrorMessageTarget{"numerics", "timeStepType"}),
                             [](const ::testing::TestParamInfo<EnumErrorMessageTarget>& info) {
                                 return info.param.section + "_" + info.param.key;
                             });

    TEST_F(MduConversionTest, ToMduData_InvalidDateTimeValue_ErrorMessageContainsExpectedFormat)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("time").setPropertyValue("tStart", "##invalid##");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Error));
        const Issue* error = firstIssue(report, Severity::Error);
        ASSERT_NE(error, nullptr);
        EXPECT_NE(error->message.find("yyyymmddhhmmss"), std::string::npos)
            << "Expected date/time format \"yyyymmddhhmmss\" in error message";
    }

    TEST_F(MduConversionTest, ToMduData_InvalidDateValue_ErrorMessageContainsExpectedFormat)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("time").setPropertyValue("refDate", "##invalid##");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Error));
        const Issue* error = firstIssue(report, Severity::Error);
        ASSERT_NE(error, nullptr);
        EXPECT_NE(error->message.find("yyyymmdd"), std::string::npos)
            << "Expected date format \"yyyymmdd\" in error message";
    }

    // -------------------------------------------------------------------------
    // Convert IniData → MduData — absent property with default falls back to schema default
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ToMduData_AbsentIntPropertyWithDefault_UsesCorrectDefaultValue)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("numerics").removeAllProperties("maxNonLinearIterations");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        const std::string key = formatKey("numerics", "maxNonLinearIterations");
        EXPECT_TRUE(mdu_data.hasValue(key));
        EXPECT_EQ(mdu_data.getValueAs<int>(key), 100);
    }

    TEST_F(MduConversionTest, ToMduData_AbsentFloatPropertyWithDefault_UsesCorrectDefaultValue)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("geometry").removeAllProperties("bedLevUni");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        const std::string key = formatKey("geometry", "bedLevUni");
        EXPECT_TRUE(mdu_data.hasValue(key));
        EXPECT_DOUBLE_EQ(mdu_data.getValueAs<double>(key), -5.0);
    }

    TEST_F(MduConversionTest, ToMduData_AbsentEnumPropertyWithDefault_UsesCorrectDefaultValue)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("numerics").removeAllProperties("verticalAdvectionType");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        const std::string key = formatKey("numerics", "verticalAdvectionType");
        EXPECT_TRUE(mdu_data.hasValue(key));
        EXPECT_EQ(mdu_data.getValueAs<StringEnumValue>(key).value, "higherOrderUpwindExplicit");
    }

    // -------------------------------------------------------------------------
    // Convert IniData → MduData — obsolete sections, properties and enum values are skipped
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ToMduData_ObsoleteSection_PropertiesOmittedFromMduData)
    {
        ini::IniData ini_data = testIniData();
        auto& section = ini_data.addSection("model");
        section.addProperty("program", "D-Flow FM");
        section.addProperty("mduFormatVersion", "1.09");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_FALSE(mdu_data.hasValue(formatKey("model", "program")))
            << "Property from obsolete section should be omitted: model.program";
        EXPECT_FALSE(mdu_data.hasValue(formatKey("model", "mduFormatVersion")))
            << "Property from obsolete section should be omitted: model.mduFormatVersion";
    }

    TEST_F(MduConversionTest, ToMduData_ObsoleteProperty_PropertyOmittedFromMduData)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("numerics").addProperty("qhRelax", 0.05);

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        const std::string key = formatKey("numerics", "qhRelax");
        EXPECT_FALSE(mdu_data.hasValue(key));
    }

    TEST_F(MduConversionTest, ToMduData_ObsoletePropertyValue_ObsoleteValueSkippedAndDefaultValueUsedInstead)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("geometry").setPropertyValue("layerType", 4);

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        const std::string key = formatKey("geometry", "layerType");
        // The obsolete value (4) is skipped, so the schema default value (1) is used instead.
        EXPECT_TRUE(mdu_data.hasValue(key));
        EXPECT_EQ(mdu_data.getValueAs<IntEnumValue>(key).value, 1);
    }

    // -------------------------------------------------------------------------
    // Convert IniData → MduData — deprecated sections, properties and enum values are converted
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ToMduData_DeprecatedSection_PropertiesPresentInMduData)
    {
        ini::IniData ini_data = testIniData();
        auto& section = ini_data.addSection("sediment");
        section.addProperty("nrOfSedFractions", 2);

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        const std::string key = formatKey("sediment", "nrOfSedFractions");
        EXPECT_TRUE(mdu_data.hasValue(key))
            << "Property from deprecated section should still be converted: sediment.nrOfSedFractions";
        EXPECT_EQ(mdu_data.getValueAs<int>(key), 2);
    }

    TEST_F(MduConversionTest, ToMduData_DeprecatedProperty_PropertyPresentInMduData)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("numerics").setPropertyValue("vertAdvTypSal", 6);

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        const std::string key = formatKey("numerics", "vertAdvTypSal");
        EXPECT_TRUE(mdu_data.hasValue(key)) << "Deprecated property should still be converted: numerics.vertAdvTypSal";
        EXPECT_EQ(mdu_data.getValueAs<IntEnumValue>(key).value, 6);
    }

    TEST_F(MduConversionTest, ToMduData_DeprecatedEnumValue_PropertyPresentInMduData)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("geometry").setPropertyValue("layerType", 3);

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        const std::string key = formatKey("geometry", "layerType");
        EXPECT_TRUE(mdu_data.hasValue(key));
        EXPECT_EQ(mdu_data.getValueAs<IntEnumValue>(key).value, 3);
    }

    // -------------------------------------------------------------------------
    // Convert IniData → MduData — valid property values per type
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ToMduData_ValidStringValue_ConvertsSuccessfully)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("general").setPropertyValue("fileVersion", "some_string");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_FALSE(hasIssue(report, Severity::Error));
        const std::string key = formatKey("general", "fileVersion");
        EXPECT_TRUE(mdu_data.hasValue(key));
        EXPECT_EQ(mdu_data.getValueAs<std::string>(key), "some_string");
    }

    TEST_F(MduConversionTest, ToMduData_ValidIntValue_ConvertsSuccessfully)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("numerics").setPropertyValue("maxNonLinearIterations", "42");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_FALSE(hasIssue(report, Severity::Error));
        const std::string key = formatKey("numerics", "maxNonLinearIterations");
        EXPECT_TRUE(mdu_data.hasValue(key));
        EXPECT_EQ(mdu_data.getValueAs<int>(key), 42);
    }

    TEST_F(MduConversionTest, ToMduData_ValidFloatValue_ConvertsSuccessfully)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("geometry").setPropertyValue("bedLevUni", "3.14");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_FALSE(hasIssue(report, Severity::Error));
        const std::string key = formatKey("geometry", "bedLevUni");
        EXPECT_TRUE(mdu_data.hasValue(key));
        EXPECT_DOUBLE_EQ(mdu_data.getValueAs<double>(key), 3.14);
    }

    TEST_F(MduConversionTest, ToMduData_ValidIntBoolValue_ConvertsSuccessfully)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("geometry").setPropertyValue("useCaching", "1");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_FALSE(hasIssue(report, Severity::Error));
        const std::string key = formatKey("geometry", "useCaching");
        EXPECT_TRUE(mdu_data.hasValue(key));
        EXPECT_TRUE(mdu_data.getValueAs<bool>(key));
    }

    TEST_F(MduConversionTest, ToMduData_ValidPathValue_ConvertsSuccessfully)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("geometry").setPropertyValue("netFile", "some/path/file.nc");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_FALSE(hasIssue(report, Severity::Error));
        const std::string key = formatKey("geometry", "netFile");
        EXPECT_TRUE(mdu_data.hasValue(key));
        EXPECT_EQ(mdu_data.getValueAs<std::filesystem::path>(key), std::filesystem::path("some/path/file.nc"));
    }

    TEST_F(MduConversionTest, ToMduData_ValidStringEnumValue_ConvertsSuccessfully)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("numerics").setPropertyValue("verticalAdvectionType", "higherOrderUpwindExplicit");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_FALSE(hasIssue(report, Severity::Error));
        const std::string key = formatKey("numerics", "verticalAdvectionType");
        EXPECT_TRUE(mdu_data.hasValue(key));
        EXPECT_EQ(mdu_data.getValueAs<StringEnumValue>(key).value, "higherOrderUpwindExplicit");
    }

    TEST_F(MduConversionTest, ToMduData_ValidIntEnumValue_ConvertsSuccessfully)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("numerics").setPropertyValue("timeStepType", 2);

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_FALSE(hasIssue(report, Severity::Error));
        const std::string key = formatKey("numerics", "timeStepType");
        EXPECT_TRUE(mdu_data.hasValue(key));
        EXPECT_EQ(mdu_data.getValueAs<IntEnumValue>(key).value, 2);
    }

    TEST_F(MduConversionTest, ToMduData_ValidPathListValue_ConvertsSuccessfully)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("geometry").setPropertyValue("structureFile", "path/a.nc path/b.nc path/c.nc");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_FALSE(hasIssue(report, Severity::Error));
        const std::string key = formatKey("geometry", "structureFile");
        EXPECT_TRUE(mdu_data.hasValue(key));
        const auto& paths = mdu_data.getValueAs<std::vector<std::filesystem::path>>(key);
        ASSERT_EQ(paths.size(), 3);
        EXPECT_EQ(paths[0], std::filesystem::path("path/a.nc"));
        EXPECT_EQ(paths[1], std::filesystem::path("path/b.nc"));
        EXPECT_EQ(paths[2], std::filesystem::path("path/c.nc"));
    }

    TEST_F(MduConversionTest, ToMduData_ValidStringListValue_ConvertsSuccessfully)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("geometry").setPropertyValue("activeProcesses", "proc1 proc2 proc3");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_FALSE(hasIssue(report, Severity::Error));
        const std::string key = formatKey("geometry", "activeProcesses");
        EXPECT_TRUE(mdu_data.hasValue(key));
        const auto& paths = mdu_data.getValueAs<std::vector<std::string>>(key);
        ASSERT_EQ(paths.size(), 3);
        EXPECT_EQ(paths[0], "proc1");
        EXPECT_EQ(paths[1], "proc2");
        EXPECT_EQ(paths[2], "proc3");
    }

    TEST_F(MduConversionTest, ToMduData_ValidFloatListValue_ConvertsSuccessfully)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("geometry").setPropertyValue("stretchCoef", "1.0 2.0 3.0");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_FALSE(hasIssue(report, Severity::Error));
        const std::string key = formatKey("geometry", "stretchCoef");
        EXPECT_TRUE(mdu_data.hasValue(key));
        const auto& values = mdu_data.getValueAs<std::vector<double>>(key);
        ASSERT_EQ(values.size(), 3);
        EXPECT_DOUBLE_EQ(values[0], 1.0);
        EXPECT_DOUBLE_EQ(values[1], 2.0);
        EXPECT_DOUBLE_EQ(values[2], 3.0);
    }

    TEST_F(MduConversionTest, ToMduData_ValidDateTimeValue_ConvertsSuccessfully)
    {
        ini::IniData ini_data = testIniData();
        ini_data.getSection("time").setPropertyValue("tStart", "20230115120000");

        const auto [mdu_data, report] = conversion::toMduData(ini_data, schema);

        EXPECT_FALSE(hasIssue(report, Severity::Error));
        const std::string key = formatKey("time", "tStart");
        EXPECT_TRUE(mdu_data.hasValue(key));
        const auto expected =
            std::chrono::sys_days{std::chrono::year{2023} / std::chrono::January / std::chrono::day{15}} +
            std::chrono::hours{12};
        const auto& actual = mdu_data.getValueAs<std::optional<std::chrono::system_clock::time_point>>(key);
        ASSERT_TRUE(actual.has_value());
        EXPECT_EQ(actual.value(), expected);
    }

    // -------------------------------------------------------------------------
    // Convert MduData → IniData — fully compliant input
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ToIniData_FullyCompliantInput_ReturnsNonEmptyIniData)
    {
        MduData mdu_data = testMduData();

        const ini::IniData ini_data = conversion::toIniData(mdu_data, schema);

        EXPECT_FALSE(ini_data.getSections().empty());
    }

    TEST_F(MduConversionTest, ToIniData_FullyCompliantInput_AllPropertiesPresentInIniData)
    {
        MduData mdu_data = testMduData();

        const ini::IniData ini_data = conversion::toIniData(mdu_data, schema);

        mdu_data.visitKeyValuePairs([&](std::string_view key, const Value& value) {
            const auto [section_name, property_key] = splitKey(std::string(key));

            ASSERT_TRUE(ini_data.hasSection(section_name)) << "Missing section for MduData entry: " << section_name;

            EXPECT_TRUE(ini_data.getSection(section_name).hasProperty(property_key))
                << "Missing property for MduData entry: " << section_name << "." << property_key;
        });
    }

    TEST_F(MduConversionTest, ToIniData_FullyCompliantInput_PropertiesInSchemaOrder)
    {
        MduData mdu_data = testMduData();

        const ini::IniData ini_data = conversion::toIniData(mdu_data, schema);

        std::size_t previous_index = 0;
        for (const auto& section : ini_data.getSections())
        {
            const auto schema_it = std::find_if(schema.sections().begin(), schema.sections().end(),
                                                [&](const auto& s) { return s.name == section.getName(); });
            ASSERT_NE(schema_it, schema.sections().end());
            const std::size_t schema_index = std::distance(schema.sections().begin(), schema_it);
            EXPECT_GE(schema_index, previous_index) << "Section out of schema order: " << section.getName();
            previous_index = schema_index;

            std::size_t previous_property_index = 0;
            for (const auto& property : section.getProperties())
            {
                const auto prop_it = std::find_if(schema_it->properties.begin(), schema_it->properties.end(),
                                                  [&](const auto& p) { return p.key == property.getKey(); });
                ASSERT_NE(prop_it, schema_it->properties.end())
                    << "Property not in schema: " << section.getName() << "." << property.getKey();
                const std::size_t property_index = std::distance(schema_it->properties.begin(), prop_it);
                EXPECT_GE(property_index, previous_property_index)
                    << "Property out of schema order: " << section.getName() << "." << property.getKey();
                previous_property_index = property_index;
            }
        }
    }

    // -------------------------------------------------------------------------
    // Convert MduData → IniData — obsolete sections, properties and values are omitted
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ToIniData_ObsoleteSection_OmittedFromIniData)
    {
        const MduData mdu_data = testMduData();

        const ini::IniData ini_data = conversion::toIniData(mdu_data, schema);

        EXPECT_FALSE(ini_data.hasSection("model"));
    }

    TEST_F(MduConversionTest, ToIniData_ObsoleteProperty_OmittedFromIniData)
    {
        const MduData mdu_data = testMduData();

        const ini::IniData ini_data = conversion::toIniData(mdu_data, schema);

        ASSERT_TRUE(ini_data.hasSection("numerics"));
        EXPECT_FALSE(ini_data.getSection("numerics").hasProperty("qhRelax"));
    }

    TEST_F(MduConversionTest, ToIniData_ObsoleteEnumValue_OmittedFromIniData)
    {
        std::unordered_map<std::string, Value> entries = schema.defaultValues();
        entries[formatKey("geometry", "layerType")] = IntEnumValue{4};
        const MduData mdu_data(std::move(entries));

        const ini::IniData ini_data = conversion::toIniData(mdu_data, schema);

        ASSERT_TRUE(ini_data.hasSection("geometry"));
        EXPECT_FALSE(ini_data.getSection("geometry").hasProperty("layerType"));
    }

    // -------------------------------------------------------------------------
    // Convert MduData → IniData — comments
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ToIniData_FullyCompliantInput_SectionsHaveNoCommentBlock)
    {
        MduData mdu_data = testMduData();

        const ini::IniData ini_data = conversion::toIniData(mdu_data, schema);

        for (const auto& section : ini_data.getSections())
            EXPECT_TRUE(section.getComments().empty()) << "Unexpected comment block on section: " << section.getName();
    }

    TEST_F(MduConversionTest, ToIniData_FullyCompliantInput_AllPropertiesHaveComment)
    {
        MduData mdu_data = testMduData();

        const ini::IniData ini_data = conversion::toIniData(mdu_data, schema);

        for (const auto& section : ini_data.getSections())
            for (const auto& property : section.getProperties())
                EXPECT_TRUE(property.hasComment())
                    << "Property missing comment: " << section.getName() << "." << property.getKey();
    }

    // -------------------------------------------------------------------------
    // Round-trip: IniData → MduData → IniData
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, RoundTrip_IniToMduToIni_PropertyValuesPreserved)
    {
        const ini::IniData original = testIniData();

        const auto [mdu_data, report] = conversion::toMduData(original, schema);
        ASSERT_FALSE(hasIssue(report, Severity::Error));

        const ini::IniData round_tripped = conversion::toIniData(mdu_data, schema);

        for (const auto& section_schema : schema.sections())
        {
            if (!original.hasSection(section_schema.name)) continue;

            ASSERT_TRUE(round_tripped.hasSection(section_schema.name))
                << "Missing section after round-trip: " << section_schema.name;

            const auto& original_section = original.getSection(section_schema.name);
            const auto& round_tripped_section = round_tripped.getSection(section_schema.name);

            for (const auto& prop_schema : section_schema.properties)
            {
                if (!original_section.hasProperty(prop_schema.key)) continue;

                ASSERT_TRUE(round_tripped_section.hasProperty(prop_schema.key))
                    << "Missing property after round-trip: " << section_schema.name << "." << prop_schema.key;

                EXPECT_EQ(original_section.getProperty(prop_schema.key).getValue(),
                          round_tripped_section.getProperty(prop_schema.key).getValue())
                    << "Value changed in round-trip: " << section_schema.name << "." << prop_schema.key;
            }
        }
    }

    // -------------------------------------------------------------------------
    // ValueFromString — String
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ValueFromString_String_ReturnsCorrectValue)
    {
        auto schema = makePropertySchema(ValueType::String);
        auto result = conversion::valueFromString(schema, "hello");

        EXPECT_EQ(std::get<std::string>(result), "hello");
    }

    // -------------------------------------------------------------------------
    // ValueFromString — Int
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ValueFromString_Int_ReturnsCorrectValue)
    {
        auto schema = makePropertySchema(ValueType::Int);
        auto result = conversion::valueFromString(schema, "42");

        EXPECT_EQ(std::get<int>(result), 42);
    }

    TEST_F(MduConversionTest, ValueFromString_Int_InvalidValue_ThrowsInvalidArgument)
    {
        auto schema = makePropertySchema(ValueType::Int);

        EXPECT_THROW(conversion::valueFromString(schema, "not_an_int"), std::invalid_argument);
    }

    // -------------------------------------------------------------------------
    // ValueFromString — Float
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ValueFromString_Float_ReturnsCorrectValue)
    {
        auto schema = makePropertySchema(ValueType::Float);
        auto result = conversion::valueFromString(schema, "3.14");

        EXPECT_DOUBLE_EQ(std::get<double>(result), 3.14);
    }

    TEST_F(MduConversionTest, ValueFromString_Float_FortranExponent_ReturnsCorrectValue)
    {
        auto schema = makePropertySchema(ValueType::Float);
        auto result = conversion::valueFromString(schema, "1.0d-3");

        EXPECT_DOUBLE_EQ(std::get<double>(result), 1.0e-3);
    }

    TEST_F(MduConversionTest, ValueFromString_Float_InvalidValue_ThrowsInvalidArgument)
    {
        auto schema = makePropertySchema(ValueType::Float);

        EXPECT_THROW(conversion::valueFromString(schema, "not_a_float"), std::invalid_argument);
    }

    // -------------------------------------------------------------------------
    // ValueFromString — IntBool
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ValueFromString_IntBool_Zero_ReturnsFalse)
    {
        auto schema = makePropertySchema(ValueType::IntBool);
        auto result = conversion::valueFromString(schema, "0");

        EXPECT_EQ(std::get<bool>(result), false);
    }

    TEST_F(MduConversionTest, ValueFromString_IntBool_One_ReturnsTrue)
    {
        auto schema = makePropertySchema(ValueType::IntBool);
        auto result = conversion::valueFromString(schema, "1");

        EXPECT_EQ(std::get<bool>(result), true);
    }

    TEST_F(MduConversionTest, ValueFromString_IntBool_InvalidValue_ThrowsInvalidArgument)
    {
        auto schema = makePropertySchema(ValueType::IntBool);

        EXPECT_THROW(conversion::valueFromString(schema, "not_a_bool"), std::invalid_argument);
    }

    // -------------------------------------------------------------------------
    // ValueFromString — Path
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ValueFromString_Path_ReturnsCorrectValue)
    {
        auto schema = makePropertySchema(ValueType::Path);
        auto result = conversion::valueFromString(schema, "some/path/file.txt");

        EXPECT_EQ(std::get<std::filesystem::path>(result), std::filesystem::path("some/path/file.txt"));
    }

    // -------------------------------------------------------------------------
    // ValueFromString — DateTime
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ValueFromString_DateTime_CompactDateTime_ReturnsCorrectValue)
    {
        auto schema = makePropertySchema(ValueType::DateTime);
        auto result = conversion::valueFromString(schema, "20200130120000");

        const auto expected =
            std::chrono::sys_days{std::chrono::year{2020} / std::chrono::month{1} / std::chrono::day{30}} +
            std::chrono::hours{12};

        const auto& actual = std::get<std::optional<std::chrono::system_clock::time_point>>(result);
        ASSERT_TRUE(actual.has_value());
        EXPECT_EQ(actual.value(), expected);
    }

    TEST_F(MduConversionTest, ValueFromString_DateTime_DateFormat_ReturnsCorrectValue)
    {
        auto schema = makePropertySchema(ValueType::DateTime, FormatType::Date);
        auto result = conversion::valueFromString(schema, "20200130");

        const auto expected =
            std::chrono::sys_days{std::chrono::year{2020} / std::chrono::month{1} / std::chrono::day{30}};

        const auto& actual = std::get<std::optional<std::chrono::system_clock::time_point>>(result);
        ASSERT_TRUE(actual.has_value());
        EXPECT_EQ(actual.value(), expected);
    }

    TEST_F(MduConversionTest, ValueFromString_DateTime_DateFormat_WithTimeComponent_ThrowsInvalidArgument)
    {
        // Schema expects CompactDateOnly, but the value carries a time component.
        auto schema = makePropertySchema(ValueType::DateTime, FormatType::Date);

        EXPECT_THROW(conversion::valueFromString(schema, "20200130120000"), std::invalid_argument);
    }

    TEST_F(MduConversionTest, ValueFromString_DateTime_CompactDateTime_DateOnlyValue_ThrowsInvalidArgument)
    {
        // Schema expects CompactDateTime, but the value only carries a date.
        auto schema = makePropertySchema(ValueType::DateTime);

        EXPECT_THROW(conversion::valueFromString(schema, "20200130"), std::invalid_argument);
    }

    TEST_F(MduConversionTest, ValueFromString_DateTime_InvalidValue_ThrowsInvalidArgument)
    {
        auto schema = makePropertySchema(ValueType::DateTime);

        EXPECT_THROW(conversion::valueFromString(schema, "not_a_date"), std::invalid_argument);
    }

    TEST_F(MduConversionTest, ValueFromString_DateTime_EmptyValue_ReturnsNullopt)
    {
        auto schema = makePropertySchema(ValueType::DateTime);
        auto result = conversion::valueFromString(schema, "");

        const auto& actual = std::get<std::optional<std::chrono::system_clock::time_point>>(result);
        EXPECT_FALSE(actual.has_value());
    }

    // -------------------------------------------------------------------------
    // ValueFromString — List types
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ValueFromString_StringList_ReturnsCorrectValues)
    {
        auto schema = makePropertySchema(ValueType::StringList);
        auto result = conversion::valueFromString(schema, "a b c");

        auto values = std::get<std::vector<std::string>>(result);
        ASSERT_EQ(values.size(), 3u);
        EXPECT_EQ(values[0], "a");
        EXPECT_EQ(values[1], "b");
        EXPECT_EQ(values[2], "c");
    }

    TEST_F(MduConversionTest, ValueFromString_FloatList_ReturnsCorrectValues)
    {
        auto schema = makePropertySchema(ValueType::FloatList);
        auto result = conversion::valueFromString(schema, "1.0 2.0 3.0");

        auto values = std::get<std::vector<double>>(result);
        ASSERT_EQ(values.size(), 3u);
        EXPECT_DOUBLE_EQ(values[0], 1.0);
        EXPECT_DOUBLE_EQ(values[1], 2.0);
        EXPECT_DOUBLE_EQ(values[2], 3.0);
    }

    TEST_F(MduConversionTest, ValueFromString_PathList_MixedSeparators_ReturnsCorrectValues)
    {
        const auto schema = makePropertySchema(ValueType::PathList);
        const auto result = conversion::valueFromString(schema, "first.ini; second.ini third.ini");

        const auto& values = std::get<std::vector<std::filesystem::path>>(result);
        EXPECT_EQ(values, (std::vector<std::filesystem::path>{"first.ini", "second.ini", "third.ini"}));
    }

    TEST_F(MduConversionTest, ValueFromString_PathList_QuotedPathWithSpaces_ReturnsCorrectValues)
    {
        const auto schema = makePropertySchema(ValueType::PathList);
        const auto result = conversion::valueFromString(schema, "\"my structures.ini\" other.ini");

        const auto& values = std::get<std::vector<std::filesystem::path>>(result);
        EXPECT_EQ(values, (std::vector<std::filesystem::path>{"my structures.ini", "other.ini"}));
    }

    TEST_F(MduConversionTest, ValueFromString_PathList_QuotedPathWithSemicolon_ReturnsCorrectValues)
    {
        const auto schema = makePropertySchema(ValueType::PathList);
        const auto result = conversion::valueFromString(schema, "\"my;structures.ini\"; other.ini");

        const auto& values = std::get<std::vector<std::filesystem::path>>(result);
        EXPECT_EQ(values, (std::vector<std::filesystem::path>{"my;structures.ini", "other.ini"}));
    }

    // -------------------------------------------------------------------------
    // ValueFromString — Enum types
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ValueFromString_StringEnum_ValidName_ReturnsCorrectValue)
    {
        auto schema = makeEnumSchema(ValueType::StringEnum, {"None", "Explicit", "Implicit"});
        auto result = conversion::valueFromString(schema, "Explicit");

        EXPECT_EQ(std::get<StringEnumValue>(result).value, "Explicit");
    }

    TEST_F(MduConversionTest, ValueFromString_StringEnum_NameCaseInsensitive_ReturnsCorrectValue)
    {
        auto schema = makeEnumSchema(ValueType::StringEnum, {"None", "Explicit"});
        auto result = conversion::valueFromString(schema, "explicit");

        EXPECT_EQ(std::get<StringEnumValue>(result).value, "Explicit");
    }

    TEST_F(MduConversionTest, ValueFromString_StringEnum_InvalidName_ThrowsInvalidArgument)
    {
        auto schema = makeEnumSchema(ValueType::StringEnum, {"None", "Explicit"});

        EXPECT_THROW(conversion::valueFromString(schema, "Unknown"), std::invalid_argument);
    }

    TEST_F(MduConversionTest, ValueFromString_IntEnum_ValidNumber_ReturnsCorrectValue)
    {
        auto schema = makeEnumSchema(ValueType::IntEnum, {"0", "1", "2"});
        auto result = conversion::valueFromString(schema, "2");

        EXPECT_EQ(std::get<IntEnumValue>(result).value, 2);
    }

    TEST_F(MduConversionTest, ValueFromString_IntEnum_OutOfRangeNumber_ThrowsInvalidArgument)
    {
        auto schema = makeEnumSchema(ValueType::IntEnum, {"0", "1"});

        EXPECT_THROW(conversion::valueFromString(schema, "99"), std::invalid_argument);
    }

    TEST_F(MduConversionTest, ValueFromString_IntEnum_InvalidString_ThrowsInvalidArgument)
    {
        auto schema = makeEnumSchema(ValueType::IntEnum, {"0", "1"});

        EXPECT_THROW(conversion::valueFromString(schema, "not_a_number"), std::invalid_argument);
    }

    // -------------------------------------------------------------------------
    // ValueToString — String
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ValueToString_String_ReturnsCorrectValue)
    {
        auto schema = makePropertySchema(ValueType::String);
        auto result = conversion::valueToString(schema, Value{std::string("hello")});

        EXPECT_EQ(result, "hello");
    }

    // -------------------------------------------------------------------------
    // ValueToString — Int
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ValueToString_Int_ReturnsCorrectValue)
    {
        auto schema = makePropertySchema(ValueType::Int);
        auto result = conversion::valueToString(schema, Value{42});

        EXPECT_EQ(result, "42");
    }

    // -------------------------------------------------------------------------
    // ValueToString — Float
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ValueToString_Float_ReturnsCorrectValue)
    {
        auto schema = makePropertySchema(ValueType::Float);
        auto result = conversion::valueToString(schema, Value{3.14});

        EXPECT_EQ(result, "3.14");
    }

    TEST_F(MduConversionTest, ValueToString_Float_FixedFormat_ReturnsFixedNotation)
    {
        auto schema = makePropertySchema(ValueType::Float, FormatType::Fixed);
        auto result = conversion::valueToString(schema, Value{1234.5});

        EXPECT_EQ(result, "1234.500000");
    }

    TEST_F(MduConversionTest, ValueToString_Float_ScientificFormat_ReturnsScientificNotation)
    {
        auto schema = makePropertySchema(ValueType::Float, FormatType::Scientific);
        auto result = conversion::valueToString(schema, Value{1234.5});

        EXPECT_EQ(result, "1.234500e+03");
    }

    // -------------------------------------------------------------------------
    // ValueToString — IntBool
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ValueToString_IntBool_False_ReturnsZero)
    {
        auto schema = makePropertySchema(ValueType::IntBool);
        auto result = conversion::valueToString(schema, Value{false});

        EXPECT_EQ(result, "0");
    }

    TEST_F(MduConversionTest, ValueToString_IntBool_True_ReturnsOne)
    {
        auto schema = makePropertySchema(ValueType::IntBool);
        auto result = conversion::valueToString(schema, Value{true});

        EXPECT_EQ(result, "1");
    }

    // -------------------------------------------------------------------------
    // ValueToString — Path
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ValueToString_Path_ReturnsCorrectValue)
    {
        auto schema = makePropertySchema(ValueType::Path);
        auto result = conversion::valueToString(schema, Value{std::filesystem::path("some/path")});

        EXPECT_EQ(result, "some/path");
    }

    // -------------------------------------------------------------------------
    // ValueToString — DateTime
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ValueToString_DateTime_ReturnsCorrectValue)
    {
        auto schema = makePropertySchema(ValueType::DateTime);

        const auto time_point =
            std::chrono::sys_days{std::chrono::year{2020} / std::chrono::month{1} / std::chrono::day{30}};

        auto result =
            conversion::valueToString(schema, Value{std::optional<std::chrono::system_clock::time_point>{time_point}});

        EXPECT_EQ(result, "20200130000000");
    }

    TEST_F(MduConversionTest, ValueToString_DateTime_DateFormat_ReturnsDateOnly)
    {
        auto schema = makePropertySchema(ValueType::DateTime, FormatType::Date);

        const auto time_point =
            std::chrono::sys_days{std::chrono::year{2020} / std::chrono::month{1} / std::chrono::day{30}};

        auto result =
            conversion::valueToString(schema, Value{std::optional<std::chrono::system_clock::time_point>{time_point}});

        EXPECT_EQ(result, "20200130");
    }

    TEST_F(MduConversionTest, ValueToString_DateTime_Nullopt_ReturnsEmptyString)
    {
        auto schema = makePropertySchema(ValueType::DateTime);

        auto result = conversion::valueToString(
            schema, Value{std::optional<std::chrono::system_clock::time_point>{std::nullopt}});

        EXPECT_TRUE(result.empty());
    }

    // -------------------------------------------------------------------------
    // ValueToString — List types
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ValueToString_PathListWithSpaces_QuotesPaths)
    {
        const auto schema = makePropertySchema(ValueType::PathList);
        const Value value = std::vector<std::filesystem::path>{"my structures.ini", "other.ini"};
        const auto result = conversion::valueToString(schema, value);

        EXPECT_EQ(result, "\"my structures.ini\" other.ini");
    }

    TEST_F(MduConversionTest, ValueToString_StringList_ReturnsSpaceSeparated)
    {
        auto schema = makePropertySchema(ValueType::StringList);
        Value v = std::vector<std::string>{"a", "b", "c"};
        auto result = conversion::valueToString(schema, v);

        EXPECT_EQ(result, "a b c");
    }

    TEST_F(MduConversionTest, ValueToString_FloatList_ReturnsSpaceSeparated)
    {
        auto schema = makePropertySchema(ValueType::FloatList);
        Value v = std::vector<double>{1.0, 2.0, 3.0};
        auto result = conversion::valueToString(schema, v);

        EXPECT_EQ(result, "1.0 2.0 3.0");
    }

    TEST_F(MduConversionTest, ValueToString_FloatList_FixedFormat_ReturnsFixedNotation)
    {
        auto schema = makePropertySchema(ValueType::FloatList, FormatType::Fixed);
        Value v = std::vector<double>{1.0, 2.5};
        auto result = conversion::valueToString(schema, v);

        EXPECT_EQ(result, "1.000000 2.500000");
    }

    TEST_F(MduConversionTest, ValueToString_FloatList_ScientificFormat_ReturnsScientificNotation)
    {
        auto schema = makePropertySchema(ValueType::FloatList, FormatType::Scientific);
        Value v = std::vector<double>{1.0, 2.5};
        auto result = conversion::valueToString(schema, v);

        EXPECT_EQ(result, "1.000000e+00 2.500000e+00");
    }

    // -------------------------------------------------------------------------
    // ValueToString — Enum types
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ValueToString_StringEnum_ReturnsEnumName)
    {
        auto schema = makeEnumSchema(ValueType::StringEnum, {"None", "Explicit", "Implicit"});
        auto result = conversion::valueToString(schema, Value{StringEnumValue{"Explicit"}});

        EXPECT_EQ(result, "Explicit");
    }

    TEST_F(MduConversionTest, ValueToString_StringEnum_NameCaseInsensitive_ReturnsEnumName)
    {
        auto schema = makeEnumSchema(ValueType::StringEnum, {"None", "Explicit"});
        auto result = conversion::valueToString(schema, Value{StringEnumValue{"explicit"}});

        EXPECT_EQ(result, "Explicit");
    }

    TEST_F(MduConversionTest, ValueToString_StringEnum_OutOfRange_ThrowsInvalidArgument)
    {
        auto schema = makeEnumSchema(ValueType::StringEnum, {"None", "Explicit"});

        EXPECT_THROW(conversion::valueToString(schema, Value{StringEnumValue{"Implicit"}}), std::invalid_argument);
    }

    TEST_F(MduConversionTest, ValueToString_IntEnum_ReturnsIntegerString)
    {
        auto schema = makeEnumSchema(ValueType::IntEnum, {"0", "1", "2"});
        auto result = conversion::valueToString(schema, Value{IntEnumValue{2}});

        EXPECT_EQ(result, "2");
    }

    TEST_F(MduConversionTest, ValueToString_IntEnum_OutOfRange_ThrowsInvalidArgument)
    {
        auto schema = makeEnumSchema(ValueType::IntEnum, {"0", "1", "2"});

        EXPECT_THROW(conversion::valueToString(schema, Value{IntEnumValue{3}}), std::invalid_argument);
    }

    // -------------------------------------------------------------------------
    // Error handling
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, ValueFromString_InvalidValueType_ThrowsLogicError)
    {
        auto schema = makePropertySchema(static_cast<ValueType>(9999));

        EXPECT_THROW(conversion::valueFromString(schema, "value"), std::logic_error);
    }

    TEST_F(MduConversionTest, ValueToString_InvalidValueType_ThrowsLogicError)
    {
        auto schema = makePropertySchema(static_cast<ValueType>(9999));

        EXPECT_THROW(conversion::valueToString(schema, Value{std::string("value")}), std::logic_error);
    }

    // -------------------------------------------------------------------------
    // Round-trip
    // -------------------------------------------------------------------------

    TEST_F(MduConversionTest, RoundTrip_PathListWithSpaces)
    {
        const auto schema = makePropertySchema(ValueType::PathList);
        const Value original = std::vector<std::filesystem::path>{"my structures.ini", "other.ini"};

        const auto raw = conversion::valueToString(schema, original);
        const auto result = conversion::valueFromString(schema, raw);

        EXPECT_EQ(std::get<std::vector<std::filesystem::path>>(result),
                  std::get<std::vector<std::filesystem::path>>(original));
    }

    TEST_F(MduConversionTest, RoundTrip_Int)
    {
        const auto schema = makePropertySchema(ValueType::Int);
        const Value original = 42;

        auto raw = conversion::valueToString(schema, original);
        auto result = conversion::valueFromString(schema, raw);

        EXPECT_EQ(std::get<int>(result), 42);
    }

    TEST_F(MduConversionTest, RoundTrip_Float)
    {
        const auto schema = makePropertySchema(ValueType::Float);
        const Value original = 1.5;

        auto raw = conversion::valueToString(schema, original);
        auto result = conversion::valueFromString(schema, raw);

        EXPECT_DOUBLE_EQ(std::get<double>(result), 1.5);
    }

    TEST_F(MduConversionTest, RoundTrip_StringEnum)
    {
        auto schema = makeEnumSchema(ValueType::StringEnum, {"None", "Explicit"});
        const Value original = StringEnumValue{"Explicit"};

        auto raw = conversion::valueToString(schema, original);
        auto result = conversion::valueFromString(schema, raw);

        EXPECT_EQ(std::get<StringEnumValue>(result).value, "Explicit");
    }

    TEST_F(MduConversionTest, RoundTrip_IntEnum)
    {
        auto schema = makeEnumSchema(ValueType::IntEnum, {"0", "1", "2"});
        const Value original = IntEnumValue{1};

        auto raw = conversion::valueToString(schema, original);
        auto result = conversion::valueFromString(schema, raw);

        EXPECT_EQ(std::get<IntEnumValue>(result).value, 1);
    }

    TEST_F(MduConversionTest, RoundTrip_DateTime_CompactDateTime)
    {
        auto schema = makePropertySchema(ValueType::DateTime, FormatType::DateTime);
        const auto time_point = std::chrono::system_clock::time_point{
            std::chrono::sys_days{std::chrono::year{2020} / std::chrono::month{1} / std::chrono::day{30}} +
            std::chrono::hours{12}};
        const Value original = std::optional<std::chrono::system_clock::time_point>{time_point};

        auto raw = conversion::valueToString(schema, original);
        auto result = conversion::valueFromString(schema, raw);

        const auto& actual = std::get<std::optional<std::chrono::system_clock::time_point>>(result);
        ASSERT_TRUE(actual.has_value());
        EXPECT_EQ(actual.value(), time_point);
    }

    TEST_F(MduConversionTest, RoundTrip_DateTime_DateFormat)
    {
        auto schema = makePropertySchema(ValueType::DateTime, FormatType::Date);
        const auto time_point = std::chrono::system_clock::time_point{
            std::chrono::sys_days{std::chrono::year{2020} / std::chrono::month{1} / std::chrono::day{30}}};
        const Value original = std::optional<std::chrono::system_clock::time_point>{time_point};

        auto raw = conversion::valueToString(schema, original);
        auto result = conversion::valueFromString(schema, raw);

        const auto& actual = std::get<std::optional<std::chrono::system_clock::time_point>>(result);
        ASSERT_TRUE(actual.has_value());
        EXPECT_EQ(actual.value(), time_point);
    }

} // namespace dflowfm_io::test
