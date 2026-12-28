#include <gtest/gtest.h>

#include <dflowfm_io/IssueReport.h>

#include <ini/IniData.h>
#include <ini/IniSection.h>

#include "MduTestData.h"
#include "MduValidation.h"

namespace dflowfm_io::test
{

    // -------------------------------------------------------------------------
    // Fixture
    // -------------------------------------------------------------------------

    class MduValidationTest : public ::testing::Test
    {
    protected:
        const MduSchema& schema = testSchema();
        ini::IniData ini_data = testIniData();
    };

    // -------------------------------------------------------------------------
    // Validate — fully compliant input
    // -------------------------------------------------------------------------

    TEST_F(MduValidationTest, Validate_FullyCompliantInput_HasNoErrors)
    {
        const IssueReport report = validation::validate(ini_data, schema);

        EXPECT_FALSE(hasIssue(report, Severity::Error));
    }

    TEST_F(MduValidationTest, Validate_FullyCompliantInput_HasNoWarnings)
    {
        const IssueReport report = validation::validate(ini_data, schema);

        EXPECT_FALSE(hasIssue(report, Severity::Warning));
    }

    // -------------------------------------------------------------------------
    // Validate — missing required section
    // -------------------------------------------------------------------------

    TEST_F(MduValidationTest, Validate_MissingRequiredSection_ReturnsError)
    {
        const IssueReport report = validation::validate(ini::IniData{}, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Error));
    }

    TEST_F(MduValidationTest, Validate_MissingRequiredSection_ErrorMentionsSectionName)
    {
        const IssueReport report = validation::validate(ini::IniData{}, schema);

        const Issue* error = firstIssue(report, Severity::Error);
        ASSERT_NE(error, nullptr);
        EXPECT_NE(error->message.find("general"), std::string::npos);
    }

    // -------------------------------------------------------------------------
    // Validate — missing required property
    // -------------------------------------------------------------------------

    TEST_F(MduValidationTest, Validate_MissingRequiredProperty_ReturnsError)
    {
        ini_data.getSection("general").removeAllProperties("fileVersion");

        const IssueReport report = validation::validate(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Error));
    }

    TEST_F(MduValidationTest, Validate_MissingRequiredProperty_ErrorMentionsSectionAndProperty)
    {
        ini_data.getSection("general").removeAllProperties("fileVersion");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* error = firstIssue(report, Severity::Error);
        ASSERT_NE(error, nullptr);
        EXPECT_NE(error->message.find("general"), std::string::npos);
        EXPECT_NE(error->message.find("fileVersion"), std::string::npos);
    }

    // -------------------------------------------------------------------------
    // Validate — required property present but without a value
    // -------------------------------------------------------------------------

    TEST_F(MduValidationTest, Validate_RequiredPropertyWithoutValue_ReturnsError)
    {
        ini_data.getSection("general").setPropertyValue("fileVersion", "");

        const IssueReport report = validation::validate(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Error));
    }

    TEST_F(MduValidationTest, Validate_RequiredPropertyWithoutValue_ErrorMentionsSectionAndProperty)
    {
        ini_data.getSection("general").setPropertyValue("fileVersion", "");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* error = firstIssue(report, Severity::Error);
        ASSERT_NE(error, nullptr);
        EXPECT_NE(error->message.find("general"), std::string::npos);
        EXPECT_NE(error->message.find("fileVersion"), std::string::npos);
    }

    // -------------------------------------------------------------------------
    // Validate — optional property present but without a value
    // -------------------------------------------------------------------------

    TEST_F(MduValidationTest, Validate_OptionalPropertyWithoutValue_ReturnsInfo)
    {
        ini_data.getSection("geometry").setPropertyValue("bedLevUni", "");

        const IssueReport report = validation::validate(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Info));
    }

    TEST_F(MduValidationTest, Validate_OptionalPropertyWithoutValue_InfoMentionsSectionAndPropertyAndDefault)
    {
        ini_data.getSection("geometry").setPropertyValue("bedLevUni", "");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* info = firstIssue(report, Severity::Info);
        ASSERT_NE(info, nullptr);
        EXPECT_NE(info->message.find("geometry"), std::string::npos);
        EXPECT_NE(info->message.find("bedLevUni"), std::string::npos);
        EXPECT_NE(info->message.find("-5.0"), std::string::npos);
    }

    // -------------------------------------------------------------------------
    // Validate — missing optional property with default value
    // -------------------------------------------------------------------------

    TEST_F(MduValidationTest, Validate_MissingOptionalPropertyWithDefault_ReturnsDebug)
    {
        ini_data.getSection("geometry").removeAllProperties("bedLevUni");

        const IssueReport report = validation::validate(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Debug));
    }

    TEST_F(MduValidationTest, Validate_MissingOptionalPropertyWithDefault_DebugMentionsSectionAndPropertyAndDefault)
    {
        ini_data.getSection("geometry").removeAllProperties("bedLevUni");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* debug = firstIssue(report, Severity::Debug);
        ASSERT_NE(debug, nullptr);
        EXPECT_NE(debug->message.find("geometry"), std::string::npos);
        EXPECT_NE(debug->message.find("bedLevUni"), std::string::npos);
        EXPECT_NE(debug->message.find("-5.0"), std::string::npos);
    }

    // -------------------------------------------------------------------------
    // Validate — unknown section
    // -------------------------------------------------------------------------

    TEST_F(MduValidationTest, Validate_UnknownSection_ReturnsWarning)
    {
        ini_data.addSection("UnknownSection_XYZ");

        const IssueReport report = validation::validate(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Warning));
    }

    TEST_F(MduValidationTest, Validate_UnknownSection_WarningMentionsSectionName)
    {
        ini_data.addSection("UnknownSection_XYZ");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* warning = firstIssue(report, Severity::Warning);
        ASSERT_NE(warning, nullptr);
        EXPECT_NE(warning->message.find("UnknownSection_XYZ"), std::string::npos);
    }

    // -------------------------------------------------------------------------
    // Validate — unknown property
    // -------------------------------------------------------------------------

    TEST_F(MduValidationTest, Validate_UnknownProperty_ReturnsWarning)
    {
        ini_data.getSection("general").addProperty("unknownProperty_XYZ", "value");

        const IssueReport report = validation::validate(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Warning));
    }

    TEST_F(MduValidationTest, Validate_UnknownProperty_WarningMentionsSectionAndProperty)
    {
        ini_data.getSection("general").addProperty("unknownProperty_XYZ", "value");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* warning = firstIssue(report, Severity::Warning);
        ASSERT_NE(warning, nullptr);
        EXPECT_NE(warning->message.find("general"), std::string::npos);
        EXPECT_NE(warning->message.find("unknownProperty_XYZ"), std::string::npos);
    }

    // -------------------------------------------------------------------------
    // Validate — obsolete section
    // -------------------------------------------------------------------------

    TEST_F(MduValidationTest, Validate_ObsoleteSection_ReturnsError)
    {
        ini_data.addSection("model");

        const IssueReport report = validation::validate(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Error));
    }

    TEST_F(MduValidationTest, Validate_ObsoleteSection_ErrorMentionsSection)
    {
        ini_data.addSection("model");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* error = firstIssue(report, Severity::Error);
        ASSERT_NE(error, nullptr);
        EXPECT_NE(error->message.find("obsolete"), std::string::npos);
        EXPECT_NE(error->message.find("model"), std::string::npos);
    }

    TEST_F(MduValidationTest, Validate_ObsoleteSectionWithObsoleteProperty_ErrorMentionsProperty)
    {
        ini::IniSection& section = ini_data.addSection("model");
        section.addProperty("convertLongCulverts", "1");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* error = findIssue(report, Severity::Error, "convertLongCulverts");
        ASSERT_NE(error, nullptr);
        EXPECT_NE(error->message.find("obsolete"), std::string::npos);
        EXPECT_NE(error->message.find("model"), std::string::npos);
        EXPECT_NE(error->message.find("convertLongCulverts"), std::string::npos);
    }

    TEST_F(MduValidationTest, Validate_ObsoleteSectionWithDeprecatedProperty_NoMessageForProperty)
    {
        ini::IniSection& section = ini_data.addSection("model");
        section.addProperty("mduFormatVersion", "1.09");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* issue = findIssue(report, "mduFormatVersion");
        EXPECT_EQ(issue, nullptr);
    }

    TEST_F(MduValidationTest, Validate_ObsoleteSectionWithDeprecatedEnumValue_NoMessageForProperty)
    {
        ini::IniSection& section = ini_data.addSection("model");
        section.setPropertyValue("autoStart", "2");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* issue = findIssue(report, "autoStart");
        EXPECT_EQ(issue, nullptr);
    }

    TEST_F(MduValidationTest, Validate_ObsoleteSectionWithAvailableProperty_NoMessageForProperty)
    {
        ini::IniSection& section = ini_data.addSection("model");
        section.addProperty("program", "D-Flow FM");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* issue = findIssue(report, "program");
        EXPECT_EQ(issue, nullptr);
    }

    TEST_F(MduValidationTest, Validate_ObsoleteSectionMissingRequiredProperty_NoMessageForProperty)
    {
        ini_data.addSection("model");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* issue = findIssue(report, "program");
        EXPECT_EQ(issue, nullptr);
    }

    TEST_F(MduValidationTest, Validate_ObsoleteSectionWithUnknownProperty_NoMessageForProperty)
    {
        ini::IniSection& section = ini_data.addSection("model");
        section.addProperty("someUnknownKey", "value");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* issue = findIssue(report, "someUnknownKey");
        EXPECT_EQ(issue, nullptr);
    }

    // -------------------------------------------------------------------------
    // Validate — deprecated section
    // -------------------------------------------------------------------------

    TEST_F(MduValidationTest, Validate_DeprecatedSection_ReturnsWarning)
    {
        ini_data.addSection("sediment");

        const IssueReport report = validation::validate(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Warning));
    }

    TEST_F(MduValidationTest, Validate_DeprecatedSection_WarningMentionsSection)
    {
        ini_data.addSection("sediment");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* warning = firstIssue(report, Severity::Warning);
        ASSERT_NE(warning, nullptr);
        EXPECT_NE(warning->message.find("deprecated"), std::string::npos);
        EXPECT_NE(warning->message.find("sediment"), std::string::npos);
    }

    TEST_F(MduValidationTest, Validate_DeprecatedSectionWithObsoleteProperty_ErrorMentionsProperty)
    {
        ini::IniSection& section = ini_data.addSection("sediment");
        section.addProperty("morMaxDtEps", "0.0");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* error = findIssue(report, Severity::Error, "morMaxDtEps");
        ASSERT_NE(error, nullptr);
        EXPECT_NE(error->message.find("obsolete"), std::string::npos);
        EXPECT_NE(error->message.find("sediment"), std::string::npos);
        EXPECT_NE(error->message.find("morMaxDtEps"), std::string::npos);
        EXPECT_NE(error->message.find("2022.02"), std::string::npos);
    }

    TEST_F(MduValidationTest, Validate_DeprecatedSectionWithObsoleteEnumValue_ErrorMentionsPropertyAndValue)
    {
        ini::IniSection& section = ini_data.addSection("sediment");
        section.setPropertyValue("sedimentModelNr", "2");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* error = findIssue(report, Severity::Error, "sedimentModelNr");
        ASSERT_NE(error, nullptr);
        EXPECT_NE(error->message.find("obsolete"), std::string::npos);
        EXPECT_NE(error->message.find("sediment"), std::string::npos);
        EXPECT_NE(error->message.find("sedimentModelNr"), std::string::npos);
        EXPECT_NE(error->message.find("2"), std::string::npos);
    }

    TEST_F(MduValidationTest, Validate_DeprecatedSectionWithDeprecatedProperty_WarningMentionsProperty)
    {
        ini::IniSection& section = ini_data.addSection("sediment");
        section.addProperty("morFile", "test.mor");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* warning = findIssue(report, Severity::Warning, "morFile");
        ASSERT_NE(warning, nullptr);
        EXPECT_NE(warning->message.find("deprecated"), std::string::npos);
        EXPECT_NE(warning->message.find("sediment"), std::string::npos);
        EXPECT_NE(warning->message.find("morFile"), std::string::npos);
    }

    TEST_F(MduValidationTest, Validate_DeprecatedSectionWithDeprecatedEnumValue_WarningMentionsPropertyAndValue)
    {
        ini::IniSection& section = ini_data.addSection("sediment");
        section.setPropertyValue("sedimentModelNr", "1");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* warning = findIssue(report, Severity::Warning, "sedimentModelNr");
        ASSERT_NE(warning, nullptr);
        EXPECT_NE(warning->message.find("deprecated"), std::string::npos);
        EXPECT_NE(warning->message.find("sediment"), std::string::npos);
        EXPECT_NE(warning->message.find("sedimentModelNr"), std::string::npos);
        EXPECT_NE(warning->message.find("1"), std::string::npos);
    }

    TEST_F(MduValidationTest, Validate_DeprecatedSectionWithAvaiableProperty_NoMessageForProperty)
    {
        ini::IniSection& section = ini_data.addSection("sediment");
        section.addProperty("nrOfSedFractions", "0");

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* issue = findIssue(report, "nrOfSedFractions");
        EXPECT_EQ(issue, nullptr);
    }

    // -------------------------------------------------------------------------
    // Validate — obsolete property
    // -------------------------------------------------------------------------

    TEST_F(MduValidationTest, Validate_ObsoleteProperty_ReturnsError)
    {
        ini_data.getSection("numerics").setPropertyValue("qhRelax", 0.02);

        const IssueReport report = validation::validate(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Error));
    }

    TEST_F(MduValidationTest, Validate_ObsoleteProperty_ErrorMentionsSectionAndPropertyAndSinceRelease)
    {
        ini_data.getSection("numerics").setPropertyValue("qhRelax", 0.02);

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* error = firstIssue(report, Severity::Error);
        ASSERT_NE(error, nullptr);
        EXPECT_NE(error->message.find("obsolete"), std::string::npos);
        EXPECT_NE(error->message.find("2022.02"), std::string::npos);
        EXPECT_NE(error->message.find("numerics"), std::string::npos);
        EXPECT_NE(error->message.find("qhRelax"), std::string::npos);
    }

    // -------------------------------------------------------------------------
    // Validate — obsolete enum value
    // -------------------------------------------------------------------------

    TEST_F(MduValidationTest, Validate_ObsoleteEnumValue_ReturnsError)
    {
        ini_data.getSection("geometry").setPropertyValue("layerType", 4);

        const IssueReport report = validation::validate(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Error));
    }

    TEST_F(MduValidationTest, Validate_ObsoleteEnumValue_ErrorMentionsSectionAndPropertyAndValueAndSinceRelease)
    {
        ini_data.getSection("geometry").setPropertyValue("layerType", 4);

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* error = firstIssue(report, Severity::Error);
        ASSERT_NE(error, nullptr);
        EXPECT_NE(error->message.find("obsolete"), std::string::npos);
        EXPECT_NE(error->message.find("2026.02"), std::string::npos);
        EXPECT_NE(error->message.find("geometry"), std::string::npos);
        EXPECT_NE(error->message.find("layerType"), std::string::npos);
        EXPECT_NE(error->message.find("4"), std::string::npos);
    }

    // -------------------------------------------------------------------------
    // Validate — deprecated property
    // -------------------------------------------------------------------------

    TEST_F(MduValidationTest, Validate_DeprecatedProperty_ReturnsWarning)
    {
        ini_data.getSection("numerics").setPropertyValue("vertAdvTypSal", 6);

        const IssueReport report = validation::validate(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Warning));
    }

    TEST_F(MduValidationTest, Validate_DeprecatedProperty_WarningMentionsSectionAndProperty)
    {
        ini_data.getSection("numerics").setPropertyValue("vertAdvTypSal", 6);

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* warning = firstIssue(report, Severity::Warning);
        ASSERT_NE(warning, nullptr);
        EXPECT_NE(warning->message.find("deprecated"), std::string::npos);
        EXPECT_NE(warning->message.find("numerics"), std::string::npos);
        EXPECT_NE(warning->message.find("vertAdvTypSal"), std::string::npos);
    }

    TEST_F(MduValidationTest, Validate_DeprecatedPropertyWithDeprecatedEnumValue_ReturnsOnlyPropertyWarning)
    {
        ini_data.getSection("numerics").setPropertyValue("vertAdvTypSal", 4);

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* warning = findIssue(report, Severity::Warning, "vertAdvTypSal");
        ASSERT_NE(warning, nullptr);
        EXPECT_EQ(findIssue(report, Severity::Warning, "vertAdvTypSal=4"), nullptr);
        EXPECT_FALSE(hasIssue(report, Severity::Error));
    }

    TEST_F(MduValidationTest, Validate_DeprecatedPropertyWithObsoleteEnumValue_ReturnsErrorAndPropertyWarning)
    {
        ini_data.getSection("numerics").setPropertyValue("vertAdvTypSal", 0);

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* warning = findIssue(report, Severity::Warning, "vertAdvTypSal");
        ASSERT_NE(warning, nullptr);
        const Issue* error = findIssue(report, Severity::Error, "vertAdvTypSal=0");
        ASSERT_NE(error, nullptr);
        EXPECT_NE(error->message.find("obsolete"), std::string::npos);
        EXPECT_NE(error->message.find("2026.02"), std::string::npos);
    }

    // -------------------------------------------------------------------------
    // Validate — deprecated enum value
    // -------------------------------------------------------------------------

    TEST_F(MduValidationTest, Validate_DeprecatedEnumValue_ReturnsWarning)
    {
        ini_data.getSection("geometry").setPropertyValue("layerType", 3);

        const IssueReport report = validation::validate(ini_data, schema);

        EXPECT_TRUE(hasIssue(report, Severity::Warning));
    }

    TEST_F(MduValidationTest, Validate_DeprecatedEnumValue_WarningMentionsSectionAndPropertyAndValue)
    {
        ini_data.getSection("geometry").setPropertyValue("layerType", 3);

        const IssueReport report = validation::validate(ini_data, schema);

        const Issue* warning = firstIssue(report, Severity::Warning);
        ASSERT_NE(warning, nullptr);
        EXPECT_NE(warning->message.find("deprecated"), std::string::npos);
        EXPECT_NE(warning->message.find("geometry"), std::string::npos);
        EXPECT_NE(warning->message.find("layerType"), std::string::npos);
        EXPECT_NE(warning->message.find("3"), std::string::npos);
    }

} // namespace dflowfm_io::test
