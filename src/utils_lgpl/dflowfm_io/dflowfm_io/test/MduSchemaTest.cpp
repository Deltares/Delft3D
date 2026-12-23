#include <gtest/gtest.h>

#include "MduSchema.h"

#include "MduConversion.h"
#include "MduTestData.h"

namespace dflowfm_io::test
{

    // -------------------------------------------------------------------------
    // Constructor
    // -------------------------------------------------------------------------

    TEST(MduSchemaTest, Constructor_DuplicateSectionNameDifferentCase_ThrowsLogicError)
    {
        const std::vector sections = {makeSectionSchema("general"), makeSectionSchema("General")};

        EXPECT_THROW(MduSchema("test", sections), std::logic_error);
    }

    TEST(MduSchemaTest, Constructor_DuplicatePropertyKeyDifferentCase_ThrowsLogicError)
    {
        const SectionSchema section =
            makeSectionSchema("general", {makePropertySchema(ValueType::String, std::nullopt, "fileType"),
                                          makePropertySchema(ValueType::String, std::nullopt, "FILETYPE")});

        EXPECT_THROW(MduSchema("test", {section}), std::logic_error);
    }

    // -------------------------------------------------------------------------
    // FindSection
    // -------------------------------------------------------------------------

    TEST(MduSchemaTest, FindSection_ExistingSection_ReturnsSection)
    {
        const MduSchema& schema = testSchema();

        const SectionSchema* section = schema.findSection("general");

        ASSERT_NE(section, nullptr);
        EXPECT_EQ(section->name, "general");
    }

    TEST(MduSchemaTest, FindSection_ExistingSectionUpperCase_ReturnsSection)
    {
        const MduSchema& schema = testSchema();

        const SectionSchema* section = schema.findSection("GENERAL");

        ASSERT_NE(section, nullptr);
    }

    TEST(MduSchemaTest, FindSection_NonExistingSection_ReturnsNullptr)
    {
        const MduSchema& schema = testSchema();

        const SectionSchema* section = schema.findSection("nonexistent_xyz");

        EXPECT_EQ(section, nullptr);
    }

    // -------------------------------------------------------------------------
    // FindProperty (fully qualified key)
    // -------------------------------------------------------------------------

    TEST(MduSchemaTest, FindProperty_ExistingKey_ReturnsProperty)
    {
        const MduSchema& schema = testSchema();

        const PropertySchema* prop = schema.findProperty("general.fileType");

        ASSERT_NE(prop, nullptr);
        EXPECT_EQ(prop->key, "fileType");
    }

    TEST(MduSchemaTest, FindProperty_ExistingKeyUpperCase_ReturnsProperty)
    {
        const MduSchema& schema = testSchema();

        const PropertySchema* prop = schema.findProperty("GENERAL.FILETYPE");

        ASSERT_NE(prop, nullptr);
    }

    TEST(MduSchemaTest, FindProperty_NonExistingProperty_ReturnsNullptr)
    {
        const MduSchema& schema = testSchema();

        const PropertySchema* prop = schema.findProperty("general.nonexistent_xyz");

        EXPECT_EQ(prop, nullptr);
    }

    TEST(MduSchemaTest, FindProperty_NonExistingSection_ReturnsNullptr)
    {
        const MduSchema& schema = testSchema();

        const PropertySchema* prop = schema.findProperty("nonexistent_xyz.fileType");

        EXPECT_EQ(prop, nullptr);
    }

    TEST(MduSchemaTest, FindProperty_NoDotSeparator_ReturnsNullptr)
    {
        const MduSchema& schema = testSchema();

        const PropertySchema* prop = schema.findProperty("generalfileType");

        EXPECT_EQ(prop, nullptr);
    }

    // -------------------------------------------------------------------------
    // FindProperty (section name + property key)
    // -------------------------------------------------------------------------

    TEST(MduSchemaTest, FindPropertyByParts_ExistingProperty_ReturnsProperty)
    {
        const MduSchema& schema = testSchema();

        const PropertySchema* prop = schema.findProperty("general", "fileType");

        ASSERT_NE(prop, nullptr);
        EXPECT_EQ(prop->key, "fileType");
    }

    TEST(MduSchemaTest, FindPropertyByParts_ExistingPropertyUpperCase_ReturnsProperty)
    {
        const MduSchema& schema = testSchema();

        const PropertySchema* prop = schema.findProperty("GENERAL", "FILETYPE");

        ASSERT_NE(prop, nullptr);
    }

    TEST(MduSchemaTest, FindPropertyByParts_NonExistingProperty_ReturnsNullptr)
    {
        const MduSchema& schema = testSchema();

        const PropertySchema* prop = schema.findProperty("general", "nonexistent_xyz");

        EXPECT_EQ(prop, nullptr);
    }

    // -------------------------------------------------------------------------
    // FindEnumValue
    // -------------------------------------------------------------------------

    TEST(MduSchemaTest, FindEnumValue_ExistingIntEnumValue_ReturnsEnumValue)
    {
        const MduSchema& schema = testSchema();

        const PropertySchema* prop = schema.findProperty("geometry.layerType");
        ASSERT_NE(prop, nullptr);

        const EnumValueSchema* enum_value = schema.findEnumValue(*prop, "1");

        ASSERT_NE(enum_value, nullptr);
        EXPECT_EQ(enum_value->value, "1");
    }

    TEST(MduSchemaTest, FindEnumValue_ExistingStringEnumValue_ReturnsEnumValue)
    {
        const MduSchema& schema = testSchema();

        const PropertySchema* prop = schema.findProperty("numerics.verticalAdvectionType");
        ASSERT_NE(prop, nullptr);

        const EnumValueSchema* enum_value = schema.findEnumValue(*prop, "centralImplicit");

        ASSERT_NE(enum_value, nullptr);
        EXPECT_EQ(enum_value->value, "centralImplicit");
    }

    TEST(MduSchemaTest, FindEnumValue_ExistingStringEnumValueDifferentCase_ReturnsEnumValue)
    {
        const MduSchema& schema = testSchema();

        const PropertySchema* prop = schema.findProperty("numerics.verticalAdvectionType");
        ASSERT_NE(prop, nullptr);

        const EnumValueSchema* enum_value = schema.findEnumValue(*prop, "CENTRALIMPLICIT");

        ASSERT_NE(enum_value, nullptr);
        EXPECT_EQ(enum_value->value, "centralImplicit");
    }

    TEST(MduSchemaTest, FindEnumValue_NonExistingEnumValue_ReturnsNullptr)
    {
        const MduSchema& schema = testSchema();

        const PropertySchema* prop = schema.findProperty("geometry.layerType");
        ASSERT_NE(prop, nullptr);

        const EnumValueSchema* enum_value = schema.findEnumValue(*prop, "nonexistent_xyz");

        EXPECT_EQ(enum_value, nullptr);
    }

    TEST(MduSchemaTest, FindEnumValue_NonEnumProperty_ReturnsNullptr)
    {
        const MduSchema& schema = testSchema();

        const PropertySchema* prop = schema.findProperty("general.fileVersion");
        ASSERT_NE(prop, nullptr);
        ASSERT_EQ(prop->value_type, ValueType::String);

        const EnumValueSchema* enum_value = schema.findEnumValue(*prop, "anyvalue");

        EXPECT_EQ(enum_value, nullptr);
    }

    // -------------------------------------------------------------------------
    // IsObsoleteValue
    // -------------------------------------------------------------------------

    TEST(MduSchemaTest, IsObsoleteValue_ObsoleteNonEnumProperty_ReturnsFalse)
    {
        const MduSchema& schema = testSchema();

        const PropertySchema* prop = schema.findProperty("numerics.qhRelax");
        ASSERT_NE(prop, nullptr);
        ASSERT_EQ(prop->status.type, StatusType::Obsolete);

        EXPECT_FALSE(schema.isObsoleteValue(*prop, "0.01"));
    }

    TEST(MduSchemaTest, IsObsoleteValue_NonObsoleteStringEnumValue_ReturnsFalse)
    {
        const MduSchema& schema = testSchema();

        const PropertySchema* prop = schema.findProperty("general.fileType");
        ASSERT_NE(prop, nullptr);

        EXPECT_FALSE(schema.isObsoleteValue(*prop, "modelDef"));
    }

    TEST(MduSchemaTest, IsObsoleteValue_ObsoleteIntEnumValue_ReturnsTrue)
    {
        const MduSchema& schema = testSchema();

        const PropertySchema* prop = schema.findProperty("geometry.layerType");
        ASSERT_NE(prop, nullptr);

        EXPECT_TRUE(schema.isObsoleteValue(*prop, "4"));
    }

    TEST(MduSchemaTest, IsObsoleteValue_NonObsoleteIntEnumValue_ReturnsFalse)
    {
        const MduSchema& schema = testSchema();

        const PropertySchema* prop = schema.findProperty("geometry.layerType");
        ASSERT_NE(prop, nullptr);

        EXPECT_FALSE(schema.isObsoleteValue(*prop, "1"));
    }

    TEST(MduSchemaTest, IsObsoleteValue_DeprecatedIntEnumValue_ReturnsFalse)
    {
        const MduSchema& schema = testSchema();

        const PropertySchema* prop = schema.findProperty("geometry.layerType");
        ASSERT_NE(prop, nullptr);

        EXPECT_FALSE(schema.isObsoleteValue(*prop, "3"));
    }

    // -------------------------------------------------------------------------
    // DefaultValues
    // -------------------------------------------------------------------------

    TEST(MduSchemaTest, DefaultValues_NonObsoleteProperty_HasDefaultValue)
    {
        const auto& entries = testSchema().defaultValues();

        const std::string key = formatKey("numerics", "maxNonLinearIterations");
        ASSERT_TRUE(entries.contains(key));
        EXPECT_EQ(std::get<int>(entries.at(key)), 100);
    }

    TEST(MduSchemaTest, DefaultValues_PropertyInObsoleteSection_Omitted)
    {
        const auto& entries = testSchema().defaultValues();

        EXPECT_FALSE(entries.contains(formatKey("model", "program")));
    }

    TEST(MduSchemaTest, DefaultValues_ObsoleteProperty_Omitted)
    {
        const auto& entries = testSchema().defaultValues();

        EXPECT_FALSE(entries.contains(formatKey("numerics", "qhRelax")));
    }

    TEST(MduSchemaTest, DefaultValues_DeprecatedProperty_Included)
    {
        const auto& entries = testSchema().defaultValues();

        EXPECT_TRUE(entries.contains(formatKey("sediment", "morFile")));
    }

    // -------------------------------------------------------------------------
    // FormatKey
    // -------------------------------------------------------------------------

    TEST(MduSchemaTest, FormatKey_ProducesLowercaseDotSeparatedKey)
    {
        EXPECT_EQ(formatKey("General", "FileType"), "general.filetype");
    }

    TEST(MduSchemaTest, FormatKey_AlreadyLowerCase_Unchanged)
    {
        EXPECT_EQ(formatKey("general", "filetype"), "general.filetype");
    }

    // -------------------------------------------------------------------------
    // Global schema sanity checks
    // -------------------------------------------------------------------------

    TEST(MduSchemaTest, Schema_HasAtLeastOneSection) { EXPECT_FALSE(getGeneratedMduSchema().sections().empty()); }

    TEST(MduSchemaTest, Schema_AllSectionsHaveAtLeastOneProperty)
    {
        for (const auto& section : getGeneratedMduSchema().sections())
            EXPECT_FALSE(section.properties.empty()) << "Empty section: " << section.name;
    }

    TEST(MduSchemaTest, Schema_AllPropertiesHaveNonEmptyKey)
    {
        for (const auto& section : getGeneratedMduSchema().sections())
            for (const auto& prop : section.properties)
                EXPECT_FALSE(prop.key.empty()) << "Empty key in section: " << section.name;
    }

    TEST(MduSchemaTest, Schema_AllEnumPropertiesHaveAtLeastOneEnumValue)
    {
        for (const auto& section : getGeneratedMduSchema().sections())
            for (const auto& prop : section.properties)
                if (prop.value_type == ValueType::StringEnum || prop.value_type == ValueType::IntEnum)
                    EXPECT_FALSE(prop.enum_values.empty())
                        << "Enum property has no values: " << section.name << "." << prop.key;
    }

    TEST(MduSchemaTest, Schema_NonEnumPropertiesHaveNoEnumValues)
    {
        for (const auto& section : getGeneratedMduSchema().sections())
            for (const auto& prop : section.properties)
                if (prop.value_type != ValueType::StringEnum && prop.value_type != ValueType::IntEnum)
                    EXPECT_TRUE(prop.enum_values.empty())
                        << "Non-enum property has enum values: " << section.name << "." << prop.key;
    }

    TEST(MduSchemaTest, Schema_DeprecatedOrObsoletePropertiesHaveComment)
    {
        for (const auto& section : getGeneratedMduSchema().sections())
            for (const auto& prop : section.properties)
                if (prop.status.type == StatusType::Deprecated || prop.status.type == StatusType::Obsolete)
                    EXPECT_FALSE(prop.status.comment.empty())
                        << "Deprecated/Obsolete property missing comment: " << section.name << "." << prop.key;
    }

    TEST(MduSchemaTest, Schema_DeprecatedOrObsoleteEnumValuesHaveComment)
    {
        for (const auto& section : getGeneratedMduSchema().sections())
            for (const auto& prop : section.properties)
                for (const auto& enum_value : prop.enum_values)
                    if (enum_value.status.type == StatusType::Deprecated ||
                        enum_value.status.type == StatusType::Obsolete)
                        EXPECT_FALSE(enum_value.status.comment.empty())
                            << "Deprecated/Obsolete enum value missing comment: " << section.name << "." << prop.key
                            << " (value=" << enum_value.value << ")";
    }

    TEST(MduSchemaTest, Schema_ObsoletePropertiesHaveSinceRelease)
    {
        for (const auto& section : getGeneratedMduSchema().sections())
            for (const auto& prop : section.properties)
                if (prop.status.type == StatusType::Obsolete)
                    EXPECT_FALSE(prop.status.since.empty())
                        << "Obsolete property missing since: " << section.name << "." << prop.key;
    }

    TEST(MduSchemaTest, Schema_ObsoleteEnumValuesHaveSinceRelease)
    {
        for (const auto& section : getGeneratedMduSchema().sections())
            for (const auto& prop : section.properties)
                for (const auto& enum_value : prop.enum_values)
                    if (enum_value.status.type == StatusType::Obsolete)
                        EXPECT_FALSE(enum_value.status.since.empty())
                            << "Obsolete enum value missing since: " << section.name << "." << prop.key
                            << " (value=" << enum_value.value << ")";
    }

    TEST(MduSchemaTest, Schema_NonObsoletePropertiesDoNotHaveObsoleteDefaultValue)
    {
        const MduSchema& schema = getGeneratedMduSchema();
        for (const auto& section : schema.sections())
            for (const auto& prop : section.properties)
                if (prop.status.type != StatusType::Obsolete)
                {
                    const std::string default_value = conversion::valueToString(prop, prop.default_value);
                    EXPECT_FALSE(schema.isObsoleteValue(prop, default_value))
                        << "Property has obsolete default value: " << section.name << "." << prop.key
                        << " (value=" << default_value << ")";
                }
    }

    TEST(MduSchemaTest, Schema_FormatOnlySetForApplicableValueTypes)
    {
        for (const auto& section : getGeneratedMduSchema().sections())
            for (const auto& prop : section.properties)
                if (prop.format.has_value())
                    EXPECT_TRUE(prop.value_type == ValueType::Float || prop.value_type == ValueType::FloatList ||
                                prop.value_type == ValueType::DateTime)
                        << "Format set for unsupported value type: " << section.name << "." << prop.key;
    }

    TEST(MduSchemaTest, Schema_DateTimeValueTypeUsesDateOrDateTimeFormat)
    {
        for (const auto& section : getGeneratedMduSchema().sections())
            for (const auto& prop : section.properties)
                if (prop.value_type == ValueType::DateTime && prop.format.has_value())
                    EXPECT_TRUE(*prop.format == FormatType::Date || *prop.format == FormatType::DateTime)
                        << "DateTime property has non-date format: " << section.name << "." << prop.key;
    }

    TEST(MduSchemaTest, Schema_FloatOrFloatListValueTypeDoesNotUseDateFormat)
    {
        for (const auto& section : getGeneratedMduSchema().sections())
            for (const auto& prop : section.properties)
                if ((prop.value_type == ValueType::Float || prop.value_type == ValueType::FloatList) &&
                    prop.format.has_value())
                    EXPECT_TRUE(*prop.format == FormatType::General || *prop.format == FormatType::Fixed ||
                                *prop.format == FormatType::Scientific)
                        << "Float/FloatList property has a date-related format: " << section.name << "." << prop.key;
    }

} // namespace dflowfm_io::test
