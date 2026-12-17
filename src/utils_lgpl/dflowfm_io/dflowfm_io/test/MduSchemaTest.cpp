#include <gtest/gtest.h>

#include "MduSchema.h"

#include "MduTestData.h"

namespace dflowfm_io::test
{

    // -------------------------------------------------------------------------
    // Constructor
    // -------------------------------------------------------------------------

    TEST(MduSchemaTest, Constructor_DuplicateSectionNameDifferentCase_ThrowsLogicError)
    {
        const std::vector sections = {MakeSectionSchema("general"), MakeSectionSchema("General")};

        EXPECT_THROW(MduSchema("test", sections), std::logic_error);
    }

    TEST(MduSchemaTest, Constructor_DuplicatePropertyKeyDifferentCase_ThrowsLogicError)
    {
        const SectionSchema section = MakeSectionSchema(
            "general", {MakePropertySchema(ValueType::String, std::nullopt, "fileType"),
                        MakePropertySchema(ValueType::String, std::nullopt, "FILETYPE")});

        EXPECT_THROW(MduSchema("test", {section}), std::logic_error);
    }

    TEST(MduSchemaTest, Constructor_InvalidIntDefaultValue_ThrowsLogicError)
    {
        PropertySchema property = MakePropertySchema(ValueType::Int);
        property.default_value = "abc";

        EXPECT_THROW(MduSchema("test", {MakeSectionSchema("numerics", {property})}), std::logic_error);
    }

    TEST(MduSchemaTest, Constructor_DefaultValueNotInEnumValues_ThrowsLogicError)
    {
        PropertySchema property = MakeEnumSchema(ValueType::StringEnum, {"modelDef"});
        property.default_value = "unknown";

        EXPECT_THROW(MduSchema("test", {MakeSectionSchema("general", {property})}), std::logic_error);
    }

    // -------------------------------------------------------------------------
    // FindSection
    // -------------------------------------------------------------------------

    TEST(MduSchemaTest, FindSection_ExistingSection_ReturnsSection)
    {
        const MduSchema& schema = TestSchema();

        const SectionSchema* section = schema.FindSection("general");

        ASSERT_NE(section, nullptr);
        EXPECT_EQ(section->name, "general");
    }

    TEST(MduSchemaTest, FindSection_ExistingSectionUpperCase_ReturnsSection)
    {
        const MduSchema& schema = TestSchema();

        const SectionSchema* section = schema.FindSection("GENERAL");

        ASSERT_NE(section, nullptr);
    }

    TEST(MduSchemaTest, FindSection_NonExistingSection_ReturnsNullptr)
    {
        const MduSchema& schema = TestSchema();

        const SectionSchema* section = schema.FindSection("nonexistent_xyz");

        EXPECT_EQ(section, nullptr);
    }

    // -------------------------------------------------------------------------
    // FindProperty (fully qualified key)
    // -------------------------------------------------------------------------

    TEST(MduSchemaTest, FindProperty_ExistingKey_ReturnsProperty)
    {
        const MduSchema& schema = TestSchema();

        const PropertySchema* prop = schema.FindProperty("general.fileType");

        ASSERT_NE(prop, nullptr);
        EXPECT_EQ(prop->key, "fileType");
    }

    TEST(MduSchemaTest, FindProperty_ExistingKeyUpperCase_ReturnsProperty)
    {
        const MduSchema& schema = TestSchema();

        const PropertySchema* prop = schema.FindProperty("GENERAL.FILETYPE");

        ASSERT_NE(prop, nullptr);
    }

    TEST(MduSchemaTest, FindProperty_NonExistingProperty_ReturnsNullptr)
    {
        const MduSchema& schema = TestSchema();

        const PropertySchema* prop = schema.FindProperty("general.nonexistent_xyz");

        EXPECT_EQ(prop, nullptr);
    }

    TEST(MduSchemaTest, FindProperty_NonExistingSection_ReturnsNullptr)
    {
        const MduSchema& schema = TestSchema();

        const PropertySchema* prop = schema.FindProperty("nonexistent_xyz.fileType");

        EXPECT_EQ(prop, nullptr);
    }

    TEST(MduSchemaTest, FindProperty_NoDotSeparator_ReturnsNullptr)
    {
        const MduSchema& schema = TestSchema();

        const PropertySchema* prop = schema.FindProperty("generalfileType");

        EXPECT_EQ(prop, nullptr);
    }

    // -------------------------------------------------------------------------
    // FindProperty (section name + property key)
    // -------------------------------------------------------------------------

    TEST(MduSchemaTest, FindPropertyByParts_ExistingProperty_ReturnsProperty)
    {
        const MduSchema& schema = TestSchema();

        const PropertySchema* prop = schema.FindProperty("general", "fileType");

        ASSERT_NE(prop, nullptr);
        EXPECT_EQ(prop->key, "fileType");
    }

    TEST(MduSchemaTest, FindPropertyByParts_ExistingPropertyUpperCase_ReturnsProperty)
    {
        const MduSchema& schema = TestSchema();

        const PropertySchema* prop = schema.FindProperty("GENERAL", "FILETYPE");

        ASSERT_NE(prop, nullptr);
    }

    TEST(MduSchemaTest, FindPropertyByParts_NonExistingProperty_ReturnsNullptr)
    {
        const MduSchema& schema = TestSchema();

        const PropertySchema* prop = schema.FindProperty("general", "nonexistent_xyz");

        EXPECT_EQ(prop, nullptr);
    }

    // -------------------------------------------------------------------------
    // FindEnumValue
    // -------------------------------------------------------------------------

    TEST(MduSchemaTest, FindEnumValue_ExistingIntEnumValue_ReturnsEnumValue)
    {
        const MduSchema& schema = TestSchema();

        const PropertySchema* prop = schema.FindProperty("geometry.layerType");
        ASSERT_NE(prop, nullptr);

        const EnumValueSchema* enumValue = schema.FindEnumValue(*prop, "1");

        ASSERT_NE(enumValue, nullptr);
        EXPECT_EQ(enumValue->value, "1");
    }

    TEST(MduSchemaTest, FindEnumValue_ExistingStringEnumValue_ReturnsEnumValue)
    {
        const MduSchema& schema = TestSchema();

        const PropertySchema* prop = schema.FindProperty("numerics.verticalAdvectionType");
        ASSERT_NE(prop, nullptr);

        const EnumValueSchema* enumValue = schema.FindEnumValue(*prop, "centralImplicit");

        ASSERT_NE(enumValue, nullptr);
        EXPECT_EQ(enumValue->value, "centralImplicit");
    }

    TEST(MduSchemaTest, FindEnumValue_ExistingStringEnumValueDifferentCase_ReturnsEnumValue)
    {
        const MduSchema& schema = TestSchema();

        const PropertySchema* prop = schema.FindProperty("numerics.verticalAdvectionType");
        ASSERT_NE(prop, nullptr);

        const EnumValueSchema* enumValue = schema.FindEnumValue(*prop, "CENTRALIMPLICIT");

        ASSERT_NE(enumValue, nullptr);
        EXPECT_EQ(enumValue->value, "centralImplicit");
    }

    TEST(MduSchemaTest, FindEnumValue_NonExistingEnumValue_ReturnsNullptr)
    {
        const MduSchema& schema = TestSchema();

        const PropertySchema* prop = schema.FindProperty("geometry.layerType");
        ASSERT_NE(prop, nullptr);

        const EnumValueSchema* enumValue = schema.FindEnumValue(*prop, "nonexistent_xyz");

        EXPECT_EQ(enumValue, nullptr);
    }

    TEST(MduSchemaTest, FindEnumValue_NonEnumProperty_ReturnsNullptr)
    {
        const MduSchema& schema = TestSchema();

        const PropertySchema* prop = schema.FindProperty("general.fileVersion");
        ASSERT_NE(prop, nullptr);
        ASSERT_EQ(prop->value_type, ValueType::String);

        const EnumValueSchema* enumValue = schema.FindEnumValue(*prop, "anyvalue");

        EXPECT_EQ(enumValue, nullptr);
    }

    // -------------------------------------------------------------------------
    // IsObsolete
    // -------------------------------------------------------------------------

    TEST(MduSchemaTest, IsObsolete_ObsoleteProperty_ReturnsTrue)
    {
        const MduSchema& schema = TestSchema();

        const PropertySchema* prop = schema.FindProperty("numerics.qhRelax");
        ASSERT_NE(prop, nullptr);
        ASSERT_EQ(prop->status.type, StatusType::Obsolete);

        EXPECT_TRUE(schema.IsObsolete(*prop, "0.01"));
    }

    TEST(MduSchemaTest, IsObsolete_NonObsoleteProperty_ReturnsFalse)
    {
        const MduSchema& schema = TestSchema();

        const PropertySchema* prop = schema.FindProperty("general.fileType");
        ASSERT_NE(prop, nullptr);
        ASSERT_NE(prop->status.type, StatusType::Obsolete);

        EXPECT_FALSE(schema.IsObsolete(*prop, "modelDef"));
    }

    TEST(MduSchemaTest, IsObsolete_ObsoleteEnumValue_ReturnsTrue)
    {
        const MduSchema& schema = TestSchema();

        const PropertySchema* prop = schema.FindProperty("geometry.layerType");
        ASSERT_NE(prop, nullptr);

        EXPECT_TRUE(schema.IsObsolete(*prop, "4"));
    }

    TEST(MduSchemaTest, IsObsolete_NonObsoleteEnumValue_ReturnsFalse)
    {
        const MduSchema& schema = TestSchema();

        const PropertySchema* prop = schema.FindProperty("geometry.layerType");
        ASSERT_NE(prop, nullptr);

        EXPECT_FALSE(schema.IsObsolete(*prop, "1"));
    }

    TEST(MduSchemaTest, IsObsolete_DeprecatedEnumValue_ReturnsFalse)
    {
        const MduSchema& schema = TestSchema();

        const PropertySchema* prop = schema.FindProperty("geometry.layerType");
        ASSERT_NE(prop, nullptr);

        EXPECT_FALSE(schema.IsObsolete(*prop, "3"));
    }

    // -------------------------------------------------------------------------
    // DefaultValues
    // -------------------------------------------------------------------------

    TEST(MduSchemaTest, DefaultValues_PopulatesEntries)
    {
        const MduSchema& schema = TestSchema();
        const auto& entries = schema.DefaultValues();

        EXPECT_FALSE(entries.empty());
    }

    TEST(MduSchemaTest, DefaultValues_ContainsAllNonObsoleteProperties)
    {
        const MduSchema& schema = TestSchema();
        const auto& entries = schema.DefaultValues();

        for (const auto& sectionSchema : schema.Sections())
            if (sectionSchema.status.type != StatusType::Obsolete)
                for (const auto& propertySchema : sectionSchema.properties)
                    if (!schema.IsObsolete(propertySchema, propertySchema.default_value))
                    {
                        const std::string key = FormatKey(sectionSchema.name, propertySchema.key);
                        EXPECT_TRUE(entries.contains(key)) << "Missing key: " << key;
                    }
    }

    TEST(MduSchemaTest, DefaultValues_DoesNotContainPropertiesFromObsoleteSections)
    {
        const MduSchema& schema = TestSchema();
        const auto& entries = schema.DefaultValues();

        for (const auto& sectionSchema : schema.Sections())
            if (sectionSchema.status.type == StatusType::Obsolete)
                for (const auto& propertySchema : sectionSchema.properties)
                {
                    const std::string key = FormatKey(sectionSchema.name, propertySchema.key);
                    EXPECT_FALSE(entries.contains(key));
                }
    }

    TEST(MduSchemaTest, DefaultValues_DoesNotContainObsoleteProperties)
    {
        const MduSchema& schema = TestSchema();
        const auto& entries = schema.DefaultValues();

        for (const auto& sectionSchema : schema.Sections())
            for (const auto& propertySchema : sectionSchema.properties)
                if (schema.IsObsolete(propertySchema, propertySchema.default_value))
                {
                    const std::string key = FormatKey(sectionSchema.name, propertySchema.key);
                    EXPECT_FALSE(entries.contains(key));
                }
    }

    TEST(MduSchemaTest, DefaultValues_IntPropertyHasCorrectDefaultValue)
    {
        const MduSchema& schema = TestSchema();
        const auto& entries = schema.DefaultValues();

        const std::string key = FormatKey("numerics", "maxNonLinearIterations");
        EXPECT_EQ(std::get<int>(entries.at(key)), 100);
    }

    TEST(MduSchemaTest, DefaultValues_FloatPropertyHasCorrectDefaultValue)
    {
        const MduSchema& schema = TestSchema();
        const auto& entries = schema.DefaultValues();

        const std::string key = FormatKey("geometry", "bedLevUni");
        EXPECT_DOUBLE_EQ(std::get<double>(entries.at(key)), -5.0);
    }

    TEST(MduSchemaTest, DefaultValues_StringPropertyHasCorrectDefaultValue)
    {
        const MduSchema& schema = TestSchema();
        const auto& entries = schema.DefaultValues();

        const std::string key = FormatKey("general", "fileVersion");
        EXPECT_EQ(std::get<std::string>(entries.at(key)), "1.09");
    }

    TEST(MduSchemaTest, DefaultValues_PropertyWithoutSchemaDefault_GetsDummyDefault)
    {
        const MduSchema& schema = TestSchema();
        const auto& entries = schema.DefaultValues();

        for (const auto& sectionSchema : schema.Sections())
            if (sectionSchema.status.type != StatusType::Obsolete)
                for (const auto& propertySchema : sectionSchema.properties)
                    if (propertySchema.default_value.empty() && propertySchema.status.type != StatusType::Obsolete)
                    {
                        const std::string key = FormatKey(sectionSchema.name, propertySchema.key);
                        EXPECT_TRUE(entries.contains(key))
                            << "Expected dummy default for property without schema default: " << key;
                    }
    }

    // -------------------------------------------------------------------------
    // FormatKey
    // -------------------------------------------------------------------------

    TEST(MduSchemaTest, FormatKey_ProducesLowercaseDotSeparatedKey)
    {
        EXPECT_EQ(FormatKey("General", "FileType"), "general.filetype");
    }

    TEST(MduSchemaTest, FormatKey_AlreadyLowerCase_Unchanged)
    {
        EXPECT_EQ(FormatKey("general", "filetype"), "general.filetype");
    }

    // -------------------------------------------------------------------------
    // Global schema sanity checks
    // -------------------------------------------------------------------------

    TEST(MduSchemaTest, Schema_HasAtLeastOneSection)
    {
        EXPECT_FALSE(GetGeneratedMduSchema().Sections().empty());
    }

    TEST(MduSchemaTest, Schema_AllSectionsHaveAtLeastOneProperty)
    {
        for (const auto& section : GetGeneratedMduSchema().Sections())
            EXPECT_FALSE(section.properties.empty()) << "Empty section: " << section.name;
    }

    TEST(MduSchemaTest, Schema_AllPropertiesHaveNonEmptyKey)
    {
        for (const auto& section : GetGeneratedMduSchema().Sections())
            for (const auto& prop : section.properties)
                EXPECT_FALSE(prop.key.empty()) << "Empty key in section: " << section.name;
    }

    TEST(MduSchemaTest, Schema_AllEnumPropertiesHaveAtLeastOneEnumValue)
    {
        for (const auto& section : GetGeneratedMduSchema().Sections())
            for (const auto& prop : section.properties)
                if (prop.value_type == ValueType::StringEnum || prop.value_type == ValueType::IntEnum)
                    EXPECT_FALSE(prop.enum_values.empty())
                        << "Enum property has no values: " << section.name << "." << prop.key;
    }

    TEST(MduSchemaTest, Schema_NonEnumPropertiesHaveNoEnumValues)
    {
        for (const auto& section : GetGeneratedMduSchema().Sections())
            for (const auto& prop : section.properties)
                if (prop.value_type != ValueType::StringEnum && prop.value_type != ValueType::IntEnum)
                    EXPECT_TRUE(prop.enum_values.empty())
                        << "Non-enum property has enum values: " << section.name << "." << prop.key;
    }

    TEST(MduSchemaTest, Schema_DeprecatedOrObsoletePropertiesHaveComment)
    {
        for (const auto& section : GetGeneratedMduSchema().Sections())
            for (const auto& prop : section.properties)
                if (prop.status.type == StatusType::Deprecated || prop.status.type == StatusType::Obsolete)
                    EXPECT_FALSE(prop.status.comment.empty())
                        << "Deprecated/Obsolete property missing comment: " << section.name << "." << prop.key;
    }

    TEST(MduSchemaTest, Schema_DeprecatedOrObsoleteEnumValuesHaveComment)
    {
        for (const auto& section : GetGeneratedMduSchema().Sections())
            for (const auto& prop : section.properties)
                for (const auto& enumValue : prop.enum_values)
                    if (enumValue.status.type == StatusType::Deprecated || enumValue.status.type == StatusType::Obsolete)
                        EXPECT_FALSE(enumValue.status.comment.empty())
                            << "Deprecated/Obsolete enum value missing comment: " << section.name << "." << prop.key
                            << " (value=" << enumValue.value << ")";
    }

    TEST(MduSchemaTest, Schema_ObsoletePropertiesHaveSinceRelease)
    {
        for (const auto& section : GetGeneratedMduSchema().Sections())
            for (const auto& prop : section.properties)
                if (prop.status.type == StatusType::Obsolete)
                    EXPECT_FALSE(prop.status.since.empty())
                        << "Obsolete property missing since: " << section.name << "." << prop.key;
    }

    TEST(MduSchemaTest, Schema_ObsoleteEnumValuesHaveSinceRelease)
    {
        for (const auto& section : GetGeneratedMduSchema().Sections())
            for (const auto& prop : section.properties)
                for (const auto& enumValue : prop.enum_values)
                    if (enumValue.status.type == StatusType::Obsolete)
                        EXPECT_FALSE(enumValue.status.since.empty())
                            << "Obsolete enum value missing since: " << section.name << "." << prop.key
                            << " (value=" << enumValue.value << ")";
    }

    TEST(MduSchemaTest, Schema_FormatOnlySetForApplicableValueTypes)
    {
        for (const auto& section : GetGeneratedMduSchema().Sections())
            for (const auto& prop : section.properties)
                if (prop.format.has_value())
                    EXPECT_TRUE(prop.value_type == ValueType::Float ||
                                prop.value_type == ValueType::FloatList ||
                                prop.value_type == ValueType::DateTime)
                        << "Format set for unsupported value type: " << section.name << "." << prop.key;
    }

    TEST(MduSchemaTest, Schema_DateTimeValueTypeUsesDateOrDateTimeFormat)
    {
        for (const auto& section : GetGeneratedMduSchema().Sections())
            for (const auto& prop : section.properties)
                if (prop.value_type == ValueType::DateTime && prop.format.has_value())
                    EXPECT_TRUE(*prop.format == FormatType::Date || *prop.format == FormatType::DateTime)
                        << "DateTime property has non-date format: " << section.name << "." << prop.key;
    }

    TEST(MduSchemaTest, Schema_FloatOrFloatListValueTypeDoesNotUseDateFormat)
    {
        for (const auto& section : GetGeneratedMduSchema().Sections())
            for (const auto& prop : section.properties)
                if ((prop.value_type == ValueType::Float || prop.value_type == ValueType::FloatList) && prop.format.has_value())
                    EXPECT_TRUE(*prop.format == FormatType::General ||
                                *prop.format == FormatType::Fixed ||
                                *prop.format == FormatType::Scientific)
                        << "Float/FloatList property has a date-related format: " << section.name << "." << prop.key;
    }

} // namespace dflowfm_io::test