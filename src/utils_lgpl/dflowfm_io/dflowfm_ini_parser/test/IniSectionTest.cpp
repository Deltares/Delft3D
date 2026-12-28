#include <gtest/gtest.h>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

#include "ini/IniProperty.h"
#include "ini/IniSection.h"

namespace ini::test
{

    // -------------------------------------------------------------------------
    // Constructors
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, Constructor_EmptyName_ThrowsInvalidArgument)
    {
        EXPECT_THROW(IniSection(""), std::invalid_argument);
    }

    TEST(IniSectionTest, Constructor_ValidName_InitializesProperties)
    {
        IniSection section("TestSection");

        EXPECT_EQ(section.getName(), "TestSection");
        EXPECT_TRUE(section.getProperties().empty());
        EXPECT_TRUE(section.getComments().empty());
        EXPECT_EQ(section.getLineNumber(), 0);
        EXPECT_EQ(section.getProperties().size(), 0);
        EXPECT_EQ(section.getComments().size(), 0);
    }

    TEST(IniSectionTest, Constructor_EmptyNameAndValidSection_ThrowsInvalidArgument)
    {
        IniSection section("TestSection");

        EXPECT_THROW(IniSection("", std::move(section)), std::invalid_argument);
    }

    TEST(IniSectionTest, Constructor_ValidSection_InitializesProperties)
    {
        IniSection section("TestSection");
        section.setLineNumber(2);
        IniProperty property("TestProperty", "TestValue");
        section.addProperty(property);
        section.addComment("TestComment");

        IniSection copied_section("OtherSection", std::move(section));

        EXPECT_EQ(copied_section.getName(), "OtherSection");
        EXPECT_EQ(copied_section.getLineNumber(), 2);
        ASSERT_EQ(copied_section.getProperties().size(), 1);
        EXPECT_EQ(copied_section.getProperties()[0], property);
        ASSERT_EQ(copied_section.getComments().size(), 1);
        EXPECT_EQ(copied_section.getComments()[0], "TestComment");
    }

    // -------------------------------------------------------------------------
    // GetProperties
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, GetProperties_Iteration_NoProperties_BeginEqualsEnd)
    {
        IniSection section("TestSection");

        EXPECT_EQ(section.getProperties().begin(), section.getProperties().end());
    }

    TEST(IniSectionTest, GetProperties_Iteration_WithProperties_IteratesInOrder)
    {
        IniSection section("TestSection");
        section.addProperty("Key1", "Value1");
        section.addProperty("Key2", "Value2");
        section.addProperty("Key3", "Value3");

        auto it = section.getProperties().begin();
        EXPECT_EQ((it++)->getKey(), "Key1");
        EXPECT_EQ((it++)->getKey(), "Key2");
        EXPECT_EQ((it++)->getKey(), "Key3");
        EXPECT_EQ(it, section.getProperties().end());
    }

    TEST(IniSectionTest, GetProperties_ConstOwner_ViewsStoredProperties)
    {
        IniSection mutable_section("TestSection");
        mutable_section.addProperty("Key1", "Value1");
        mutable_section.addProperty("Key2", "Value2");
        const IniSection& section = mutable_section;

        auto properties = section.getProperties();

        EXPECT_EQ(properties.data(), &section.getProperty("Key1"));
        EXPECT_EQ(properties.size(), 2);
    }

    TEST(IniSectionTest, GetProperties_NonConstOwner_ViewsStoredProperties)
    {
        IniSection section("TestSection");
        section.addProperty("Key1", "Value1");
        section.addProperty("Key2", "Value2");

        auto properties = section.getProperties();
        EXPECT_EQ(properties.data(), &section.getProperty("Key1"));

        ASSERT_EQ(properties.size(), 2);
        EXPECT_EQ(properties[0].getValue(), "Value1");
        EXPECT_EQ(properties[1].getValue(), "Value2");
    }

    // -------------------------------------------------------------------------
    // GetProperties size / empty
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, GetProperties_Size_NoProperties_ReturnsZero)
    {
        IniSection section("TestSection");

        EXPECT_EQ(section.getProperties().size(), 0);
    }

    TEST(IniSectionTest, GetProperties_Size_WithProperties_ReturnsPropertyCount)
    {
        IniSection section("TestSection");
        section.addProperty("Key1", "Value1");
        section.addProperty("Key2", "Value2");

        EXPECT_EQ(section.getProperties().size(), 2);
    }

    TEST(IniSectionTest, GetProperties_Empty_NoProperties_ReturnsTrue)
    {
        IniSection section("TestSection");

        EXPECT_TRUE(section.getProperties().empty());
    }

    TEST(IniSectionTest, GetProperties_Empty_WithProperties_ReturnsFalse)
    {
        IniSection section("TestSection");
        section.addProperty("Key1", "Value1");

        EXPECT_FALSE(section.getProperties().empty());
    }

    // -------------------------------------------------------------------------
    // AddProperty - key/value
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, AddProperty_EmptyKey_ThrowsInvalidArgument)
    {
        IniSection section("TestSection");

        EXPECT_THROW(section.addProperty("", "Value"), std::invalid_argument);
    }

    TEST(IniSectionTest, AddProperty_ValidStringValue_AddsPropertyWithValue)
    {
        IniSection section("TestSection");

        IniProperty& added_property = section.addProperty("TestKey", "TestValue");

        EXPECT_EQ(added_property.getKey(), "TestKey");
        EXPECT_EQ(added_property.getValue(), "TestValue");
        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], added_property);
    }

    TEST(IniSectionTest, AddProperty_ValidIntValue_AddsPropertyWithValue)
    {
        IniSection section("TestSection");

        IniProperty& added_property = section.addProperty("TestKey", 42);

        EXPECT_EQ(added_property.getKey(), "TestKey");
        EXPECT_EQ(added_property.getValue(), "42");
        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], added_property);
    }

    TEST(IniSectionTest, AddProperty_ValidFloatValue_AddsPropertyWithValue)
    {
        IniSection section("TestSection");

        IniProperty& added_property = section.addProperty("TestKey", 1.22f);

        EXPECT_EQ(added_property.getKey(), "TestKey");
        EXPECT_EQ(added_property.getValue(), "1.22");
        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], added_property);
    }

    TEST(IniSectionTest, AddProperty_ValidDoubleValue_AddsPropertyWithValue)
    {
        IniSection section("TestSection");

        IniProperty& added_property = section.addProperty("TestKey", 2.71);

        EXPECT_EQ(added_property.getKey(), "TestKey");
        EXPECT_EQ(added_property.getValue(), "2.71");
        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], added_property);
    }

    TEST(IniSectionTest, AddProperty_SamePropertyKey_AddsBothProperties)
    {
        IniSection section("TestSection");

        section.addProperty("TestKey", "TestValue");
        section.addProperty("TestKey", "TestValue");

        ASSERT_EQ(section.getProperties().size(), 2);
        EXPECT_EQ(section.getProperties()[0].getKey(), "TestKey");
        EXPECT_EQ(section.getProperties()[1].getKey(), "TestKey");
    }

    // -------------------------------------------------------------------------
    // AddProperty - IniProperty
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, AddProperty_ValidProperty_AddsProperty)
    {
        IniSection section("TestSection");
        IniProperty property("TestKey", "TestValue");

        IniProperty& added_property = section.addProperty(property);

        ASSERT_EQ(section.getProperties().size(), 1);
        ASSERT_EQ(section.getProperties()[0], property);
        EXPECT_EQ(added_property, property);
    }

    TEST(IniSectionTest, AddProperty_SamePropertyAdded_AddsBothProperties)
    {
        IniSection section("TestSection");
        IniProperty property1("TestKey", "TestValue");
        IniProperty property2("TestKey", "TestValue");

        section.addProperty(property1);
        section.addProperty(property2);

        ASSERT_EQ(section.getProperties().size(), 2);
        EXPECT_EQ(section.getProperties()[0], property1);
        EXPECT_EQ(section.getProperties()[1], property2);
    }

    TEST(IniSectionTest, AddProperty_ValidProperties_AddsPropertyAndPreservesOrder)
    {
        IniSection section("TestSection");
        IniProperty property1("TestKey1", "TestValue1");
        IniProperty property2("TestKey2", "TestValue2");
        IniProperty property3("TestKey3", "TestValue3");

        section.addProperty(property3);
        section.addProperty(property2);
        section.addProperty(property1);

        ASSERT_EQ(section.getProperties().size(), 3);
        EXPECT_EQ(section.getProperties()[0], property3);
        EXPECT_EQ(section.getProperties()[1], property2);
        EXPECT_EQ(section.getProperties()[2], property1);
    }

    // -------------------------------------------------------------------------
    // AddProperty - key/values
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, AddProperty_EmptyKeyAndValidValues_ThrowsInvalidArgument)
    {
        IniSection section("TestSection");

        EXPECT_THROW(section.addProperty("", std::vector<int>{1, 2, 4}), std::invalid_argument);
    }

    TEST(IniSectionTest, AddProperty_EmptyValues_AddsPropertyWithEmptyValue)
    {
        IniSection section("TestSection");

        IniProperty& added_property = section.addProperty("TestKey", std::vector<std::string>{});

        EXPECT_EQ(added_property.getKey(), "TestKey");
        EXPECT_TRUE(added_property.getValue().empty());
        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], added_property);
    }

    TEST(IniSectionTest, AddProperty_ValidValuesAndSpaceSeparator_AddsPropertyWithMultiValue)
    {
        IniSection section("TestSection");

        IniProperty& added_property = section.addProperty("TestKey", std::vector<int>{8, 9, 2}, ' ');

        EXPECT_EQ(added_property.getKey(), "TestKey");
        EXPECT_EQ(added_property.getValue(), "8 9 2");
        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], added_property);
    }

    TEST(IniSectionTest, AddProperty_ValidValuesAndSemicolonSeparator_AddsPropertyWithMultiValue)
    {
        IniSection section("TestSection");

        IniProperty& added_property = section.addProperty("TestKey", std::vector<int>{8, 9, 2}, ';');

        EXPECT_EQ(added_property.getKey(), "TestKey");
        EXPECT_EQ(added_property.getValue(), "8;9;2");
        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], added_property);
    }

    // -------------------------------------------------------------------------
    // AddProperties - key/values
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, AddProperties_EmptyKey_ThrowsInvalidArgument)
    {
        IniSection section("TestSection");

        EXPECT_THROW(section.addProperties("", std::vector<std::string>{"TestValue"}), std::invalid_argument);
    }

    TEST(IniSectionTest, AddProperties_EmptyValues_AddsNoProperties)
    {
        IniSection section("TestSection");

        section.addProperties("TestKey", std::vector<std::string>{});

        EXPECT_TRUE(section.getProperties().empty());
    }

    TEST(IniSectionTest, AddProperties_ValidIntValues_AddsProperties)
    {
        IniSection section("TestSection");

        section.addProperties("TestKey", std::vector<int>{12, 34});

        ASSERT_EQ(section.getProperties().size(), 2);
        EXPECT_EQ(section.getProperties()[0].getKey(), "TestKey");
        EXPECT_EQ(section.getProperties()[0].getValue(), "12");
        EXPECT_EQ(section.getProperties()[1].getKey(), "TestKey");
        EXPECT_EQ(section.getProperties()[1].getValue(), "34");
    }

    TEST(IniSectionTest, AddProperties_ValidFloatValues_AddsProperties)
    {
        IniSection section("TestSection");

        section.addProperties("TestKey", std::vector<float>{0.1f, 0.2f});

        ASSERT_EQ(section.getProperties().size(), 2);
        EXPECT_EQ(section.getProperties()[0].getKey(), "TestKey");
        EXPECT_EQ(section.getProperties()[0].getValue(), "0.1");
        EXPECT_EQ(section.getProperties()[1].getKey(), "TestKey");
        EXPECT_EQ(section.getProperties()[1].getValue(), "0.2");
    }

    TEST(IniSectionTest, AddProperties_ValidDoubleValues_AddsProperties)
    {
        IniSection section("TestSection");

        section.addProperties("TestKey", std::vector<double>{10.1, 20.2});

        ASSERT_EQ(section.getProperties().size(), 2);
        EXPECT_EQ(section.getProperties()[0].getKey(), "TestKey");
        EXPECT_EQ(section.getProperties()[0].getValue(), "10.1");
        EXPECT_EQ(section.getProperties()[1].getKey(), "TestKey");
        EXPECT_EQ(section.getProperties()[1].getValue(), "20.2");
    }

    TEST(IniSectionTest, AddProperties_ValidStringValues_AddsProperties)
    {
        IniSection section("TestSection");

        section.addProperties("TestKey", std::vector<std::string>{"TestValue", "TestValue"});

        ASSERT_EQ(section.getProperties().size(), 2);
        EXPECT_EQ(section.getProperties()[0].getKey(), "TestKey");
        EXPECT_EQ(section.getProperties()[0].getValue(), "TestValue");
        EXPECT_EQ(section.getProperties()[1].getKey(), "TestKey");
        EXPECT_EQ(section.getProperties()[1].getValue(), "TestValue");
    }

    // -------------------------------------------------------------------------
    // AddProperties - IniProperty collection
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, AddProperties_EmptyCollection_AddsNoProperties)
    {
        IniSection section("TestSection");

        section.addProperties({});

        EXPECT_TRUE(section.getProperties().empty());
    }

    TEST(IniSectionTest, AddProperties_ValidProperties_AddsProperties)
    {
        IniSection section("TestSection");
        IniProperty property1("TestKey1", "TestValue1");
        IniProperty property2("TestKey2", "TestValue2");

        section.addProperties({property1, property2});

        ASSERT_EQ(section.getProperties().size(), 2);
        EXPECT_EQ(section.getProperties()[0], property1);
        EXPECT_EQ(section.getProperties()[1], property2);
    }

    // -------------------------------------------------------------------------
    // HasProperty
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, HasProperty_EmptyKey_ThrowsInvalidArgument)
    {
        IniSection section("TestSection");

        EXPECT_THROW(section.hasProperty(""), std::invalid_argument);
    }

    class IniSectionHasPropertyCaseInsensitiveTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniSectionHasPropertyCaseInsensitiveTest, HasProperty_ExistingKeyCaseInsensitive_ReturnsTrue)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "TestValue");

        EXPECT_TRUE(section.hasProperty(GetParam()));
    }

    INSTANTIATE_TEST_SUITE_P(IniSectionTest, IniSectionHasPropertyCaseInsensitiveTest,
                             ::testing::Values("testkey", "TestKey", "TESTKEY"));

    TEST(IniSectionTest, HasProperty_PropertyDoesNotExist_ReturnsFalse)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "TestValue");

        EXPECT_FALSE(section.hasProperty("OtherKey"));
    }

    // -------------------------------------------------------------------------
    // GetProperty
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, GetProperty_EmptyKey_ThrowsInvalidArgument)
    {
        IniSection section("TestSection");

        EXPECT_THROW(section.getProperty(""), std::invalid_argument);
    }

    class IniSectionGetPropertyCaseInsensitiveTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniSectionGetPropertyCaseInsensitiveTest, GetProperty_ExistingKeyCaseInsensitive_ReturnsProperty)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        const IniProperty& found_property = section.getProperty(GetParam());

        EXPECT_EQ(found_property.getKey(), "TestKey");
    }

    INSTANTIATE_TEST_SUITE_P(IniSectionTest, IniSectionGetPropertyCaseInsensitiveTest,
                             ::testing::Values("testkey", "TestKey", "TESTKEY"));

    TEST(IniSectionTest, GetProperty_NonExistingKey_ThrowsOutOfRange)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        EXPECT_THROW(section.getProperty("NonExistingKey"), std::out_of_range);
    }

    // -------------------------------------------------------------------------
    // FindProperty
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, FindProperty_EmptyKey_ThrowsInvalidArgument)
    {
        IniSection section("TestSection");

        EXPECT_THROW(section.findProperty(""), std::invalid_argument);
    }

    class IniSectionFindPropertyCaseInsensitiveTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniSectionFindPropertyCaseInsensitiveTest, FindProperty_ExistingKeyCaseInsensitive_ReturnsProperty)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        const IniProperty* found_property = section.findProperty(GetParam());

        ASSERT_NE(found_property, nullptr);
        EXPECT_EQ(found_property->getKey(), "TestKey");
    }

    INSTANTIATE_TEST_SUITE_P(IniSectionTest, IniSectionFindPropertyCaseInsensitiveTest,
                             ::testing::Values("testkey", "TestKey", "TESTKEY"));

    TEST(IniSectionTest, FindProperty_NonExistingKey_ReturnsNullptr)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        EXPECT_EQ(section.findProperty("NonExistingKey"), nullptr);
    }

    TEST(IniSectionTest, FindProperty_MultiplePropertiesSameKey_ReturnsFirstMatch)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "FirstValue");
        section.addProperty("TestKey", "SecondValue");

        const IniProperty* found_property = section.findProperty("TestKey");

        ASSERT_NE(found_property, nullptr);
        EXPECT_EQ(found_property->getValue(), "FirstValue");
    }

    // -------------------------------------------------------------------------
    // GetPropertyValue - string
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, GetPropertyValue_EmptyKey_ThrowsInvalidArgument)
    {
        IniSection section("TestSection");

        EXPECT_THROW(section.getPropertyValue(""), std::invalid_argument);
    }

    class IniSectionGetPropertyValueCaseInsensitiveTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniSectionGetPropertyValueCaseInsensitiveTest, GetPropertyValue_ExistingKeyCaseInsensitive_ReturnsValue)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        const std::string value = section.getPropertyValue(GetParam());

        EXPECT_EQ(value, "TestValue");
    }

    INSTANTIATE_TEST_SUITE_P(IniSectionTest, IniSectionGetPropertyValueCaseInsensitiveTest,
                             ::testing::Values("testkey", "TestKey", "TESTKEY"));

    TEST(IniSectionTest, GetPropertyValue_NonExistingKey_ReturnsDefaultValue)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        const std::string value = section.getPropertyValue("NonExistentKey", "DefaultValue");

        EXPECT_EQ(value, "DefaultValue");
    }

    // -------------------------------------------------------------------------
    // GetPropertyValue - generic
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, GetPropertyValueGeneric_EmptyKey_ThrowsInvalidArgument)
    {
        IniSection section("TestSection");

        EXPECT_THROW(section.getPropertyValue<std::string>(""), std::invalid_argument);
    }

    TEST(IniSectionTest, GetPropertyValueGeneric_NonExistingKey_ReturnsDefaultValue)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        const std::string value = section.getPropertyValue<std::string>("NonExistentKey", "DefaultValue");

        EXPECT_EQ(value, "DefaultValue");
    }

    class IniSectionGetPropertyValueGenericCaseInsensitiveTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniSectionGetPropertyValueGenericCaseInsensitiveTest,
           GetPropertyValueGeneric_ExistingKeyCaseInsensitive_ReturnsValue)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        const std::string value = section.getPropertyValue<std::string>(GetParam());

        EXPECT_EQ(value, "TestValue");
    }

    INSTANTIATE_TEST_SUITE_P(IniSectionTest, IniSectionGetPropertyValueGenericCaseInsensitiveTest,
                             ::testing::Values("testkey", "TestKey", "TESTKEY"));

    TEST(IniSectionTest, GetPropertyValueGeneric_EmptyValue_ReturnsDefaultValue)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "");

        const std::string value = section.getPropertyValue<std::string>("TestKey", "DefaultValue");

        EXPECT_EQ(value, "DefaultValue");
    }

    TEST(IniSectionTest, GetPropertyValueGeneric_ValidIntValue_ReturnsConvertedValue)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "42");

        const int value = section.getPropertyValue<int>("TestKey");

        EXPECT_EQ(value, 42);
    }

    TEST(IniSectionTest, GetPropertyValueGeneric_ValidFloatValue_ReturnsConvertedValue)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "1.1300000e+00");

        const double value = section.getPropertyValue<float>("TestKey");

        EXPECT_DOUBLE_EQ(value, 1.13f);
    }

    TEST(IniSectionTest, GetPropertyValueGeneric_ValidDoubleValue_ReturnsConvertedValue)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "2.7100000e+00");

        const double value = section.getPropertyValue<double>("TestKey");

        EXPECT_DOUBLE_EQ(value, 2.71);
    }

    TEST(IniSectionTest, GetPropertyValueGeneric_ValidStringValue_ReturnsConvertedValue)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "TestValue");

        const std::string value = section.getPropertyValue<std::string>("TestKey");

        EXPECT_EQ(value, "TestValue");
    }

    TEST(IniSectionTest, GetPropertyValueGeneric_InvalidIntValue_ReturnsDefault)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "TestValue");

        const int value = section.getPropertyValue<int>("TestKey", -1);

        EXPECT_EQ(value, -1);
    }

    TEST(IniSectionTest, GetPropertyValueGeneric_InvalidFloatValue_ReturnsDefault)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "TestValue");

        const float value = section.getPropertyValue<float>("TestKey", -999.0f);

        EXPECT_FLOAT_EQ(value, -999.0f);
    }

    TEST(IniSectionTest, GetPropertyValueGeneric_InvalidDoubleValue_ReturnsDefault)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "TestValue");

        const double value = section.getPropertyValue<double>("TestKey", -999.0);

        EXPECT_DOUBLE_EQ(value, -999.0);
    }

    // -------------------------------------------------------------------------
    // GetAllPropertyValues - string
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, GetAllPropertyValues_EmptyKey_ThrowsInvalidArgument)
    {
        IniSection section("TestSection");

        EXPECT_THROW(section.getAllPropertyValues(""), std::invalid_argument);
    }

    TEST(IniSectionTest, GetAllPropertyValues_NonExistingKey_ReturnsEmptyCollection)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        const std::vector<std::string> values = section.getAllPropertyValues("NonExistentKey");

        EXPECT_TRUE(values.empty());
    }

    TEST(IniSectionTest, GetAllPropertyValues_EmptyValues_ReturnsEmptyCollection)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "");
        section.addProperty("TestKey", "");

        const std::vector<std::string> values = section.getAllPropertyValues("TestKey");

        EXPECT_TRUE(values.empty());
    }

    class IniSectionGetAllPropertyValuesCaseInsensitiveTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniSectionGetAllPropertyValuesCaseInsensitiveTest,
           GetAllPropertyValues_ExistingKeyCaseInsensitive_ReturnsValues)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue1");
        section.addProperty("TestKey", "TestValue2");

        const std::vector<std::string> values = section.getAllPropertyValues(GetParam());

        const std::vector<std::string> expected = {"TestValue1", "TestValue2"};
        EXPECT_EQ(values, expected);
    }

    INSTANTIATE_TEST_SUITE_P(IniSectionTest, IniSectionGetAllPropertyValuesCaseInsensitiveTest,
                             ::testing::Values("testkey", "TestKey", "TESTKEY"));

    // -------------------------------------------------------------------------
    // GetAllPropertyValues - generic
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, GetAllPropertyValuesGeneric_EmptyKey_ThrowsInvalidArgument)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue1");

        EXPECT_THROW(section.getAllPropertyValues<int>(""), std::invalid_argument);
    }

    TEST(IniSectionTest, GetAllPropertyValuesGeneric_NonExistingKey_ReturnsEmptyCollection)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        const std::vector<int> values = section.getAllPropertyValues<int>("NonExistentKey");

        EXPECT_TRUE(values.empty());
    }

    TEST(IniSectionTest, GetAllPropertyValuesGeneric_EmptyValues_ReturnsEmptyCollection)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "");
        section.addProperty("TestKey", "");

        const std::vector<int> values = section.getAllPropertyValues<int>("TestKey");

        EXPECT_TRUE(values.empty());
    }

    TEST(IniSectionTest, GetAllPropertyValuesGeneric_ValidIntValues_ReturnsConvertedValues)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "1");
        section.addProperty("TestKey", "9");

        const std::vector<int> values = section.getAllPropertyValues<int>("TestKey");

        const std::vector<int> expected = {1, 9};
        EXPECT_EQ(values, expected);
    }

    TEST(IniSectionTest, GetAllPropertyValuesGeneric_ValidFloatValues_ReturnsConvertedValues)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "0.1000000e+00");
        section.addProperty("TestKey", "0.2000000e+00");

        const std::vector<float> values = section.getAllPropertyValues<float>("TestKey");

        ASSERT_EQ(values.size(), 2);
        EXPECT_FLOAT_EQ(values[0], 0.1f);
        EXPECT_FLOAT_EQ(values[1], 0.2f);
    }

    TEST(IniSectionTest, GetAllPropertyValuesGeneric_ValidDoubleValues_ReturnsConvertedValues)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "3.0200000e+00");
        section.addProperty("TestKey", "5.1100000e+00");

        const std::vector<double> values = section.getAllPropertyValues<double>("TestKey");

        ASSERT_EQ(values.size(), 2);
        EXPECT_DOUBLE_EQ(values[0], 3.02);
        EXPECT_DOUBLE_EQ(values[1], 5.11);
    }

    TEST(IniSectionTest, GetAllPropertyValuesGeneric_ValidStringValues_ReturnsConvertedValues)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "TestValue");
        section.addProperty("TestKey", "TestValue");

        const std::vector<std::string> values = section.getAllPropertyValues<std::string>("TestKey");

        const std::vector<std::string> expected = {"TestValue", "TestValue"};
        EXPECT_EQ(values, expected);
    }

    TEST(IniSectionTest, GetAllPropertyValuesGeneric_InvalidFormattedValue_ReturnsEmptyCollection)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "TestValue1");
        section.addProperty("TestKey", "TestValue2");

        const std::vector<double> values = section.getAllPropertyValues<double>("TestKey");

        EXPECT_TRUE(values.empty());
    }

    // -------------------------------------------------------------------------
    // GetPropertyValues
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, GetPropertyValues_EmptyKey_ThrowsInvalidArgument)
    {
        IniSection section("TestSection");

        EXPECT_THROW(section.getPropertyValues<std::string>(""), std::invalid_argument);
    }

    class IniSectionGetPropertyValuesCaseInsensitiveTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniSectionGetPropertyValuesCaseInsensitiveTest,
           GetPropertyValues_ExistingKeyCaseInsensitive_ReturnsConvertedValues)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "1 2 3");

        const std::vector<int> values = section.getPropertyValues<int>(GetParam());

        const std::vector<int> expected = {1, 2, 3};
        EXPECT_EQ(values, expected);
    }

    INSTANTIATE_TEST_SUITE_P(IniSectionTest, IniSectionGetPropertyValuesCaseInsensitiveTest,
                             ::testing::Values("testkey", "TestKey", "TESTKEY"));

    TEST(IniSectionTest, GetPropertyValues_NonExistingKey_ReturnsEmptyCollection)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        const std::vector<std::string> values = section.getPropertyValues<std::string>("NonExistentKey");

        EXPECT_TRUE(values.empty());
    }

    TEST(IniSectionTest, GetPropertyValues_EmptyValue_ReturnsEmptyCollection)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "");

        const std::vector<std::string> values = section.getPropertyValues<std::string>("TestKey");

        EXPECT_TRUE(values.empty());
    }

    TEST(IniSectionTest, GetPropertyValues_ValidFormattedValueAndSpaceDelimiter_ReturnsConvertedValues)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "10 20 30");

        const std::vector<int> values = section.getPropertyValues<int>("TestKey", ' ');

        const std::vector<int> expected = {10, 20, 30};
        EXPECT_EQ(values, expected);
    }

    TEST(IniSectionTest, GetPropertyValues_ValidFormattedValueAndSemicolonDelimiter_ReturnsConvertedValues)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "10;20;30");

        const std::vector<int> values = section.getPropertyValues<int>("TestKey", ';');

        const std::vector<int> expected = {10, 20, 30};
        EXPECT_EQ(values, expected);
    }

    TEST(IniSectionTest, GetPropertyValues_ValidFormattedValueAndNewlineDelimiter_ReturnsConvertedValues)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "3 6 \n 9 \r\n 12");

        const std::vector<int> values = section.getPropertyValues<int>("TestKey");

        const std::vector<int> expected = {3, 6, 9, 12};
        EXPECT_EQ(values, expected);
    }

    TEST(IniSectionTest, GetPropertyValues_InvalidFormattedValue_ReturnsEmptyCollection)
    {
        IniSection section("ectionName");
        section.addProperty("TestKey", "TestValue");

        const std::vector<int> values = section.getPropertyValues<int>("TestKey");

        EXPECT_TRUE(values.empty());
    }

    // -------------------------------------------------------------------------
    // SetPropertyValue - key/value
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, SetPropertyValue_EmptyKeyAndValidValue_ThrowsInvalidArgument)
    {
        IniSection section("TestSection");

        EXPECT_THROW(section.setPropertyValue("", "TestValue"), std::invalid_argument);
    }

    class IniSectionSetPropertyValueCaseInsensitiveTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniSectionSetPropertyValueCaseInsensitiveTest,
           SetPropertyValue_ExistingKeyCaseInsensitive_UpdatesPropertyValue)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        IniProperty& updated_property = section.setPropertyValue(GetParam(), "UpdatedValue");

        EXPECT_EQ(updated_property.getKey(), "TestKey");
        EXPECT_EQ(updated_property.getValue(), "UpdatedValue");
        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], updated_property);
    }

    INSTANTIATE_TEST_SUITE_P(IniSectionTest, IniSectionSetPropertyValueCaseInsensitiveTest,
                             ::testing::Values("testkey", "TestKey", "TESTKEY"));

    TEST(IniSectionTest, SetPropertyValue_ExistingKeyAndEmptyValue_UpdatesPropertyToEmptyValue)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        IniProperty& updated_property = section.setPropertyValue("TestKey", "");

        EXPECT_EQ(updated_property.getKey(), "TestKey");
        EXPECT_TRUE(updated_property.getValue().empty());
        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], updated_property);
    }

    TEST(IniSectionTest, SetPropertyValue_NonExistingKeyAndValidValue_AddsPropertyWithValue)
    {
        IniSection section("TestSection");

        IniProperty& added_property = section.setPropertyValue("TestKey", "TestValue");

        EXPECT_EQ(added_property.getKey(), "TestKey");
        EXPECT_EQ(added_property.getValue(), "TestValue");
        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], added_property);
    }

    TEST(IniSectionTest, SetPropertyValue_NonExistingKeyAndEmptyValue_AddsPropertyWithEmptyValue)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        IniProperty& added_property = section.setPropertyValue("TestKey", "");

        EXPECT_EQ(added_property.getKey(), "TestKey");
        EXPECT_TRUE(added_property.getValue().empty());
        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], added_property);
    }

    // -------------------------------------------------------------------------
    // SetPropertyValues - key/values
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, SetPropertyValues_EmptyKeyAndValidValues_ThrowsInvalidArgument)
    {
        IniSection section("TestSection");

        EXPECT_THROW(section.setPropertyValues("", std::vector<int>{1, 2, 2}), std::invalid_argument);
    }

    class IniSectionSetPropertyValuesCaseInsensitiveTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniSectionSetPropertyValuesCaseInsensitiveTest,
           SetPropertyValues_ExistingKeyCaseInsensitive_UpdatesPropertyValue)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        IniProperty& updated_property = section.setPropertyValues(GetParam(), std::vector<int>{9, 2, 9});

        EXPECT_EQ(updated_property.getKey(), "TestKey");
        EXPECT_EQ(updated_property.getValue(), "9 2 9");
        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], updated_property);
    }

    INSTANTIATE_TEST_SUITE_P(IniSectionTest, IniSectionSetPropertyValuesCaseInsensitiveTest,
                             ::testing::Values("testkey", "TestKey", "TESTKEY"));

    TEST(IniSectionTest, SetPropertyValues_ExistingKeyAndValidValuesAndSpaceSeparator_UpdatesPropertyValue)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        IniProperty& updated_property = section.setPropertyValues("TestKey", std::vector<int>{1, 1, 1}, ' ');

        EXPECT_EQ(updated_property.getKey(), "TestKey");
        EXPECT_EQ(updated_property.getValue(), "1 1 1");
        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], updated_property);
    }

    TEST(IniSectionTest, SetPropertyValues_ExistingKeyAndValidValuesAndSemicolonSeparator_UpdatesPropertyValue)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        IniProperty& updated_property = section.setPropertyValues("TestKey", std::vector<int>{1, 1, 1}, ';');

        EXPECT_EQ(updated_property.getKey(), "TestKey");
        EXPECT_EQ(updated_property.getValue(), "1;1;1");
        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], updated_property);
    }

    TEST(IniSectionTest, SetPropertyValues_ExistingKeyAndEmptyValues_UpdatesPropertyToEmptyValue)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        IniProperty& updated_property = section.setPropertyValues("TestKey", std::vector<int>{});

        EXPECT_EQ(updated_property.getKey(), "TestKey");
        EXPECT_TRUE(updated_property.getValue().empty());
        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], updated_property);
    }

    TEST(IniSectionTest, SetPropertyValues_NonExistingKeyAndValidValuesAndSpaceSeparator_AddsPropertyWithValue)
    {
        IniSection section("TestSection");

        IniProperty& added_property = section.setPropertyValues("TestKey", std::vector<int>{9, 2, 1}, ' ');

        EXPECT_EQ(added_property.getKey(), "TestKey");
        EXPECT_EQ(added_property.getValue(), "9 2 1");
        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], added_property);
    }

    TEST(IniSectionTest, SetPropertyValues_NonExistingKeyAndValidValuesAndSemicolonSeparator_AddsPropertyWithValue)
    {
        IniSection section("TestSection");

        IniProperty& added_property = section.setPropertyValues("TestKey", std::vector<int>{9, 2, 1}, ';');

        EXPECT_EQ(added_property.getKey(), "TestKey");
        EXPECT_EQ(added_property.getValue(), "9;2;1");
        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], added_property);
    }

    TEST(IniSectionTest, SetPropertyValues_NonExistingKeyAndEmptyValues_AddsPropertyWithEmptyValue)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "TestValue");

        IniProperty& added_property = section.setPropertyValues("TestKey", std::vector<double>{});

        EXPECT_EQ(added_property.getKey(), "TestKey");
        EXPECT_TRUE(added_property.getValue().empty());
        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], added_property);
    }

    // -------------------------------------------------------------------------
    // RemoveProperty
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, RemoveProperty_ExistingProperty_RemovesProperty)
    {
        IniSection section("TestSection");
        IniProperty property("TestKey");
        section.addProperty(property);

        section.removeProperty(property);

        EXPECT_TRUE(section.getProperties().empty());
    }

    TEST(IniSectionTest, RemoveProperty_SamePropertyDifferentInstance_RemovesProperty)
    {
        IniSection section("TestSection");
        IniProperty property1("TestKey");
        IniProperty property2("TestKey");

        section.addProperty(property1);
        section.removeProperty(property2);

        EXPECT_TRUE(section.getProperties().empty());
    }

    TEST(IniSectionTest, RemoveProperty_DifferentProperty_DoesNotRemoveProperty)
    {
        IniSection section("TestSection");
        IniProperty property1("TestKey");
        IniProperty property2("OtherKey");

        section.addProperty(property1);
        section.removeProperty(property2);

        ASSERT_EQ(section.getProperties().size(), 1);
        EXPECT_EQ(section.getProperties()[0], property1);
    }

    TEST(IniSectionTest, RemoveProperty_ExistingProperty_PreservesOrder)
    {
        IniSection section("TestSection");
        section.addProperty("Key1", "Value1");
        section.addProperty("Key2", "Value2");
        section.addProperty("Key1", "Value3");

        section.removeProperty(section.getProperties()[0]);

        section.addProperty("Key3", "Value4");

        ASSERT_EQ(section.getProperties().size(), 3);
        EXPECT_EQ(section.getProperties()[0].getKey(), "Key2");
        EXPECT_EQ(section.getProperties()[1].getKey(), "Key1");
        EXPECT_EQ(section.getProperties()[2].getKey(), "Key3");
    }

    // -------------------------------------------------------------------------
    // RemoveAllProperties - by key
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, RemoveAllProperties_EmptyKey_ThrowsInvalidArgument)
    {
        IniSection section("TestSection");

        EXPECT_THROW(section.removeAllProperties(""), std::invalid_argument);
    }

    class IniSectionRemoveAllPropertiesCaseInsensitiveTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniSectionRemoveAllPropertiesCaseInsensitiveTest,
           RemoveAllProperties_ExistingKeyCaseInsensitive_RemovesMatchingProperties)
    {
        IniSection section("TestSection");
        section.addProperty("Key1", "Value1");
        section.addProperty("Key2", "Value2");
        section.addProperty("Key1", "Value3");

        section.removeAllProperties(GetParam());

        EXPECT_FALSE(section.hasProperty("Key1"));
        EXPECT_EQ(section.getProperties().size(), 1);
    }

    INSTANTIATE_TEST_SUITE_P(IniSectionTest, IniSectionRemoveAllPropertiesCaseInsensitiveTest,
                             ::testing::Values("key1", "Key1", "KEY1"));

    TEST(IniSectionTest, RemoveAllProperties_NonExistingKey_DoesNothing)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "Value1");

        section.removeAllProperties("NonExistingKey");

        EXPECT_EQ(section.getProperties().size(), 1);
    }

    // -------------------------------------------------------------------------
    // RemoveAllProperties - by predicate
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, RemoveAllProperties_PredicateMatches_RemovesMatchingProperties)
    {
        IniSection section("TestSection");
        section.addProperty("Key1", "Value1");
        section.addProperty("Key2", "Value2");
        section.addProperty("Key1", "Value1");

        section.removeAllProperties([](const IniProperty& p) { return p.getValue() == "Value1"; });

        EXPECT_FALSE(section.hasProperty("Key1"));
        EXPECT_EQ(section.getProperties().size(), 1);
    }

    TEST(IniSectionTest, RemoveAllProperties_PredicateDoesNotMatch_DoesNothing)
    {
        IniSection section("TestSection");
        section.addProperty("TestKey", "Value1");

        section.removeAllProperties([](const IniProperty&) { return false; });

        EXPECT_EQ(section.getProperties().size(), 1);
    }

    // -------------------------------------------------------------------------
    // ClearProperties
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, ClearProperties_WithProperties_RemovesAllProperties)
    {
        IniSection section("TestSection");
        section.addProperty("Key1", "Value1");
        section.addProperty("Key2", "Value2");

        section.clearProperties();

        EXPECT_TRUE(section.getProperties().empty());
    }

    TEST(IniSectionTest, ClearProperties_WithoutProperties_DoesNothing)
    {
        IniSection section("TestSection");

        section.clearProperties();

        EXPECT_TRUE(section.getProperties().empty());
    }

    // -------------------------------------------------------------------------
    // RenameProperties
    // -------------------------------------------------------------------------

    class IniSectionRenamePropertiesInvalidKeyTest
        : public ::testing::TestWithParam<std::pair<std::string, std::string>>
    {
    };

    TEST_P(IniSectionRenamePropertiesInvalidKeyTest, RenameProperties_KeyIsEmpty_ThrowsInvalidArgument)
    {
        IniSection section("TestSection");
        auto [old_key, new_key] = GetParam();

        EXPECT_THROW(section.renameProperties(old_key, new_key), std::invalid_argument);
    }

    INSTANTIATE_TEST_SUITE_P(IniSectionTest, IniSectionRenamePropertiesInvalidKeyTest,
                             ::testing::Values(std::make_pair("", "TestProperty"), std::make_pair("TestProperty", "")));

    class IniSectionRenamePropertiesCaseInsensitiveTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniSectionRenamePropertiesCaseInsensitiveTest, RenameProperties_ExistingKeyCaseInsensitive_KeyRenamed)
    {
        IniSection section("TestSection");
        section.addProperty("Key1", "Value1");
        section.addProperty("Key2", "Value2");
        section.addProperty("Key1", "Value3");

        section.renameProperties(GetParam(), "NewKey");

        ASSERT_EQ(section.getProperties().size(), 3);
        EXPECT_EQ(section.getProperties()[0].getKey(), "NewKey");
        EXPECT_EQ(section.getProperties()[1].getKey(), "Key2");
        EXPECT_EQ(section.getProperties()[2].getKey(), "NewKey");
    }

    INSTANTIATE_TEST_SUITE_P(IniSectionTest, IniSectionRenamePropertiesCaseInsensitiveTest,
                             ::testing::Values("key1", "Key1", "KEY1"));

    TEST(IniSectionTest, RenameProperties_NonExistingKey_NoChanges)
    {
        IniSection section("ectionName");
        section.addProperty("Key1", "Value1");
        section.addProperty("Key2", "Value2");

        section.renameProperties("NonExistentKey", "NewKey");

        EXPECT_EQ(section.getProperties()[0].getKey(), "Key1");
        EXPECT_EQ(section.getProperties()[1].getKey(), "Key2");
    }

    // -------------------------------------------------------------------------
    // AddComment
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, AddComment_EmptyComment_AddsComment)
    {
        IniSection section("TestSection");

        section.addComment("");

        ASSERT_EQ(section.getComments().size(), 1);
        EXPECT_EQ(section.getComments()[0], "");
    }

    TEST(IniSectionTest, AddComment_WhitespaceComment_AddsComment)
    {
        IniSection section("TestSection");

        section.addComment("  ");

        ASSERT_EQ(section.getComments().size(), 1);
        EXPECT_EQ(section.getComments()[0], "  ");
    }

    TEST(IniSectionTest, AddComment_ValidComment_AddsComment)
    {
        IniSection section("TestSection");

        section.addComment("TestComment");

        ASSERT_EQ(section.getComments().size(), 1);
        EXPECT_EQ(section.getComments()[0], "TestComment");
    }

    // -------------------------------------------------------------------------
    // AddComments
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, AddComments_ValidComments_AddsComments)
    {
        IniSection section("TestSection");

        section.addComments({"TestComment1", "TestComment2"});

        const std::vector<std::string> expected = {"TestComment1", "TestComment2"};
        EXPECT_EQ(section.getComments(), expected);
    }

    TEST(IniSectionTest, AddComments_ExistingComments_AppendsComments)
    {
        IniSection section("TestSection");
        section.addComment("TestComment1");

        section.addComments({"TestComment2", "TestComment3"});

        const std::vector<std::string> expected = {"TestComment1", "TestComment2", "TestComment3"};
        EXPECT_EQ(section.getComments(), expected);
    }

    // -------------------------------------------------------------------------
    // RemoveComment
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, RemoveComment_EmptyComment_ThrowsInvalidArgument)
    {
        IniSection section("TestSection");

        EXPECT_THROW(section.removeComment(""), std::invalid_argument);
    }

    TEST(IniSectionTest, RemoveComment_ExistingComment_RemovesComment)
    {
        IniSection section("TestSection");
        section.addComment("TestComment");

        section.removeComment("TestComment");

        EXPECT_TRUE(section.getComments().empty());
    }

    TEST(IniSectionTest, RemoveComment_DifferentComment_DoesNotRemoveComment)
    {
        IniSection section("TestSection");
        section.addComment("TestComment");

        section.removeComment("OtherComment");

        ASSERT_EQ(section.getComments().size(), 1);
        EXPECT_EQ(section.getComments()[0], "TestComment");
    }

    // -------------------------------------------------------------------------
    // ClearComments
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, ClearComments_WithComments_RemovesAllComments)
    {
        IniSection section("TestSection");
        section.addComment("Comment1");
        section.addComment("Comment2");

        section.clearComments();

        EXPECT_TRUE(section.getComments().empty());
    }

    TEST(IniSectionTest, ClearComments_WithoutComments_DoesNothing)
    {
        IniSection section("TestSection");

        section.clearComments();

        EXPECT_TRUE(section.getComments().empty());
    }

    // -------------------------------------------------------------------------
    // IsNameEqualTo
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, IsNameEqualTo_EmptyName_ThrowsInvalidArgument)
    {
        IniSection section("TestSection");

        EXPECT_THROW(section.isNameEqualTo(""), std::invalid_argument);
    }

    class IniSectionIsNameEqualToCaseInsensitiveTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniSectionIsNameEqualToCaseInsensitiveTest, IsNameEqualTo_SameCaseInsensitiveName_ReturnsTrue)
    {
        IniSection section("TestSection");

        EXPECT_TRUE(section.isNameEqualTo(GetParam()));
    }

    INSTANTIATE_TEST_SUITE_P(IniSectionTest, IniSectionIsNameEqualToCaseInsensitiveTest,
                             ::testing::Values("testsection", "TestSection", "TESTSECTION"));

    TEST(IniSectionTest, IsNameEqualTo_DifferentName_ReturnsFalse)
    {
        IniSection section("TestSection");

        EXPECT_FALSE(section.isNameEqualTo("OtherSection"));
    }

    // -------------------------------------------------------------------------
    // Equality
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, Equals_SameSectionReference_ReturnsTrue)
    {
        IniSection section("TestSection");

        EXPECT_TRUE(section == section);
    }

    TEST(IniSectionTest, Equals_SameSectionsCaseInsensitive_ReturnsTrue)
    {
        IniSection section1("TestSection");
        section1.setLineNumber(3);
        section1.addProperty("TestKey", "TestValue");
        section1.addComment("TestComment");

        IniSection section2("TESTSECTION");
        section2.setLineNumber(3);
        section2.addProperty("TestKey", "TestValue");
        section2.addComment("TestComment");

        EXPECT_TRUE(section1 == section2);
    }

    TEST(IniSectionTest, Equals_DifferentSections_ReturnsFalse)
    {
        IniSection section1("TestSection");
        IniSection section2("OtherSection");

        EXPECT_FALSE(section1 == section2);
    }

    TEST(IniSectionTest, Equals_SameSectionsDifferentProperties_ReturnsFalse)
    {
        IniSection section1("TestSection");
        IniSection section2("TestSection");

        section1.addProperty("TestKey", "TestValue");
        section2.addProperty("TestKey", "OtherValue");

        EXPECT_FALSE(section1 == section2);
    }

    TEST(IniSectionTest, Equals_SameSectionsDifferentComments_ReturnsFalse)
    {
        IniSection section1("TestSection");
        IniSection section2("TestSection");

        section1.addComment("TestComment");
        section1.addComment("OtherComment");

        EXPECT_FALSE(section1 == section2);
    }

    TEST(IniSectionTest, NotEquals_DifferentSections_ReturnsTrue)
    {
        IniSection section1("TestSection");
        IniSection section2("OtherSection");

        EXPECT_TRUE(section1 != section2);
    }

    // -------------------------------------------------------------------------
    // SetName / ToString equivalent
    // -------------------------------------------------------------------------

    TEST(IniSectionTest, GetName_ReturnsName)
    {
        IniSection section("TestSection");

        EXPECT_EQ(section.getName(), "TestSection");
    }

} // namespace ini::test
