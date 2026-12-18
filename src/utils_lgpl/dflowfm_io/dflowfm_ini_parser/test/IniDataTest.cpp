#include <gtest/gtest.h>
#include <stdexcept>
#include <string>

#include "ini/IniData.h"
#include "ini/IniSection.h"

namespace ini::test
{

    // -------------------------------------------------------------------------
    // Constructor
    // -------------------------------------------------------------------------

    TEST(IniDataTest, Constructor_InitializesProperties)
    {
        IniData ini_data;

        EXPECT_TRUE(ini_data.getSections().empty());
        EXPECT_EQ(ini_data.getSections().size(), 0);
    }

    TEST(IniDataTest, Constructor_CopyConstructor_CopiesSections)
    {
        IniSection section("Section1");
        section.addProperty("TestKey", "TestValue");

        IniData ini_data;
        ini_data.addSection(section);

        IniData copied_ini_data(ini_data);

        ASSERT_EQ(copied_ini_data.getSections().size(), 1);

        const IniSection& copied_section = copied_ini_data.getSections()[0];
        EXPECT_NE(&copied_section, &section);
        EXPECT_EQ(copied_section, section);
    }

    // -------------------------------------------------------------------------
    // GetSections
    // -------------------------------------------------------------------------

    TEST(IniDataTest, GetSections_Iteration_EmptyData_BeginEqualsEnd)
    {
        IniData ini_data;

        EXPECT_EQ(ini_data.getSections().begin(), ini_data.getSections().end());
    }

    TEST(IniDataTest, GetSections_Iteration_WithSections_IteratesInOrder)
    {
        IniData ini_data;
        ini_data.addSection("Section1");
        ini_data.addSection("Section2");
        ini_data.addSection("Section3");

        auto it = ini_data.getSections().begin();
        EXPECT_EQ((it++)->getName(), "Section1");
        EXPECT_EQ((it++)->getName(), "Section2");
        EXPECT_EQ((it++)->getName(), "Section3");
        EXPECT_EQ(it, ini_data.getSections().end());
    }

    TEST(IniDataTest, GetSections_ConstOwner_ViewsStoredSections)
    {
        IniData mutable_ini_data;
        mutable_ini_data.addSection("Section1");
        mutable_ini_data.addSection("Section2");
        const IniData& ini_data = mutable_ini_data;

        auto sections = ini_data.getSections();

        EXPECT_EQ(sections.data(), &ini_data.getSection("Section1"));
        EXPECT_EQ(sections.size(), 2);
    }

    TEST(IniDataTest, GetSections_NonConstOwner_ViewsStoredSections)
    {
        IniData ini_data;
        ini_data.addSection("Section1");
        ini_data.addSection("Section2");

        auto sections = ini_data.getSections();
        EXPECT_EQ(sections.data(), &ini_data.getSection("Section1"));

        ASSERT_EQ(sections.size(), 2);
        EXPECT_EQ(sections[0].getName(), "Section1");
        EXPECT_EQ(sections[1].getName(), "Section2");
    }

    // -------------------------------------------------------------------------
    // GetSections size / empty
    // -------------------------------------------------------------------------

    TEST(IniDataTest, GetSections_Size_EmptyData_ReturnsZero)
    {
        IniData ini_data;

        EXPECT_EQ(ini_data.getSections().size(), 0);
    }

    TEST(IniDataTest, GetSections_Size_WithSections_ReturnsCorrectCount)
    {
        IniData ini_data;
        ini_data.addSection("Section1");
        ini_data.addSection("Section2");
        ini_data.addSection("Section3");

        EXPECT_EQ(ini_data.getSections().size(), 3);
    }

    TEST(IniDataTest, GetSections_Empty_EmptyData_ReturnsTrue)
    {
        IniData ini_data;

        EXPECT_TRUE(ini_data.getSections().empty());
    }

    TEST(IniDataTest, GetSections_Empty_WithSections_ReturnsFalse)
    {
        IniData ini_data;
        ini_data.addSection("Section1");

        EXPECT_FALSE(ini_data.getSections().empty());
    }

    // -------------------------------------------------------------------------
    // AddSection - by name
    // -------------------------------------------------------------------------

    TEST(IniDataTest, AddSection_EmptyName_ThrowsInvalidArgument)
    {
        IniData ini_data;

        EXPECT_THROW(ini_data.addSection(""), std::invalid_argument);
    }

    TEST(IniDataTest, AddSection_ValidSectionName_AddsSection)
    {
        IniData ini_data;

        IniSection& section = ini_data.addSection("TestSection");

        EXPECT_EQ(section.getName(), "TestSection");
        EXPECT_EQ(ini_data.getSections().size(), 1);
    }

    TEST(IniDataTest, AddSection_SameSectionName_AddsBothSections)
    {
        IniData ini_data;

        ini_data.addSection("TestSection");
        ini_data.addSection("TestSection");

        ASSERT_EQ(ini_data.getSections().size(), 2);
        EXPECT_EQ(ini_data.getSections()[0].getName(), "TestSection");
        EXPECT_EQ(ini_data.getSections()[1].getName(), "TestSection");
    }

    // -------------------------------------------------------------------------
    // AddSection - by section
    // -------------------------------------------------------------------------

    TEST(IniDataTest, AddSection_ValidSection_AddsSection)
    {
        IniData ini_data;
        IniSection section("TestSection");

        ini_data.addSection(section);

        ASSERT_EQ(ini_data.getSections().size(), 1);
        EXPECT_EQ(ini_data.getSections()[0].getName(), "TestSection");
    }

    TEST(IniDataTest, AddSection_SameSection_AddsBothSections)
    {
        IniData ini_data;
        IniSection section1("TestSection");
        IniSection section2("TestSection");

        ini_data.addSection(section1);
        ini_data.addSection(section2);

        EXPECT_EQ(ini_data.getSections().size(), 2);
        EXPECT_EQ(ini_data.getSections()[0], section1);
        EXPECT_EQ(ini_data.getSections()[1], section2);
    }

    TEST(IniDataTest, AddSection_ValidSections_PreservesOrder)
    {
        IniData ini_data;
        IniSection section1("TestSection1");
        IniSection section2("TestSection2");
        IniSection section3("TestSection3");

        ini_data.addSection(section3);
        ini_data.addSection(section2);
        ini_data.addSection(section1);

        EXPECT_EQ(ini_data.getSections()[0], section3);
        EXPECT_EQ(ini_data.getSections()[1], section2);
        EXPECT_EQ(ini_data.getSections()[2], section1);
    }

    // -------------------------------------------------------------------------
    // AddSections
    // -------------------------------------------------------------------------

    TEST(IniDataTest, AddSections_ValidSections_AddsSections)
    {
        IniData ini_data;
        IniSection section1("Section1");
        IniSection section2("Section2");

        ini_data.addSections({section1, section2});

        EXPECT_EQ(ini_data.getSections().size(), 2);
        EXPECT_EQ(ini_data.getSections()[0], section1);
        EXPECT_EQ(ini_data.getSections()[1], section2);
    }

    // -------------------------------------------------------------------------
    // HasSection
    // -------------------------------------------------------------------------

    TEST(IniDataTest, HasSection_EmptyName_ThrowsInvalidArgument)
    {
        IniData ini_data;

        EXPECT_THROW(ini_data.hasSection(""), std::invalid_argument);
    }

    class IniDataHasSectionCaseInsensitiveTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniDataHasSectionCaseInsensitiveTest, HasSection_ExistingCaseInsensitiveName_ReturnsTrue)
    {
        IniData ini_data;
        ini_data.addSection("TestSection");

        EXPECT_TRUE(ini_data.hasSection(GetParam()));
    }

    INSTANTIATE_TEST_SUITE_P(IniDataTest, IniDataHasSectionCaseInsensitiveTest,
                             ::testing::Values("testsection", "TestSection", "TESTSECTION"));

    TEST(IniDataTest, HasSection_SectionDoesNotExist_ReturnsFalse)
    {
        IniData ini_data;
        ini_data.addSection("TestSection");

        EXPECT_FALSE(ini_data.hasSection("OtherSection"));
    }

    // -------------------------------------------------------------------------
    // GetSection
    // -------------------------------------------------------------------------

    TEST(IniDataTest, GetSection_EmptyName_ThrowsInvalidArgument)
    {
        IniData ini_data;

        EXPECT_THROW(ini_data.getSection(""), std::invalid_argument);
    }

    class IniDataFindSectionCaseInsensitiveTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniDataFindSectionCaseInsensitiveTest, GetSection_ExistingCaseInsensitiveName_ReturnsSection)
    {
        IniData ini_data;
        ini_data.addSection("TestSection");

        const IniSection& section = ini_data.getSection(GetParam());

        EXPECT_EQ(section.getName(), "TestSection");
    }

    INSTANTIATE_TEST_SUITE_P(IniDataTest, IniDataFindSectionCaseInsensitiveTest,
                             ::testing::Values("testsection", "TestSection", "TESTSECTION"));

    TEST(IniDataTest, GetSection_NonExistingName_ThrowsOutOfRange)
    {
        IniData ini_data;
        ini_data.addSection("TestSection");

        EXPECT_THROW(ini_data.getSection("NonExistingName"), std::out_of_range);
    }

    // -------------------------------------------------------------------------
    // FindSection
    // -------------------------------------------------------------------------

    TEST(IniDataTest, FindSection_EmptyName_ThrowsInvalidArgument)
    {
        IniData ini_data;

        EXPECT_THROW(ini_data.findSection(""), std::invalid_argument);
    }

    class IniDataFindSectionPointerCaseInsensitiveTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniDataFindSectionPointerCaseInsensitiveTest, FindSection_ExistingCaseInsensitiveName_ReturnsSection)
    {
        IniData ini_data;
        ini_data.addSection("TestSection");

        const IniSection* section = ini_data.findSection(GetParam());

        ASSERT_NE(section, nullptr);
        EXPECT_EQ(section->getName(), "TestSection");
    }

    INSTANTIATE_TEST_SUITE_P(IniDataTest, IniDataFindSectionPointerCaseInsensitiveTest,
                             ::testing::Values("testsection", "TestSection", "TESTSECTION"));

    TEST(IniDataTest, FindSection_NonExistingName_ReturnsNullptr)
    {
        IniData ini_data;
        ini_data.addSection("TestSection");

        EXPECT_EQ(ini_data.findSection("NonExistingName"), nullptr);
    }

    TEST(IniDataTest, FindSection_MultipleSectionsSameName_ReturnsFirstMatch)
    {
        IniData ini_data;
        IniSection& first = ini_data.addSection("TestSection");
        first.addProperty("Key", "FirstValue");
        ini_data.addSection("TestSection").addProperty("Key", "SecondValue");

        const IniSection* found = ini_data.findSection("TestSection");

        ASSERT_NE(found, nullptr);
        EXPECT_EQ(found->getPropertyValue("Key"), "FirstValue");
    }

    // -------------------------------------------------------------------------
    // HasProperty
    // -------------------------------------------------------------------------

    TEST(IniDataTest, HasProperty_EmptySectionName_ThrowsInvalidArgument)
    {
        IniData ini_data;

        EXPECT_THROW(ini_data.hasProperty("", "TestKey"), std::invalid_argument);
    }

    TEST(IniDataTest, HasProperty_EmptyKey_ThrowsInvalidArgument)
    {
        IniData ini_data;
        ini_data.addSection("TestSection");

        EXPECT_THROW(ini_data.hasProperty("TestSection", ""), std::invalid_argument);
    }

    TEST(IniDataTest, HasProperty_ExistingSectionAndKey_ReturnsTrue)
    {
        IniData ini_data;
        ini_data.addSection("TestSection").addProperty("TestKey", "TestValue");

        EXPECT_TRUE(ini_data.hasProperty("TestSection", "TestKey"));
    }

    TEST(IniDataTest, HasProperty_NonExistingSection_ReturnsFalse)
    {
        IniData ini_data;
        ini_data.addSection("TestSection").addProperty("TestKey", "TestValue");

        EXPECT_FALSE(ini_data.hasProperty("OtherSection", "TestKey"));
    }

    TEST(IniDataTest, HasProperty_NonExistingKey_ReturnsFalse)
    {
        IniData ini_data;
        ini_data.addSection("TestSection").addProperty("TestKey", "TestValue");

        EXPECT_FALSE(ini_data.hasProperty("TestSection", "OtherKey"));
    }

    // -------------------------------------------------------------------------
    // GetProperty
    // -------------------------------------------------------------------------

    TEST(IniDataTest, GetProperty_EmptySectionName_ThrowsInvalidArgument)
    {
        IniData ini_data;

        EXPECT_THROW(ini_data.getProperty("", "TestKey"), std::invalid_argument);
    }

    TEST(IniDataTest, GetProperty_EmptyKey_ThrowsInvalidArgument)
    {
        IniData ini_data;
        ini_data.addSection("TestSection");

        EXPECT_THROW(ini_data.getProperty("TestSection", ""), std::invalid_argument);
    }

    TEST(IniDataTest, GetProperty_ExistingSectionAndKey_ReturnsProperty)
    {
        IniData ini_data;
        ini_data.addSection("TestSection").addProperty("TestKey", "TestValue");

        const IniProperty& property = ini_data.getProperty("TestSection", "TestKey");

        EXPECT_EQ(property.getValue(), "TestValue");
    }

    TEST(IniDataTest, GetProperty_NonExistingSection_ThrowsOutOfRange)
    {
        IniData ini_data;
        ini_data.addSection("TestSection").addProperty("TestKey", "TestValue");

        EXPECT_THROW(ini_data.getProperty("OtherSection", "TestKey"), std::out_of_range);
    }

    TEST(IniDataTest, GetProperty_NonExistingKey_ThrowsOutOfRange)
    {
        IniData ini_data;
        ini_data.addSection("TestSection").addProperty("TestKey", "TestValue");

        EXPECT_THROW(ini_data.getProperty("TestSection", "OtherKey"), std::out_of_range);
    }

    TEST(IniDataTest, GetProperty_NonConstIniData_AllowsModifyingProperty)
    {
        IniData ini_data;
        ini_data.addSection("TestSection").addProperty("TestKey", "TestValue");

        IniProperty& property = ini_data.getProperty("TestSection", "TestKey");
        property.setValue("UpdatedValue");

        EXPECT_EQ(ini_data.getProperty("TestSection", "TestKey").getValue(), "UpdatedValue");
    }

    // -------------------------------------------------------------------------
    // FindProperty
    // -------------------------------------------------------------------------

    TEST(IniDataTest, FindProperty_EmptySectionName_ThrowsInvalidArgument)
    {
        IniData ini_data;

        EXPECT_THROW(ini_data.findProperty("", "TestKey"), std::invalid_argument);
    }

    TEST(IniDataTest, FindProperty_EmptyKey_ThrowsInvalidArgument)
    {
        IniData ini_data;
        ini_data.addSection("TestSection");

        EXPECT_THROW(ini_data.findProperty("TestSection", ""), std::invalid_argument);
    }

    TEST(IniDataTest, FindProperty_ExistingSectionAndKey_ReturnsProperty)
    {
        IniData ini_data;
        ini_data.addSection("TestSection").addProperty("TestKey", "TestValue");

        const IniProperty* property = ini_data.findProperty("TestSection", "TestKey");

        ASSERT_NE(property, nullptr);
        EXPECT_EQ(property->getValue(), "TestValue");
    }

    TEST(IniDataTest, FindProperty_NonExistingSection_ReturnsNullptr)
    {
        IniData ini_data;
        ini_data.addSection("TestSection").addProperty("TestKey", "TestValue");

        EXPECT_EQ(ini_data.findProperty("OtherSection", "TestKey"), nullptr);
    }

    TEST(IniDataTest, FindProperty_NonExistingKey_ReturnsNullptr)
    {
        IniData ini_data;
        ini_data.addSection("TestSection").addProperty("TestKey", "TestValue");

        EXPECT_EQ(ini_data.findProperty("TestSection", "OtherKey"), nullptr);
    }

    // -------------------------------------------------------------------------
    // RemoveSection
    // -------------------------------------------------------------------------

    TEST(IniDataTest, RemoveSection_ExistingSection_RemovesSection)
    {
        IniData ini_data;
        IniSection& section = ini_data.addSection("TestSection");

        ini_data.removeSection(section);

        EXPECT_TRUE(ini_data.getSections().empty());
    }

    TEST(IniDataTest, RemoveSection_SameSectionDifferentInstance_RemovesFirstMatchingSection)
    {
        IniData ini_data;
        ini_data.addSection("TestSection");
        IniSection other("TestSection");

        ini_data.removeSection(other);

        EXPECT_TRUE(ini_data.getSections().empty());
    }

    TEST(IniDataTest, RemoveSection_DifferentSection_DoesNotRemoveSection)
    {
        IniData ini_data;
        IniSection& section1 = ini_data.addSection("TestSection");
        IniSection section2("OtherSection");

        ini_data.removeSection(section2);

        ASSERT_EQ(ini_data.getSections().size(), 1);
        EXPECT_EQ(ini_data.getSections()[0], section1);
    }

    TEST(IniDataTest, RemoveSection_ExistingSection_PreservesOrder)
    {
        IniData ini_data;
        ini_data.addSection("Section1");
        ini_data.addSection("Section2");
        ini_data.addSection("Section3");

        ini_data.removeSection(ini_data.getSections()[0]);

        ini_data.addSection("Section4");

        ASSERT_EQ(ini_data.getSections().size(), 3);
        EXPECT_EQ(ini_data.getSections()[0].getName(), "Section2");
        EXPECT_EQ(ini_data.getSections()[1].getName(), "Section3");
        EXPECT_EQ(ini_data.getSections()[2].getName(), "Section4");
    }

    // -------------------------------------------------------------------------
    // RemoveAllSections - by name
    // -------------------------------------------------------------------------

    TEST(IniDataTest, RemoveAllSections_EmptyName_ThrowsInvalidArgument)
    {
        IniData ini_data;

        EXPECT_THROW(ini_data.removeAllSections(""), std::invalid_argument);
    }

    class IniDataRemoveAllSectionsCaseInsensitiveTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniDataRemoveAllSectionsCaseInsensitiveTest,
           RemoveAllSections_ExistingCaseInsensitiveName_RemovesMatchingSections)
    {
        IniData ini_data;
        ini_data.addSection("Section1");
        ini_data.addSection("Section2");
        ini_data.addSection("Section1");

        ini_data.removeAllSections(GetParam());

        EXPECT_FALSE(ini_data.hasSection("Section1"));
        EXPECT_EQ(ini_data.getSections().size(), 1);
    }

    INSTANTIATE_TEST_SUITE_P(IniDataTest, IniDataRemoveAllSectionsCaseInsensitiveTest,
                             ::testing::Values("section1", "Section1", "SECTION1"));

    TEST(IniDataTest, RemoveAllSections_NonExistingName_DoesNothing)
    {
        IniData ini_data;
        ini_data.addSection("Section1");

        ini_data.removeAllSections("NonExistingName");

        EXPECT_EQ(ini_data.getSections().size(), 1);
    }

    // -------------------------------------------------------------------------
    // RemoveAllSections - by predicate
    // -------------------------------------------------------------------------

    TEST(IniDataTest, RemoveAllSections_PredicateMatches_RemovesMatchingSections)
    {
        IniData ini_data;
        ini_data.addSection("Section1");
        ini_data.addSection("Section2");
        ini_data.addSection("Section1");

        ini_data.removeAllSections([](const IniSection& s) { return s.isNameEqualTo("Section1"); });

        EXPECT_EQ(ini_data.getSections().size(), 1);
        EXPECT_FALSE(ini_data.hasSection("Section1"));
    }

    TEST(IniDataTest, RemoveAllSections_PredicateDoesNotMatch_DoesNothing)
    {
        IniData ini_data;
        ini_data.addSection("Section1");

        ini_data.removeAllSections([](const IniSection&) { return false; });

        EXPECT_EQ(ini_data.getSections().size(), 1);
    }

    // -------------------------------------------------------------------------
    // ClearSections
    // -------------------------------------------------------------------------

    TEST(IniDataTest, ClearSections_WithSections_RemovesAllSections)
    {
        IniData ini_data;
        ini_data.addSection("Section1");
        ini_data.addSection("Section2");

        ini_data.clearSections();

        EXPECT_TRUE(ini_data.getSections().empty());
    }

    TEST(IniDataTest, ClearSections_WithoutSections_DoesNothing)
    {
        IniData ini_data;

        ini_data.clearSections();

        EXPECT_TRUE(ini_data.getSections().empty());
    }

    // -------------------------------------------------------------------------
    // RenameSections
    // -------------------------------------------------------------------------

    class IniDataRenameSectionsInvalidNameTest : public ::testing::TestWithParam<std::pair<std::string, std::string>>
    {
    };

    TEST_P(IniDataRenameSectionsInvalidNameTest, RenameSections_NameIsEmpty_ThrowsInvalidArgument)
    {
        IniData ini_data;
        auto [old_name, new_name] = GetParam();

        EXPECT_THROW(ini_data.renameSections(old_name, new_name), std::invalid_argument);
    }

    INSTANTIATE_TEST_SUITE_P(IniDataTest, IniDataRenameSectionsInvalidNameTest,
                             ::testing::Values(std::make_pair("", "TestSection"), std::make_pair("TestSection", "")));

    class IniDataRenameSectionsCaseInsensitiveTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniDataRenameSectionsCaseInsensitiveTest,
           RenameSections_ExistingCaseInsensitiveName_RenamesAllMatchingSections)
    {
        IniData ini_data;
        ini_data.addSection("Name1");
        ini_data.addSection("Name2");
        ini_data.addSection("Name1");

        ini_data.renameSections(GetParam(), "NewName");

        ASSERT_EQ(ini_data.getSections().size(), 3);
        EXPECT_EQ(ini_data.getSections()[0].getName(), "NewName");
        EXPECT_EQ(ini_data.getSections()[1].getName(), "Name2");
        EXPECT_EQ(ini_data.getSections()[2].getName(), "NewName");
    }

    INSTANTIATE_TEST_SUITE_P(IniDataTest, IniDataRenameSectionsCaseInsensitiveTest,
                             ::testing::Values("name1", "Name1", "NAME1"));

    TEST(IniDataTest, RenameSections_SectionDoesNotExist_NoChanges)
    {
        IniData ini_data;
        ini_data.addSection("Name1");
        ini_data.addSection("Name2");

        ini_data.renameSections("NonExistentName", "NewName");

        EXPECT_EQ(ini_data.getSections()[0].getName(), "Name1");
        EXPECT_EQ(ini_data.getSections()[1].getName(), "Name2");
    }

    // -------------------------------------------------------------------------
    // Equality
    // -------------------------------------------------------------------------

    TEST(IniDataTest, Equals_SameReference_ReturnsTrue)
    {
        IniData ini_data;

        EXPECT_TRUE(ini_data == ini_data);
    }

    TEST(IniDataTest, Equals_SameIniDataCaseInsensitive_ReturnsTrue)
    {
        IniData ini_data1;
        IniData ini_data2;

        ini_data1.addSection("TestSection");
        ini_data2.addSection("TESTSECTION");

        EXPECT_TRUE(ini_data1 == ini_data2);
    }

    TEST(IniDataTest, Equals_DifferentIniData_ReturnsFalse)
    {
        IniData ini_data1;
        IniData ini_data2;

        ini_data1.addSection("TestSection");
        ini_data2.addSection("OtherSection");

        EXPECT_FALSE(ini_data1 == ini_data2);
    }

    TEST(IniDataTest, Equals_EmptyIniData_ReturnsTrue)
    {
        IniData ini_data1;
        IniData ini_data2;

        EXPECT_TRUE(ini_data1 == ini_data2);
    }

    TEST(IniDataTest, NotEquals_DifferentIniData_ReturnsTrue)
    {
        IniData ini_data1;
        IniData ini_data2;

        ini_data1.addSection("TestSection");
        ini_data2.addSection("OtherSection");

        EXPECT_TRUE(ini_data1 != ini_data2);
    }

    // -------------------------------------------------------------------------
    // GetSections indexed access
    // -------------------------------------------------------------------------

    TEST(IniDataTest, GetSections_Index_ValidIndices_ReturnSections)
    {
        IniData ini_data;
        ini_data.addSection("Section1");
        ini_data.addSection("Section2");
        ini_data.addSection("Section3");

        EXPECT_EQ(ini_data.getSections()[0].getName(), "Section1");
        EXPECT_EQ(ini_data.getSections()[1].getName(), "Section2");
        EXPECT_EQ(ini_data.getSections()[2].getName(), "Section3");
    }

    TEST(IniDataTest, GetSections_Index_ConstOwner_ReturnsSection)
    {
        IniData ini_data;
        IniSection& section = ini_data.addSection("TestSection");

        const IniData& const_ini_data = ini_data;

        EXPECT_EQ(const_ini_data.getSections()[0], section);
    }

} // namespace ini::test
