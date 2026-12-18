#include <dflowfm_io/Value.h>
#include <dflowfm_io/MduDocument.h>

#include <gtest/gtest.h>

namespace dflowfm_io::test
{
    TEST(MduPublicApiTest, DefaultConstructor_PopulatesGlobalSchemaDefaults)
    {
        MduDocument doc;

        EXPECT_FALSE(doc.getValue<std::string>("general.fileVersion").empty());
    }

    TEST(MduPublicApiTest, Value_CanBeSetAndReadWithoutSchemaDefinition)
    {
        MduDocument doc;
        Value value = -12.5;

        doc.setValue("geometry.bedLevUni", value);

        EXPECT_DOUBLE_EQ(doc.getValue<double>("geometry.bedLevUni"), std::get<double>(value));
    }
} // namespace dflowfm_io::test
