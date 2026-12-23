#include <gtest/gtest.h>

#include "StringStorage.h"

namespace dflowfm_io_api::helpers::test
{
    TEST(StringStorageTest, ClearAndStore_SingleString_ReturnsOwnedString)
    {
        StringStorage storage;
        const char* result = storage.clearAndStore(std::string(256, 'x'));

        ASSERT_NE(result, nullptr);
        EXPECT_STREQ(result, std::string(256, 'x').c_str());
    }

    TEST(StringStorageTest, ClearAndStore_EmptyString_ReturnsEmptyCString)
    {
        StringStorage storage;
        const char* result = storage.clearAndStore(std::string());

        ASSERT_NE(result, nullptr);
        EXPECT_STREQ(result, "");
    }

    TEST(StringStorageTest, ClearAndStore_StringList_PreservesContentsAndOrder)
    {
        StringStorage storage;
        uint64_t size = 0;
        const char** result = storage.clearAndStore({"first", "", std::string(256, 'x')}, size);

        ASSERT_EQ(size, 3);
        ASSERT_NE(result, nullptr);
        EXPECT_STREQ(result[0], "first");
        EXPECT_STREQ(result[1], "");
        EXPECT_STREQ(result[2], std::string(256, 'x').c_str());
    }

    TEST(StringStorageTest, ClearAndStore_ReplacesList_UpdatesContentsAndSize)
    {
        StringStorage storage;
        uint64_t size = 0;
        const char** result = storage.clearAndStore({"first", "second", "third"}, size);
        ASSERT_EQ(size, 3);
        ASSERT_NE(result, nullptr);

        result = storage.clearAndStore({"replacement"}, size);

        ASSERT_EQ(size, 1);
        ASSERT_NE(result, nullptr);
        EXPECT_STREQ(result[0], "replacement");
    }

    TEST(StringStorageTest, ClearAndStore_EmptyList_ResetsSize)
    {
        StringStorage storage;
        uint64_t size = 42;
        const char** result = storage.clearAndStore({}, size);
        EXPECT_EQ(size, 0);

        result = storage.clearAndStore({"first", "second"}, size);
        ASSERT_EQ(size, 2);
        ASSERT_NE(result, nullptr);

        result = storage.clearAndStore({}, size);
        EXPECT_EQ(size, 0);
    }

    TEST(StringStorageTest, ClearAndStore_SwitchesBetweenSingleStringAndList)
    {
        StringStorage storage;
        EXPECT_STREQ(storage.clearAndStore(std::string("single")), "single");

        uint64_t size = 0;
        const char** result = storage.clearAndStore({"first", "second"}, size);
        ASSERT_EQ(size, 2);
        ASSERT_NE(result, nullptr);
        EXPECT_STREQ(result[0], "first");
        EXPECT_STREQ(result[1], "second");

        EXPECT_STREQ(storage.clearAndStore(std::string("replacement")), "replacement");
    }
} // namespace dflowfm_io_api::helpers::test
