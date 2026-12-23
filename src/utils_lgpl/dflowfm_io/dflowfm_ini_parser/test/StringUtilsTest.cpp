#include <gtest/gtest.h>

#include "StringUtils.h"

namespace ini::test
{

    TEST(StringUtilsTest, IEquals_IdenticalStrings_ReturnsTrue) { EXPECT_TRUE(iequals("hello", "hello")); }

    TEST(StringUtilsTest, IEquals_EmptyStrings_ReturnsTrue) { EXPECT_TRUE(iequals("", "")); }

    TEST(StringUtilsTest, IEquals_DifferentCase_ReturnsTrue)
    {
        EXPECT_TRUE(iequals("Hello", "hello"));
        EXPECT_TRUE(iequals("HELLO", "hello"));
        EXPECT_TRUE(iequals("hElLo", "HeLlO"));
    }

    TEST(StringUtilsTest, IEquals_AllUppercase_ReturnsTrue) { EXPECT_TRUE(iequals("HELLO", "HELLO")); }

    TEST(StringUtilsTest, IEquals_DifferentContent_ReturnsFalse) { EXPECT_FALSE(iequals("hello", "world")); }

    TEST(StringUtilsTest, IEquals_DifferentLength_ReturnsFalse)
    {
        EXPECT_FALSE(iequals("hello", "hell"));
        EXPECT_FALSE(iequals("hell", "hello"));
    }

    TEST(StringUtilsTest, IEquals_EmptyAndNonEmpty_ReturnsFalse)
    {
        EXPECT_FALSE(iequals("", "hello"));
        EXPECT_FALSE(iequals("hello", ""));
    }

    TEST(StringUtilsTest, IEquals_StringsWithDigits_ReturnsTrue) { EXPECT_TRUE(iequals("abc123", "ABC123")); }

    TEST(StringUtilsTest, IEquals_StringsWithDigits_DifferentDigits_ReturnsFalse)
    {
        EXPECT_FALSE(iequals("abc123", "abc456"));
    }

    TEST(StringUtilsTest, IEquals_StringsWithSpecialCharacters_ReturnsTrue)
    {
        EXPECT_TRUE(iequals("hello_world", "HELLO_WORLD"));
    }

    TEST(StringUtilsTest, ToLower_AllUppercase_ReturnsAllLowercase) { EXPECT_EQ(tolower("HELLO"), "hello"); }

    TEST(StringUtilsTest, ToLower_AllLowercase_ReturnsSameString) { EXPECT_EQ(tolower("hello"), "hello"); }

    TEST(StringUtilsTest, ToLower_MixedCase_ReturnsAllLowercase) { EXPECT_EQ(tolower("HeLlO"), "hello"); }

    TEST(StringUtilsTest, ToLower_EmptyString_ReturnsEmptyString) { EXPECT_EQ(tolower(""), ""); }

    TEST(StringUtilsTest, ToLower_StringWithDigits_DigitsUnchanged) { EXPECT_EQ(tolower("ABC123"), "abc123"); }

    TEST(StringUtilsTest, ToLower_StringWithSpecialCharacters_SpecialCharactersUnchanged)
    {
        EXPECT_EQ(tolower("HELLO_WORLD"), "hello_world");
    }

    TEST(StringUtilsTest, ToLower_DoesNotModifyInput)
    {
        const std::string input = "HELLO";

        EXPECT_EQ(tolower(input), "hello");
        EXPECT_EQ(input, "HELLO");
    }

    TEST(StringUtilsTest, Split_MultipleSeparators_PreservesEmptyItems)
    {
        EXPECT_EQ(split(" a; b c;;", " ;"), (std::vector<std::string>{"", "a", "", "b", "c", "", ""}));
    }

    TEST(StringUtilsTest, Split_QuotedValue_KeepsQuotes)
    {
        EXPECT_EQ(split("\"a;b\" c", ";"), (std::vector<std::string>{"\"a", "b\" c"}));
    }

    TEST(StringUtilsTest, Split_EmptyAndWhitespaceItems_PreservesAllItems)
    {
        EXPECT_EQ(split("", ";"), (std::vector<std::string>{""}));
        EXPECT_EQ(split(";; \t\r\n;;", ";"), (std::vector<std::string>{"", "", " \t\r\n", "", ""}));
    }

    TEST(StringUtilsTest, Split_NoSeparators_PreservesWholeValue)
    {
        EXPECT_EQ(split(" \tfirst;second\r\n", ""), (std::vector<std::string>{" \tfirst;second\r\n"}));
    }

    TEST(StringUtilsTest, SplitQuoted_MultipleSeparatorsAndQuotedValues_ReturnsItems)
    {
        EXPECT_EQ(splitQuoted("\"my structures.ini\"; 'other;file.ini' third.ini", " ;"),
                  (std::vector<std::string>{"my structures.ini", "", "other;file.ini", "third.ini"}));
    }

    TEST(StringUtilsTest, SplitQuoted_LineBreakNotInSeparators_KeepsLineBreakInItem)
    {
        EXPECT_EQ(splitQuoted("a\nb;c", ";"), (std::vector<std::string>{"a\nb", "c"}));
    }

    TEST(StringUtilsTest, SplitQuoted_UnterminatedQuote_ThrowsInvalidArgument)
    {
        EXPECT_THROW(splitQuoted("\"unfinished path.ini", " ;"), std::invalid_argument);
        EXPECT_THROW(splitQuoted("'unfinished", ";"), std::invalid_argument);
    }

    TEST(StringUtilsTest, SplitQuoted_MismatchedQuotes_ThrowsInvalidArgument)
    {
        EXPECT_THROW(splitQuoted("\"mismatched'", ";"), std::invalid_argument);
    }

    TEST(StringUtilsTest, SplitQuoted_WhitespaceBeforeOpeningQuote_DiscardsWhitespace)
    {
        EXPECT_EQ(splitQuoted(" \t\"a\"", ";"), (std::vector<std::string>{"a"}));
    }

    TEST(StringUtilsTest, SplitQuoted_WhitespaceAfterClosingQuote_DiscardsWhitespace)
    {
        EXPECT_EQ(splitQuoted("\"a\" \t;b", ";"), (std::vector<std::string>{"a", "b"}));
        EXPECT_EQ(splitQuoted("\"a\" \t", ";"), (std::vector<std::string>{"a"}));
    }

    TEST(StringUtilsTest, SplitQuoted_WhitespaceInsideQuotes_PreservesWhitespace)
    {
        EXPECT_EQ(splitQuoted("\" first;file \"", ";"), (std::vector<std::string>{" first;file "}));
    }

    TEST(StringUtilsTest, SplitQuoted_EmptyQuotedValues_ReturnsEmptyItems)
    {
        EXPECT_EQ(splitQuoted("\"\";''", ";"), (std::vector<std::string>{"", ""}));
    }

    TEST(StringUtilsTest, SplitQuoted_EmptyInputAndSeparators_PreservesEmptyItems)
    {
        EXPECT_EQ(splitQuoted("", ";"), (std::vector<std::string>{""}));
        EXPECT_EQ(splitQuoted(";\"a;b\";;", ";"), (std::vector<std::string>{"", "a;b", "", ""}));
        EXPECT_EQ(splitQuoted("; \"a\" ;", ";"), (std::vector<std::string>{"", "a", ""}));
    }

    TEST(StringUtilsTest, SplitQuoted_UnquotedWhitespace_PreservesWhitespace)
    {
        EXPECT_EQ(splitQuoted(" first \t;second ", ";"), (std::vector<std::string>{" first \t", "second "}));
    }

    TEST(StringUtilsTest, SplitQuoted_WhitespaceItemsAroundQuotedValue_PreservesWhitespaceItems)
    {
        EXPECT_EQ(splitQuoted(" ; \"a\" ; ", ";"), (std::vector<std::string>{" ", "a", " "}));
    }

    TEST(StringUtilsTest, SplitQuoted_QuoteInsideUnquotedValue_KeepsQuote)
    {
        EXPECT_EQ(splitQuoted("ab\"c", ";"), (std::vector<std::string>{"ab\"c"}));
        EXPECT_EQ(splitQuoted("third'file", ";"), (std::vector<std::string>{"third'file"}));
    }

    TEST(StringUtilsTest, SplitQuoted_SingleQuoteInsideDoubleQuotes_KeepsSingleQuote)
    {
        EXPECT_EQ(splitQuoted("\"it's\"", ";"), (std::vector<std::string>{"it's"}));
    }

    TEST(StringUtilsTest, SplitQuoted_DoubleQuotesInsideSingleQuotes_KeepsDoubleQuotes)
    {
        EXPECT_EQ(splitQuoted("'say \"hi\"'", ";"), (std::vector<std::string>{"say \"hi\""}));
    }

    TEST(StringUtilsTest, SplitQuoted_ContentAfterClosedQuoteWithoutSeparator_ThrowsInvalidArgument)
    {
        EXPECT_THROW(splitQuoted("\"a\"suffix", " ;"), std::invalid_argument);
        EXPECT_THROW(splitQuoted("\"a\" \"b\"", ";"), std::invalid_argument);
    }

} // namespace ini::test
