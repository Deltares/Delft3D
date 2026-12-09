#include <gtest/gtest.h>
#include <chrono>
#include <concepts>
#include <filesystem>
#include <limits>
#include <stdexcept>
#include <string>
#include <string_view>
#include <vector>

#include "ini/IniValueConversion.h"

namespace ini::test
{
    using path = std::filesystem::path;
    using time_point = std::chrono::system_clock::time_point;
    using namespace conversion;

    // -------------------------------------------------------------------------
    // Compile-time API checks
    // -------------------------------------------------------------------------

    template <typename T, typename... Args>
    concept CanConvertToString = requires(const T& value, Args... args) {
        ToString(value, args...);
    };

    template <typename T, typename... Args>
    concept CanConvertFromString = requires(std::string_view value, Args... args) {
        FromString<T>(value, args...);
    };

    template <typename T, typename... Args>
    concept CanConvertToListString = requires(const std::vector<T>& values, Args... args) {
        ToListString(values, args...);
    };

    template <typename T, typename... Args>
    concept CanConvertFromListString = requires(std::string_view value, Args... args) {
        FromListString<T>(value, args...);
    };

    // Supported: exact value types and applicable format overloads.
    static_assert(CanConvertToString<bool>);
    static_assert(CanConvertToString<bool, BoolFormat>);
    static_assert(CanConvertToString<int>);
    static_assert(CanConvertToString<double>);
    static_assert(CanConvertToString<double, FloatFormat>);
    static_assert(CanConvertToString<time_point>);
    static_assert(CanConvertToString<time_point, TimePointFormat>);
    static_assert(CanConvertToString<path>);
    static_assert(CanConvertToString<std::string>);

    static_assert(CanConvertFromString<bool>);
    static_assert(CanConvertFromString<int>);
    static_assert(CanConvertFromString<double>);
    static_assert(CanConvertFromString<time_point>);
    static_assert(CanConvertFromString<time_point, TimePointFormat>);
    static_assert(CanConvertFromString<path>);
    static_assert(CanConvertFromString<std::string>);

    static_assert(CanConvertToListString<bool, char>);
    static_assert(CanConvertToListString<int, char>);
    static_assert(CanConvertToListString<double, char>);
    static_assert(CanConvertToListString<time_point, char>);
    static_assert(CanConvertToListString<path, char>);
    static_assert(CanConvertToListString<std::string, char>);

    static_assert(CanConvertToListString<bool, char, BoolFormat>);
    static_assert(CanConvertToListString<double, char, FloatFormat>);
    static_assert(CanConvertToListString<time_point, char, TimePointFormat>);

    static_assert(CanConvertFromListString<double, std::string_view>);
    static_assert(CanConvertFromListString<bool, std::string_view>);
    static_assert(CanConvertFromListString<int, std::string_view>);
    static_assert(CanConvertFromListString<time_point, std::string_view>);
    static_assert(CanConvertFromListString<path, std::string_view>);
    static_assert(CanConvertFromListString<std::string, std::string_view>);
    static_assert(CanConvertFromListString<time_point, std::string_view, TimePointFormat>);

    // Unsupported: value types that only match through implicit conversions.
    static_assert(!CanConvertToString<const char*>);
    static_assert(!CanConvertToString<char[4]>);
    static_assert(!CanConvertToString<std::string_view>);
    static_assert(!CanConvertToString<unsigned int>);
    static_assert(!CanConvertToString<float>);
    static_assert(!CanConvertFromString<unsigned int>);
    static_assert(!CanConvertFromString<float>);

    // Unsupported: format types that do not belong to the value type.
    static_assert(!CanConvertToString<double, BoolFormat>);
    static_assert(!CanConvertToString<int, FloatFormat>);
    static_assert(!CanConvertFromString<time_point, FloatFormat>);
    static_assert(!CanConvertToListString<int, char, FloatFormat>);
    static_assert(!CanConvertFromListString<std::string, std::string_view, FloatFormat>);

    // Unsupported: formats when converting from a string to values that accept any format.
    static_assert(!CanConvertFromString<bool, BoolFormat>);
    static_assert(!CanConvertFromString<double, FloatFormat>);
    static_assert(!CanConvertFromListString<double, std::string_view, FloatFormat>);

    // -------------------------------------------------------------------------
    // ToString - bool
    // -------------------------------------------------------------------------

    TEST(IniValueConversionTest, ToString_TrueValue_ReturnsFormattedString)
    {
        EXPECT_EQ(ToString(true), "True");
    }

    TEST(IniValueConversionTest, ToString_FalseValue_ReturnsFormattedString)
    {
        EXPECT_EQ(ToString(false), "False");
    }

    // -------------------------------------------------------------------------
    // ToString - bool with BoolFormat
    // -------------------------------------------------------------------------

    class IniValueConversionToStringBoolWithFormatTest
        : public ::testing::TestWithParam<std::tuple<bool, BoolFormat, std::string>>
    {
    };

    TEST_P(IniValueConversionToStringBoolWithFormatTest, ToString_BoolValueWithFormat_ReturnsFormattedString)
    {
        auto [value, format, expected] = GetParam();
        EXPECT_EQ(ToString(value, format), expected);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionToStringBoolWithFormatTest,
                             ::testing::Values(std::make_tuple(true, BoolFormat::ZeroOne, "1"),
                                               std::make_tuple(false, BoolFormat::ZeroOne, "0"),
                                               std::make_tuple(true, BoolFormat::YesNo, "yes"),
                                               std::make_tuple(false, BoolFormat::YesNo, "no"),
                                               std::make_tuple(true, BoolFormat::TrueFalse, "True"),
                                               std::make_tuple(false, BoolFormat::TrueFalse, "False")));

    // -------------------------------------------------------------------------
    // ToString - int
    // -------------------------------------------------------------------------

    class IniValueConversionToStringIntTest : public ::testing::TestWithParam<std::pair<int, std::string>>
    {
    };

    TEST_P(IniValueConversionToStringIntTest, ToString_IntValue_ReturnsFormattedString)
    {
        auto [value, expected] = GetParam();
        EXPECT_EQ(ToString(value), expected);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionToStringIntTest,
                             ::testing::Values(std::make_pair(0, "0"),
                                               std::make_pair(42, "42"),
                                               std::make_pair(-100, "-100")));

    // -------------------------------------------------------------------------
    // ToString - double
    // -------------------------------------------------------------------------

    class IniValueConversionToStringDoubleTest : public ::testing::TestWithParam<std::pair<double, std::string>>
    {
    };

    TEST_P(IniValueConversionToStringDoubleTest, ToString_DoubleValue_ReturnsFormattedString)
    {
        auto [value, expected] = GetParam();
        EXPECT_EQ(ToString(value), expected);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionToStringDoubleTest,
                             ::testing::Values(std::make_pair(0.0, "0.0"),
                                               std::make_pair(2.718281828, "2.718281828"),
                                               std::make_pair(-12345.6789, "-12345.6789")));

    // -------------------------------------------------------------------------
    // ToString - double with FloatFormat
    // -------------------------------------------------------------------------

    class IniValueConversionToStringDoubleWithFormatTest
        : public ::testing::TestWithParam<std::pair<FloatFormat, std::string>>
    {
    };

    TEST_P(IniValueConversionToStringDoubleWithFormatTest, ToString_DoubleValueWithFormat_ReturnsFormattedString)
    {
        auto [format, expected] = GetParam();
        EXPECT_EQ(ToString(3.14, format), expected);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionToStringDoubleWithFormatTest,
                             ::testing::Values(std::make_pair(FloatFormat::Fixed, "3.140000"),
                                               std::make_pair(FloatFormat::Scientific, "3.140000e+00"),
                                               std::make_pair(FloatFormat::General, "3.14")));

    // -------------------------------------------------------------------------
    // ToString - time_point
    // -------------------------------------------------------------------------

    class IniValueConversionToStringTimePointTest : public ::testing::TestWithParam<std::pair<time_point, std::string>>
    {
    };

    TEST_P(IniValueConversionToStringTimePointTest, ToString_TimePointValue_ReturnsFormattedString)
    {
        auto [value, expected] = GetParam();
        EXPECT_EQ(ToString(value), expected);
    }

    static time_point MakeTimePoint(int year, int month, int day, int hour, int min, int sec)
    {
        using namespace std::chrono;
        return sys_days{year_month_day{year_month_day{std::chrono::year(year) / month / day}}} + hours(hour) +
               minutes(min) + seconds(sec);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionToStringTimePointTest,
                             ::testing::Values(std::make_pair(MakeTimePoint(2023, 8, 14, 15, 30, 0), "20230814153000"),
                                               std::make_pair(MakeTimePoint(2000, 1, 1, 0, 0, 0), "20000101000000")));

    // -------------------------------------------------------------------------
    // ToString - time_point with TimePointFormat
    // -------------------------------------------------------------------------

    class IniValueConversionToStringTimePointWithFormatTest
        : public ::testing::TestWithParam<std::pair<TimePointFormat, std::string>>
    {
    };

    TEST_P(IniValueConversionToStringTimePointWithFormatTest,
           ToString_TimePointValueWithFormat_ReturnsFormattedString)
    {
        auto [format, expected] = GetParam();
        EXPECT_EQ(ToString(MakeTimePoint(2023, 8, 14, 15, 30, 0), format), expected);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionToStringTimePointWithFormatTest,
                             ::testing::Values(std::make_pair(TimePointFormat::CompactDateOnly, "20230814"),
                                               std::make_pair(TimePointFormat::CompactDateTime, "20230814153000"),
                                               std::make_pair(TimePointFormat::IsoDate, "2023-08-14"),
                                               std::make_pair(TimePointFormat::IsoDateTime, "2023-08-14 15:30:00"),
                                               std::make_pair(TimePointFormat::SlashDate, "2023/08/14"),
                                               std::make_pair(TimePointFormat::SlashDateTime, "2023/08/14 15:30:00")));

    // -------------------------------------------------------------------------
    // ToString - path
    // -------------------------------------------------------------------------

    class IniValueConversionToStringPathTest : public ::testing::TestWithParam<std::pair<path, std::string>>
    {
    };

    TEST_P(IniValueConversionToStringPathTest, ToString_PathValue_ReturnsFormattedString)
    {
        auto [value, expected] = GetParam();
        EXPECT_EQ(ToString(value), expected);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionToStringPathTest,
                             ::testing::Values(std::make_pair(path("foo/bar.txt"), "foo/bar.txt"),
                                               std::make_pair(path("C:\\some\\path"), "C:\\some\\path"),
                                               std::make_pair(path("relative"), "relative"),
                                               std::make_pair(path(""), "")));

    // -------------------------------------------------------------------------
    // ToString - string
    // -------------------------------------------------------------------------

    TEST(IniValueConversionTest, ToString_EmptyStringValue_ReturnsEmptyString)
    {
        EXPECT_EQ(ToString(std::string("")), "");
    }

    TEST(IniValueConversionTest, ToString_WhitespaceStringValue_ReturnsWhitespaceString)
    {
        EXPECT_EQ(ToString(std::string(" ")), " ");
    }

    TEST(IniValueConversionTest, ToString_NonEmptyStringValue_ReturnsFormattedString)
    {
        EXPECT_EQ(ToString(std::string("Hello, World!")), "Hello, World!");
    }

    // -------------------------------------------------------------------------
    // FromString - bool
    // -------------------------------------------------------------------------

    TEST(IniValueConversionTest, FromString_EmptyBooleanString_ThrowsInvalidArgument)
    {
        EXPECT_THROW(FromString<bool>(""), std::invalid_argument);
    }

    class IniValueConversionFromStringInvalidBoolTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniValueConversionFromStringInvalidBoolTest, FromString_InvalidBooleanFormattedString_ThrowsInvalidArgument)
    {
        EXPECT_THROW(FromString<bool>(GetParam()), std::invalid_argument);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromStringInvalidBoolTest,
                             ::testing::Values("tue", "fals", "fals e", "#true", "invalid", "trué"));

    class IniValueConversionFromStringBoolTest : public ::testing::TestWithParam<std::pair<std::string, bool>>
    {
    };

    TEST_P(IniValueConversionFromStringBoolTest, FromString_BooleanFormattedString_ReturnsBooleanValue)
    {
        auto [value, expected] = GetParam();
        EXPECT_EQ(FromString<bool>(value), expected);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromStringBoolTest,
                             ::testing::Values(std::make_pair("True", true), std::make_pair(" True", true),
                                               std::make_pair("TRUE", true), std::make_pair("false", false),
                                               std::make_pair("false  ", false), std::make_pair("YES", true),
                                               std::make_pair("yes", true), std::make_pair("no", false),
                                               std::make_pair("1", true), std::make_pair(" 1", true),
                                               std::make_pair("0", false), std::make_pair("0 ", false)));

    // -------------------------------------------------------------------------
    // FromString - int
    // -------------------------------------------------------------------------

    TEST(IniValueConversionTest, FromString_EmptyIntegerString_ThrowsInvalidArgument)
    {
        EXPECT_THROW(FromString<int>(""), std::invalid_argument);
    }

    TEST(IniValueConversionTest, FromString_IntegerLimits_ReturnsIntegerValues)
    {
        for (const int value : {std::numeric_limits<int>::min(), std::numeric_limits<int>::max()})
        {
            EXPECT_EQ(FromString<int>(std::to_string(value)), value);
        }
    }

    TEST(IniValueConversionTest, FromString_IntegerOutsideRange_ThrowsInvalidArgument)
    {
        EXPECT_THROW(FromString<int>(std::to_string(std::numeric_limits<int>::max()) + "0"), std::invalid_argument);
        EXPECT_THROW(FromString<int>(std::to_string(std::numeric_limits<int>::min()) + "0"), std::invalid_argument);
    }

    class IniValueConversionFromStringInvalidIntTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniValueConversionFromStringInvalidIntTest, FromString_InvalidIntegerFormattedString_ThrowsInvalidArgument)
    {
        EXPECT_THROW(FromString<int>(GetParam()), std::invalid_argument);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromStringInvalidIntTest,
                             ::testing::Values(".1", "1.", "1.0", "1x", "2-1", "true", "invalid", "42x"));

    class IniValueConversionFromStringIntTest : public ::testing::TestWithParam<std::pair<std::string, int>>
    {
    };

    TEST_P(IniValueConversionFromStringIntTest, FromString_IntegerFormattedString_ReturnsIntegerValue)
    {
        auto [value, expected] = GetParam();
        EXPECT_EQ(FromString<int>(value), expected);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromStringIntTest,
                             ::testing::Values(std::make_pair("42", 42), std::make_pair("3 ", 3),
                                               std::make_pair("-999", -999), std::make_pair(" -1", -1),
                                               std::make_pair("0", 0), std::make_pair(" +100", 100),
                                               std::make_pair("0000123", 123), std::make_pair(" 42 \r\n", 42)));

    // -------------------------------------------------------------------------
    // FromString - double
    // -------------------------------------------------------------------------

    TEST(IniValueConversionTest, FromString_EmptyDoubleString_ThrowsInvalidArgument)
    {
        EXPECT_THROW(FromString<double>(""), std::invalid_argument);
    }

    class IniValueConversionFromStringInvalidDoubleTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniValueConversionFromStringInvalidDoubleTest, FromString_InvalidDoubleFormattedString_ThrowsInvalidArgument)
    {
        EXPECT_THROW(FromString<double>(GetParam()), std::invalid_argument);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromStringInvalidDoubleTest,
                             ::testing::Values("invalid", "true", "123abc", "12.34.56", "1.5x"));

    class IniValueConversionFromStringDoubleTest : public ::testing::TestWithParam<std::pair<std::string, double>>
    {
    };

    TEST_P(IniValueConversionFromStringDoubleTest, FromString_DoubleFormattedString_ReturnsDoubleValue)
    {
        auto [value, expected] = GetParam();
        EXPECT_DOUBLE_EQ(FromString<double>(value), expected);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromStringDoubleTest,
                             ::testing::Values(std::make_pair("0", 0.0),
                                               std::make_pair("3.34343e+00", 3.34343),
                                               std::make_pair("1.23", 1.23),
                                               std::make_pair("-100.456", -100.456),
                                               std::make_pair("1e3", 1000.0),
                                               std::make_pair("2.5e-3", 0.0025),
                                               std::make_pair("1234.567890", 1234.56789),
                                               std::make_pair("-1.2e+02", -120.0)));

    TEST(IniValueConversionTest, FromString_HighPrecisionDoubleString_PreservesPrecision)
    {
        EXPECT_DOUBLE_EQ(FromString<double>("1.23456789012345"), 1.23456789012345);
    }

    class IniValueConversionFromStringFortranDoubleTest : public ::testing::TestWithParam<std::pair<std::string, double>>
    {
    };

    TEST_P(IniValueConversionFromStringFortranDoubleTest, FromString_FortranFormattedDoubleString_ReturnsDoubleValue)
    {
        auto [value, expected] = GetParam();
        EXPECT_DOUBLE_EQ(FromString<double>(value), expected);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromStringFortranDoubleTest,
                             ::testing::Values(std::make_pair("1.234D+05", 1.234e5),
                                               std::make_pair("1.234d+05", 1.234e5),
                                               std::make_pair("1.234D-05", 1.234e-5),
                                               std::make_pair("1.234d-05", 1.234e-5),
                                               std::make_pair("-1.234D+05", -1.234e5),
                                               std::make_pair("5D3", 5e3),
                                               std::make_pair("5d3", 5e3),
                                               std::make_pair("1.5D2", 1.5e2),
                                               std::make_pair("1.5d2", 1.5e2),
                                               std::make_pair(" 1.5D+0 \r\n", 1.5),
                                               std::make_pair("-3.25D-01", -3.25e-1)));

    class IniValueConversionFromStringInvalidFortranDoubleTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniValueConversionFromStringInvalidFortranDoubleTest,
           FromString_InvalidFortranFormattedDoubleString_ThrowsInvalidArgument)
    {
        EXPECT_THROW(FromString<double>(GetParam()), std::invalid_argument);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromStringInvalidFortranDoubleTest,
                             ::testing::Values("1.234D+05D", "1.5D2D", "DD", "1.2.3D5"));

    // -------------------------------------------------------------------------
    // FromString - time_point
    // -------------------------------------------------------------------------

    TEST(IniValueConversionTest, FromString_EmptyTimePointString_ThrowsInvalidArgument)
    {
        EXPECT_THROW(FromString<time_point>(""), std::invalid_argument);
    }

    class IniValueConversionFromStringTimePointTest
        : public ::testing::TestWithParam<std::pair<std::string, time_point>>
    {
    };

    TEST_P(IniValueConversionFromStringTimePointTest, FromString_TimePointFormattedString_ReturnsTimePointValue)
    {
        auto [value, expected] = GetParam();
        EXPECT_EQ(FromString<time_point>(value), expected);
    }

    INSTANTIATE_TEST_SUITE_P(
        IniValueConversionTest, IniValueConversionFromStringTimePointTest,
        ::testing::Values(std::make_pair("20230814153000", MakeTimePoint(2023, 8, 14, 15, 30, 0)),
                          std::make_pair("20000101000000", MakeTimePoint(2000, 1, 1, 0, 0, 0)),
                          std::make_pair(" 20231231235959 ", MakeTimePoint(2023, 12, 31, 23, 59, 59))));

    class IniValueConversionFromStringInvalidTimePointTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniValueConversionFromStringInvalidTimePointTest, FromString_InvalidTimePointString_ThrowsInvalidArgument)
    {
        EXPECT_THROW(FromString<time_point>(GetParam()), std::invalid_argument);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromStringInvalidTimePointTest,
                             ::testing::Values("abcdefgh", "23.0", "true", "20200130", "20200130120000x",
                                               "2020-01-30 12:00:00", "20200130 120000"));

    // -------------------------------------------------------------------------
    // FromString - time_point with TimePointFormat
    // -------------------------------------------------------------------------

    TEST(IniValueConversionTest, FromString_EmptyTimePointValueWithFormat_ThrowsInvalidArgument)
    {
        EXPECT_THROW(FromString<time_point>("", TimePointFormat::IsoDateTime), std::invalid_argument);
    }

    class IniValueConversionFromStringTimePointWithFormatTest
        : public ::testing::TestWithParam<std::tuple<std::string, TimePointFormat, time_point>>
    {
    };

    TEST_P(IniValueConversionFromStringTimePointWithFormatTest,
           FromString_TimePointValueWithFormat_ReturnsTimePointValue)
    {
        auto [value, format, expected] = GetParam();
        EXPECT_EQ(FromString<time_point>(value, format), expected);
    }

    INSTANTIATE_TEST_SUITE_P(
        IniValueConversionTest, IniValueConversionFromStringTimePointWithFormatTest,
        ::testing::Values(
            std::make_tuple("2023-08-14 12:10:01", TimePointFormat::IsoDateTime, MakeTimePoint(2023, 8, 14, 12, 10, 1)),
            std::make_tuple("2022-12-31", TimePointFormat::IsoDate, MakeTimePoint(2022, 12, 31, 0, 0, 0)),
            std::make_tuple("20200130120000", TimePointFormat::CompactDateTime, MakeTimePoint(2020, 1, 30, 12, 0, 0)),
            std::make_tuple("20200130", TimePointFormat::CompactDateOnly, MakeTimePoint(2020, 1, 30, 0, 0, 0)),
            std::make_tuple("2020/01/01 00:00:00", TimePointFormat::SlashDateTime, MakeTimePoint(2020, 1, 1, 0, 0, 0)),
            std::make_tuple("2020/01/01", TimePointFormat::SlashDate, MakeTimePoint(2020, 1, 1, 0, 0, 0)),
            std::make_tuple("20010101", TimePointFormat::CompactDateOnly, MakeTimePoint(2001, 1, 1, 0, 0, 0)),
            std::make_tuple("20231231235959", TimePointFormat::CompactDateTime, MakeTimePoint(2023, 12, 31, 23, 59, 59)),
            std::make_tuple(" 2022-12-31 \r\n", TimePointFormat::IsoDate, MakeTimePoint(2022, 12, 31, 0, 0, 0))));

    class IniValueConversionFromStringTimePointMismatchedFormatTest
        : public ::testing::TestWithParam<std::pair<std::string, TimePointFormat>>
    {
    };

    TEST_P(IniValueConversionFromStringTimePointMismatchedFormatTest,
           FromString_TimePointValueWithMismatchedFormat_ThrowsInvalidArgument)
    {
        auto [value, format] = GetParam();
        EXPECT_THROW(FromString<time_point>(value, format), std::invalid_argument);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromStringTimePointMismatchedFormatTest,
                             ::testing::Values(std::make_pair("20200130120000", TimePointFormat::CompactDateOnly),
                                               std::make_pair("2022-12-31", TimePointFormat::IsoDateTime),
                                               std::make_pair("2022-12-31", TimePointFormat::SlashDate),
                                               std::make_pair("2020/01/01", TimePointFormat::IsoDate),
                                               std::make_pair("20200130", TimePointFormat::CompactDateTime),
                                               std::make_pair("2020-01-01 12:00:00", TimePointFormat::SlashDateTime),
                                               std::make_pair("2020/01/01 12:00:00", TimePointFormat::CompactDateTime),
                                               std::make_pair("2020/01/01", TimePointFormat::SlashDateTime),
                                               std::make_pair("2023-08-14 12:10:01", TimePointFormat::IsoDate),
                                               std::make_pair("2020/01/01 12:00:00", TimePointFormat::SlashDate),
                                               std::make_pair("20200130", TimePointFormat::IsoDate),
                                               std::make_pair("2022-12-31", TimePointFormat::CompactDateOnly),
                                               std::make_pair("not-a-date", TimePointFormat::IsoDateTime)));

    class IniValueConversionFromStringInvalidTimePointWithFormatTest
        : public ::testing::TestWithParam<std::pair<std::string, TimePointFormat>>
    {
    };

    TEST_P(IniValueConversionFromStringInvalidTimePointWithFormatTest,
           FromString_InvalidTimePointStringWithFormat_ThrowsInvalidArgument)
    {
        auto [value, format] = GetParam();
        EXPECT_THROW(FromString<time_point>(value, format), std::invalid_argument);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromStringInvalidTimePointWithFormatTest,
                             ::testing::Values(std::make_pair("abcdefgh", TimePointFormat::IsoDate),
                                               std::make_pair("23.0", TimePointFormat::CompactDateOnly),
                                               std::make_pair("true", TimePointFormat::SlashDate),
                                               std::make_pair("20010101x", TimePointFormat::CompactDateOnly),
                                               std::make_pair("20200130120000x", TimePointFormat::CompactDateTime),
                                               std::make_pair("2020-01-30x", TimePointFormat::IsoDate),
                                               std::make_pair("200201011", TimePointFormat::CompactDateOnly),
                                               std::make_pair("20200130 12:00:00", TimePointFormat::CompactDateTime)));

    // -------------------------------------------------------------------------
    // FromString - path
    // -------------------------------------------------------------------------

    class IniValueConversionFromStringPathTest : public ::testing::TestWithParam<std::pair<std::string, path>>
    {
    };

    TEST_P(IniValueConversionFromStringPathTest, FromString_PathFormattedString_ReturnsPathValue)
    {
        auto [value, expected] = GetParam();
        EXPECT_EQ(FromString<path>(value), expected);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromStringPathTest,
                             ::testing::Values(std::make_pair("", path()),
                                               std::make_pair("   ", path()),
                                               std::make_pair("foo/bar.txt", path("foo/bar.txt")),
                                               std::make_pair("C:\\some\\path", path("C:\\some\\path")),
                                               std::make_pair("relative", path("relative")),
                                               std::make_pair(" trimmed ", path("trimmed"))));

    // -------------------------------------------------------------------------
    // FromString - string
    // -------------------------------------------------------------------------

    class IniValueConversionFromStringStringTest : public ::testing::TestWithParam<std::pair<std::string, std::string>>
    {
    };

    TEST_P(IniValueConversionFromStringStringTest, FromString_StringValue_ReturnsStringValue)
    {
        auto [value, expected] = GetParam();
        EXPECT_EQ(FromString<std::string>(value), expected);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromStringStringTest,
                             ::testing::Values(std::make_pair("", ""), 
                                               std::make_pair("   ", ""),
                                               std::make_pair("Hello, World!", "Hello, World!"),
                                               std::make_pair(" XYZ ", "XYZ")));

    // -------------------------------------------------------------------------
    // ToListString - bool
    // -------------------------------------------------------------------------

    class IniValueConversionToListStringBoolTest
        : public ::testing::TestWithParam<std::pair<std::vector<bool>, std::string>>
    {
    };

    TEST_P(IniValueConversionToListStringBoolTest, ToListString_BooleanValues_ReturnsFormattedString)
    {
        auto [values, expected] = GetParam();
        EXPECT_EQ(ToListString(values), expected);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionToListStringBoolTest,
                             ::testing::Values(std::make_pair(std::vector<bool>{true, false, true}, "True False True"),
                                               std::make_pair(std::vector<bool>{false, false}, "False False"),
                                               std::make_pair(std::vector<bool>{true}, "True")));

    // -------------------------------------------------------------------------
    // ToListString - bool with BoolFormat
    // -------------------------------------------------------------------------

    class IniValueConversionToListStringBoolWithFormatTest
        : public ::testing::TestWithParam<std::tuple<BoolFormat, char, std::string>>
    {
    };

    TEST_P(IniValueConversionToListStringBoolWithFormatTest,
           ToListString_BooleanValuesWithFormat_ReturnsFormattedString)
    {
        auto [format, separator, expected] = GetParam();
        std::vector<bool> values = {true, false};
        EXPECT_EQ(ToListString(values, separator, format), expected);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionToListStringBoolWithFormatTest,
                             ::testing::Values(std::make_tuple(BoolFormat::ZeroOne, ' ', "1 0"),
                                               std::make_tuple(BoolFormat::YesNo, ';', "yes;no"),
                                               std::make_tuple(BoolFormat::TrueFalse, ' ', "True False")));

    // -------------------------------------------------------------------------
    // ToListString - int
    // -------------------------------------------------------------------------

    class IniValueConversionToListStringIntTest
        : public ::testing::TestWithParam<std::pair<std::vector<int>, std::string>>
    {
    };

    TEST_P(IniValueConversionToListStringIntTest, ToListString_IntegerValues_ReturnsFormattedString)
    {
        auto [values, expected] = GetParam();
        EXPECT_EQ(ToListString(values), expected);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionToListStringIntTest,
                             ::testing::Values(std::make_pair(std::vector<int>{10, 30, -3}, "10 30 -3"),
                                               std::make_pair(std::vector<int>{0, 100, -100}, "0 100 -100"),
                                               std::make_pair(std::vector<int>{42}, "42")));

    TEST(IniValueConversionTest, ToListString_IntegerLimitsWithCustomSeparator_ReturnsFormattedString)
    {
        const int min = std::numeric_limits<int>::min();
        const int max = std::numeric_limits<int>::max();

        EXPECT_EQ(ToListString<int>({min, 0, max}, ';'), std::to_string(min) + ";0;" + std::to_string(max));
    }

    // -------------------------------------------------------------------------
    // ToListString - double
    // -------------------------------------------------------------------------

    class IniValueConversionToListStringDoubleTest
        : public ::testing::TestWithParam<std::pair<std::vector<double>, std::string>>
    {
    };

    TEST_P(IniValueConversionToListStringDoubleTest, ToListString_DoubleValues_ReturnsFormattedString)
    {
        auto [values, expected] = GetParam();
        EXPECT_EQ(ToListString(values), expected);
    }

    INSTANTIATE_TEST_SUITE_P(
        IniValueConversionTest, IniValueConversionToListStringDoubleTest,
        ::testing::Values(std::make_pair(std::vector<double>{1.218281, 2.22358, -7.7412}, "1.218281 2.22358 -7.7412"),
                          std::make_pair(std::vector<double>{0.0, 3.14, 2.71828}, "0.0 3.14 2.71828"),
                          std::make_pair(std::vector<double>{42.0}, "42.0")));

    // -------------------------------------------------------------------------
    // ToListString - double with FloatFormat
    // -------------------------------------------------------------------------

    class IniValueConversionToListStringDoubleWithFormatTest
        : public ::testing::TestWithParam<std::tuple<FloatFormat, char, std::string>>
    {
    };

    TEST_P(IniValueConversionToListStringDoubleWithFormatTest,
           ToListString_DoubleValuesWithFormat_ReturnsFormattedString)
    {
        auto [format, separator, expected] = GetParam();
        std::vector<double> values = {3.14, -1.5};
        EXPECT_EQ(ToListString(values, separator, format), expected);
    }

    INSTANTIATE_TEST_SUITE_P(
        IniValueConversionTest, IniValueConversionToListStringDoubleWithFormatTest,
        ::testing::Values(std::make_tuple(FloatFormat::General, ' ', "3.14 -1.5"),
                          std::make_tuple(FloatFormat::Fixed, ';', "3.140000;-1.500000"),
                          std::make_tuple(FloatFormat::Scientific, ' ', "3.140000e+00 -1.500000e+00"),
                          std::make_tuple(FloatFormat::Scientific, ';', "3.140000e+00;-1.500000e+00")));

    // -------------------------------------------------------------------------
    // ToListString - time_point
    // -------------------------------------------------------------------------

    class IniValueConversionToListStringTimePointTest
        : public ::testing::TestWithParam<std::pair<std::vector<time_point>, std::string>>
    {
    };

    TEST_P(IniValueConversionToListStringTimePointTest, ToListString_MultipleTimePointValues_ReturnsFormattedString)
    {
        auto [values, expected] = GetParam();
        EXPECT_EQ(ToListString(values), expected);
    }

    INSTANTIATE_TEST_SUITE_P(
        IniValueConversionTest, IniValueConversionToListStringTimePointTest,
        ::testing::Values(
            std::make_pair(std::vector<time_point>{
                                MakeTimePoint(2020, 1, 1, 0, 0, 0)}, "20200101000000"),
            std::make_pair(std::vector<time_point>{
                                MakeTimePoint(2021, 1, 4, 18, 0, 0),
                                MakeTimePoint(2023, 8, 14, 15, 30, 0)},
                            "20210104180000 20230814153000"),
            std::make_pair(std::vector<time_point>{
                                MakeTimePoint(2020, 12, 31, 23, 59, 59),
                                MakeTimePoint(2020, 1, 1, 12, 0, 0)},
                            "20201231235959 20200101120000")));

    // -------------------------------------------------------------------------
    // ToListString - time_point with TimePointFormat
    // -------------------------------------------------------------------------

    class IniValueConversionToListStringTimePointWithFormatTest
        : public ::testing::TestWithParam<std::tuple<TimePointFormat, char, std::string>>
    {
    };

    TEST_P(IniValueConversionToListStringTimePointWithFormatTest,
           ToListString_TimePointValuesWithFormat_ReturnsFormattedString)
    {
        auto [format, separator, expected] = GetParam();
        std::vector<time_point> values = {MakeTimePoint(2020, 1, 1, 0, 0, 0), MakeTimePoint(2021, 1, 4, 18, 0, 0)};
        EXPECT_EQ(ToListString(values, separator, format), expected);
    }

    INSTANTIATE_TEST_SUITE_P(
        IniValueConversionTest, IniValueConversionToListStringTimePointWithFormatTest,
        ::testing::Values(std::make_tuple(TimePointFormat::CompactDateOnly, ' ', "20200101 20210104"),
                          std::make_tuple(TimePointFormat::CompactDateTime, ';', "20200101000000;20210104180000")));

    // -------------------------------------------------------------------------
    // ToListString - path
    // -------------------------------------------------------------------------

    class IniValueConversionToListStringPathTest
        : public ::testing::TestWithParam<std::pair<std::vector<path>, std::string>>
    {
    };

    TEST_P(IniValueConversionToListStringPathTest, ToListString_PathValues_ReturnsFormattedString)
    {
        auto [values, expected] = GetParam();
        EXPECT_EQ(ToListString(values), expected);
    }

    INSTANTIATE_TEST_SUITE_P(
        IniValueConversionTest, IniValueConversionToListStringPathTest,
        ::testing::Values(std::make_pair(std::vector<path>{"foo/bar.txt"}, "foo/bar.txt"),
                          std::make_pair(std::vector<path>{"foo/bar.txt", "baz/qux.txt"},
                                         "foo/bar.txt baz/qux.txt"),
                          std::make_pair(std::vector<path>{"my structures.ini", "other.ini"},
                                         "\"my structures.ini\" other.ini"),
                          std::make_pair(std::vector<path>{"a \"quoted\" path.ini"},
                                         "'a \"quoted\" path.ini'")));

    TEST(IniValueConversionTest, ToListString_PathWithSpacesAndBothQuoteTypes_ThrowsInvalidArgument)
    {
        const std::vector<path> values{"a 'single' and \"double\".ini"};
        EXPECT_THROW(ToListString(values), std::invalid_argument);
    }

    TEST(IniValueConversionTest, ToListString_PathWithCustomSeparator_QuotesOnlyPathsContainingSeparator)
    {
        const std::vector<path> values{"my structures.ini", "my;other.ini"};
        EXPECT_EQ(ToListString(values, ';'), "my structures.ini;\"my;other.ini\"");
    }

    // -------------------------------------------------------------------------
    // ToListString - string
    // -------------------------------------------------------------------------

    class IniValueConversionToListStringStringTest
        : public ::testing::TestWithParam<std::pair<std::vector<std::string>, std::string>>
    {
    };

    TEST_P(IniValueConversionToListStringStringTest, ToListString_StringValues_ReturnsFormattedString)
    {
        auto [values, expected] = GetParam();
        EXPECT_EQ(ToListString(values), expected);
    }

    INSTANTIATE_TEST_SUITE_P(
        IniValueConversionTest, IniValueConversionToListStringStringTest,
        ::testing::Values(std::make_pair(std::vector<std::string>{""}, ""),
                          std::make_pair(std::vector<std::string>{" "}, " "),
                          std::make_pair(std::vector<std::string>{"Hello", "World!"}, "Hello World!"),
                          std::make_pair(std::vector<std::string>{"Test", "String"}, "Test String"),
                          std::make_pair(std::vector<std::string>{"Single"}, "Single")));

    // -------------------------------------------------------------------------
    // ToListString - custom separator
    // -------------------------------------------------------------------------

    TEST(IniValueConversionTest, ToListString_CustomSeparator_ReturnsFormattedString)
    {
        std::vector<int> values = {1, 2, 3};
        EXPECT_EQ(ToListString(values, ';'), "1;2;3");
    }

    TEST(IniValueConversionTest, ToListString_BoolValuesAndCustomSeparator_UsesDefaultFormat)
    {
        const std::vector<bool> values{true, false};

        EXPECT_EQ(ToListString(values, ';'), "True;False");
    }

    TEST(IniValueConversionTest, ToListString_DoubleValuesAndCustomSeparator_UsesDefaultFormat)
    {
        EXPECT_EQ(ToListString(std::vector<double>{1.5, 2.5}, ';'), "1.5;2.5");
    }

    // -------------------------------------------------------------------------
    // FromListString - bool
    // -------------------------------------------------------------------------

    TEST(IniValueConversionTest, FromListString_EmptyBooleanString_ReturnsEmptyVector)
    {
        EXPECT_EQ(FromListString<bool>(""), std::vector<bool>{});
    }

    class IniValueConversionFromListStringInvalidBoolTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniValueConversionFromListStringInvalidBoolTest,
           FromListString_InvalidBooleanFormattedString_ThrowsInvalidArgument)
    {
        EXPECT_THROW(FromListString<bool>(GetParam()), std::invalid_argument);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromListStringInvalidBoolTest,
                             ::testing::Values("truetrue", "true true treu", "#true false", "true false invalid"));

    class IniValueConversionFromListStringBoolTest
        : public ::testing::TestWithParam<std::pair<std::string, std::vector<bool>>>
    {
    };

    TEST_P(IniValueConversionFromListStringBoolTest, FromListString_BooleanFormattedString_ReturnsBooleanValues)
    {
        auto [value, expected] = GetParam();
        EXPECT_EQ(FromListString<bool>(value), expected);
    }

    INSTANTIATE_TEST_SUITE_P(
        IniValueConversionTest, IniValueConversionFromListStringBoolTest,
        ::testing::Values(std::make_pair(" True", std::vector<bool>{true}),
                          std::make_pair("True \n True \n True", std::vector<bool>{true, true, true}),
                          std::make_pair("True Yes 1", std::vector<bool>{true, true, true}),
                          std::make_pair("False ", std::vector<bool>{false}),
                          std::make_pair("False\r\nFalse\r\nFalse", std::vector<bool>{false, false, false}),
                          std::make_pair("False No 0", std::vector<bool>{false, false, false}),
                          std::make_pair("true false 1 0 yes no", std::vector<bool>{true, false, true, false, true, false})));

    // -------------------------------------------------------------------------
    // FromListString - int
    // -------------------------------------------------------------------------

    TEST(IniValueConversionTest, FromListString_EmptyIntegerString_ReturnsEmptyVector)
    {
        EXPECT_EQ(FromListString<int>(""), std::vector<int>{});
    }

    class IniValueConversionFromListStringInvalidIntTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniValueConversionFromListStringInvalidIntTest,
           FromListString_InvalidIntegerFormattedString_ThrowsInvalidArgument)
    {
        EXPECT_THROW(FromListString<int>(GetParam()), std::invalid_argument);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromListStringInvalidIntTest,
                             ::testing::Values(".1", "1.", "1.0", "1x", "2 1 x", "1 2 3.0", "true", "invalid"));

    class IniValueConversionFromListStringIntTest
        : public ::testing::TestWithParam<std::pair<std::string, std::vector<int>>>
    {
    };

    TEST_P(IniValueConversionFromListStringIntTest, FromListString_IntegerFormattedString_ReturnsIntegerValues)
    {
        auto [value, expected] = GetParam();
        EXPECT_EQ(FromListString<int>(value), expected);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromListStringIntTest,
                             ::testing::Values(std::make_pair("42 3", std::vector<int>{42, 3}),
                                               std::make_pair("3 \r\n 4 \r\n 5", std::vector<int>{3, 4, 5}),
                                               std::make_pair(" 0 1 -1 ", std::vector<int>{0, 1, -1}),
                                               std::make_pair(" +100 -100 0 ", std::vector<int>{100, -100, 0}),
                                               std::make_pair("   1 2 3   ", std::vector<int>{1, 2, 3}),
                                               std::make_pair("0000123 45", std::vector<int>{123, 45}),
                                               std::make_pair(" -10 20 -30 40 ", std::vector<int>{-10, 20, -30, 40}),
                                               std::make_pair("1\n2\n-3\n-4\n5", std::vector<int>{1, 2, -3, -4, 5}),
                                               std::make_pair("3  ", std::vector<int>{3})));

    // -------------------------------------------------------------------------
    // FromListString - double
    // -------------------------------------------------------------------------

    TEST(IniValueConversionTest, FromListString_EmptyDoubleString_ReturnsEmptyVector)
    {
        EXPECT_EQ(FromListString<double>(""), std::vector<double>{});
    }

    class IniValueConversionFromListStringInvalidDoubleTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniValueConversionFromListStringInvalidDoubleTest,
           FromListString_InvalidDoubleFormattedString_ThrowsInvalidArgument)
    {
        EXPECT_THROW(FromListString<double>(GetParam()), std::invalid_argument);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromListStringInvalidDoubleTest,
                             ::testing::Values("true", "invalid", "123abc", "12.34.56", "1.6 2.12 x", "invalid float",
                                               "1.0 2.0 invalid", "true false", "3.14 invalid 2.71", "  invalid  ",
                                               "3.0 -4.5 text", "float NaN", "2.5 3.5 4.5 invalid text"));

    class IniValueConversionFromListStringDoubleTest
        : public ::testing::TestWithParam<std::pair<std::string, std::vector<double>>>
    {
    };

    TEST_P(IniValueConversionFromListStringDoubleTest, FromListString_DoubleFormattedString_ReturnsDoubleValues)
    {
        auto [value, expected] = GetParam();
        const std::vector<double> result = FromListString<double>(value);
        ASSERT_EQ(result.size(), expected.size());
        for (std::size_t i = 0; i < result.size(); ++i)
        {
            EXPECT_DOUBLE_EQ(result[i], expected[i]);
        }
    }

    INSTANTIATE_TEST_SUITE_P(
        IniValueConversionTest, IniValueConversionFromListStringDoubleTest,
        ::testing::Values(std::make_pair("3.0", std::vector<double>{3.0}),
                          std::make_pair("2.718\r\n3.14159", std::vector<double>{2.718, 3.14159}),
                          std::make_pair("1.0 2.0 -3.5", std::vector<double>{1.0, 2.0, -3.5}),
                          std::make_pair("0.0 -1.5 4.5", std::vector<double>{0.0, -1.5, 4.5}),
                          std::make_pair("1.234e+00 5.678e-001", std::vector<double>{1.234, 0.5678}),
                          std::make_pair(" 10.5 20.0 -30.0  ", std::vector<double>{10.5, 20.0, -30.0}),
                          std::make_pair("3.14 \n 2.71 \n 1.62", std::vector<double>{3.14, 2.71, 1.62}),
                          std::make_pair("0.1 0.2 0.3", std::vector<double>{0.1, 0.2, 0.3})));

    TEST(IniValueConversionTest, FromListString_HighPrecisionDoubleString_PreservesPrecision)
    {
        EXPECT_EQ(FromListString<double>(" 1.23456789012345;;2.5\r\n; ", ";"),
                  (std::vector<double>{1.23456789012345, 2.5}));
    }

    class IniValueConversionFromListStringFortranDoubleTest
        : public ::testing::TestWithParam<std::pair<std::string, std::vector<double>>>
    {
    };

    TEST_P(IniValueConversionFromListStringFortranDoubleTest,
           FromListString_FortranFormattedDoubleString_ReturnsDoubleValues)
    {
        auto [value, expected] = GetParam();
        const std::vector<double> result = FromListString<double>(value);
        ASSERT_EQ(result.size(), expected.size());
        for (std::size_t i = 0; i < result.size(); ++i)
        {
            EXPECT_DOUBLE_EQ(result[i], expected[i]);
        }
    }

    INSTANTIATE_TEST_SUITE_P(
        IniValueConversionTest, IniValueConversionFromListStringFortranDoubleTest,
        ::testing::Values(std::make_pair("1.234D+05 5.678D-02", std::vector<double>{1.234e5, 5.678e-2}),
                          std::make_pair("1.234d+05\r\n5.678d-02", std::vector<double>{1.234e5, 5.678e-2}),
                          std::make_pair("-1.234D+05 5D3 -3.25d-01", std::vector<double>{-1.234e5, 5e3, -3.25e-1}),
                          std::make_pair("1.0D0 2.0E0 3.0", std::vector<double>{1.0, 2.0, 3.0})));

    // -------------------------------------------------------------------------
    // FromListString - time_point
    // -------------------------------------------------------------------------

    TEST(IniValueConversionTest, FromListString_EmptyTimePointString_ReturnsEmptyVector)
    {
        EXPECT_EQ(FromListString<time_point>(""), std::vector<time_point>{});
    }

    TEST(IniValueConversionTest, FromListString_WhitespaceTimePointString_ReturnsEmptyVector)
    {
        EXPECT_TRUE(FromListString<time_point>(" \t\r\n ").empty());
    }

    class IniValueConversionFromListStringInvalidTimePointTest : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniValueConversionFromListStringInvalidTimePointTest,
           FromListString_InvalidTimePointFormattedString_ThrowsInvalidArgument)
    {
        EXPECT_THROW(FromListString<time_point>(GetParam()), std::invalid_argument);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromListStringInvalidTimePointTest,
                             ::testing::Values("invalid", "20230814153000 invalid", "2023-08-14",
                                               "20230814 20230814153000"));

    class IniValueConversionFromListStringTimePointTest
        : public ::testing::TestWithParam<std::pair<std::string, std::vector<time_point>>>
    {
    };

    TEST_P(IniValueConversionFromListStringTimePointTest,
           FromListString_TimePointFormattedString_ReturnsTimePointValues)
    {
        auto [value, expected] = GetParam();
        EXPECT_EQ(FromListString<time_point>(value), expected);
    }

    INSTANTIATE_TEST_SUITE_P(
        IniValueConversionTest, IniValueConversionFromListStringTimePointTest,
        ::testing::Values(std::make_pair("20230814153000",
                                         std::vector<time_point>{MakeTimePoint(2023, 8, 14, 15, 30, 0)}),
                          std::make_pair("20210104180000 20230814153000",
                                         std::vector<time_point>{MakeTimePoint(2021, 1, 4, 18, 0, 0),
                                                                 MakeTimePoint(2023, 8, 14, 15, 30, 0)}),
                          std::make_pair("20210101000000\r\n20220101000000",
                                         std::vector<time_point>{MakeTimePoint(2021, 1, 1, 0, 0, 0),
                                                                 MakeTimePoint(2022, 1, 1, 0, 0, 0)})));

    // -------------------------------------------------------------------------
    // FromListString - time_point with TimePointFormat
    // -------------------------------------------------------------------------

    TEST(IniValueConversionTest, FromListString_EmptyTimePointStringWithFormat_ReturnsEmptyVector)
    {
        EXPECT_EQ(FromListString<time_point>("", " ", TimePointFormat::IsoDate), std::vector<time_point>{});
    }

    TEST(IniValueConversionTest, FromListString_WhitespaceTimePointStringWithFormat_ReturnsEmptyVector)
    {
        EXPECT_TRUE(FromListString<time_point>(" \t\r\n ", " ", TimePointFormat::IsoDate).empty());
    }

    class IniValueConversionFromListStringInvalidTimePointWithFormatTest
        : public ::testing::TestWithParam<std::string>
    {
    };

    TEST_P(IniValueConversionFromListStringInvalidTimePointWithFormatTest,
           FromListString_InvalidTimePointStringWithFormat_ThrowsInvalidArgument)
    {
        EXPECT_THROW(FromListString<time_point>(GetParam(), " ", TimePointFormat::IsoDate), std::invalid_argument);
    }

    INSTANTIATE_TEST_SUITE_P(IniValueConversionTest, IniValueConversionFromListStringInvalidTimePointWithFormatTest,
                             ::testing::Values("invalid", "2023-08-14 invalid", "true false",
                                               "12/31/2020 2020/01/01 12:00:00 invalid",
                                               "2023-08-14 12:00:00 invalid 2022-01-01",
                                               "invalid date1 invalid date2",
                                               "2021-01-04 18:00:00 invalid time",
                                               "2023/08/14 15:30:00 invalid format",
                                               "2021-01-01 2020/12/31"));

    class IniValueConversionFromListStringTimePointWithFormatTest
        : public ::testing::TestWithParam<std::tuple<std::string, TimePointFormat, std::vector<time_point>>>
    {
    };

    TEST_P(IniValueConversionFromListStringTimePointWithFormatTest,
           FromListString_TimePointStringWithFormat_ReturnsTimePointValues)
    {
        auto [value, format, expected] = GetParam();
        EXPECT_EQ(FromListString<time_point>(value, " ", format), expected);
    }

    INSTANTIATE_TEST_SUITE_P(
        IniValueConversionTest, IniValueConversionFromListStringTimePointWithFormatTest,
        ::testing::Values(std::make_tuple("2023-08-14", TimePointFormat::IsoDate,
                                          std::vector<time_point>{MakeTimePoint(2023, 8, 14, 0, 0, 0)}),
                          std::make_tuple("2021-01-01\r\n2022-01-01", TimePointFormat::IsoDate,
                                          std::vector<time_point>{MakeTimePoint(2021, 1, 1, 0, 0, 0),
                                                                  MakeTimePoint(2022, 1, 1, 0, 0, 0)}),
                          std::make_tuple("2021/01/01 2020/12/31", TimePointFormat::SlashDate,
                                          std::vector<time_point>{MakeTimePoint(2021, 1, 1, 0, 0, 0),
                                                                  MakeTimePoint(2020, 12, 31, 0, 0, 0)})));

    TEST(IniValueConversionTest, FromListString_TimePointsWithCustomSeparatorAndFormat_ReturnsTimePointValues)
    {
        const auto result =
            FromListString<time_point>("2023-08-14 12:10:01;2020-01-01 00:00:00", ";", TimePointFormat::IsoDateTime);
        EXPECT_EQ(result,
                  (std::vector<time_point>{MakeTimePoint(2023, 8, 14, 12, 10, 1), MakeTimePoint(2020, 1, 1, 0, 0, 0)}));
    }

    // -------------------------------------------------------------------------
    // FromListString - path
    // -------------------------------------------------------------------------

    TEST(IniValueConversionTest, FromListString_EmptyPathString_ReturnsEmptyVector)
    {
        EXPECT_EQ(FromListString<path>(""), std::vector<path>{});
    }

    class IniValueConversionFromListStringPathTest
        : public ::testing::TestWithParam<std::pair<std::string, std::vector<path>>>
    {
    };

    TEST_P(IniValueConversionFromListStringPathTest, FromListString_PathFormattedString_ReturnsPathValues)
    {
        auto [value, expected] = GetParam();
        EXPECT_EQ(FromListString<path>(value), expected);
    }

    INSTANTIATE_TEST_SUITE_P(
        IniValueConversionTest, IniValueConversionFromListStringPathTest,
        ::testing::Values(std::make_pair("foo/bar.txt", std::vector<path>{"foo/bar.txt"}),
                          std::make_pair(" \ttrimmed.ini\t ", std::vector<path>{"trimmed.ini"}),
                          std::make_pair(" \t\r\n ", std::vector<path>{}),
                          std::make_pair("\" first.ini \" \"\" ' \t ' second.ini ",
                                         std::vector<path>{"first.ini", "second.ini"}),
                          std::make_pair("foo/bar.txt\r\nbaz/qux.txt",
                                         std::vector<path>{"foo/bar.txt", "baz/qux.txt"})));

    TEST(IniValueConversionTest, FromListString_QuotedPathsWithMultipleSeparators_ReturnsPaths)
    {
        EXPECT_EQ(FromListString<path>("\"my structures.ini\" other.ini; 'my;structures.ini'; third.ini", " ;"),
                  (std::vector<path>{"my structures.ini", "other.ini", "my;structures.ini", "third.ini"}));
    }

    TEST(IniValueConversionTest, FromListString_UnterminatedQuoteInPath_ThrowsInvalidArgument)
    {
        EXPECT_THROW(FromListString<path>("\"unfinished path.ini", " ;"), std::invalid_argument);
    }

    // -------------------------------------------------------------------------
    // FromListString - string
    // -------------------------------------------------------------------------

    TEST(IniValueConversionTest, FromListString_EmptyString_ReturnsEmptyVector)
    {
        EXPECT_EQ(FromListString<std::string>(""), std::vector<std::string>{});
    }

    class IniValueConversionFromListStringStringTest
        : public ::testing::TestWithParam<std::pair<std::string, std::vector<std::string>>>
    {
    };

    TEST_P(IniValueConversionFromListStringStringTest, FromListString_StringValue_ReturnsStringValues)
    {
        auto [value, expected] = GetParam();
        EXPECT_EQ(FromListString<std::string>(value), expected);
    }

    INSTANTIATE_TEST_SUITE_P(
        IniValueConversionTest, IniValueConversionFromListStringStringTest,
        ::testing::Values(std::make_pair("Hello, World!", std::vector<std::string>{"Hello,", "World!"}),
                          std::make_pair(" XYZ ", std::vector<std::string>{"XYZ"}),
                          std::make_pair(" \tXYZ\t  \t  ABC\t ", std::vector<std::string>{"XYZ", "ABC"}),
                          std::make_pair(" \t\r\n ", std::vector<std::string>{}),
                          std::make_pair("Sample\r\nString", std::vector<std::string>{"Sample", "String"}),
                          std::make_pair("A \n B \n C \n D \n E", std::vector<std::string>{"A", "B", "C", "D", "E"})));

    TEST(IniValueConversionTest, FromListString_QuotedStrings_KeepsQuotes)
    {
        EXPECT_EQ(FromListString<std::string>("'a;b' \"c\"", " ;"), (std::vector<std::string>{"'a", "b'", "\"c\""}));
    }

    // -------------------------------------------------------------------------
    // FromListString - custom separator
    // -------------------------------------------------------------------------

    TEST(IniValueConversionTest, FromListString_CustomSeparator_ReturnsValues)
    {
        const std::vector<int> result = FromListString<int>("1;2;3", ";");
        EXPECT_EQ(result, (std::vector<int>{1, 2, 3}));
    }

    TEST(IniValueConversionTest, FromListString_CustomSeparatorAndLineBreaks_SplitsOnBoth)
    {
        const std::vector<int> result = FromListString<int>("1;2\n3\r\n4", ";");
        EXPECT_EQ(result, (std::vector<int>{1, 2, 3, 4}));
    }

    // -------------------------------------------------------------------------
    // Round trips
    // -------------------------------------------------------------------------

    TEST(IniValueConversionTest, RoundTrip_IntegerValueAndList_PreservesValues)
    {
        const int value = 42;
        EXPECT_EQ(FromString<int>(ToString(value)), value);
        const std::vector<int> values{1, value};
        EXPECT_EQ(FromListString<int>(ToListString(values, ';'), ";"), values);
    }

    TEST(IniValueConversionTest, RoundTrip_DoubleValueAndList_PreservesValues)
    {
        const double value = 1.5;
        const auto format = FloatFormat::Scientific;
        EXPECT_EQ(FromString<double>(ToString(value)), value);
        EXPECT_EQ(FromString<double>(ToString(value, format)), value);
        const std::vector<double> values{value, 2.5};
        EXPECT_EQ(FromListString<double>(ToListString(values, ';', format), ";"), values);
    }

    TEST(IniValueConversionTest, RoundTrip_TimePointValueAndList_PreservesValues)
    {
        const auto format = TimePointFormat::IsoDateTime;
        const auto value = MakeTimePoint(2023, 8, 14, 12, 10, 1);
        EXPECT_EQ(FromString<time_point>(ToString(value, format), format), value);
        const std::vector<time_point> values{value, MakeTimePoint(2020, 1, 1, 0, 0, 0)};
        EXPECT_EQ(FromListString<time_point>(ToListString(values, ';', format), ";", format), values);
    }

    TEST(IniValueConversionTest, RoundTrip_PathValueAndList_PreservesValues)
    {
        const path value = "my structures.ini";
        EXPECT_EQ(FromString<path>(ToString(value)), value);
        const std::vector<path> values{value, "other.ini", "a \"quoted\" path.ini"};
        EXPECT_EQ(FromListString<path>(ToListString(values)), values);
        EXPECT_EQ(FromListString<path>(ToListString(values, ';'), ";"), values);
    }

    TEST(IniValueConversionTest, RoundTrip_StringValueAndList_PreservesValues)
    {
        const std::string value = "\"two words\"";
        EXPECT_EQ(FromString<std::string>(ToString(value)), value);
        const std::vector<std::string> values{value, "'other value'"};
        EXPECT_EQ(FromListString<std::string>(ToListString(values, ';'), ";"), values);
    }

} // namespace ini::test
