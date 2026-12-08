#pragma once

#include <chrono>
#include <filesystem>
#include <sstream>
#include <string>
#include <string_view>
#include <vector>

namespace ini
{
    /// @brief Describes the string format for boolean values.
    enum class BoolFormat
    {
        ZeroOne,
        YesNo,
        TrueFalse
    };

    /// @brief Describes the string format for floating point values.
    enum class FloatFormat
    {
        General,
        Fixed,
        Scientific
    };

    /// @brief Describes the string format for date/time values.
    enum class TimePointFormat
    {
        CompactDateOnly, // 20200130
        CompactDateTime, // 20200130120000
        IsoDate,         // 2020-01-30
        IsoDateTime,     // 2020-01-30 12:00:00
        SlashDate,       // 2020/01/30
        SlashDateTime,   // 2020/01/30 12:00:00
    };

    /// @brief Converts values to and from their string representations in INI files.
    /// @details Parsing trims surrounding whitespace and throws std::invalid_argument for invalid values.
    ///          Multi-value strings ignore empty items and use line breaks as separators. Quoted items are supported
    ///          only when parsing paths.
    namespace conversion
    {
        using path = std::filesystem::path;
        using time_point = std::chrono::system_clock::time_point;

        /// @brief Formats a boolean using the specified representation.
        std::string ToString(bool value, BoolFormat format = BoolFormat::TrueFalse);

        /// @brief Formats an int without changing its stream representation.
        std::string ToString(int value);

        /// @brief Formats a float using the specified representation.
        std::string ToString(float value, FloatFormat format = FloatFormat::General);

        /// @brief Formats a double using the specified representation.
        std::string ToString(double value, FloatFormat format = FloatFormat::General);

        /// @brief Formats a time point using the required date/time format, truncated to seconds.
        std::string ToString(time_point value, TimePointFormat format);

        /// @brief Converts a path to its native string representation.
        std::string ToString(const path& value);

        /// @brief Returns a string unchanged for writing to an INI file.
        std::string ToString(const std::string& value);

        /// @brief Creates a string from a null-terminated character sequence.
        std::string ToString(const char* value);

        // --------------------------------------------------------------------------------------------------------

        /// @brief Formats values as a multi-value string using their default string representations.
        template <typename T>
            requires requires(const T& value) { ToString(value); }
        std::string ToMultiValueString(const std::vector<T>& values, char separator = ' ')
        {
            std::ostringstream oss;
            for (std::size_t i = 0; i < values.size(); ++i)
            {
                if (i > 0)
                {
                    oss << separator;
                }
                oss << ToString(values[i]);
            }

            return oss.str();
        }

        /// @brief Formats booleans as a multi-value string.
        std::string ToMultiValueString(const std::vector<bool>& values, BoolFormat format = BoolFormat::TrueFalse,
                                       char separator = ' ');

        /// @brief Formats int values as a multi-value string.
        std::string ToMultiValueString(const std::vector<int>& values, char separator = ' ');

        /// @brief Formats double values as a multi-value string.
        std::string ToMultiValueString(const std::vector<double>& values, FloatFormat format = FloatFormat::General,
                                       char separator = ' ');

        /// @brief Formats float values as a multi-value string.
        std::string ToMultiValueString(const std::vector<float>& values, FloatFormat format = FloatFormat::General,
                                       char separator = ' ');

        /// @brief Formats time points as a multi-value string using the required date/time format.
        std::string ToMultiValueString(const std::vector<time_point>& values, TimePointFormat format,
                                       char separator = ' ');

        /// @brief Formats paths as a multi-value string, quoting paths containing the separator.
        std::string ToMultiValueString(const std::vector<path>& values, char separator = ' ');

        /// @brief Joins strings without changing their contents.
        std::string ToMultiValueString(const std::vector<std::string>& values, char separator = ' ');

        // --------------------------------------------------------------------------------------------------------

        /// @brief Parses a string as the requested supported type.
        template <typename T>
        T FromString(std::string_view value);

        /// @brief Parses true/false, yes/no or 1/0, case-insensitively.
        template <>
        bool FromString<bool>(std::string_view value);

        /// @brief Parses an int, requiring the entire trimmed string to be consumed.
        template <>
        int FromString<int>(std::string_view value);

        /// @brief Parses a double, including Fortran D/d exponents.
        template <>
        double FromString<double>(std::string_view value);

        /// @brief Parses a float, including Fortran D/d exponents.
        template <>
        float FromString<float>(std::string_view value);

        /// @brief Parses a time point using the required date/time format.
        time_point FromString(std::string_view value, TimePointFormat format);

        /// @brief Creates a path from the trimmed string.
        template <>
        path FromString<path>(std::string_view value);

        /// @brief Returns the trimmed string.
        template <>
        std::string FromString<std::string>(std::string_view value);

        // --------------------------------------------------------------------------------------------------------

        /// @brief Parses a multi-value string into a list of values of the requested type.
        template <typename T>
        std::vector<T> FromMultiValueString(std::string_view value, std::string_view separators = " ");

        /// @brief Parses a multi-value string into a list of booleans.
        template <>
        std::vector<bool> FromMultiValueString<bool>(std::string_view value, std::string_view separators);

        /// @brief Parses a multi-value string into a list of int values.
        template <>
        std::vector<int> FromMultiValueString<int>(std::string_view value, std::string_view separators);

        /// @brief Parses a multi-value string into a list of double values.
        template <>
        std::vector<double> FromMultiValueString<double>(std::string_view value, std::string_view separators);

        /// @brief Parses a multi-value string into a list of float values.
        template <>
        std::vector<float> FromMultiValueString<float>(std::string_view value, std::string_view separators);

        /// @brief Parses a multi-value string into a list of time points using the required date/time format.
        std::vector<time_point> FromMultiValueString(std::string_view value, TimePointFormat format,
                                                    std::string_view separators = " ");

        /// @brief Parses a multi-value string into a list of paths.
        template <>
        std::vector<path> FromMultiValueString<path>(std::string_view value, std::string_view separators);

        /// @brief Splits a multi-value string into trimmed, non-empty strings.
        template <>
        std::vector<std::string> FromMultiValueString<std::string>(std::string_view value, std::string_view separators);
    } // namespace conversion

} // namespace ini
