#pragma once

#include <chrono>
#include <concepts>
#include <filesystem>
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
        General,   // 3.14
        Fixed,     // 3.140000
        Scientific // 3.140000e+00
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

    /// @brief Converts values to and from their INI string representations.
    /// @details Converting from a string trims surrounding whitespace and throws std::invalid_argument for invalid
    ///          values. List strings use separator characters or line breaks between values and ignore empty items.
    ///          Quoted items are supported only for paths.
    namespace conversion
    {
        /// @brief Contains implementation details for the conversion API.
        namespace detail
        {
            template <typename T, typename... Ts>
            concept OneOf = (std::same_as<T, Ts> || ...);
        } // namespace detail

        /// @brief A value type that can be converted to and from its INI string representation.
        template <typename T>
        concept IniValue = detail::OneOf<T, bool, int, double, std::string, std::filesystem::path,
                                         std::chrono::system_clock::time_point>;

        /// @brief A format type that controls the string representation of an @ref IniValue.
        template <typename T>
        concept IniFormat = detail::OneOf<T, BoolFormat, FloatFormat, TimePointFormat>;

        // --------------------------------------------------------------------------------------------------------

        /// @brief Converts a value to a string.
        template <IniValue T>
        std::string toString(const T& value) = delete;

        /// @brief Converts a value to a string using the specified format.
        template <IniValue T, IniFormat Format>
        std::string toString(const T& value, Format format) = delete;

        /// @brief Converts a boolean to a string using the True/False format.
        template <>
        std::string toString<bool>(const bool& value);

        /// @brief Converts a boolean to a string using the specified format.
        template <>
        std::string toString<bool>(const bool& value, BoolFormat format);

        /// @brief Converts an int to a string.
        template <>
        std::string toString<int>(const int& value);

        /// @brief Converts a double to a string using the general format.
        template <>
        std::string toString<double>(const double& value);

        /// @brief Converts a double to a string using the specified format.
        template <>
        std::string toString<double>(const double& value, FloatFormat format);

        /// @brief Converts a time point to a string using the compact date/time format.
        template <>
        std::string toString<std::chrono::system_clock::time_point>(const std::chrono::system_clock::time_point& value);

        /// @brief Converts a time point to a string using the specified format.
        template <>
        std::string toString<std::chrono::system_clock::time_point>(const std::chrono::system_clock::time_point& value,
                                                                    TimePointFormat format);

        /// @brief Converts a path to its native string representation.
        template <>
        std::string toString<std::filesystem::path>(const std::filesystem::path& value);

        /// @brief Returns the string unchanged.
        template <>
        std::string toString<std::string>(const std::string& value);

        // --------------------------------------------------------------------------------------------------------

        /// @brief Converts a string to a value.
        template <IniValue T>
        T fromString(std::string_view value) = delete;

        /// @brief Converts a string to a value using the specified format.
        template <IniValue T, IniFormat Format>
        T fromString(std::string_view value, Format format) = delete;

        /// @brief Converts a string to a boolean.
        template <>
        bool fromString<bool>(std::string_view value);

        /// @brief Converts a string to an int.
        template <>
        int fromString<int>(std::string_view value);

        /// @brief Converts a string to a double.
        template <>
        double fromString<double>(std::string_view value);

        /// @brief Converts a string to a time point using the compact date/time format.
        template <>
        std::chrono::system_clock::time_point fromString<std::chrono::system_clock::time_point>(std::string_view value);

        /// @brief Converts a string to a time point using the specified format.
        template <>
        std::chrono::system_clock::time_point fromString<std::chrono::system_clock::time_point>(std::string_view value,
                                                                                                TimePointFormat format);

        /// @brief Converts a string to a path.
        template <>
        std::filesystem::path fromString<std::filesystem::path>(std::string_view value);

        /// @brief Converts a string to a trimmed string.
        template <>
        std::string fromString<std::string>(std::string_view value);

        // --------------------------------------------------------------------------------------------------------

        /// @brief Converts values to a list string.
        template <IniValue T>
        std::string toListString(const std::vector<T>& values, char separator = ' ') = delete;

        /// @brief Converts values to a list string using the specified format.
        template <IniValue T, IniFormat Format>
        std::string toListString(const std::vector<T>& values, char separator, Format format) = delete;

        /// @brief Converts booleans to a list string using the True/False format.
        template <>
        std::string toListString<bool>(const std::vector<bool>& values, char separator);

        /// @brief Converts booleans to a list string using the specified format.
        template <>
        std::string toListString<bool>(const std::vector<bool>& values, char separator, BoolFormat format);

        /// @brief Converts ints to a list string.
        template <>
        std::string toListString<int>(const std::vector<int>& values, char separator);

        /// @brief Converts doubles to a list string using the general format.
        template <>
        std::string toListString<double>(const std::vector<double>& values, char separator);

        /// @brief Converts doubles to a list string using the specified format.
        template <>
        std::string toListString<double>(const std::vector<double>& values, char separator, FloatFormat format);

        /// @brief Converts time points to a list string using the compact date/time format.
        template <>
        std::string toListString<std::chrono::system_clock::time_point>(
            const std::vector<std::chrono::system_clock::time_point>& values, char separator);

        /// @brief Converts time points to a list string using the specified format.
        template <>
        std::string toListString<std::chrono::system_clock::time_point>(
            const std::vector<std::chrono::system_clock::time_point>& values, char separator, TimePointFormat format);

        /// @brief Converts paths to a list string, quoting paths that contain the separator.
        template <>
        std::string toListString<std::filesystem::path>(const std::vector<std::filesystem::path>& values,
                                                        char separator);

        /// @brief Converts strings to a list string without changing their contents.
        template <>
        std::string toListString<std::string>(const std::vector<std::string>& values, char separator);

        // --------------------------------------------------------------------------------------------------------

        /// @brief Converts a list string to values.
        template <IniValue T>
        std::vector<T> fromListString(std::string_view value, std::string_view separators = " ") = delete;

        /// @brief Converts a list string to values using the specified format.
        template <IniValue T, IniFormat Format>
        std::vector<T> fromListString(std::string_view value, std::string_view separators, Format format) = delete;

        /// @brief Converts a list string to booleans.
        template <>
        std::vector<bool> fromListString<bool>(std::string_view value, std::string_view separators);

        /// @brief Converts a list string to ints.
        template <>
        std::vector<int> fromListString<int>(std::string_view value, std::string_view separators);

        /// @brief Converts a list string to doubles.
        template <>
        std::vector<double> fromListString<double>(std::string_view value, std::string_view separators);

        /// @brief Converts a list string to time points using the compact date/time format.
        template <>
        std::vector<std::chrono::system_clock::time_point> fromListString<std::chrono::system_clock::time_point>(
            std::string_view value, std::string_view separators);

        /// @brief Converts a list string to time points using the specified format.
        template <>
        std::vector<std::chrono::system_clock::time_point> fromListString<std::chrono::system_clock::time_point>(
            std::string_view value, std::string_view separators, TimePointFormat format);

        /// @brief Converts a list string to paths.
        template <>
        std::vector<std::filesystem::path> fromListString<std::filesystem::path>(std::string_view value,
                                                                                 std::string_view separators);

        /// @brief Converts a list string to trimmed strings.
        template <>
        std::vector<std::string> fromListString<std::string>(std::string_view value, std::string_view separators);
    } // namespace conversion

} // namespace ini
