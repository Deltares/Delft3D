#pragma once

#include <chrono>
#include <filesystem>
#include <optional>
#include <string>
#include <variant>
#include <vector>

namespace dflowfm_io
{
    /// @brief Represents a single value within an integer enumeration property.
    struct IntEnumValue
    {
        int value;
    };

    /// @brief Represents a single value within a string enumeration property.
    struct StringEnumValue
    {
        std::string value;
    };

    /// @brief A discriminated union of all supported MDU property value types.
    using Value = std::variant<
        std::string,
        int,
        double,
        bool,
        std::filesystem::path,
        StringEnumValue,
        IntEnumValue,
        std::optional<std::chrono::system_clock::time_point>,
        std::vector<std::string>,
        std::vector<std::filesystem::path>,
        std::vector<double>
    >;

} // namespace dflowfm_io
