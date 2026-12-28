#pragma once

#include "ini/IniData.h"
#include "ini/IniOptions.h"

#include <ostream>
#include <string>

namespace ini
{

    /// @brief Formats the specified INI data to an INI-formatted string.
    /// @param ini_data The @ref IniData to format.
    /// @param scheme The delimiters defining sections, properties and comments.
    /// @param options The options controlling formatting.
    /// @return The formatted INI string.
    std::string format(const IniData& ini_data, IniScheme scheme = {}, IniFormatterOptions options = {});

    /// @brief Formats the specified INI data and writes it to the specified stream.
    /// @param ini_data The @ref IniData to format.
    /// @param stream The stream to write the formatted INI data to.
    /// @param scheme The delimiters defining sections, properties and comments.
    /// @param options The options controlling formatting.
    void format(const IniData& ini_data, std::ostream& stream, IniScheme scheme = {}, IniFormatterOptions options = {});

} // namespace ini
