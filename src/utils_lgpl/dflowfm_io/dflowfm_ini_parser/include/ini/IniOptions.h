#pragma once

#include <optional>

namespace ini
{

    /// @brief Defines the format of an INI file through customization of the delimiters
    ///        that define sections, property value assignment and comments.
    ///
    /// @details By default, the various delimiters for the INI file are set to:
    ///
    /// - `#` for one-line comments and inline comments
    /// - `[` `]` for delimiting a section
    /// - `=` for property key / value pairs
    /// - `\` for multi-line property values
    struct IniScheme
    {
        /// @brief The delimiter used to indicate comments in INI data.
        char comment_delimiter = '#';

        /// @brief The delimiter used to indicate the start of sections in INI data.
        char section_start_delimiter = '[';

        /// @brief The delimiter used to indicate the end of sections in INI data.
        char section_end_delimiter = ']';

        /// @brief The delimiter used to separate property keys and values in INI data.
        char property_assignment_delimiter = '=';

        /// @brief The delimiter marking a value continuing on the next line.
        ///        If empty, every following non-property line continues the value.
        std::optional<char> multi_line_value_delimiter{'\\'};
    };

    /// @brief Represents the options for parsing INI data.
    struct IniParserOptions
    {
        /// @brief Indicates whether property keys with whitespace are allowed during parsing.
        bool allow_property_keys_with_spaces = false;

        /// @brief Indicates whether duplicate sections are allowed during parsing.
        bool allow_duplicate_sections = true;

        /// @brief Indicates whether duplicate properties within a section are allowed during parsing.
        bool allow_duplicate_properties = true;

        /// @brief Indicates whether multi-line property values are allowed during parsing.
        bool allow_multi_line_values = false;

        /// @brief Indicates whether property and section comments are parsed.
        bool parse_comments = true;
    };

    /// @brief Represents the options for formatting INI data.
    struct IniFormatterOptions
    {
        /// @brief Returns options configured for formatting without any whitespace padding.
        static IniFormatterOptions emptySpace()
        {
            IniFormatterOptions options;
            options.property_indentation_level = 0;
            options.property_key_width = 0;
            options.property_value_width = 0;
            options.property_assignment_padding = 0;
            options.property_comment_padding = 0;
            return options;
        }

        /// @brief The indentation level (number of spaces) before each property key.
        int property_indentation_level = 0;

        /// @brief The minimum width reserved for the property key column.
        int property_key_width = 21;

        /// @brief The minimum width reserved for the property value column.
        int property_value_width = 20;

        /// @brief The number of spaces padding around the property assignment delimiter.
        int property_assignment_padding = 1;

        /// @brief The number of spaces between the property value and the comment.
        int property_comment_padding = 1;

        /// @brief Indicates whether comments are written during formatting.
        bool write_comments = true;

        /// @brief Indicates whether sections without properties are written.
        bool write_empty_sections = true;

        /// @brief Indicates whether properties without a value are written.
        bool write_property_without_value = false;
    };

    /// @brief Represents the options for reading and writing INI files.
    ///
    /// @details This struct combines the scheme, parser options and formatter options
    ///          into a single configuration object that can be passed to INI file functions.
    struct IniFileOptions
    {
        /// @brief The scheme defining the format of the INI file.
        IniScheme scheme;

        /// @brief The options controlling parsing behavior.
        IniParserOptions parser_options;

        /// @brief The options controlling formatting behavior.
        IniFormatterOptions formatter_options;
    };

} // namespace ini
