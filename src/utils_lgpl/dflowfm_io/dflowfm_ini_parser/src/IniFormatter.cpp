#include "ini/IniFormatter.h"
#include "ini/IniProperty.h"
#include "ini/IniSection.h"

#include <algorithm>
#include <iomanip>
#include <sstream>
#include <string_view>
#include <utility>
#include <vector>

namespace ini
{

    namespace
    {
        void writeNewLine(std::ostream& stream) { stream << '\n'; }

        void writeComment(std::string_view comment, std::ostream& stream, const IniScheme& scheme,
                          const IniFormatterOptions& options)
        {
            if (comment.empty()) return;

            stream << scheme.comment_delimiter;

            if (options.property_comment_padding > 0)
            {
                stream << std::setw(options.property_comment_padding) << "";
            }

            stream << comment;
        }

        void writeComments(const std::vector<std::string>& comments, std::ostream& stream, const IniScheme& scheme,
                           const IniFormatterOptions& options)
        {
            for (const std::string& comment : comments)
            {
                writeComment(comment, stream, scheme, options);
                writeNewLine(stream);
            }
        }

        bool canWriteProperty(const IniProperty& property, const IniFormatterOptions& options)
        {
            return property.hasValue() || options.write_property_without_value;
        }

        void writeProperty(const IniProperty& property, std::ostream& stream, const IniScheme& scheme,
                           const IniFormatterOptions& options)
        {
            if (options.property_indentation_level > 0) stream << std::setw(options.property_indentation_level) << "";

            const std::string& key = property.getKey();
            if (options.property_key_width > 0)
            {
                stream << std::left << std::setw(options.property_key_width) << key;
            }
            else
            {
                stream << key;
            }

            if (options.property_assignment_padding > 0)
            {
                stream << std::setw(options.property_assignment_padding) << "";
            }

            stream << scheme.property_assignment_delimiter;

            if (options.property_assignment_padding > 0)
            {
                stream << std::setw(options.property_assignment_padding) << "";
            }

            if (options.property_value_width > 0)
            {
                // If the key exceeded the configurable key width, reduce the value width to compensate
                const int key_overflow = static_cast<int>(key.size()) - options.property_key_width;
                const int adjusted_value_width = options.property_value_width - std::max(0, key_overflow);

                if (adjusted_value_width > 0)
                {
                    stream << std::left << std::setw(adjusted_value_width) << property.getValue();
                }
                else
                {
                    stream << property.getValue();
                }
            }
            else
            {
                stream << property.getValue();
            }

            if (options.write_comments && property.hasComment())
            {
                if (options.property_comment_padding > 0)
                {
                    stream << std::setw(options.property_comment_padding) << "";
                }

                writeComment(property.getComment(), stream, scheme, options);
            }
        }

        void writeProperties(const IniSection& section, std::ostream& stream, const IniScheme& scheme,
                             const IniFormatterOptions& options)
        {
            for (const IniProperty& property : section.getProperties())
            {
                if (canWriteProperty(property, options))
                {
                    writeProperty(property, stream, scheme, options);
                    writeNewLine(stream);
                }
            }
        }

        bool canWriteSection(const IniSection& section, const IniFormatterOptions& options)
        {
            return !section.getProperties().empty() || options.write_empty_sections;
        }

        void writeSection(const IniSection& section, std::ostream& stream, const IniScheme& scheme,
                          const IniFormatterOptions& options)
        {
            const std::vector<std::string>& comments = section.getComments();

            if (options.write_comments && !comments.empty())
            {
                writeComments(comments, stream, scheme, options);
            }

            stream << scheme.section_start_delimiter << section.getName() << scheme.section_end_delimiter;

            if (!section.getProperties().empty())
            {
                writeNewLine(stream);
                writeProperties(section, stream, scheme, options);
            }
        }

        void writeSections(const IniData& ini_data, std::ostream& stream, const IniScheme& scheme,
                           const IniFormatterOptions& options)
        {
            for (const IniSection& section : ini_data.getSections())
            {
                if (canWriteSection(section, options))
                {
                    writeSection(section, stream, scheme, options);
                    writeNewLine(stream);
                }
            }
        }

    } // namespace

    std::string format(const IniData& ini_data, IniScheme scheme, IniFormatterOptions options)
    {
        std::ostringstream oss;
        format(ini_data, oss, std::move(scheme), std::move(options));
        return std::move(oss).str();
    }

    void format(const IniData& ini_data, std::ostream& stream, IniScheme scheme, IniFormatterOptions options)
    {
        writeSections(ini_data, stream, scheme, options);
    }

} // namespace ini
