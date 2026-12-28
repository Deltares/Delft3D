#include "MduValidation.h"

#include "MduConversion.h"
#include "MduSchema.h"
#include <dflowfm_io/IssueReport.h>

#include <ini/IniData.h>
#include <ini/IniSection.h>
#include <ini/IniProperty.h>

namespace dflowfm_io::validation
{
    namespace
    {
        std::string formatDefaultValue(const PropertySchema& property_schema)
        {
            return conversion::valueToString(property_schema, property_schema.default_value);
        }

        void validateRequired(const ini::IniData& ini_data, const MduSchema& schema, IssueReport& report)
        {
            for (const auto& section_schema : schema.sections())
            {
                if (section_schema.status.type == StatusType::Obsolete) continue;

                if (!ini_data.hasSection(section_schema.name))
                {
                    if (section_schema.required)
                        report.add<Severity::Error>("Required section [{}] is missing.", section_schema.name);

                    for (const auto& property_schema : section_schema.properties)
                        if (property_schema.required)
                            report.add<Severity::Error>("Required property [{}].{} is missing.", section_schema.name,
                                                        property_schema.key);

                    continue;
                }

                const ini::IniSection& section = ini_data.getSection(section_schema.name);
                for (const auto& property_schema : section_schema.properties)
                {
                    if (!section.hasProperty(property_schema.key))
                    {
                        if (property_schema.required)
                            report.add<Severity::Error>("Required property [{}].{} is missing.", section_schema.name,
                                                        property_schema.key);
                        else if (const auto default_value = formatDefaultValue(property_schema); !default_value.empty())
                            report.add<Severity::Debug>("Property [{}].{} is not provided. Default is used: \"{}\".",
                                                        section_schema.name, property_schema.key, default_value);
                        continue;
                    }

                    const ini::IniProperty& property = section.getProperty(property_schema.key);
                    if (!property.hasValue())
                    {
                        if (property_schema.required)
                            report.add<Severity::Error>(property.getLineNumber(),
                                                        "Required property [{}].{} is specified without a value.",
                                                        section_schema.name, property_schema.key);
                        else if (const auto default_value = formatDefaultValue(property_schema); !default_value.empty())
                            report.add<Severity::Info>(
                                property.getLineNumber(),
                                "Property [{}].{} is specified without a value. Default is used: \"{}\".",
                                section_schema.name, property_schema.key, default_value);
                    }
                }
            }
        }

        void validateUnsupported(const ini::IniData& ini_data, const MduSchema& schema, IssueReport& report)
        {
            for (const auto& section : ini_data.getSections())
            {
                const auto* section_schema = schema.findSection(section.getName());
                if (!section_schema)
                {
                    report.add<Severity::Warning>(section.getLineNumber(), "Section [{}] is not a supported section.",
                                                  section.getName());
                    continue;
                }

                if (section_schema->status.type == StatusType::Obsolete) continue;

                for (const auto& property : section.getProperties())
                {
                    const auto* property_schema = schema.findProperty(section.getName(), property.getKey());
                    if (!property_schema)
                        report.add<Severity::Warning>(property.getLineNumber(),
                                                      "Property [{}].{} is not a supported property.",
                                                      section.getName(), property.getKey());
                }
            }
        }

        void validateStatus(const ini::IniData& ini_data, const MduSchema& schema, IssueReport& report)
        {
            for (const auto& section : ini_data.getSections())
            {
                const auto* section_schema = schema.findSection(section.getName());
                if (!section_schema) continue;

                if (section_schema->status.type == StatusType::Obsolete)
                {
                    report.add<Severity::Error>(section.getLineNumber(), "Section [{}] is obsolete since {}. {}",
                                                section.getName(), section_schema->status.since,
                                                section_schema->status.comment);
                }

                if (section_schema->status.type == StatusType::Deprecated)
                {
                    report.add<Severity::Warning>(section.getLineNumber(), "Section [{}] is deprecated. {}",
                                                  section.getName(), section_schema->status.comment);
                }

                for (const auto& property : section.getProperties())
                {
                    const auto* property_schema = schema.findProperty(section.getName(), property.getKey());
                    if (!property_schema) continue;

                    if (property_schema->status.type == StatusType::Obsolete)
                    {
                        report.add<Severity::Error>(
                            property.getLineNumber(), "Property [{}].{} is obsolete since {}. {}", section.getName(),
                            property.getKey(), property_schema->status.since, property_schema->status.comment);
                        continue;
                    }

                    if (property_schema->status.type == StatusType::Deprecated &&
                        section_schema->status.type != StatusType::Obsolete)
                    {
                        report.add<Severity::Warning>(property.getLineNumber(), "Property [{}].{} is deprecated. {}",
                                                      section.getName(), property.getKey(),
                                                      property_schema->status.comment);
                    }

                    if (property_schema->value_type != ValueType::StringEnum &&
                        property_schema->value_type != ValueType::IntEnum)
                        continue;

                    if (!property.hasValue()) continue;

                    const auto* enum_value_schema = schema.findEnumValue(*property_schema, property.getValue());
                    if (!enum_value_schema) continue;

                    if (enum_value_schema->status.type == StatusType::Obsolete)
                    {
                        report.add<Severity::Error>(property.getLineNumber(),
                                                    "Property [{}].{}={} is obsolete since {}. {}", section.getName(),
                                                    property.getKey(), property.getValue(),
                                                    enum_value_schema->status.since, enum_value_schema->status.comment);
                    }
                    else if (enum_value_schema->status.type == StatusType::Deprecated &&
                             property_schema->status.type != StatusType::Deprecated &&
                             section_schema->status.type != StatusType::Obsolete)
                    {
                        report.add<Severity::Warning>(property.getLineNumber(), "Property [{}].{}={} is deprecated. {}",
                                                      section.getName(), property.getKey(), property.getValue(),
                                                      enum_value_schema->status.comment);
                    }
                }
            }
        }
    } // namespace

    IssueReport validate(const ini::IniData& ini_data, const MduSchema& schema)
    {
        IssueReport report;
        validateRequired(ini_data, schema, report);
        validateUnsupported(ini_data, schema, report);
        validateStatus(ini_data, schema, report);
        return report;
    }

} // namespace dflowfm_io::validation
