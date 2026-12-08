#include "MduConversion.h"
#include "MduValidation.h"

#include "MduSchema.h"
#include "StringUtils.h"

#include <ini/IniData.h>
#include <ini/IniValueConversion.h>

#include <chrono>
#include <filesystem>
#include <format>
#include <variant>

namespace dflowfm_io::conversion
{

    namespace
    {
        std::string getExpectedValueDescription(const PropertySchema& property_schema)
        {
            static constexpr std::string_view prefix = "Expected value type: ";
            switch (property_schema.value_type)
            {
                case ValueType::String:
                    return std::format("{}\"string\"", prefix);
                case ValueType::Int:
                    return std::format("{}\"integer\"", prefix);
                case ValueType::IntBool:
                    return std::format("{}\"integer (0 or 1)\"", prefix);
                case ValueType::Float:
                    return std::format("{}\"float\"", prefix);
                case ValueType::Path:
                    return std::format("{}\"path\"", prefix);
                case ValueType::PathList:
                    return std::format("{}\"list of paths (separated by whitespace or semicolon)\"", prefix);
                case ValueType::FloatList:
                    return std::format("{}\"list of floats (separated by whitespace)\"", prefix);
                case ValueType::StringList:
                    return std::format("{}\"list of strings (separated by whitespace)\"", prefix);
                case ValueType::StringEnum:
                case ValueType::IntEnum: {
                    std::string values;
                    for (const auto& ev : property_schema.enum_values)
                    {
                        if (!values.empty()) values += ", ";
                        values += std::format("\"{}\"", ev.value);
                    }
                    return std::format("Supported values: {}", values);
                }
                case ValueType::DateTime: {
                    const std::string date_time_format =
                        property_schema.format.has_value() && *property_schema.format == FormatType::Date
                            ? "yyyymmdd"
                            : "yyyymmddhhmmss";
                    return std::format("{}\"datetime with format {}\"", prefix, date_time_format);
                }
                default:
                    throw std::invalid_argument(
                        std::format("Unhandled ValueType: {}", static_cast<int>(property_schema.value_type)));
            }
        }

        ini::FloatFormat getFloatFormat(const PropertySchema& schema)
        {
            if (schema.format == FormatType::Fixed) return ini::FloatFormat::Fixed;
            if (schema.format == FormatType::Scientific) return ini::FloatFormat::Scientific;
            return ini::FloatFormat::General;
        }

        ini::TimePointFormat getTimePointFormat(const PropertySchema& schema)
        {
            return (schema.format.has_value() && schema.format.value() == FormatType::Date)
                       ? ini::TimePointFormat::CompactDateOnly
                       : ini::TimePointFormat::CompactDateTime;
        }

        Value dateTimeFromString(const PropertySchema& schema, std::string_view raw)
        {
            if (raw.empty()) return std::optional<std::chrono::system_clock::time_point>{};

            return std::optional<std::chrono::system_clock::time_point>{
                ini::conversion::fromString(raw, getTimePointFormat(schema))};
        }

        [[noreturn]] void throwInvalidEnumValue(const PropertySchema& schema, std::string_view raw)
        {
            throw std::invalid_argument(
                std::format("Enum value '{}' is not a valid value for property '{}'.", raw, schema.key));
        }

        Value stringEnumFromString(const PropertySchema& schema, std::string_view raw)
        {
            for (const auto& ev : schema.enum_values)
                if (iequals(ev.value, raw)) return StringEnumValue{ev.value};
            throwInvalidEnumValue(schema, raw);
        }

        Value intEnumFromString(const PropertySchema& schema, std::string_view raw)
        {
            for (const auto& ev : schema.enum_values)
                if (iequals(ev.value, raw)) return IntEnumValue{ini::conversion::fromString<int>(ev.value)};
            throwInvalidEnumValue(schema, raw);
        }

        std::string dateTimeToString(const PropertySchema& schema, const Value& value)
        {
            const auto& date_time_value = std::get<std::optional<std::chrono::system_clock::time_point>>(value);
            if (!date_time_value.has_value()) return std::string{};

            return ini::conversion::toString(*date_time_value, getTimePointFormat(schema));
        }

        std::string stringEnumToString(const PropertySchema& schema, const Value& value)
        {
            const auto& enum_value = std::get<StringEnumValue>(value);
            for (const auto& ev : schema.enum_values)
                if (iequals(ev.value, enum_value.value)) return ev.value;
            throwInvalidEnumValue(schema, enum_value.value);
        }

        std::string intEnumToString(const PropertySchema& schema, const Value& value)
        {
            const auto& enum_value = std::get<IntEnumValue>(value);
            auto value_str = ini::conversion::toString(enum_value.value);
            for (const auto& ev : schema.enum_values)
                if (ev.value == value_str) return value_str;
            throwInvalidEnumValue(schema, value_str);
        }

    } // namespace

    std::pair<MduData, IssueReport> toMduData(const ini::IniData& ini_data, const MduSchema& schema)
    {
        IssueReport report = validation::validate(ini_data, schema);
        MduData mdu_data(schema.defaultValues());

        for (const auto& section_schema : schema.sections())
        {
            if (section_schema.status.type == StatusType::Obsolete) continue;

            for (const auto& property_schema : section_schema.properties)
            {
                if (property_schema.status.type == StatusType::Obsolete) continue;

                const auto* ini_property = ini_data.findProperty(section_schema.name, property_schema.key);

                if (!ini_property || !ini_property->hasValue()) continue;

                if (schema.isObsoleteValue(property_schema, ini_property->getValue())) continue;

                const std::string key = formatKey(section_schema.name, property_schema.key);

                try
                {
                    auto converted_value = valueFromString(property_schema, ini_property->getValue());
                    mdu_data.setValue(key, std::move(converted_value));
                }
                catch (const std::exception&)
                {
                    const std::string expected = getExpectedValueDescription(property_schema);
                    report.add<Severity::Error>(
                        ini_property->getLineNumber(), "Property [{}].{} contains invalid value: \"{}\". {}.",
                        section_schema.name, property_schema.key, ini_property->getValue(), expected);
                }
            }
        }

        return {std::move(mdu_data), std::move(report)};
    }

    ini::IniData toIniData(const MduData& mdu_data, const MduSchema& schema)
    {
        ini::IniData ini_data;

        for (const auto& section_schema : schema.sections())
        {
            if (section_schema.status.type == StatusType::Obsolete) continue;

            auto& ini_section = ini_data.addSection(section_schema.name);

            for (const auto& property_schema : section_schema.properties)
            {
                if (property_schema.status.type == StatusType::Obsolete) continue;

                const std::string key = formatKey(section_schema.name, property_schema.key);
                auto value = valueToString(property_schema, mdu_data.getValue(key));
                if (schema.isObsoleteValue(property_schema, value)) continue;

                ini::IniProperty property(property_schema.key, std::move(value), property_schema.description);
                ini_section.addProperty(std::move(property));
            }
        }

        return ini_data;
    }

    Value valueFromString(const PropertySchema& schema, std::string_view raw)
    {
        switch (schema.value_type)
        {
            case ValueType::String:
                return ini::conversion::fromString<std::string>(raw);
            case ValueType::Int:
                return ini::conversion::fromString<int>(raw);
            case ValueType::Float:
                return ini::conversion::fromString<double>(raw);
            case ValueType::IntBool:
                return ini::conversion::fromString<bool>(raw);
            case ValueType::Path:
                return ini::conversion::fromString<std::filesystem::path>(raw);
            case ValueType::DateTime:
                return dateTimeFromString(schema, raw);
            case ValueType::StringList:
                return ini::conversion::fromMultiValueString<std::string>(raw);
            case ValueType::PathList:
                return ini::conversion::fromMultiValueString<std::filesystem::path>(raw, " ;");
            case ValueType::FloatList:
                return ini::conversion::fromMultiValueString<double>(raw);
            case ValueType::StringEnum:
                return stringEnumFromString(schema, raw);
            case ValueType::IntEnum:
                return intEnumFromString(schema, raw);
            default:
                throw std::logic_error(std::format("Unhandled ValueType for property '{}'.", schema.key));
        }
    }

    std::string valueToString(const PropertySchema& schema, const Value& value)
    {
        switch (schema.value_type)
        {
            case ValueType::String:
                return ini::conversion::toString(std::get<std::string>(value));
            case ValueType::Int:
                return ini::conversion::toString(std::get<int>(value));
            case ValueType::Float:
                return ini::conversion::toString(std::get<double>(value), getFloatFormat(schema));
            case ValueType::IntBool:
                return ini::conversion::toString(std::get<bool>(value), ini::BoolFormat::ZeroOne);
            case ValueType::Path:
                return ini::conversion::toString(std::get<std::filesystem::path>(value));
            case ValueType::DateTime:
                return dateTimeToString(schema, value);
            case ValueType::StringList:
                return ini::conversion::toMultiValueString(std::get<std::vector<std::string>>(value));
            case ValueType::PathList:
                return ini::conversion::toMultiValueString(std::get<std::vector<std::filesystem::path>>(value));
            case ValueType::FloatList:
                return ini::conversion::toMultiValueString(std::get<std::vector<double>>(value),
                                                           getFloatFormat(schema));
            case ValueType::StringEnum:
                return stringEnumToString(schema, value);
            case ValueType::IntEnum:
                return intEnumToString(schema, value);
            default:
                throw std::logic_error(std::format("Unhandled ValueType for property '{}'.", schema.key));
        }
    }

} // namespace dflowfm_io::conversion
