#include "MduSchema.h"
#include <dflowfm_io/MduSchemaGenerated.h>
#include "StringUtils.h"

#include "MduConversion.h"

#include <format>
#include <stdexcept>

namespace dflowfm_io
{
    namespace
    {
        std::unordered_map<std::string, const SectionSchema*> createSectionMap(const MduSchema& schema)
        {
            std::unordered_map<std::string, const SectionSchema*> section_map;
            for (const auto& section_schema : schema.sections())
                if (!section_map.emplace(tolower(section_schema.name), &section_schema).second)
                    throw std::logic_error(std::format("Duplicate section in MDU schema: [{}].", section_schema.name));

            return section_map;
        }

        std::unordered_map<std::string, const PropertySchema*> createPropertyMap(const MduSchema& schema)
        {
            std::unordered_map<std::string, const PropertySchema*> property_map;
            for (const auto& section_schema : schema.sections())
                for (const auto& property_schema : section_schema.properties)
                    if (!property_map.emplace(formatKey(section_schema.name, property_schema.key), &property_schema)
                             .second)
                        throw std::logic_error(std::format("Duplicate property in MDU schema: [{}].{}.",
                                                           section_schema.name, property_schema.key));

            return property_map;
        }

        std::unordered_map<std::string, Value> createDefaultValues(const MduSchema& schema)
        {
            std::unordered_map<std::string, Value> default_values;
            for (const auto& section_schema : schema.sections())
            {
                if (section_schema.status.type == StatusType::Obsolete) continue;

                for (const auto& property_schema : section_schema.properties)
                {
                    if (schema.isObsolete(property_schema, property_schema.default_value)) continue;

                    Value value = conversion::valueFromString(property_schema, property_schema.default_value);
                    std::string key = formatKey(section_schema.name, property_schema.key);
                    default_values[std::move(key)] = std::move(value);
                }
            }

            return default_values;
        }
    } // namespace

    MduSchema::MduSchema(std::string description, std::vector<SectionSchema> sections)
        : description_(std::move(description)),
          sections_(std::move(sections)),
          section_map_(createSectionMap(*this)),
          property_map_(createPropertyMap(*this)),
          default_values_(createDefaultValues(*this))
    {
    }

    const SectionSchema* MduSchema::findSection(std::string_view name) const
    {
        auto it = section_map_.find(tolower(name));
        return it != section_map_.end() ? it->second : nullptr;
    }

    const PropertySchema* MduSchema::findProperty(std::string_view key) const
    {
        auto it = property_map_.find(tolower(key));
        return it != property_map_.end() ? it->second : nullptr;
    }

    const PropertySchema* MduSchema::findProperty(std::string_view section, std::string_view property) const
    {
        auto it = property_map_.find(formatKey(section, property));
        return it != property_map_.end() ? it->second : nullptr;
    }

    const EnumValueSchema* MduSchema::findEnumValue(const PropertySchema& property_schema,
                                                    std::string_view raw_value) const
    {
        if (property_schema.value_type != ValueType::StringEnum && property_schema.value_type != ValueType::IntEnum)
            return nullptr;

        for (const auto& enum_value_schema : property_schema.enum_values)
            if (iequals(raw_value, enum_value_schema.value)) return &enum_value_schema;

        return nullptr;
    }

    bool MduSchema::isObsolete(const PropertySchema& property_schema, std::string_view raw_value) const
    {
        if (property_schema.status.type == StatusType::Obsolete) return true;

        const auto* enum_value_schema = findEnumValue(property_schema, raw_value);
        return enum_value_schema && enum_value_schema->status.type == StatusType::Obsolete;
    }

    std::string formatKey(std::string_view section, std::string_view property)
    {
        return tolower(std::format("{}.{}", section, property));
    }

    const MduSchema& getGeneratedMduSchema()
    {
        static const MduSchema instance = buildMduSchema();
        return instance;
    }

} // namespace dflowfm_io
