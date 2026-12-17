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
        std::unordered_map<std::string, const SectionSchema*> CreateSectionMap(const MduSchema& schema)
        {
            std::unordered_map<std::string, const SectionSchema*> sectionMap;
            for (const auto& sectionSchema : schema.Sections())
                if (!sectionMap.emplace(tolower(sectionSchema.name), &sectionSchema).second)
                    throw std::logic_error(std::format("Duplicate section in MDU schema: [{}].", sectionSchema.name));

            return sectionMap;
        }

        std::unordered_map<std::string, const PropertySchema*> CreatePropertyMap(const MduSchema& schema)
        {
            std::unordered_map<std::string, const PropertySchema*> propertyMap;
            for (const auto& sectionSchema : schema.Sections())
                for (const auto& propertySchema : sectionSchema.properties)
                    if (!propertyMap.emplace(FormatKey(sectionSchema.name, propertySchema.key), &propertySchema).second)
                        throw std::logic_error(std::format("Duplicate property in MDU schema: [{}].{}.",
                                                           sectionSchema.name, propertySchema.key));

            return propertyMap;
        }

        std::unordered_map<std::string, Value> CreateDefaultValues(const MduSchema& schema)
        {
            std::unordered_map<std::string, Value> defaultValues;
            for (const auto& sectionSchema : schema.Sections())
            {
                if (sectionSchema.status.type == StatusType::Obsolete) continue;

                for (const auto& propertySchema : sectionSchema.properties)
                {
                    if (schema.IsObsolete(propertySchema, propertySchema.default_value)) continue;

                    Value value = conversion::ValueFromString(propertySchema, propertySchema.default_value);
                    std::string key = FormatKey(sectionSchema.name, propertySchema.key);
                    defaultValues[std::move(key)] = std::move(value);
                }
            }

            return defaultValues;
        }
    } // namespace

    MduSchema::MduSchema(std::string description, std::vector<SectionSchema> sections)
        : description(std::move(description)),
          sections(std::move(sections)),
          section_map(CreateSectionMap(*this)),
          property_map(CreatePropertyMap(*this)),
          default_values(CreateDefaultValues(*this))
    {
    }

    const SectionSchema* MduSchema::FindSection(std::string_view name) const
    {
        auto it = section_map.find(tolower(name));
        return it != section_map.end() ? it->second : nullptr;
    }

    const PropertySchema* MduSchema::FindProperty(std::string_view key) const
    {
        auto it = property_map.find(tolower(key));
        return it != property_map.end() ? it->second : nullptr;
    }

    const PropertySchema* MduSchema::FindProperty(std::string_view section, std::string_view property) const
    {
        auto it = property_map.find(FormatKey(section, property));
        return it != property_map.end() ? it->second : nullptr;
    }

    const EnumValueSchema* MduSchema::FindEnumValue(const PropertySchema& propertySchema, std::string_view rawValue) const
    {
        if (propertySchema.value_type != ValueType::StringEnum && propertySchema.value_type != ValueType::IntEnum)
            return nullptr;

        for (const auto& enumValueSchema : propertySchema.enum_values)
            if (iequals(rawValue, enumValueSchema.value)) return &enumValueSchema;

        return nullptr;
    }

    bool MduSchema::IsObsolete(const PropertySchema& propertySchema, std::string_view rawValue) const
    {
        if (propertySchema.status.type == StatusType::Obsolete) return true;

        const auto* enumValueSchema = FindEnumValue(propertySchema, rawValue);
        return enumValueSchema && enumValueSchema->status.type == StatusType::Obsolete;
    }

    std::string FormatKey(std::string_view section, std::string_view property)
    {
        return tolower(std::format("{}.{}", section, property));
    }

    const MduSchema& GetGeneratedMduSchema()
    {
        static const MduSchema instance = BuildMduSchema();
        return instance;
    }

} // namespace dflowfm_io