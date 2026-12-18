#pragma once

#include <dflowfm_io/Value.h>

#include <optional>
#include <string>
#include <string_view>
#include <unordered_map>
#include <vector>

namespace dflowfm_io
{
    /// @brief Describes the expected data type of a property value in an MDU file.
    enum class ValueType
    {
        String,
        Int,
        Float,
        IntBool,
        Path,
        StringEnum,
        IntEnum,
        PathList,
        StringList,
        FloatList,
        DateTime,
    };

    /// @brief Describes the formatting style.
    enum class FormatType
    {
        General,
        Fixed,
        Scientific,
        Date,
        DateTime,
    };

    /// @brief Describes the lifecycle status of a property in the MDU schema.
    enum class StatusType
    {
        Available,  ///< Generally Available; stable and supported.
        Research,   ///< Experimental feature; may change without notice.
        Deprecated, ///< Discouraged; still functional but scheduled for removal.
        Obsolete    ///< No longer supported; may be ignored or cause errors.
    };

    /// @brief Lifecycle status of a property or enum value.
    struct Status
    {
        StatusType type = StatusType::Available; ///< The lifecycle status of the property or enum value.
        std::string comment;                     ///< Explanation for Deprecated and Obsolete status types.
        std::string since;                       ///< Since which this status applies.
    };

    /// @brief Schema metadata for a single value within an enumeration property.
    struct EnumValueSchema
    {
        std::string value; ///< The enum value as it appears in the MDU schema.
        Status status;     ///< Lifecycle status of this enum value.
    };

    /// @brief Schema definition for a single property within an MDU section.
    struct PropertySchema
    {
        std::string key;                  ///< Case-insensitive property key as it appears in the MDU file.
        ValueType value_type;             ///< Expected type of the property value.
        std::string default_value;        ///< Default value as a raw string, as it appears in the MDU file.
        std::optional<FormatType> format; ///< Optional format for Float, FloatList and DateTime properties.
        std::string description;          ///< Human-readable description of the property.
        bool required = false;            ///< Whether the property must be present in the MDU file.
        Status status;                    ///< Describes the lifecycle status of the property.
        std::vector<EnumValueSchema>
            enum_values; ///< Ordered list of enum value schemas for StringEnum and IntEnum types.
    };

    /// @brief Schema definition for a single section within an MDU file.
    struct SectionSchema
    {
        std::string name;                       ///< Case-insensitive section name as it appears in the MDU file.
        bool required = false;                  ///< Whether this section must be present in the MDU file.
        std::string description;                ///< Human-readable description of the section.
        Status status;                          ///< Describes the lifecycle status of the schema.
        std::vector<PropertySchema> properties; ///< Ordered list of property schemas within this section.
    };

    /// @brief Top-level schema definition for an MDU file.
    class MduSchema
    {
    public:
        /// @brief Constructs an @ref MduSchema.
        /// @param description The overall schema description.
        /// @param sections The sections that make up the schema.
        /// @throws std::logic_error if a section name or a property key within a section is not unique
        ///         (case-insensitive), or if a property's default value cannot be converted to its
        ///         declared @ref ValueType.
        MduSchema(std::string description, std::vector<SectionSchema> sections);

        /// @brief Non-copyable and non-movable.
        MduSchema(const MduSchema&) = delete;
        MduSchema& operator=(const MduSchema&) = delete;
        MduSchema(MduSchema&&) = delete;
        MduSchema& operator=(MduSchema&&) = delete;

        /// @brief Returns the overall description of the schema.
        const std::string& description() const { return description_; }

        /// @brief Returns all sections in the schema.
        const std::vector<SectionSchema>& sections() const { return sections_; }

        /// @brief Finds a section schema by name (case-insensitive).
        /// @param name The section name to look up.
        /// @return The matching @ref SectionSchema, or nullptr if not found.
        const SectionSchema* findSection(std::string_view name) const;

        /// @brief Finds a property schema by its fully qualified key (case-insensitive).
        /// @param key Fully qualified property key in the form "section.property".
        /// @return The matching @ref PropertySchema, or nullptr if not found.
        const PropertySchema* findProperty(std::string_view key) const;

        /// @brief Finds a property schema by section name and property key (case-insensitive).
        /// @param section The section name to look up.
        /// @param property The property key to look up.
        /// @return The matching @ref PropertySchema, or nullptr if not found.
        const PropertySchema* findProperty(std::string_view section, std::string_view property) const;

        /// @brief Finds the enum value schema within @p property_schema whose value/label matches @p raw_value.
        /// @param property_schema The schema of the property (must be of type StringEnum or IntEnum).
        /// @param raw_value The raw string value as it appears in the MDU file.
        /// @return The matching @ref EnumValueSchema, or nullptr if no match is found
        ///         or the property is not an StringEnum/IntEnum.
        const EnumValueSchema* findEnumValue(const PropertySchema& property_schema, std::string_view raw_value) const;

        /// @brief Determines whether @p raw_value is obsolete for @p property_schema, either because the
        /// property itself is obsolete, or because @p raw_value matches an obsolete enum value.
        /// @param property_schema The schema of the property.
        /// @param raw_value The raw string value as it appears in the MDU file.
        /// @return True if the property or the matching enum value is obsolete.
        bool isObsolete(const PropertySchema& property_schema, std::string_view raw_value) const;

        /// @brief Returns the default key-value data for this schema.
        /// @return A mapping of fully qualified property keys to their default @ref Value.
        const std::unordered_map<std::string, Value>& defaultValues() const { return default_values_; }

    private:
        std::string description_;
        std::vector<SectionSchema> sections_;
        std::unordered_map<std::string, const SectionSchema*> section_map_;
        std::unordered_map<std::string, const PropertySchema*> property_map_;
        std::unordered_map<std::string, Value> default_values_;
    };

    /// @brief Formats a fully qualified property key from a section name and property key.
    /// @param section The section name.
    /// @param property The property key.
    /// @return A lowercase dot-separated string in the form "sectionname.propertykey".
    std::string formatKey(std::string_view section, std::string_view property);

    /// @brief Returns the global MDU schema instance, generated from mdu.json.
    const MduSchema& getGeneratedMduSchema();

} // namespace dflowfm_io
