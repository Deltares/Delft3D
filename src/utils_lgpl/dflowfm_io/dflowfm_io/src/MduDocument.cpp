#include <dflowfm_io/MduDocument.h>

#include "MduConversion.h"
#include "MduData.h"
#include "MduSchema.h"

#include <ini/IniFile.h>
#include <ini/IniFormatter.h>
#include <ini/IniOptions.h>
#include <ini/IniParser.h>

#include <format>
#include <stdexcept>
#include <variant>

namespace dflowfm_io
{
    namespace
    {
        const ini::IniFileOptions mdu_ini_options = {
            .parser_options =
                {
                    .allow_duplicate_sections = false,
                    .allow_duplicate_properties = false,
                    .allow_multi_line_values = true,
                },
            .formatter_options = 
                {
                    .property_key_width = 42,
                    .property_value_width = 20,
                    .write_empty_sections = false
                },
        };

        void ensureEnumInRange(const MduSchema& schema, std::string_view key, const IntEnumValue& value)
        {
            const auto* ps = schema.findProperty(key);
            if (ps && !schema.findEnumValue(*ps, std::to_string(value.value)))
                throw std::out_of_range(std::format("Enum value '{}' is out of range for '{}'.", value.value, key));
        }

        void ensureEnumInRange(const MduSchema& schema, std::string_view key, const StringEnumValue& value)
        {
            const auto* ps = schema.findProperty(key);
            if (ps && !schema.findEnumValue(*ps, value.value))
                throw std::out_of_range(std::format("Enum value '{}' is out of range for '{}'.", value.value, key));
        }

        void ensureKeyInSchema(const MduSchema& schema, std::string_view key)
        {
            if (!schema.findProperty(key)) throw std::invalid_argument(std::format("Unknown MDU property: '{}'.", key));
        }

        void ensureValueInRange(const MduSchema& schema, std::string_view key, const Value& value)
        {
            if (const auto* int_enum = std::get_if<IntEnumValue>(&value))
                ensureEnumInRange(schema, key, *int_enum);
            else if (const auto* string_enum = std::get_if<StringEnumValue>(&value))
                ensureEnumInRange(schema, key, *string_enum);
        }
    } // namespace

    struct MduDocument::Impl
    {
        explicit Impl(const MduSchema& schema) : schema(schema), mdu_data(schema.defaultValues()) {}

        const MduSchema& schema;
        MduData mdu_data;
    };

    MduDocument::MduDocument() : MduDocument(getGeneratedMduSchema()) {}

    MduDocument::MduDocument(const MduSchema& schema) : impl_(std::make_unique<Impl>(schema)) {}

    MduDocument::~MduDocument() = default;

    MduDocument::MduDocument(MduDocument&& other) noexcept = default;

    MduDocument& MduDocument::operator=(MduDocument&& other) noexcept = default;

    IssueReport MduDocument::loadFromString(std::string_view text)
    {
        const ini::IniData ini_data = ini::parse(text, mdu_ini_options.scheme, mdu_ini_options.parser_options);
        std::pair<MduData, IssueReport> result = conversion::toMduData(ini_data, impl_->schema);
        impl_->mdu_data = std::move(result.first);
        return std::move(result.second);
    }

    IssueReport MduDocument::loadFromFile(const std::filesystem::path& path)
    {
        const ini::IniData ini_data = ini::load(path, mdu_ini_options);
        std::pair<MduData, IssueReport> result = conversion::toMduData(ini_data, impl_->schema);
        impl_->mdu_data = std::move(result.first);
        return std::move(result.second);
    }

    std::string MduDocument::saveToString() const
    {
        const ini::IniData ini_data = conversion::toIniData(impl_->mdu_data, impl_->schema);
        return ini::format(ini_data, mdu_ini_options.scheme, mdu_ini_options.formatter_options);
    }

    void MduDocument::saveToFile(const std::filesystem::path& path) const
    {
        const ini::IniData ini_data = conversion::toIniData(impl_->mdu_data, impl_->schema);
        ini::save(path, ini_data, mdu_ini_options);
    }

    void MduDocument::setValue(std::string_view key, Value value)
    {
        ensureKeyInSchema(impl_->schema, key);
        ensureValueInRange(impl_->schema, key, value);
        impl_->mdu_data.setValue(key, std::move(value));
    }

    const Value& MduDocument::getStoredValue(std::string_view key) const
    {
        ensureKeyInSchema(impl_->schema, key);
        return impl_->mdu_data.getValue(key);
    }

} // namespace dflowfm_io
