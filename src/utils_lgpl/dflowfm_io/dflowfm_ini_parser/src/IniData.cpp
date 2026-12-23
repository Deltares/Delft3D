#include "ini/IniData.h"

#include <algorithm>
#include <format>
#include <iterator>
#include <stdexcept>
#include <utility>

namespace ini
{

    IniSection& IniData::addSection(std::string name)
    {
        if (name.empty())
        {
            throw std::invalid_argument("Section name cannot be empty.");
        }

        return sections_.emplace_back(std::move(name));
    }

    IniSection& IniData::addSection(IniSection section) { return sections_.emplace_back(std::move(section)); }

    void IniData::addSections(std::vector<IniSection> sections_to_add)
    {
        sections_.insert(sections_.end(), std::make_move_iterator(sections_to_add.begin()),
                         std::make_move_iterator(sections_to_add.end()));
    }

    bool IniData::hasSection(std::string_view name) const { return findSection(name) != nullptr; }

    const IniSection& IniData::getSection(std::string_view name) const
    {
        const IniSection* section = findSection(name);
        if (section == nullptr)
        {
            throw std::out_of_range(std::format("No section with name '{}' was found.", name));
        }

        return *section;
    }

    IniSection& IniData::getSection(std::string_view name)
    {
        return const_cast<IniSection&>(std::as_const(*this).getSection(name));
    }

    const IniSection* IniData::findSection(std::string_view name) const
    {
        if (name.empty())
        {
            throw std::invalid_argument("Section name cannot be empty.");
        }

        const auto it = std::find_if(sections_.cbegin(), sections_.cend(),
                                     [&name](const IniSection& section) { return section.isNameEqualTo(name); });

        return it == sections_.cend() ? nullptr : &*it;
    }

    IniSection* IniData::findSection(std::string_view name)
    {
        return const_cast<IniSection*>(std::as_const(*this).findSection(name));
    }

    bool IniData::hasProperty(std::string_view section_name, std::string_view key) const
    {
        return findProperty(section_name, key) != nullptr;
    }

    const IniProperty& IniData::getProperty(std::string_view section_name, std::string_view key) const
    {
        const IniProperty* property = findProperty(section_name, key);
        if (property == nullptr)
        {
            throw std::out_of_range(
                std::format("No property with key '{}' was found in section with name '{}'.", key, section_name));
        }

        return *property;
    }

    IniProperty& IniData::getProperty(std::string_view section_name, std::string_view key)
    {
        return const_cast<IniProperty&>(std::as_const(*this).getProperty(section_name, key));
    }

    const IniProperty* IniData::findProperty(std::string_view section_name, std::string_view key) const
    {
        if (section_name.empty())
        {
            throw std::invalid_argument("Section name cannot be empty.");
        }

        if (key.empty())
        {
            throw std::invalid_argument("Property key cannot be empty.");
        }

        const IniSection* section = findSection(section_name);
        return section == nullptr ? nullptr : section->findProperty(key);
    }

    IniProperty* IniData::findProperty(std::string_view section_name, std::string_view key)
    {
        return const_cast<IniProperty*>(std::as_const(*this).findProperty(section_name, key));
    }

    void IniData::removeSection(const IniSection& section)
    {
        const auto it = std::find(sections_.begin(), sections_.end(), section);

        if (it != sections_.end())
        {
            sections_.erase(it);
        }
    }

    void IniData::removeAllSections(std::string_view name)
    {
        if (name.empty())
        {
            throw std::invalid_argument("Section name cannot be empty.");
        }

        removeAllSections([&name](const IniSection& section) { return section.isNameEqualTo(name); });
    }

    void IniData::removeAllSections(const std::function<bool(const IniSection&)>& predicate)
    {
        sections_.erase(std::remove_if(sections_.begin(), sections_.end(), predicate), sections_.end());
    }

    void IniData::clearSections() { sections_.clear(); }

    void IniData::renameSections(std::string_view old_name, std::string_view new_name)
    {
        if (old_name.empty())
        {
            throw std::invalid_argument("Old section name cannot be empty.");
        }

        if (new_name.empty())
        {
            throw std::invalid_argument("New section name cannot be empty.");
        }

        for (IniSection& section : sections_)
        {
            if (section.isNameEqualTo(old_name))
            {
                section = IniSection(std::string(new_name), std::move(section));
            }
        }
    }

    bool IniData::operator==(const IniData& other) const { return sections_ == other.sections_; }

    bool IniData::operator!=(const IniData& other) const { return !(*this == other); }

} // namespace ini
