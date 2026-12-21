#include "ini/IniSection.h"
#include "ini/IniProperty.h"
#include "StringUtils.h"

#include <algorithm>
#include <format>
#include <iterator>
#include <stdexcept>
#include <utility>

namespace ini
{

    IniSection::IniSection(std::string name) : name_(std::move(name))
    {
        if (name_.empty())
        {
            throw std::invalid_argument("Section name cannot be empty.");
        }
    }

    IniSection::IniSection(std::string name, IniSection&& other)
        : name_(std::move(name)),
          line_number_(other.line_number_),
          comments_(std::move(other.comments_)),
          properties_(std::move(other.properties_))
    {
        if (name_.empty())
        {
            throw std::invalid_argument("Section name cannot be empty.");
        }
    }

    IniProperty& IniSection::addProperty(std::string key, std::string value)
    {
        return properties_.emplace_back(std::move(key), std::move(value));
    }

    IniProperty& IniSection::addProperty(IniProperty property) { return properties_.emplace_back(std::move(property)); }

    void IniSection::addProperties(std::vector<IniProperty> properties_to_add)
    {
        properties_.insert(properties_.end(), std::make_move_iterator(properties_to_add.begin()),
                           std::make_move_iterator(properties_to_add.end()));
    }

    bool IniSection::hasProperty(std::string_view key) const { return findProperty(key) != nullptr; }

    IniProperty& IniSection::getProperty(std::string_view key)
    {
        return const_cast<IniProperty&>(std::as_const(*this).getProperty(key));
    }

    const IniProperty& IniSection::getProperty(std::string_view key) const
    {
        const IniProperty* property = findProperty(key);
        if (property == nullptr)
        {
            throw std::out_of_range(std::format("No property with key '{}' was found.", key));
        }

        return *property;
    }

    const IniProperty* IniSection::findProperty(std::string_view key) const
    {
        if (key.empty())
        {
            throw std::invalid_argument("Property key cannot be empty.");
        }

        const auto it = std::find_if(properties_.cbegin(), properties_.cend(),
                                     [&key](const IniProperty& p) { return p.isKeyEqualTo(key); });

        return it == properties_.cend() ? nullptr : &*it;
    }

    IniProperty* IniSection::findProperty(std::string_view key)
    {
        return const_cast<IniProperty*>(std::as_const(*this).findProperty(key));
    }

    std::string IniSection::getPropertyValue(std::string_view key, const std::string& default_value) const
    {
        const IniProperty* property = findProperty(key);
        if (property == nullptr)
        {
            return default_value;
        }

        return property->hasValue() ? property->getValue() : default_value;
    }

    std::vector<std::string> IniSection::getAllPropertyValues(std::string_view key) const
    {
        if (key.empty())
        {
            throw std::invalid_argument("Property key cannot be empty.");
        }

        std::vector<std::string> result;
        for (const IniProperty& property : properties_)
        {
            if (property.isKeyEqualTo(key) && property.hasValue())
            {
                result.push_back(property.getValue());
            }
        }

        return result;
    }

    IniProperty& IniSection::setPropertyValue(std::string_view key, std::string value)
    {
        IniProperty* property = findProperty(key);
        if (property == nullptr)
        {
            return addProperty(std::string(key), std::move(value));
        }

        property->setValue(std::move(value));
        return *property;
    }

    void IniSection::removeProperty(const IniProperty& property)
    {
        const auto it = std::find(properties_.begin(), properties_.end(), property);

        if (it != properties_.end())
        {
            properties_.erase(it);
        }
    }

    void IniSection::removeAllProperties(std::string_view key)
    {
        if (key.empty())
        {
            throw std::invalid_argument("Property key cannot be empty.");
        }

        removeAllProperties([&key](const IniProperty& p) { return p.isKeyEqualTo(key); });
    }

    void IniSection::removeAllProperties(const std::function<bool(const IniProperty&)>& predicate)
    {
        properties_.erase(std::remove_if(properties_.begin(), properties_.end(), predicate), properties_.end());
    }

    void IniSection::clearProperties() { properties_.clear(); }

    void IniSection::renameProperties(std::string_view old_key, std::string_view new_key)
    {
        if (old_key.empty())
        {
            throw std::invalid_argument("Old property key cannot be empty.");
        }

        if (new_key.empty())
        {
            throw std::invalid_argument("New property key cannot be empty.");
        }

        for (IniProperty& property : properties_)
        {
            if (property.isKeyEqualTo(old_key))
            {
                property = IniProperty(std::string(new_key), std::move(property));
            }
        }
    }

    void IniSection::addComment(std::string comment) { comments_.emplace_back(std::move(comment)); }

    void IniSection::addComments(std::vector<std::string> comments_to_add)
    {
        comments_.insert(comments_.end(), std::make_move_iterator(comments_to_add.begin()),
                         std::make_move_iterator(comments_to_add.end()));
    }

    void IniSection::removeComment(std::string_view comment)
    {
        if (comment.empty())
        {
            throw std::invalid_argument("Comment cannot be empty.");
        }

        const auto it = std::find_if(comments_.begin(), comments_.end(), [comment](const std::string& value) {
            return std::string_view(value) == comment;
        });
        if (it != comments_.end())
        {
            comments_.erase(it);
        }
    }

    void IniSection::clearComments() { comments_.clear(); }

    bool IniSection::isNameEqualTo(std::string_view other) const
    {
        if (other.empty())
        {
            throw std::invalid_argument("Section name cannot be empty.");
        }

        return iequals(name_, other);
    }

    bool IniSection::operator==(const IniSection& other) const
    {
        return isNameEqualTo(other.name_) && line_number_ == other.line_number_ && properties_ == other.properties_ &&
               comments_ == other.comments_;
    }

    bool IniSection::operator!=(const IniSection& other) const { return !(*this == other); }

} // namespace ini
