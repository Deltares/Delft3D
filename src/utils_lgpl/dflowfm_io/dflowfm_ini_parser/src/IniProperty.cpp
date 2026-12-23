#include "ini/IniProperty.h"
#include "StringUtils.h"

#include <stdexcept>
#include <utility>

namespace ini
{

    IniProperty::IniProperty(std::string key, std::string value, std::string comment)
        : key_(std::move(key)), value_(std::move(value)), comment_(std::move(comment))
    {
        if (key_.empty())
        {
            throw std::invalid_argument("Property key cannot be empty.");
        }
    }

    IniProperty::IniProperty(std::string key, IniProperty&& other)
        : key_(std::move(key)),
          value_(std::move(other.value_)),
          comment_(std::move(other.comment_)),
          line_number_(other.line_number_)
    {
        if (key_.empty())
        {
            throw std::invalid_argument("Property key cannot be empty.");
        }
    }

    bool IniProperty::hasValue() const { return !value_.empty(); }

    bool IniProperty::hasComment() const { return !comment_.empty(); }

    bool IniProperty::isKeyEqualTo(std::string_view other) const
    {
        if (other.empty())
        {
            throw std::invalid_argument("Property key cannot be empty.");
        }

        return iequals(key_, other);
    }

    bool IniProperty::operator==(const IniProperty& other) const
    {
        return isKeyEqualTo(other.key_) && iequals(value_, other.value_) && iequals(comment_, other.comment_) &&
               line_number_ == other.line_number_;
    }

    bool IniProperty::operator!=(const IniProperty& other) const { return !(*this == other); }

} // namespace ini
