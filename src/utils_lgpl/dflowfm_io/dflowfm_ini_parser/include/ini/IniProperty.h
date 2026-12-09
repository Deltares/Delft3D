#pragma once

#include "ini/IniValueConversion.h"

#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace ini
{
    /// @brief Represents a property with a key-value pair in an INI file.
    ///
    /// @details This class encapsulates a key-value pair in an INI section. The value can either
    ///          be a single value string or a list string, with separators between individual values.
    class IniProperty
    {
    public:
        /// @brief Constructs an @ref IniProperty with the specified key and optional value and comment.
        /// @param key The key of the property.
        /// @param value The optional value of the property. The default is an empty string.
        /// @param comment The optional comment associated with the property. The default is an empty string.
        /// @throws std::invalid_argument When @p key is empty.
        explicit IniProperty(std::string key, std::string value = {}, std::string comment = {});

        /// @brief Constructs an @ref IniProperty with the specified key and the same values
        ///        as the specified property.
        /// @param key The key of the property.
        /// @param other The property to move values from.
        /// @throws std::invalid_argument When @p key is empty.
        IniProperty(std::string key, IniProperty&& other);

        /// @brief Gets the key of the property.
        const std::string& GetKey() const { return key; }

        /// @brief Gets the value of the property.
        /// @details The value can be a single value string or a list string, with
        ///          separators between individual values.
        const std::string& GetValue() const { return value; }

        /// @brief Sets the value of the property.
        /// @param value The new value.
        void SetValue(std::string value) { this->value = std::move(value); }

        /// @brief Gets the comment associated with the property.
        const std::string& GetComment() const { return comment; }

        /// @brief Sets the comment associated with the property.
        /// @param value The new comment.
        void SetComment(std::string value) { comment = std::move(value); }

        /// @brief Gets the line number where the property is located in the INI file.
        int GetLineNumber() const { return lineNumber; }

        /// @brief Sets the line number where the property is located in the INI file.
        /// @param value The new line number.
        void SetLineNumber(int value) { lineNumber = value; }

        /// @brief Creates a new @ref IniProperty with the specified key and string value.
        /// @param key The key of the property.
        /// @param value The value to store.
        /// @throws std::invalid_argument When @p key is empty.
        static IniProperty Create(std::string key, std::string value)
        {
            return IniProperty(std::move(key), std::move(value));
        }

        /// @brief Creates a new @ref IniProperty with the specified key and a string
        ///        representation of @p value.
        /// @tparam T The type of the value.
        /// @param key The key of the property.
        /// @param value The value to convert and store.
        /// @throws std::invalid_argument When @p key is empty.
        template <conversion::IniValue T>
        static IniProperty Create(std::string key, const T& value)
        {
            return IniProperty(std::move(key), conversion::ToString(value));
        }

        /// @brief Creates a new @ref IniProperty with the specified key and a list string
        ///        representation of the specified collection.
        /// @tparam T The type of the values in the collection.
        /// @param key The key of the property.
        /// @param values The collection of values to convert to a list string.
        /// @param separator The character used to separate the values. The default is a space.
        /// @throws std::invalid_argument When @p key is empty.
        template <conversion::IniValue T>
        static IniProperty Create(std::string key, const std::vector<T>& values, char separator = ' ')
        {
            return IniProperty(std::move(key), conversion::ToListString(values, separator));
        }

        /// @brief Returns whether the property has a non-empty value.
        /// @return @c true if the property has a value; otherwise @c false.
        bool HasValue() const;

        /// @brief Returns whether the property has a non-empty comment.
        /// @return @c true if the property has a comment; otherwise @c false.
        bool HasComment() const;

        /// @brief Tries to convert the property value to the specified type.
        /// @tparam T The type to convert to.
        /// @return The converted value if successful; otherwise std::nullopt.
        template <conversion::IniValue T>
        std::optional<T> TryGetValue() const
        {
            if (!HasValue())
            {
                return std::nullopt;
            }

            try
            {
                return conversion::FromString<T>(value);
            }
            catch (const std::exception&)
            {
                return std::nullopt;
            }
        }

        /// @brief Tries to convert the property value, which can be a list string, to a
        ///        collection of the specified type.
        /// @tparam T The type to convert the values to.
        /// @param separators The characters used to separate the values. The default is a space.
        /// @return The converted values if successful; otherwise std::nullopt.
        template <conversion::IniValue T>
        std::optional<std::vector<T>> TryGetValues(std::string_view separators = " ") const
        {
            if (!HasValue())
            {
                return std::nullopt;
            }

            try
            {
                return conversion::FromListString<T>(value, separators);
            }
            catch (const std::exception&)
            {
                return std::nullopt;
            }
        }

        /// @brief Sets the property value by converting @p value to a string representation.
        /// @tparam T The type of the value.
        /// @param value The new value to convert and store.
        template <conversion::IniValue T>
        void SetValue(const T& value)
        {
            this->value = conversion::ToString(value);
        }

        /// @brief Sets the property value by converting the specified collection to a list string.
        /// @tparam T The type of the values in the collection.
        /// @param values The collection of values to convert and store.
        /// @param separator The character used to separate the values. The default is a space.
        template <conversion::IniValue T>
        void SetValues(const std::vector<T>& values, char separator = ' ')
        {
            value = conversion::ToListString(values, separator);
        }

        /// @brief Returns whether the key of this property equals @p other (case-insensitive).
        /// @param other The key to compare against.
        /// @throws std::invalid_argument When @p other is empty.
        bool IsKeyEqualTo(std::string_view other) const;

        /// @brief Returns whether this property is equal to @p other.
        /// @details Two properties are equal when their keys, values and comments are equal.
        bool operator==(const IniProperty& other) const;

        /// @brief Returns whether this property is not equal to @p other.
        /// @details Two properties are not equal when their keys, values or comments differ.
        bool operator!=(const IniProperty& other) const;

    private:
        int lineNumber{0};
        std::string key;
        std::string value;
        std::string comment;
    };

} // namespace ini