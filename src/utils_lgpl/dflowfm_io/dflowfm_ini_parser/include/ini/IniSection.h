#pragma once

#include "ini/IniProperty.h"

#include <functional>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace ini
{

    /// @brief Represents a section with properties in an INI file.
    ///
    /// @details This class encapsulates a single section in an INI file containing properties
    ///          with key-value pairs.
    ///
    ///          It is allowed to add multiple properties with the same key within a section.
    ///          When using methods like @ref getProperty, @ref getPropertyValue and @ref setPropertyValue,
    ///          the first property found with the specified key is operated upon.
    ///
    ///          Properties can be either single-value or multi-value, both of which use
    ///          @ref IniProperty::getValue() for storage. Single-value properties contain a
    ///          single value string, while multi-value properties contain a list string.
    ///
    ///          Property keys are compared in a case-insensitive manner.
    class IniSection
    {
    public:
        /// @brief Constructs an @ref IniSection with the specified name.
        /// @param name The name of the section.
        /// @throws std::invalid_argument When @p name is empty.
        explicit IniSection(std::string name);

        /// @brief Constructs an @ref IniSection with the specified name and the same values
        ///        as the specified section.
        /// @param name The name of the section.
        /// @param other The section to move values from.
        /// @throws std::invalid_argument When @p name is empty.
        IniSection(std::string name, IniSection&& other);

        /// @brief Gets the name of the section.
        const std::string& getName() const { return name_; }

        /// @brief Gets the line number where the section is located in the INI file.
        int getLineNumber() const { return line_number_; }

        /// @brief Sets the line number where the section is located in the INI file.
        /// @param value The new line number.
        void setLineNumber(int value) { line_number_ = value; }

        /// @brief Gets a read-only view of the properties in the section.
        /// @details The view must not outlive this object and must be reacquired after adding or removing properties.
        std::span<const IniProperty> getProperties() const { return properties_; }

        /// @brief Returns the comments associated with this section.
        const std::vector<std::string>& getComments() const { return comments_; }

        /// @brief Adds a new property with the specified key and optional string value to the section.
        /// @param key The key of the property.
        /// @param value The value of the property. Defaults to an empty string.
        /// @return A reference to the added property.
        /// @throws std::invalid_argument When @p key is empty.
        IniProperty& addProperty(std::string key, std::string value = {});

        /// @brief Adds a new property with the specified key and value to the section.
        /// @tparam T The type of the value.
        /// @param key The key of the property.
        /// @param value The value of the property.
        /// @return A reference to the added property.
        /// @throws std::invalid_argument When @p key is empty.
        template <conversion::IniValue T>
        IniProperty& addProperty(std::string key, const T& value)
        {
            return addProperty(IniProperty::create(std::move(key), value));
        }

        /// @brief Adds a property to the section.
        /// @param property The property to add.
        /// @return A reference to the added property.
        IniProperty& addProperty(IniProperty property);

        /// @brief Adds a new multi-value property with the specified key and values to the section.
        /// @tparam T The type of the values.
        /// @param key The key of the property.
        /// @param values The collection of values associated with the property.
        /// @param separator The character used to separate the values. The default is a space.
        /// @return A reference to the added property.
        /// @throws std::invalid_argument When @p key is empty.
        template <conversion::IniValue T>
        IniProperty& addProperty(std::string key, const std::vector<T>& values, char separator = ' ')
        {
            return addProperty(IniProperty::create(std::move(key), values, separator));
        }

        /// @brief Adds multiple properties with the same key to the section, each with a different value.
        /// @tparam T The type of the values.
        /// @param key The key of the properties to add.
        /// @param values The collection of values for the properties to add.
        /// @throws std::invalid_argument When @p key is empty.
        template <conversion::IniValue T>
        void addProperties(std::string key, const std::vector<T>& values)
        {
            for (const auto& value : values)
            {
                addProperty(key, value);
            }
        }

        /// @brief Adds a collection of properties to the section.
        /// @param properties_to_add The properties to add.
        void addProperties(std::vector<IniProperty> properties_to_add);

        /// @brief Returns whether the section contains a property with the specified key.
        /// @param key The key to search for (case-insensitive).
        /// @return @c true if a matching property was found; otherwise @c false.
        /// @throws std::invalid_argument When @p key is empty.
        bool hasProperty(std::string_view key) const;

        /// @brief Returns the first property with the specified key.
        /// @param key The key to search for (case-insensitive).
        /// @return A reference to the first matching property.
        /// @throws std::invalid_argument When @p key is empty.
        /// @throws std::out_of_range When no property with @p key was found.
        IniProperty& getProperty(std::string_view key);

        /// @copydoc IniSection::getProperty(std::string_view)
        const IniProperty& getProperty(std::string_view key) const;

        /// @brief Finds the first property with the specified key.
        /// @param key The key to search for (case-insensitive).
        /// @return A pointer to the first matching property, or @c nullptr when none is found.
        /// @throws std::invalid_argument When @p key is empty.
        IniProperty* findProperty(std::string_view key);

        /// @copydoc IniSection::findProperty(std::string_view)
        const IniProperty* findProperty(std::string_view key) const;

        /// @brief Gets the value of the first property with the specified key, or a default value
        ///        if the property is not found.
        /// @param key The key to search for (case-insensitive).
        /// @param default_value The value to return if the property is not found.
        /// @return The value of the first matching property, or @p default_value if not found.
        /// @throws std::invalid_argument When @p key is empty.
        std::string getPropertyValue(std::string_view key, const std::string& default_value = {}) const;

        /// @brief Gets the converted value of the first property with the specified key, or a
        ///        default value if the property is not found or conversion fails.
        /// @tparam T The target type to convert the property value to.
        /// @param key The key to search for (case-insensitive).
        /// @param default_value The value to return if the property is not found or conversion fails.
        /// @return The converted value of the first matching property, or @p default_value.
        /// @throws std::invalid_argument When @p key is empty.
        template <conversion::IniValue T>
        T getPropertyValue(std::string_view key, const T& default_value = {}) const
        {
            const IniProperty* property = findProperty(key);
            if (property == nullptr)
            {
                return default_value;
            }

            auto converted_value = property->tryGetValue<T>();
            return std::move(converted_value).value_or(default_value);
        }

        /// @brief Gets the values of all properties with the specified key.
        /// @param key The key to search for (case-insensitive).
        /// @return The values of all matching properties that have a non-empty value.
        /// @throws std::invalid_argument When @p key is empty.
        std::vector<std::string> getAllPropertyValues(std::string_view key) const;

        /// @brief Gets the converted values of all properties with the specified key.
        /// @tparam T The target type to convert the property values to.
        /// @param key The key to search for (case-insensitive).
        /// @return The successfully converted values of all matching properties.
        /// @throws std::invalid_argument When @p key is empty.
        template <conversion::IniValue T>
        std::vector<T> getAllPropertyValues(std::string_view key) const
        {
            std::vector<T> result;
            for (const auto& property : properties_)
            {
                if (!property.isKeyEqualTo(key))
                {
                    continue;
                }

                if (auto converted_value = property.tryGetValue<T>())
                {
                    result.push_back(std::move(*converted_value));
                }
            }

            return result;
        }

        /// @brief Gets the converted values of the first multi-value property with the specified key.
        /// @tparam T The target type to convert the values to.
        /// @param key The key to search for (case-insensitive).
        /// @param separators The characters used to separate the values. The default is a space.
        /// @return The converted values, or an empty collection if the property was not found.
        /// @throws std::invalid_argument When @p key is empty.
        template <conversion::IniValue T>
        std::vector<T> getPropertyValues(std::string_view key, std::string_view separators = " ") const
        {
            const IniProperty* property = findProperty(key);
            if (property == nullptr)
            {
                return {};
            }

            auto converted_values = property->tryGetValues<T>(separators);
            return std::move(converted_values).value_or(std::vector<T>{});
        }

        /// @brief Sets the value of the first property with the specified key, or adds a new
        ///        property if none is found.
        /// @param key The key to search for (case-insensitive).
        /// @param value The value to set.
        /// @return A reference to the added or updated property.
        /// @throws std::invalid_argument When @p key is empty.
        IniProperty& setPropertyValue(std::string_view key, std::string value);

        /// @brief Sets the value of the first property with the specified key, or adds a new
        ///        property if none is found.
        /// @tparam T The type of the value.
        /// @param key The key to search for (case-insensitive).
        /// @param value The value to set.
        /// @return A reference to the added or updated property.
        /// @throws std::invalid_argument When @p key is empty.
        template <conversion::IniValue T>
        IniProperty& setPropertyValue(std::string_view key, const T& value)
        {
            IniProperty* property = findProperty(key);
            if (property == nullptr)
            {
                return addProperty(std::string(key), value);
            }

            property->setValue(value);
            return *property;
        }

        /// @brief Sets the values of the first multi-value property with the specified key, or
        ///        adds a new property if none is found.
        /// @tparam T The type of the values.
        /// @param key The key to search for (case-insensitive).
        /// @param values The collection of values to set.
        /// @param separator The character used to separate the values. The default is a space.
        /// @return A reference to the added or updated property.
        /// @throws std::invalid_argument When @p key is empty.
        template <conversion::IniValue T>
        IniProperty& setPropertyValues(std::string_view key, const std::vector<T>& values, char separator = ' ')
        {
            IniProperty* property = findProperty(key);
            if (property == nullptr)
            {
                return addProperty(std::string(key), values, separator);
            }

            property->setValues(values, separator);
            return *property;
        }

        /// @brief Removes the specified property from the section.
        /// @param property The property to remove.
        /// @details Returns silently if the property was not found in the section.
        void removeProperty(const IniProperty& property);

        /// @brief Removes all properties with the specified key from the section.
        /// @param key The key of the properties to remove (case-insensitive).
        /// @details Returns silently if no property with the specified key was found.
        /// @throws std::invalid_argument When @p key is empty.
        void removeAllProperties(std::string_view key);

        /// @brief Removes all properties matching the specified predicate from the section.
        /// @param predicate A function that defines the conditions of the properties to remove.
        /// @details Returns silently if no property matched the predicate.
        void removeAllProperties(const std::function<bool(const IniProperty&)>& predicate);

        /// @brief Removes all properties from the section.
        void clearProperties();

        /// @brief Renames all properties with the specified old key to the new key.
        /// @param old_key The key of the properties to rename (case-insensitive).
        /// @param new_key The new key to assign.
        /// @details Returns silently if no property with @p old_key was found.
        /// @throws std::invalid_argument When @p old_key or @p new_key is empty.
        void renameProperties(std::string_view old_key, std::string_view new_key);

        /// @brief Adds a comment to the section.
        /// @param comment The comment to add.
        void addComment(std::string comment);

        /// @brief Adds a collection of comments to the section.
        /// @param comments_to_add The comments to add.
        void addComments(std::vector<std::string> comments_to_add);

        /// @brief Removes the specified comment from the section.
        /// @param comment The comment to remove.
        /// @details Returns silently if the comment was not found.
        /// @throws std::invalid_argument When @p comment is empty.
        void removeComment(std::string_view comment);

        /// @brief Removes all comments from the section.
        void clearComments();

        /// @brief Returns whether the name of this section equals @p other (case-insensitive).
        /// @param other The name to compare against.
        /// @throws std::invalid_argument When @p other is empty.
        bool isNameEqualTo(std::string_view other) const;

        /// @brief Returns whether this section is equal to @p other.
        /// @details Two sections are equal when their names, properties and comments are equal.
        bool operator==(const IniSection& other) const;

        /// @brief Returns whether this section is not equal to @p other.
        /// @details Two sections are not equal when their names, properties or comments differ.
        bool operator!=(const IniSection& other) const;

    private:
        int line_number_{0};
        std::string name_;
        std::vector<IniProperty> properties_;
        std::vector<std::string> comments_;
    };

} // namespace ini
