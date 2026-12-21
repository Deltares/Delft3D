#pragma once

#include "ini/IniSection.h"

#include <functional>
#include <span>
#include <string>
#include <string_view>
#include <vector>

namespace ini
{

    /// @brief Represents a collection of sections in an INI file.
    ///
    /// @details This class encapsulates a collection of sections within an INI data structure.
    ///
    ///          It is allowed to add multiple sections with the same name within the INI data.
    ///          When using methods like @ref getSection and @ref removeSection, the first section
    ///          found with the specified name is operated upon.
    ///
    ///          Section names are compared in a case-insensitive manner.
    class IniData
    {
    public:
        /// @brief Gets a read-only view of the sections in the INI data.
        /// @details The view must not outlive this object and must be reacquired after adding or removing sections.
        std::span<const IniSection> getSections() const { return sections_; }

        /// @brief Adds a new section with the specified name to the INI data.
        /// @param name The name of the section.
        /// @return A reference to the added section.
        /// @throws std::invalid_argument When @p name is empty.
        IniSection& addSection(std::string name);

        /// @brief Adds a section to the INI data.
        /// @param section The section to add.
        /// @return A reference to the added section.
        IniSection& addSection(IniSection section);

        /// @brief Adds a collection of sections to the INI data.
        /// @param sections_to_add The sections to add.
        void addSections(std::vector<IniSection> sections_to_add);

        /// @brief Returns whether the INI data contains a section with the specified name.
        /// @param name The name of the section to locate (case-insensitive).
        /// @return @c true if a section with the specified name is found; otherwise @c false.
        /// @throws std::invalid_argument When @p name is empty.
        bool hasSection(std::string_view name) const;

        /// @brief Returns the first section with the specified name.
        /// @param name The name to search for (case-insensitive).
        /// @return A reference to the first matching section.
        /// @throws std::invalid_argument When @p name is empty.
        /// @throws std::out_of_range When no section with @p name was found.
        IniSection& getSection(std::string_view name);

        /// @copydoc IniData::getSection(std::string_view)
        const IniSection& getSection(std::string_view name) const;

        /// @brief Finds the first section with the specified name.
        /// @param name The name to search for (case-insensitive).
        /// @return The first matching section, or @c nullptr when none is found.
        /// @throws std::invalid_argument When @p name is empty.
        IniSection* findSection(std::string_view name);

        /// @copydoc IniData::findSection(std::string_view)
        const IniSection* findSection(std::string_view name) const;

        /// @brief Returns whether the first section with the specified name contains a property with the specified key.
        /// @param section_name The section name to search for (case-insensitive).
        /// @param key The property key to search for (case-insensitive).
        /// @return @c true if the property is found; otherwise @c false.
        /// @throws std::invalid_argument When @p section_name or @p key is empty.
        bool hasProperty(std::string_view section_name, std::string_view key) const;

        /// @brief Returns the property with the specified key from the first section with the specified name.
        /// @param section_name The section name to search for (case-insensitive).
        /// @param key The property key to search for (case-insensitive).
        /// @return A reference to the matching property.
        /// @throws std::invalid_argument When @p section_name or @p key is empty.
        /// @throws std::out_of_range When no matching section or property is found.
        IniProperty& getProperty(std::string_view section_name, std::string_view key);

        /// @copydoc IniData::getProperty(std::string_view, std::string_view)
        const IniProperty& getProperty(std::string_view section_name, std::string_view key) const;

        /// @brief Finds a property in the first section with the specified name.
        /// @param section_name The section name to search for (case-insensitive).
        /// @param key The property key to search for (case-insensitive).
        /// @return A pointer to the matching property, or @c nullptr when the section or property is not found.
        /// @throws std::invalid_argument When @p section_name or @p key is empty.
        IniProperty* findProperty(std::string_view section_name, std::string_view key);

        /// @copydoc IniData::findProperty(std::string_view, std::string_view)
        const IniProperty* findProperty(std::string_view section_name, std::string_view key) const;

        /// @brief Removes the specified section from the INI data.
        /// @param section The section to remove.
        /// @details Returns silently if no matching section was found.
        void removeSection(const IniSection& section);

        /// @brief Removes all sections with the specified name from the INI data.
        /// @param name The name of the sections to remove (case-insensitive).
        /// @details Returns silently if no section with the specified name was found.
        /// @throws std::invalid_argument When @p name is empty.
        void removeAllSections(std::string_view name);

        /// @brief Removes all sections matching the specified predicate from the INI data.
        /// @param predicate A function that defines the conditions of the sections to remove.
        /// @details Returns silently if no section matched the predicate.
        void removeAllSections(const std::function<bool(const IniSection&)>& predicate);

        /// @brief Removes all sections from the INI data.
        void clearSections();

        /// @brief Renames all sections with the specified old name to the new name.
        /// @param old_name The name of the sections to rename (case-insensitive).
        /// @param new_name The new name to assign.
        /// @details Returns silently if no section with @p old_name was found.
        /// @throws std::invalid_argument When @p old_name or @p new_name is empty.
        void renameSections(std::string_view old_name, std::string_view new_name);

        /// @brief Returns whether this INI data is equal to @p other.
        /// @details Two INI data objects are equal when their sections are equal and in the same order.
        bool operator==(const IniData& other) const;

        /// @brief Returns whether this INI data is not equal to @p other.
        /// @details Two INI data objects are not equal when their sections differ.
        bool operator!=(const IniData& other) const;

    private:
        std::vector<IniSection> sections_;
    };

} // namespace ini
