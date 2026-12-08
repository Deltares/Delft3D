#pragma once

#include <algorithm>
#include <cctype>
#include <ranges>
#include <stdexcept>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

namespace ini
{

    /// @brief Returns whether two strings are equal, ignoring case.
    /// @param a The first string to compare.
    /// @param b The second string to compare.
    /// @return @c true if @p a and @p b are equal ignoring case; otherwise @c false.
    inline bool iequals(std::string_view a, std::string_view b)
    {
        constexpr auto lower = [](unsigned char c) { return std::tolower(c); };
        return std::ranges::equal(a, b, {}, lower, lower);
    }

    /// @brief Returns a lowercased copy of the specified string.
    /// @param str The string to convert.
    /// @return A copy of @p str with each character converted to lowercase.
    inline std::string tolower(std::string_view str)
    {
        std::string result(str);
        std::ranges::transform(result, result.begin(),
                               [](unsigned char c) { return static_cast<char>(std::tolower(c)); });
        return result;
    }

    /// @brief Removes leading and trailing whitespace from the specified string.
    /// @param s The string to trim.
    /// @return A copy of @p s with leading and trailing whitespace removed.
    inline std::string trim(std::string s)
    {
        constexpr auto is_space = [](unsigned char c) { return std::isspace(c) != 0; };
        s.erase(s.begin(), std::ranges::find_if_not(s, is_space));
        s.erase(std::ranges::find_if_not(s | std::views::reverse, is_space).base(), s.end());
        return s;
    }

    /// @brief Removes trailing occurrences of the specified character from the specified string.
    /// @param s The string to trim.
    /// @param c The character to remove from the end of @p s.
    /// @return A copy of @p s with all trailing occurrences of @p c removed.
    inline std::string trimEnd(std::string s, char c)
    {
        const std::size_t pos = s.find_last_not_of(c);
        s.erase(pos == std::string::npos ? 0 : pos + 1);
        return s;
    }

    /// @brief Splits a string using any of the specified separators.
    /// @param value The string to split.
    /// @param separators Characters that separate values.
    /// @return The values, preserving whitespace and empty items.
    inline std::vector<std::string> split(std::string_view value, std::string_view separators)
    {
        std::vector<std::string> result;
        std::size_t start = 0;

        while (start <= value.size())
        {
            const std::size_t end = std::min(value.find_first_of(separators, start), value.size());
            result.emplace_back(value.substr(start, end - start));
            start = end + 1;
        }

        return result;
    }

    /// @brief Splits a string using any of the specified separators, respecting single and double quotes.
    /// @param value The string to split.
    /// @param separators Characters that separate values.
    /// @return The values, preserving whitespace and empty items. Quoted values are returned verbatim
    ///         without their quotes; whitespace outside the quotes is discarded.
    /// @throws std::invalid_argument When quotes are unterminated or followed by unexpected content.
    inline std::vector<std::string> splitQuoted(std::string_view value, std::string_view separators)
    {
        std::vector<std::string> result;
        std::string item;

        char quote = '\0';
        bool quoted = false;

        constexpr auto is_space = [](unsigned char c) { return std::isspace(c) != 0; };

        const auto add_item = [&] {
            result.push_back(std::move(item));
            item.clear();
            quoted = false;
        };

        for (const char character : value)
        {
            if (quote != '\0')
            {
                if (character == quote)
                {
                    quote = '\0';
                    quoted = true;
                }
                else
                {
                    item += character;
                }
            }
            else if (separators.find(character) != std::string_view::npos)
            {
                add_item();
            }
            else if (quoted)
            {
                if (!is_space(character)) throw std::invalid_argument("Unexpected character after quoted value.");
            }
            else if ((character == '"' || character == '\'') && std::ranges::all_of(item, is_space))
            {
                item.clear();
                quote = character;
            }
            else
            {
                item += character;
            }
        }

        if (quote != '\0') throw std::invalid_argument("Unterminated quoted value in string.");

        add_item();
        return result;
    }

} // namespace ini
