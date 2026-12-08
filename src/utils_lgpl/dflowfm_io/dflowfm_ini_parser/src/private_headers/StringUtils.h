#pragma once

#include <algorithm>
#include <cctype>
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
        return a.size() == b.size() && std::equal(a.begin(), a.end(), b.begin(), [](unsigned char x, unsigned char y) {
                   return std::tolower(x) == std::tolower(y);
               });
    }

    /// @brief Returns a lowercased copy of the specified string.
    /// @param str The string to convert.
    /// @return A copy of @p str with each character converted to lowercase.
    inline std::string tolower(std::string_view str)
    {
        std::string result(str);
        std::ranges::transform(result, result.begin(), [](unsigned char c) { return std::tolower(c); });
        return result;
    }

    /// @brief Removes leading and trailing whitespace from the specified string.
    /// @param s The string to trim.
    /// @return A copy of @p s with leading and trailing whitespace removed.
    inline std::string trim(std::string s)
    {
        s.erase(s.begin(), std::find_if(s.begin(), s.end(), [](unsigned char c) { return !std::isspace(c); }));
        s.erase(std::find_if(s.rbegin(), s.rend(), [](unsigned char c) { return !std::isspace(c); }).base(), s.end());
        return s;
    }

    /// @brief Removes trailing occurrences of the specified character from the specified string.
    /// @param s The string to trim.
    /// @param c The character to remove from the end of @p s.
    /// @return A copy of @p s with all trailing occurrences of @p c removed.
    inline std::string trim_end(std::string s, unsigned c)
    {
        s.erase(std::find_if(s.rbegin(), s.rend(), [c](unsigned ch) { return ch != c; }).base(), s.end());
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
    inline std::vector<std::string> split_quoted(std::string_view value, std::string_view separators)
    {
        std::vector<std::string> result;
        std::string item;

        char quote = '\0';
        bool quoted = false;

        const auto isSpace = [](char c) { 
            return std::isspace(static_cast<unsigned char>(c)) != 0; 
        };

        const auto addItem = [&] {
            result.push_back(std::move(item));
            item.clear();
            quoted = false;
        };

        for (const char character : value)
        {
            if (quote)
            {
                if (character == quote)
                {
                    quote = '\0';
                    quoted = true;
                }
                else
                    item += character;
            }
            else if (separators.find(character) != std::string_view::npos)
                addItem();
            else if (quoted)
            {
                if (!isSpace(character)) throw std::invalid_argument("Unexpected character after quoted value.");
            }
            else if ((character == '"' || character == '\'') && std::all_of(item.begin(), item.end(), isSpace))
            {
                item.clear();
                quote = character;
            }
            else
                item += character;
        }

        if (quote) throw std::invalid_argument("Unterminated quoted value in string.");

        addItem();
        return result;
    }

} // namespace ini