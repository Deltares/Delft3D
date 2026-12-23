#pragma once

#include <algorithm>
#include <cctype>
#include <ranges>
#include <string>
#include <string_view>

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

} // namespace ini
