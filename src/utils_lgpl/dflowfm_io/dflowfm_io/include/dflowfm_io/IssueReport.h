#pragma once

#include <format>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <vector>

namespace dflowfm_io
{

    /// @brief Severity level of a reported issue.
    enum class Severity
    {
        Debug,
        Info,
        Warning,
        Error
    };

    /// @brief A single diagnostic issue.
    struct Issue
    {
        Severity severity;              ///< Severity level of the issue.
        std::string message;            ///< Human-readable description of the issue.
        std::optional<int> line_number; ///< Line number in the source file where the issue occurred, if known.
    };

    /// @brief Collects diagnostic issues produced during parsing or validation.
    ///
    /// Issues are stored sorted by line number. Issues without a line number are placed before
    /// those with one. Multiple issues at the same line number are ordered by insertion order.
    class IssueReport
    {
    public:
        /// @brief Adds an issue without a line number.
        /// @tparam level Severity level of the issue.
        /// @tparam Args Types of the format arguments.
        /// @param fmt A std::format-compatible format string.
        /// @param args Arguments to substitute into the format string.
        template <Severity level, typename... Args>
        void add(std::format_string<Args...> fmt, Args&&... args)
        {
            addIssue(level, std::nullopt, std::format(fmt, std::forward<Args>(args)...));
        }

        /// @brief Adds an issue associated with a specific source line.
        /// @tparam level Severity level of the issue.
        /// @tparam Args Types of the format arguments.
        /// @param line_number 1-based line number in the source file.
        /// @param fmt A std::format-compatible format string.
        /// @param args Arguments to substitute into the format string.
        template <Severity level, typename... Args>
        void add(int line_number, std::format_string<Args...> fmt, Args&&... args)
        {
            addIssue(level, line_number, std::format(fmt, std::forward<Args>(args)...));
        }

        /// @brief Formats all issues into a human-readable multi-line string.
        /// @details Each issue is rendered on its own line as:
        ///          - `"<Severity>: <message>\n"` when no line number is present, or
        ///          - `"<Severity> on line <n>: <message>\n"` when a line number is present.
        ///          Issues are ordered by line number (issues without a line number first).
        /// @param min_severity Only issues with a severity greater than or equal to this value are
        ///                    included. Defaults to @ref Severity::Debug (includes all issues).
        /// @return A string containing all formatted issues, or an empty string if there are none.
        std::string format(Severity min_severity = Severity::Debug) const;

        /// @brief Returns the recorded issues in sorted order.
        std::span<const Issue> getIssues() const;

    private:
        std::vector<Issue> issues_;

        void addIssue(Severity severity, std::optional<int> line_number, std::string message);
    };

} // namespace dflowfm_io
