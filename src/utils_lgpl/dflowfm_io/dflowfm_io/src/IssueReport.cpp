#include <algorithm>
#include <sstream>

#include <dflowfm_io/IssueReport.h>

namespace dflowfm_io
{
    void IssueReport::addIssue(Severity severity, std::optional<int> line_number, std::string message)
    {
        auto it = std::upper_bound(
            issues_.begin(), issues_.end(), line_number,
            [](const std::optional<int>& line, const Issue& issue) { return line < issue.line_number; });
        issues_.emplace(it, severity, std::move(message), line_number);
    }

    std::span<const Issue> IssueReport::getIssues() const { return issues_; }

    std::string IssueReport::format(Severity min_severity) const
    {
        std::ostringstream oss;
        for (const auto& issue : issues_)
        {
            if (issue.severity < min_severity)
            {
                continue;
            }

            std::string severity_str;
            switch (issue.severity)
            {
                case Severity::Debug:
                    severity_str = "Debug";
                    break;
                case Severity::Info:
                    severity_str = "Info";
                    break;
                case Severity::Warning:
                    severity_str = "Warning";
                    break;
                case Severity::Error:
                    severity_str = "Error";
                    break;
            }

            if (issue.line_number)
            {
                oss << std::format("{} on line {}: {}\n", severity_str, *issue.line_number, issue.message);
            }
            else
            {
                oss << std::format("{}: {}\n", severity_str, issue.message);
            }
        }

        return std::move(oss).str();
    }

} // namespace dflowfm_io
