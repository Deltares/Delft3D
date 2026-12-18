#include <gtest/gtest.h>
#include <string>

#include <dflowfm_io/IssueReport.h>

namespace dflowfm_io::test
{

    // -------------------------------------------------------------------------
    // Constructor
    // -------------------------------------------------------------------------

    TEST(IssueReportTest, DefaultConstructed_IsEmpty)
    {
        IssueReport report;

        EXPECT_TRUE(report.getIssues().empty());
    }

    TEST(IssueReportTest, DefaultConstructed_FormatReturnsEmptyString)
    {
        IssueReport report;

        EXPECT_EQ(report.format(), "");
    }

    // -------------------------------------------------------------------------
    // Add<Severity::Error> (no line number)
    // -------------------------------------------------------------------------

    TEST(IssueReportTest, AddError_AddsOneIssue)
    {
        IssueReport report;

        report.add<Severity::Error>("An error occurred");

        EXPECT_EQ(report.getIssues().size(), 1);
    }

    TEST(IssueReportTest, AddError_IssueHasErroreverity)
    {
        IssueReport report;

        report.add<Severity::Error>("An error occurred");

        EXPECT_EQ(report.getIssues()[0].severity, Severity::Error);
    }

    TEST(IssueReportTest, AddError_IssueHasCorrectMessage)
    {
        IssueReport report;

        report.add<Severity::Error>("An error occurred");

        EXPECT_EQ(report.getIssues()[0].message, "An error occurred");
    }

    TEST(IssueReportTest, AddError_IssueHasNoLineNumber)
    {
        IssueReport report;

        report.add<Severity::Error>("An error occurred");

        EXPECT_FALSE(report.getIssues()[0].line_number.has_value());
    }

    TEST(IssueReportTest, AddError_WithFormatArgs_FormatsMessage)
    {
        IssueReport report;

        report.add<Severity::Error>("Error code: {}", 42);

        EXPECT_EQ(report.getIssues()[0].message, "Error code: 42");
    }

    // -------------------------------------------------------------------------
    // Add<Severity::Warning> (no line number)
    // -------------------------------------------------------------------------

    TEST(IssueReportTest, AddWarning_AddsOneIssue)
    {
        IssueReport report;

        report.add<Severity::Warning>("A warning occurred");

        EXPECT_EQ(report.getIssues().size(), 1);
    }

    TEST(IssueReportTest, AddWarning_IssueHasWarningeverity)
    {
        IssueReport report;

        report.add<Severity::Warning>("A warning occurred");

        EXPECT_EQ(report.getIssues()[0].severity, Severity::Warning);
    }

    TEST(IssueReportTest, AddWarning_IssueHasCorrectMessage)
    {
        IssueReport report;

        report.add<Severity::Warning>("A warning occurred");

        EXPECT_EQ(report.getIssues()[0].message, "A warning occurred");
    }

    TEST(IssueReportTest, AddWarning_IssueHasNoLineNumber)
    {
        IssueReport report;

        report.add<Severity::Warning>("A warning occurred");

        EXPECT_FALSE(report.getIssues()[0].line_number.has_value());
    }

    TEST(IssueReportTest, AddWarning_WithFormatArgs_FormatsMessage)
    {
        IssueReport report;

        report.add<Severity::Warning>("Warning on field: {}", "fieldName");

        EXPECT_EQ(report.getIssues()[0].message, "Warning on field: fieldName");
    }

    // -------------------------------------------------------------------------
    // Add<Severity::Info> (no line number)
    // -------------------------------------------------------------------------

    TEST(IssueReportTest, AddInfo_AddsOneIssue)
    {
        IssueReport report;

        report.add<Severity::Info>("An info message");

        EXPECT_EQ(report.getIssues().size(), 1);
    }

    TEST(IssueReportTest, AddInfo_IssueHasInfoeverity)
    {
        IssueReport report;

        report.add<Severity::Info>("An info message");

        EXPECT_EQ(report.getIssues()[0].severity, Severity::Info);
    }

    TEST(IssueReportTest, AddInfo_IssueHasCorrectMessage)
    {
        IssueReport report;

        report.add<Severity::Info>("An info message");

        EXPECT_EQ(report.getIssues()[0].message, "An info message");
    }

    TEST(IssueReportTest, AddInfo_IssueHasNoLineNumber)
    {
        IssueReport report;

        report.add<Severity::Info>("An info message");

        EXPECT_FALSE(report.getIssues()[0].line_number.has_value());
    }

    TEST(IssueReportTest, AddInfo_WithFormatArgs_FormatsMessage)
    {
        IssueReport report;

        report.add<Severity::Info>("Processed {} items", 5);

        EXPECT_EQ(report.getIssues()[0].message, "Processed 5 items");
    }

    // -------------------------------------------------------------------------
    // Add<Severity::Debug> (no line number)
    // -------------------------------------------------------------------------

    TEST(IssueReportTest, AddDebug_AddsOneIssue)
    {
        IssueReport report;

        report.add<Severity::Debug>("A debug message");

        EXPECT_EQ(report.getIssues().size(), 1);
    }

    TEST(IssueReportTest, AddDebug_IssueHasDebugeverity)
    {
        IssueReport report;

        report.add<Severity::Debug>("A debug message");

        EXPECT_EQ(report.getIssues()[0].severity, Severity::Debug);
    }

    TEST(IssueReportTest, AddDebug_IssueHasCorrectMessage)
    {
        IssueReport report;

        report.add<Severity::Debug>("A debug message");

        EXPECT_EQ(report.getIssues()[0].message, "A debug message");
    }

    TEST(IssueReportTest, AddDebug_IssueHasNoLineNumber)
    {
        IssueReport report;

        report.add<Severity::Debug>("A debug message");

        EXPECT_FALSE(report.getIssues()[0].line_number.has_value());
    }

    TEST(IssueReportTest, AddDebug_WithFormatArgs_FormatsMessage)
    {
        IssueReport report;

        report.add<Severity::Debug>("Debug value: {}", 7);

        EXPECT_EQ(report.getIssues()[0].message, "Debug value: 7");
    }

    // -------------------------------------------------------------------------
    // Add<Severity::Error> (with line number)
    // -------------------------------------------------------------------------

    TEST(IssueReportTest, AddError_WithLineNumber_IssueHasLineNumber)
    {
        IssueReport report;

        report.add<Severity::Error>(10, "An error occurred");

        ASSERT_TRUE(report.getIssues()[0].line_number.has_value());
        EXPECT_EQ(*report.getIssues()[0].line_number, 10);
    }

    TEST(IssueReportTest, AddError_WithLineNumber_IssueHasErroreverity)
    {
        IssueReport report;

        report.add<Severity::Error>(10, "An error occurred");

        EXPECT_EQ(report.getIssues()[0].severity, Severity::Error);
    }

    TEST(IssueReportTest, AddError_WithLineNumberAndFormatArgs_FormatsMessage)
    {
        IssueReport report;

        report.add<Severity::Error>(10, "Error code: {}", 42);

        EXPECT_EQ(report.getIssues()[0].message, "Error code: 42");
    }

    // -------------------------------------------------------------------------
    // Add<Severity::Warning> (with line number)
    // -------------------------------------------------------------------------

    TEST(IssueReportTest, AddWarning_WithLineNumber_IssueHasLineNumber)
    {
        IssueReport report;

        report.add<Severity::Warning>(20, "A warning occurred");

        ASSERT_TRUE(report.getIssues()[0].line_number.has_value());
        EXPECT_EQ(*report.getIssues()[0].line_number, 20);
    }

    TEST(IssueReportTest, AddWarning_WithLineNumber_IssueHasWarningeverity)
    {
        IssueReport report;

        report.add<Severity::Warning>(20, "A warning occurred");

        EXPECT_EQ(report.getIssues()[0].severity, Severity::Warning);
    }

    TEST(IssueReportTest, AddWarning_WithLineNumberAndFormatArgs_FormatsMessage)
    {
        IssueReport report;

        report.add<Severity::Warning>(20, "Warning on field: {}", "fieldName");

        EXPECT_EQ(report.getIssues()[0].message, "Warning on field: fieldName");
    }

    // -------------------------------------------------------------------------
    // Add<Severity::Info> (with line number)
    // -------------------------------------------------------------------------

    TEST(IssueReportTest, AddInfo_WithLineNumber_IssueHasLineNumber)
    {
        IssueReport report;

        report.add<Severity::Info>(30, "An info message");

        ASSERT_TRUE(report.getIssues()[0].line_number.has_value());
        EXPECT_EQ(*report.getIssues()[0].line_number, 30);
    }

    TEST(IssueReportTest, AddInfo_WithLineNumber_IssueHasInfoeverity)
    {
        IssueReport report;

        report.add<Severity::Info>(30, "An info message");

        EXPECT_EQ(report.getIssues()[0].severity, Severity::Info);
    }

    TEST(IssueReportTest, AddInfo_WithLineNumberAndFormatArgs_FormatsMessage)
    {
        IssueReport report;

        report.add<Severity::Info>(30, "Processed {} items", 5);

        EXPECT_EQ(report.getIssues()[0].message, "Processed 5 items");
    }

    // -------------------------------------------------------------------------
    // Add<Severity::Debug> (with line number)
    // -------------------------------------------------------------------------

    TEST(IssueReportTest, AddDebug_WithLineNumber_IssueHasLineNumber)
    {
        IssueReport report;

        report.add<Severity::Debug>(40, "A debug message");

        ASSERT_TRUE(report.getIssues()[0].line_number.has_value());
        EXPECT_EQ(*report.getIssues()[0].line_number, 40);
    }

    TEST(IssueReportTest, AddDebug_WithLineNumber_IssueHasDebugeverity)
    {
        IssueReport report;

        report.add<Severity::Debug>(40, "A debug message");

        EXPECT_EQ(report.getIssues()[0].severity, Severity::Debug);
    }

    TEST(IssueReportTest, AddDebug_WithLineNumberAndFormatArgs_FormatsMessage)
    {
        IssueReport report;

        report.add<Severity::Debug>(40, "Debug value: {}", 7);

        EXPECT_EQ(report.getIssues()[0].message, "Debug value: 7");
    }

    // -------------------------------------------------------------------------
    // Sorting by line number
    // -------------------------------------------------------------------------

    TEST(IssueReportTest, AddIssues_WithLineNumbers_SortedByLineNumber)
    {
        IssueReport report;

        report.add<Severity::Error>(30, "Error at 30");
        report.add<Severity::Warning>(10, "Warning at 10");
        report.add<Severity::Info>(20, "Info at 20");

        ASSERT_EQ(report.getIssues().size(), 3);
        EXPECT_EQ(*report.getIssues()[0].line_number, 10);
        EXPECT_EQ(*report.getIssues()[1].line_number, 20);
        EXPECT_EQ(*report.getIssues()[2].line_number, 30);
    }

    TEST(IssueReportTest, AddIssues_WithAndWithoutLineNumbers_IssuesWithoutLineNumberComeFirst)
    {
        IssueReport report;

        report.add<Severity::Error>(5, "Error at 5");
        report.add<Severity::Warning>("Warning without line");

        ASSERT_EQ(report.getIssues().size(), 2);
        EXPECT_FALSE(report.getIssues()[0].line_number.has_value());
        EXPECT_TRUE(report.getIssues()[1].line_number.has_value());
    }

    TEST(IssueReportTest, AddIssues_MutlipleWithSameLineNumber_PreservesInsertionOrder)
    {
        IssueReport report;

        report.add<Severity::Error>(10, "First error");
        report.add<Severity::Warning>(10, "Second warning");
        report.add<Severity::Info>(10, "Third info");

        ASSERT_EQ(report.getIssues().size(), 3);
        EXPECT_EQ(report.getIssues()[0].message, "First error");
        EXPECT_EQ(report.getIssues()[1].message, "Second warning");
        EXPECT_EQ(report.getIssues()[2].message, "Third info");
    }

    TEST(IssueReportTest, AddIssues_MultipleWithoutLineNumbers_PreservesInsertionOrder)
    {
        IssueReport report;

        report.add<Severity::Error>("First error");
        report.add<Severity::Warning>("Second warning");
        report.add<Severity::Info>("Third info");

        ASSERT_EQ(report.getIssues().size(), 3);
        EXPECT_EQ(report.getIssues()[0].message, "First error");
        EXPECT_EQ(report.getIssues()[1].message, "Second warning");
        EXPECT_EQ(report.getIssues()[2].message, "Third info");
    }

    // -------------------------------------------------------------------------
    // Format
    // -------------------------------------------------------------------------

    TEST(IssueReportTest, Format_SingleErrorWithoutLineNumber_ReturnsFormattedString)
    {
        IssueReport report;
        report.add<Severity::Error>("Something went wrong");

        const std::string result = report.format();

        EXPECT_EQ(result, "Error: Something went wrong\n");
    }

    TEST(IssueReportTest, Format_SingleWarningWithoutLineNumber_ReturnsFormattedString)
    {
        IssueReport report;
        report.add<Severity::Warning>("Something is suspicious");

        const std::string result = report.format();

        EXPECT_EQ(result, "Warning: Something is suspicious\n");
    }

    TEST(IssueReportTest, Format_SingleInfoWithoutLineNumber_ReturnsFormattedString)
    {
        IssueReport report;
        report.add<Severity::Info>("Something happened");

        const std::string result = report.format();

        EXPECT_EQ(result, "Info: Something happened\n");
    }

    TEST(IssueReportTest, Format_SingleDebugWithoutLineNumber_ReturnsFormattedString)
    {
        IssueReport report;
        report.add<Severity::Debug>("Some detail");

        const std::string result = report.format();

        EXPECT_EQ(result, "Debug: Some detail\n");
    }

    TEST(IssueReportTest, Format_SingleErrorWithLineNumber_ReturnsFormattedStringWithLineNumber)
    {
        IssueReport report;
        report.add<Severity::Error>(42, "Something went wrong");

        const std::string result = report.format();

        EXPECT_EQ(result, "Error on line 42: Something went wrong\n");
    }

    TEST(IssueReportTest, Format_SingleWarningWithLineNumber_ReturnsFormattedStringWithLineNumber)
    {
        IssueReport report;
        report.add<Severity::Warning>(25, "Something is suspicious");

        const std::string result = report.format();

        EXPECT_EQ(result, "Warning on line 25: Something is suspicious\n");
    }

    TEST(IssueReportTest, Format_SingleInfoWithLineNumber_ReturnsFormattedStringWithLineNumber)
    {
        IssueReport report;
        report.add<Severity::Info>(30, "Something happened");

        const std::string result = report.format();

        EXPECT_EQ(result, "Info on line 30: Something happened\n");
    }

    TEST(IssueReportTest, Format_SingleDebugWithLineNumber_ReturnsFormattedStringWithLineNumber)
    {
        IssueReport report;
        report.add<Severity::Debug>(15, "Some detail");

        const std::string result = report.format();

        EXPECT_EQ(result, "Debug on line 15: Some detail\n");
    }

    TEST(IssueReportTest, Format_MultipleIssues_ReturnsAllFormattedLines)
    {
        IssueReport report;
        report.add<Severity::Error>("An error");
        report.add<Severity::Warning>(5, "A warning");

        const std::string result = report.format();

        EXPECT_EQ(result, "Error: An error\nWarning on line 5: A warning\n");
    }

    // -------------------------------------------------------------------------
    // Format (minSeverity)
    // -------------------------------------------------------------------------

    TEST(IssueReportTest, Format_MinSeverityDebug_IncludesAllIssues)
    {
        IssueReport report;
        report.add<Severity::Debug>("A debug");
        report.add<Severity::Info>("An info");
        report.add<Severity::Warning>("A warning");
        report.add<Severity::Error>("An error");

        const std::string result = report.format(Severity::Debug);

        EXPECT_EQ(result,
                  "Debug: A debug\n"
                  "Info: An info\n"
                  "Warning: A warning\n"
                  "Error: An error\n");
    }

    TEST(IssueReportTest, Format_MinSeverityInfo_ExcludesDebug)
    {
        IssueReport report;
        report.add<Severity::Debug>("A debug");
        report.add<Severity::Info>("An info");
        report.add<Severity::Warning>("A warning");
        report.add<Severity::Error>("An error");

        const std::string result = report.format(Severity::Info);

        EXPECT_EQ(result,
                  "Info: An info\n"
                  "Warning: A warning\n"
                  "Error: An error\n");
    }

    TEST(IssueReportTest, Format_MinSeverityWarning_ExcludesDebugAndInfo)
    {
        IssueReport report;
        report.add<Severity::Debug>("A debug");
        report.add<Severity::Info>("An info");
        report.add<Severity::Warning>("A warning");
        report.add<Severity::Error>("An error");

        const std::string result = report.format(Severity::Warning);

        EXPECT_EQ(result,
                  "Warning: A warning\n"
                  "Error: An error\n");
    }

    TEST(IssueReportTest, Format_MinSeverityError_IncludesOnlyErrors)
    {
        IssueReport report;
        report.add<Severity::Debug>("A debug");
        report.add<Severity::Info>("An info");
        report.add<Severity::Warning>("A warning");
        report.add<Severity::Error>("An error");

        const std::string result = report.format(Severity::Error);

        EXPECT_EQ(result, "Error: An error\n");
    }

    TEST(IssueReportTest, Format_MinSeverityExcludesAll_ReturnsEmptyString)
    {
        IssueReport report;
        report.add<Severity::Debug>("A debug");
        report.add<Severity::Info>("An info");

        const std::string result = report.format(Severity::Warning);

        EXPECT_EQ(result, "");
    }

    TEST(IssueReportTest, GetIssues_ReturnsRecordedIssues)
    {
        IssueReport report;
        report.add<Severity::Error>("Error");
        report.add<Severity::Warning>("Warning");
        report.add<Severity::Info>("Info");

        const auto issues = report.getIssues();

        ASSERT_EQ(issues.size(), 3);
        EXPECT_EQ(issues[0].message, "Error");
        EXPECT_EQ(issues[1].message, "Warning");
        EXPECT_EQ(issues[2].message, "Info");
    }

} // namespace dflowfm_io::test
