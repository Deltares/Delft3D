#include "ini/IniValueConversion.h"
#include "StringUtils.h"

#include <ctime>
#include <format>
#include <iomanip>
#include <locale>
#include <sstream>
#include <stdexcept>
#include <unordered_map>

namespace ini::conversion
{
    namespace
    {
        const char* getTimePointFormatString(TimePointFormat format)
        {
            switch (format)
            {
                case TimePointFormat::IsoDateTime:
                    return "%Y-%m-%d %H:%M:%S";
                case TimePointFormat::SlashDateTime:
                    return "%Y/%m/%d %H:%M:%S";
                case TimePointFormat::IsoDate:
                    return "%Y-%m-%d";
                case TimePointFormat::SlashDate:
                    return "%Y/%m/%d";
                case TimePointFormat::CompactDateTime:
                    return "%Y%m%d%H%M%S";
                case TimePointFormat::CompactDateOnly:
                    return "%Y%m%d";
            }

            throw std::invalid_argument("Unknown TimePointFormat.");
        }

        template <typename T, typename Converter>
        std::string joinValues(const std::vector<T>& values, char separator, Converter&& converter)
        {
            std::ostringstream oss;
            for (std::size_t i = 0; i < values.size(); ++i)
            {
                if (i > 0)
                {
                    oss << separator;
                }
                oss << converter(values[i]);
            }

            return oss.str();
        }

        template <typename T, typename Converter>
        std::vector<T> splitValues(std::string_view value, std::string_view separators, Converter&& converter,
                                   bool parse_quotes = false)
        {
            std::vector<T> result;

            // Multi-line values are always split on line breaks, in addition to the specified separators.
            const auto all_separators = std::string(separators) + "\r\n";
            auto items = parse_quotes ? splitQuoted(value, all_separators) : split(value, all_separators);
            result.reserve(items.size());

            for (auto& item : items)
            {
                item = trim(std::move(item));
                if (!item.empty())
                {
                    result.push_back(converter(item));
                }
            }

            return result;
        }

        template <typename T>
        T parseNumber(const std::string& value)
        {
            T result{};
            std::istringstream iss(value);
            iss.imbue(std::locale::classic());
            char remaining;
            if (!(iss >> result) || (iss >> remaining))
            {
                throw std::invalid_argument("String '" + value + "' could not be converted to the target type.");
            }

            return result;
        }

        double parseDouble(std::string_view value)
        {
            std::string normalized = trim(std::string(value));

            const std::size_t pos = normalized.find_first_of("dD");
            if (pos != std::string::npos)
            {
                normalized[pos] = 'e';
            }

            return parseNumber<double>(normalized);
        }

        std::string formatDouble(double value, FloatFormat format)
        {
            switch (format)
            {
                case FloatFormat::Fixed:
                    return std::format("{:f}", value);
                case FloatFormat::Scientific:
                    return std::format("{:e}", value);
                case FloatFormat::General:
                default: {
                    std::string result = std::format("{}", value);
                    if (result.find('.') == std::string::npos &&
                        result.find('e') == std::string::npos &&
                        result.find('E') == std::string::npos)
                    {
                        result += ".0";
                    }

                    return result;
                }
            }
        }

        std::string formatBool(bool value, BoolFormat format)
        {
            switch (format)
            {
                case BoolFormat::ZeroOne:
                    return value ? "1" : "0";
                case BoolFormat::YesNo:
                    return value ? "yes" : "no";
                case BoolFormat::TrueFalse:
                default:
                    return value ? "True" : "False";
            }
        }

        bool parseBool(std::string_view value)
        {
            static const std::unordered_map<std::string, bool> mappings = {
                {"true", true}, {"false", false}, {"yes", true}, {"no", false}, {"1", true}, {"0", false},
            };

            const std::string lower = ini::tolower(trim(std::string(value)));

            const auto it = mappings.find(lower);
            if (it != mappings.end())
            {
                return it->second;
            }

            throw std::invalid_argument(std::format("String '{}' was not recognized as a valid boolean.", value));
        }

        std::string formatTimePoint(std::chrono::system_clock::time_point value, TimePointFormat format)
        {
            auto truncated = std::chrono::floor<std::chrono::seconds>(value);
            return std::vformat("{:" + std::string(getTimePointFormatString(format)) + "}",
                                std::make_format_args(truncated));
        }

        std::chrono::system_clock::time_point parseTimePoint(std::string_view value, TimePointFormat format)
        {
            const bool has_time = format == TimePointFormat::IsoDateTime || format == TimePointFormat::SlashDateTime ||
                                  format == TimePointFormat::CompactDateTime;

            std::tm fields{};
            fields.tm_sec = has_time ? -1 : 0;
            std::istringstream iss(trim(std::string(value)));
            iss.imbue(std::locale::classic());
            if (iss >> std::get_time(&fields, getTimePointFormatString(format)))
            {
                const std::chrono::year_month_day date{std::chrono::year{fields.tm_year + 1900},
                                                       std::chrono::month{static_cast<unsigned>(fields.tm_mon + 1)},
                                                       std::chrono::day{static_cast<unsigned>(fields.tm_mday)}};
                char remaining;
                if (date.ok() && fields.tm_sec >= 0 && !(iss >> remaining))
                {
                    const auto seconds = std::chrono::sys_days{date} + std::chrono::hours{fields.tm_hour} +
                                         std::chrono::minutes{fields.tm_min} + std::chrono::seconds{fields.tm_sec};
                    const auto minimum =
                        std::chrono::ceil<std::chrono::seconds>(std::chrono::system_clock::time_point::min());
                    const auto maximum =
                        std::chrono::floor<std::chrono::seconds>(std::chrono::system_clock::time_point::max());
                    if (seconds >= minimum && seconds <= maximum)
                    {
                        return std::chrono::time_point_cast<std::chrono::system_clock::time_point::duration>(seconds);
                    }
                }
            }

            throw std::invalid_argument(std::format("String '{}' was not recognized as a valid date/time.", value));
        }

        std::string quotePath(const std::filesystem::path& value, char separator)
        {
            const auto path_string = value.string();
            if (path_string.find(separator) == std::string::npos) return path_string;

            if (path_string.find('"') == std::string::npos) return std::format("\"{}\"", path_string);
            if (path_string.find('\'') == std::string::npos) return std::format("'{}'", path_string);
            throw std::invalid_argument("Cannot quote a path containing both single and double quotes.");
        }

    } // namespace

    template <>
    std::string toString<bool>(const bool& value)
    {
        return formatBool(value, BoolFormat::TrueFalse);
    }

    template <>
    std::string toString<bool>(const bool& value, BoolFormat format)
    {
        return formatBool(value, format);
    }

    template <>
    std::string toString<int>(const int& value)
    {
        return std::format("{}", value);
    }

    template <>
    std::string toString<double>(const double& value)
    {
        return formatDouble(value, FloatFormat::General);
    }

    template <>
    std::string toString<double>(const double& value, FloatFormat format)
    {
        return formatDouble(value, format);
    }

    template <>
    std::string toString<std::chrono::system_clock::time_point>(const std::chrono::system_clock::time_point& value)
    {
        return formatTimePoint(value, TimePointFormat::CompactDateTime);
    }

    template <>
    std::string toString<std::chrono::system_clock::time_point>(const std::chrono::system_clock::time_point& value,
                                                                TimePointFormat format)
    {
        return formatTimePoint(value, format);
    }

    template <>
    std::string toString<std::filesystem::path>(const std::filesystem::path& value)
    {
        return value.string();
    }

    template <>
    std::string toString<std::string>(const std::string& value)
    {
        return value;
    }

    template <>
    bool fromString<bool>(std::string_view value)
    {
        return parseBool(value);
    }

    template <>
    int fromString<int>(std::string_view value)
    {
        return parseNumber<int>(trim(std::string(value)));
    }

    template <>
    double fromString<double>(std::string_view value)
    {
        return parseDouble(value);
    }

    template <>
    std::chrono::system_clock::time_point fromString<std::chrono::system_clock::time_point>(std::string_view value)
    {
        return parseTimePoint(value, TimePointFormat::CompactDateTime);
    }

    template <>
    std::chrono::system_clock::time_point fromString<std::chrono::system_clock::time_point>(std::string_view value,
                                                                                            TimePointFormat format)
    {
        return parseTimePoint(value, format);
    }

    template <>
    std::filesystem::path fromString<std::filesystem::path>(std::string_view value)
    {
        return std::filesystem::path(trim(std::string(value)));
    }

    template <>
    std::string fromString<std::string>(std::string_view value)
    {
        return trim(std::string(value));
    }

    template <>
    std::string toListString<bool>(const std::vector<bool>& values, char separator)
    {
        return joinValues(values, separator, [](bool value) { return toString<bool>(value); });
    }

    template <>
    std::string toListString<bool>(const std::vector<bool>& values, char separator, BoolFormat format)
    {
        return joinValues(values, separator, [format](bool value) { return toString<bool>(value, format); });
    }

    template <>
    std::string toListString<int>(const std::vector<int>& values, char separator)
    {
        return joinValues(values, separator, [](int value) { return toString<int>(value); });
    }

    template <>
    std::string toListString<double>(const std::vector<double>& values, char separator)
    {
        return joinValues(values, separator, [](double value) { return toString<double>(value); });
    }

    template <>
    std::string toListString<double>(const std::vector<double>& values, char separator, FloatFormat format)
    {
        return joinValues(values, separator, [format](double value) { return toString<double>(value, format); });
    }

    template <>
    std::string toListString<std::chrono::system_clock::time_point>(
        const std::vector<std::chrono::system_clock::time_point>& values, char separator)
    {
        return joinValues(values, separator, [](const std::chrono::system_clock::time_point& value) {
            return toString<std::chrono::system_clock::time_point>(value);
        });
    }

    template <>
    std::string toListString<std::chrono::system_clock::time_point>(
        const std::vector<std::chrono::system_clock::time_point>& values, char separator, TimePointFormat format)
    {
        return joinValues(values, separator, [format](const std::chrono::system_clock::time_point& value) {
            return toString<std::chrono::system_clock::time_point>(value, format);
        });
    }

    template <>
    std::string toListString<std::filesystem::path>(const std::vector<std::filesystem::path>& values, char separator)
    {
        return joinValues(values, separator,
                          [separator](const std::filesystem::path& value) { return quotePath(value, separator); });
    }

    template <>
    std::string toListString<std::string>(const std::vector<std::string>& values, char separator)
    {
        return joinValues(values, separator, [](const std::string& value) { return toString<std::string>(value); });
    }

    template <>
    std::vector<bool> fromListString<bool>(std::string_view value, std::string_view separators)
    {
        return splitValues<bool>(value, separators, [](const std::string& item) { return fromString<bool>(item); });
    }

    template <>
    std::vector<int> fromListString<int>(std::string_view value, std::string_view separators)
    {
        return splitValues<int>(value, separators, [](const std::string& item) { return fromString<int>(item); });
    }

    template <>
    std::vector<double> fromListString<double>(std::string_view value, std::string_view separators)
    {
        return splitValues<double>(value, separators, [](const std::string& item) { return fromString<double>(item); });
    }

    template <>
    std::vector<std::chrono::system_clock::time_point> fromListString<std::chrono::system_clock::time_point>(
        std::string_view value, std::string_view separators)
    {
        return splitValues<std::chrono::system_clock::time_point>(value, separators, [](const std::string& item) {
            return fromString<std::chrono::system_clock::time_point>(item);
        });
    }

    template <>
    std::vector<std::chrono::system_clock::time_point> fromListString<std::chrono::system_clock::time_point>(
        std::string_view value, std::string_view separators, TimePointFormat format)
    {
        return splitValues<std::chrono::system_clock::time_point>(value, separators, [format](const std::string& item) {
            return fromString<std::chrono::system_clock::time_point>(item, format);
        });
    }

    template <>
    std::vector<std::filesystem::path> fromListString<std::filesystem::path>(std::string_view value,
                                                                             std::string_view separators)
    {
        return splitValues<std::filesystem::path>(
            value, separators, [](const std::string& item) { return fromString<std::filesystem::path>(item); }, true);
    }

    template <>
    std::vector<std::string> fromListString<std::string>(std::string_view value, std::string_view separators)
    {
        return splitValues<std::string>(value, separators,
                                        [](const std::string& item) { return fromString<std::string>(item); });
    }

} // namespace ini::conversion
