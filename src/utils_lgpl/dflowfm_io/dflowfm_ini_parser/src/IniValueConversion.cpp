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
    using path = std::filesystem::path;
    using time_point = std::chrono::system_clock::time_point;

    namespace
    {
        const char* GetTimePointFormatString(TimePointFormat format)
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
        std::string JoinValues(const std::vector<T>& values, char separator, Converter&& converter)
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
        std::vector<T> SplitValues(std::string_view value, std::string_view separators, Converter&& converter,
                                   bool parseQuotes = false)
        {
            std::vector<T> result;
            
            // Multi-line values are always split on line breaks, in addition to the specified separators.
            const auto allSeparators = std::string(separators) + "\r\n";
            auto items = parseQuotes ? split_quoted(value, allSeparators) : split(value, allSeparators);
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
        T ParseNumber(const std::string& value)
        {
            T result{};
            std::istringstream iss(value);
            iss.imbue(std::locale::classic());
            char remaining;
            if (!(iss >> result) || (iss >> remaining))
            {
                throw std::invalid_argument(
                    "String '" + value + "' could not be converted to the target type.");
            }

            return result;
        }

        double ParseDouble(std::string_view value)
        {
            std::string normalized = trim(std::string(value));

            const std::size_t pos = normalized.find_first_of("dD");
            if (pos != std::string::npos)
            {
                normalized[pos] = 'e';
            }

            return ParseNumber<double>(normalized);
        }

        std::string FormatDouble(double value, FloatFormat format)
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

        std::string FormatBool(bool value, BoolFormat format)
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

        bool ParseBool(std::string_view value)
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

        std::string FormatTimePoint(time_point value, TimePointFormat format)
        {
            auto truncated = std::chrono::floor<std::chrono::seconds>(value);
            return std::vformat("{:" + std::string(GetTimePointFormatString(format)) + "}",
                                std::make_format_args(truncated));
        }

        time_point ParseTimePoint(std::string_view value, TimePointFormat format)
        {
            const bool hasTime = format == TimePointFormat::IsoDateTime ||
                                 format == TimePointFormat::SlashDateTime ||
                                 format == TimePointFormat::CompactDateTime;

            std::tm fields{};
            fields.tm_sec = hasTime ? -1 : 0;
            std::istringstream iss(trim(std::string(value)));
            iss.imbue(std::locale::classic());
            if (iss >> std::get_time(&fields, GetTimePointFormatString(format)))
            {
                const std::chrono::year_month_day date{
                    std::chrono::year{fields.tm_year + 1900},
                    std::chrono::month{static_cast<unsigned>(fields.tm_mon + 1)},
                    std::chrono::day{static_cast<unsigned>(fields.tm_mday)}};
                char remaining;
                if (date.ok() && fields.tm_sec >= 0 && !(iss >> remaining))
                {
                    const auto seconds = std::chrono::sys_days{date} +
                                         std::chrono::hours{fields.tm_hour} +
                                         std::chrono::minutes{fields.tm_min} +
                                         std::chrono::seconds{fields.tm_sec};
                    const auto minimum = std::chrono::ceil<std::chrono::seconds>(time_point::min());
                    const auto maximum = std::chrono::floor<std::chrono::seconds>(time_point::max());
                    if (seconds >= minimum && seconds <= maximum)
                    {
                        return std::chrono::time_point_cast<time_point::duration>(seconds);
                    }
                }
            }

            throw std::invalid_argument(std::format("String '{}' was not recognized as a valid date/time.", value));
        }

        std::string QuotePath(const path& value, char separator)
        {
            const auto pathString = value.string();
            if (pathString.find(separator) == std::string::npos) return pathString;

            if (pathString.find('"') == std::string::npos) return std::format("\"{}\"", pathString);
            if (pathString.find('\'') == std::string::npos) return std::format("'{}'", pathString);
            throw std::invalid_argument("Cannot quote a path containing both single and double quotes.");
        }


    } // namespace

    template <>
    std::string ToString<bool>(const bool& value)
    {
        return FormatBool(value, BoolFormat::TrueFalse);
    }

    template <>
    std::string ToString<bool>(const bool& value, BoolFormat format)
    {
        return FormatBool(value, format);
    }

    template <>
    std::string ToString<int>(const int& value)
    {
        return std::format("{}", value);
    }

    template <>
    std::string ToString<double>(const double& value)
    {
        return FormatDouble(value, FloatFormat::General);
    }

    template <>
    std::string ToString<double>(const double& value, FloatFormat format)
    {
        return FormatDouble(value, format);
    }

    template <>
    std::string ToString<time_point>(const time_point& value)
    {
        return FormatTimePoint(value, TimePointFormat::CompactDateTime);
    }

    template <>
    std::string ToString<time_point>(const time_point& value, TimePointFormat format)
    {
        return FormatTimePoint(value, format);
    }

    template <>
    std::string ToString<path>(const path& value)
    {
        return value.string();
    }

    template <>
    std::string ToString<std::string>(const std::string& value)
    {
        return value;
    }

    template <>
    bool FromString<bool>(std::string_view value)
    {
        return ParseBool(value);
    }

    template <>
    int FromString<int>(std::string_view value)
    {
        return ParseNumber<int>(trim(std::string(value)));
    }

    template <>
    double FromString<double>(std::string_view value)
    {
        return ParseDouble(value);
    }

    template <>
    time_point FromString<time_point>(std::string_view value)
    {
        return ParseTimePoint(value, TimePointFormat::CompactDateTime);
    }

    template <>
    time_point FromString<time_point>(std::string_view value, TimePointFormat format)
    {
        return ParseTimePoint(value, format);
    }

    template <>
    path FromString<path>(std::string_view value)
    {
        return path(trim(std::string(value)));
    }

    template <>
    std::string FromString<std::string>(std::string_view value)
    {
        return trim(std::string(value));
    }

    template <>
    std::string ToListString<bool>(const std::vector<bool>& values, char separator)
    {
        return JoinValues(values, separator, [](bool value) {
            return ToString<bool>(value);
        });
    }

    template <>
    std::string ToListString<bool>(const std::vector<bool>& values, char separator, BoolFormat format)
    {
        return JoinValues(values, separator, [format](bool value) {
            return ToString<bool>(value, format);
        });
    }

    template <>
    std::string ToListString<int>(const std::vector<int>& values, char separator)
    {
        return JoinValues(values, separator, [](int value) {
            return ToString<int>(value);
        });
    }

    template <>
    std::string ToListString<double>(const std::vector<double>& values, char separator)
    {
        return JoinValues(values, separator, [](double value) {
            return ToString<double>(value);
        });
    }

    template <>
    std::string ToListString<double>(const std::vector<double>& values, char separator, FloatFormat format)
    {
        return JoinValues(values, separator, [format](double value) {
            return ToString<double>(value, format);
        });
    }

    template <>
    std::string ToListString<time_point>(const std::vector<time_point>& values, char separator)
    {
        return JoinValues(values, separator, [](const time_point& value) {
            return ToString<time_point>(value);
        });
    }

    template <>
    std::string ToListString<time_point>(const std::vector<time_point>& values, char separator, TimePointFormat format)
    {
        return JoinValues(values, separator, [format](const time_point& value) {
            return ToString<time_point>(value, format);
        });
    }

    template <>
    std::string ToListString<path>(const std::vector<path>& values, char separator)
    {
        return JoinValues(values, separator, [separator](const path& value) {
            return QuotePath(value, separator);
        });
    }

    template <>
    std::string ToListString<std::string>(const std::vector<std::string>& values, char separator)
    {
        return JoinValues(values, separator, [](const std::string& value) {
            return ToString<std::string>(value);
        });
    }

    template <>
    std::vector<bool> FromListString<bool>(std::string_view value, std::string_view separators)
    {
        return SplitValues<bool>(value, separators, [](const std::string& item) {
            return FromString<bool>(item);
        });
    }

    template <>
    std::vector<int> FromListString<int>(std::string_view value, std::string_view separators)
    {
        return SplitValues<int>(value, separators, [](const std::string& item) {
            return FromString<int>(item);
        });
    }

    template <>
    std::vector<double> FromListString<double>(std::string_view value, std::string_view separators)
    {
        return SplitValues<double>(value, separators, [](const std::string& item) {
            return FromString<double>(item);
        });
    }

    template <>
    std::vector<time_point> FromListString<time_point>(std::string_view value, std::string_view separators)
    {
        return SplitValues<time_point>(value, separators, [](const std::string& item) {
            return FromString<time_point>(item);
        });
    }

    template <>
    std::vector<time_point> FromListString<time_point>(std::string_view value, std::string_view separators,
                                                       TimePointFormat format)
    {
        return SplitValues<time_point>(value, separators, [format](const std::string& item) {
            return FromString<time_point>(item, format);
        });
    }

    template <>
    std::vector<path> FromListString<path>(std::string_view value, std::string_view separators)
    {
        return SplitValues<path>(value, separators, [](const std::string& item) {
            return FromString<path>(item);
        }, true);
    }

    template <>
    std::vector<std::string> FromListString<std::string>(std::string_view value, std::string_view separators)
    {
        return SplitValues<std::string>(value, separators, [](const std::string& item) {
            return FromString<std::string>(item);
        });
    }

} // namespace ini::conversion