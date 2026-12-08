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
                throw std::invalid_argument(
                    "String '" + value + "' could not be converted to the target type.");
            }

            return result;
        }

        template <typename T>
        T parseFloatingPoint(std::string_view value)
        {
            std::string normalized = trim(std::string(value));

            const std::size_t pos = normalized.find_first_of("dD");
            if (pos != std::string::npos)
            {
                normalized[pos] = 'e';
            }

            return parseNumber<T>(normalized);
        }

        template <typename T>
        std::string formatFloatingPoint(T value, FloatFormat format)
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
    } // namespace

    std::string toString(bool value, BoolFormat format)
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

    std::string toString(int value) { return std::format("{}", value); }

    std::string toString(float value, FloatFormat format) { return formatFloatingPoint(value, format); }

    std::string toString(double value, FloatFormat format) { return formatFloatingPoint(value, format); }

    std::string toString(TimePoint value, TimePointFormat format)
    {
        auto truncated = std::chrono::floor<std::chrono::seconds>(value);
        return std::vformat("{:" + std::string(getTimePointFormatString(format)) + "}",
                            std::make_format_args(truncated));
    }

    std::string toString(const Path& value) { return value.string(); }

    std::string toString(const std::string& value) { return value; }

    std::string toString(const char* value) { return value; }

    std::string toMultiValueString(const std::vector<bool>& values, BoolFormat format, char separator)
    {
        return joinValues(values, separator, [format](bool value) { return toString(value, format); });
    }

    std::string toMultiValueString(const std::vector<int>& values, char separator)
    {
        return joinValues(values, separator, [](int value) { return toString(value); });
    }

    std::string toMultiValueString(const std::vector<double>& values, FloatFormat format, char separator)
    {
        return joinValues(values, separator, [format](double value) { return toString(value, format); });
    }

    std::string toMultiValueString(const std::vector<float>& values, FloatFormat format, char separator)
    {
        return joinValues(values, separator, [format](float value) { return toString(value, format); });
    }

    std::string toMultiValueString(const std::vector<TimePoint>& values, TimePointFormat format, char separator)
    {
        return joinValues(values, separator, [format](TimePoint value) { return toString(value, format); });
    }

    std::string toMultiValueString(const std::vector<Path>& values, char separator)
    {
        return joinValues(values, separator, [separator](const Path& value) {
            const auto path_string = toString(value);
            if (path_string.find(separator) == std::string::npos) return path_string;

            if (path_string.find('"') == std::string::npos) return std::format("\"{}\"", path_string);
            if (path_string.find('\'') == std::string::npos) return std::format("'{}'", path_string);
            throw std::invalid_argument("Cannot quote a path containing both single and double quotes.");
        });
    }

    std::string toMultiValueString(const std::vector<std::string>& values, char separator)
    {
        return joinValues(values, separator, [](const std::string& value) { return toString(value); });
    }

    template <>
    bool fromString<bool>(std::string_view value)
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

    template <>
    int fromString<int>(std::string_view value)
    {
        return parseNumber<int>(trim(std::string(value)));
    }

    template <>
    double fromString<double>(std::string_view value)
    {
        return parseFloatingPoint<double>(value);
    }

    template <>
    float fromString<float>(std::string_view value)
    {
        return parseFloatingPoint<float>(value);
    }

    TimePoint fromString(std::string_view value, TimePointFormat format)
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
                const auto minimum = std::chrono::ceil<std::chrono::seconds>(TimePoint::min());
                const auto maximum = std::chrono::floor<std::chrono::seconds>(TimePoint::max());
                if (seconds >= minimum && seconds <= maximum)
                {
                    return std::chrono::time_point_cast<TimePoint::duration>(seconds);
                }
            }
        }

        throw std::invalid_argument(std::format("String '{}' was not recognized as a valid date/time.", value));
    }

    template <>
    Path fromString<Path>(std::string_view value)
    {
        return Path(trim(std::string(value)));
    }

    template <>
    std::string fromString<std::string>(std::string_view value)
    {
        return trim(std::string(value));
    }

    template <>
    std::vector<bool> fromMultiValueString<bool>(std::string_view value, std::string_view separators)
    {
        return splitValues<bool>(value, separators, [](const std::string& item) { return fromString<bool>(item); });
    }

    template <>
    std::vector<int> fromMultiValueString<int>(std::string_view value, std::string_view separators)
    {
        return splitValues<int>(value, separators, [](const std::string& item) { return fromString<int>(item); });
    }

    template <>
    std::vector<double> fromMultiValueString<double>(std::string_view value, std::string_view separators)
    {
        return splitValues<double>(value, separators, [](const std::string& item) { return fromString<double>(item); });
    }

    template <>
    std::vector<float> fromMultiValueString<float>(std::string_view value, std::string_view separators)
    {
        return splitValues<float>(value, separators, [](const std::string& item) { return fromString<float>(item); });
    }

    std::vector<TimePoint> fromMultiValueString(std::string_view value, TimePointFormat format, std::string_view separators)
    {
        return splitValues<TimePoint>(value, separators,
                                      [format](const std::string& item) { return fromString(item, format); });
    }

    template <>
    std::vector<Path> fromMultiValueString<Path>(std::string_view value, std::string_view separators)
    {
        return splitValues<Path>(
            value, separators, [](const std::string& item) { return fromString<Path>(item); }, true);
    }

    template <>
    std::vector<std::string> fromMultiValueString<std::string>(std::string_view value, std::string_view separators)
    {
        return splitValues<std::string>(value, separators,
                                        [](const std::string& item) { return fromString<std::string>(item); });
    }

} // namespace ini::conversion
