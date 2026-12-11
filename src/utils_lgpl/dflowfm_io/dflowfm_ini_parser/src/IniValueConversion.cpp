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

            return std::move(oss).str();
        }

        template <typename T, typename Converter>
        std::vector<T> SplitValues(std::string_view value, char delimiter, Converter&& converter)
        {
            const std::string delimiters = {delimiter, '\r', '\n'};
            std::vector<T> result;
            std::size_t start = 0;
            std::size_t end;

            while ((end = value.find_first_of(delimiters, start)) != std::string_view::npos)
            {
                const std::string trimmed = trim(std::string(value.substr(start, end - start)));
                if (!trimmed.empty())
                {
                    result.push_back(converter(trimmed));
                }
                start = end + 1;
            }

            const std::string trimmed = trim(std::string(value.substr(start)));
            if (!trimmed.empty())
            {
                result.push_back(converter(trimmed));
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
                throw std::invalid_argument("String '" + value + "' could not be converted to the target type.");
            }

            return result;
        }

        template <typename T>
        T ParseFloatingPoint(std::string_view value)
        {
            std::string normalized = trim(std::string(value));
            const std::size_t pos = normalized.find_first_of("dD");
            if (pos != std::string::npos)
            {
                normalized[pos] = 'e';
            }

            return ParseNumber<T>(normalized);
        }

        template <typename T>
        std::string FormatFloatingPoint(T value, FloatFormat format)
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

    std::string ToString(bool value, BoolFormat format)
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

    std::string ToString(int value)
    {
        return std::format("{}", value);
    }

    std::string ToString(float value, FloatFormat format) { return FormatFloatingPoint(value, format); }

    std::string ToString(double value, FloatFormat format) { return FormatFloatingPoint(value, format); }

    std::string ToString(time_point value, TimePointFormat format)
    {
        auto truncated = std::chrono::floor<std::chrono::seconds>(value);
        return std::vformat("{:" + std::string(GetTimePointFormatString(format)) + "}",
                            std::make_format_args(truncated));
    }

    std::string ToString(const path& value) { return value.string(); }

    std::string ToString(const std::string& value) { return value; }

    std::string ToString(const char* value) { return value; }

    std::string ToMultiValueString(const std::vector<bool>& values, BoolFormat format, char separator)
    {
        return JoinValues(values, separator, [format](bool value) { return ToString(value, format); });
    }

    std::string ToMultiValueString(const std::vector<int>& values, char separator)
    {
        return JoinValues(values, separator, [](int value) { return ToString(value); });
    }

    std::string ToMultiValueString(const std::vector<double>& values, FloatFormat format, char separator)
    {
        return JoinValues(values, separator, [format](double value) { return ToString(value, format); });
    }

    std::string ToMultiValueString(const std::vector<float>& values, FloatFormat format, char separator)
    {
        return JoinValues(values, separator, [format](float value) { return ToString(value, format); });
    }

    std::string ToMultiValueString(const std::vector<time_point>& values, TimePointFormat format, char separator)
    {
        return JoinValues(values, separator, [format](time_point value) { return ToString(value, format); });
    }

    std::string ToMultiValueString(const std::vector<path>& values, char separator)
    {
        return JoinValues(values, separator, [](const path& value) { return ToString(value); });
    }

    std::string ToMultiValueString(const std::vector<std::string>& values, char separator)
    {
        return JoinValues(values, separator, [](const std::string& value) { return ToString(value); });
    }

    template <>
    bool FromString<bool>(std::string_view value)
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
    int FromString<int>(std::string_view value)
    {
        return ParseNumber<int>(trim(std::string(value)));
    }

    template <>
    double FromString<double>(std::string_view value)
    {
        return ParseFloatingPoint<double>(value);
    }

    template <>
    float FromString<float>(std::string_view value)
    {
        return ParseFloatingPoint<float>(value);
    }

    time_point FromString(std::string_view value, TimePointFormat format)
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
    std::vector<bool> FromMultiValueString<bool>(std::string_view value, char delimiter)
    {
        return SplitValues<bool>(value, delimiter, [](const std::string& item) { return FromString<bool>(item); });
    }

    template <>
    std::vector<int> FromMultiValueString<int>(std::string_view value, char delimiter)
    {
        return SplitValues<int>(value, delimiter, [](const std::string& item) { return FromString<int>(item); });
    }

    template <>
    std::vector<double> FromMultiValueString<double>(std::string_view value, char delimiter)
    {
        return SplitValues<double>(value, delimiter, [](const std::string& item) {
            return FromString<double>(item);
        });
    }

    template <>
    std::vector<float> FromMultiValueString<float>(std::string_view value, char delimiter)
    {
        return SplitValues<float>(value, delimiter, [](const std::string& item) {
            return FromString<float>(item);
        });
    }

    std::vector<time_point> FromMultiValueString(std::string_view value, TimePointFormat format, char delimiter)
    {
        return SplitValues<time_point>(value, delimiter, [format](const std::string& item) {
            return FromString(item, format);
        });
    }

    template <>
    std::vector<path> FromMultiValueString<path>(std::string_view value, char delimiter)
    {
        return SplitValues<path>(value, delimiter, [](const std::string& item) { return FromString<path>(item); });
    }

    template <>
    std::vector<std::string> FromMultiValueString<std::string>(std::string_view value, char delimiter)
    {
        return SplitValues<std::string>(value, delimiter, [](const std::string& item) {
            return FromString<std::string>(item);
        });
    }

} // namespace ini::conversion