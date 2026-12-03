// Copyright (C) 2026 Deltares
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License version 2 as
// published by the Free Software Foundation.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
// General Public License version 2 for more details.
//
// You should have received a copy of the GNU General Public License
// along with this program; if not, write to the Free Software
// Foundation, Inc., 51 Franklin St, Fifth Floor, Boston, MA 02110-1301 USA

/**
 * @file rtcToolsBMI.cpp
 * @brief BMI bindings for RTC-Tools
 * @author Jorn Baayen
 * @version 0.1
 * @date 2015
 */

#include <cstdio>
#include <cstring>
#include <fstream>
#include <iostream>
#include <iterator>
#include <limits>
#include <memory>
#include <sstream>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>
#include <boost/filesystem.hpp>
#include <boost/property_tree/json_parser.hpp>

// These are defines in enums by RTC-Tools
#undef ABSOLUTE
#undef RELATIVE

#include "rtcToolsRuntime.h"
#include "piDiagInterface.h"
#include "bmi.h"

#include "fbc_version.h"

#if defined _WIN32
    // Undefine min and max to avoid conflict with std::numeric_limits::{min,max}.
    // See
    // https://social.msdn.microsoft.com/Forums/vstudio/en-US/e94865f7-84cd-4912-8339-6ee95fb58825/numericlimitsdoublemax-not-recognized?forum=vcgeneral
    #undef min
    #undef max
#endif

namespace
{
struct RtcSession
{
    std::unique_ptr<rtcToolsRuntime> runtime;
    std::vector<double> cache;
    int step = 0;
    double dt = 0.0;
};

std::unique_ptr<RtcSession> session;

void BMI_CALLCONV consoleLogger(BMI::Level, const char* message) { std::cerr << message << '\n'; }

BMI::BMILogger errorLogger = consoleLogger;

void reportError(const char* operation, const char* detail) noexcept
{
    try
    {
        const auto message = std::string("RTC ") + operation + " failed: " + detail;
        errorLogger(BMI::ERRORS, message.c_str());
    }
    catch (...)
    {
        // Reporting may itself throw, including in a host-supplied logger.
        std::fprintf(stderr, "RTC %s failed: %s (could not report through RTC logger)\n", operation, detail);
    }
}

template <typename Action>
int exceptionToResult(const char* operation, Action&& action) noexcept
{
    try
    {
        std::forward<Action>(action)();
        return 0;
    }
    catch (const std::exception& error)
    {
        reportError(operation, error.what());
    }
    catch (...)
    {
        reportError(operation, "unknown exception");
    }
    return 1;
}

RtcSession& activeSession()
{
    if (!session)
    {
        throw std::logic_error("RTC is not initialized");
    }
    return *session;
}

void requireArgument(const void* ptr, const char* name)
{
    if (!ptr)
    {
        throw std::invalid_argument(std::string(name) + " must not be null");
    }
}

auto readSettings(const boost::filesystem::path& settingsPath)
{
    std::ifstream settingsFile;
    if (boost::filesystem::is_regular_file(settingsPath))
    {
        settingsFile.open(settingsPath.string());
    }
    if (!settingsFile.is_open())
    {
        throw std::runtime_error("cannot read '" + settingsPath.string() +
                                 "'. Check that the RTC input directory points to the folder containing settings.json.");
    }

    try
    {
        boost::property_tree::ptree settings;
        boost::property_tree::read_json(settingsFile, settings);
        return std::pair{settings.get<std::string>("schemaDir"), settings.get<std::string>("xmlDir")};
    }
    catch (const std::exception& error)
    {
        throw std::runtime_error("invalid settings in '" + settingsPath.string() + "': " + error.what());
    }
}
} // namespace

dllexp void get_attribute(const char* attribute_name, char* attribute_value)
{
    exceptionToResult("get_attribute", [&] {
        requireArgument(attribute_name, "attribute name");
        requireArgument(attribute_value, "attribute value");
        if (std::strcmp(attribute_name, "version") == 0)
        {
            std::strcpy(attribute_value, rtctools_version);
        }
    });
}

dllexp char* get_rtctools_version() { return rtctools_version; }

dllexp char* get_rtctools_version_id() { return rtctools_version_id; }

BMI_API void BMI::set_logger(BMILogger logger) { errorLogger = logger ? logger : consoleLogger; }

BMI_API int BMI::initialize(const char* moduleDir)
{
    return exceptionToResult("initialization", [&] {
        if (session)
        {
            throw std::logic_error("RTC is already initialized");
        }
        requireArgument(moduleDir, "RTC input directory");
        piDiagInterface::freeRtcDiagWriter();

        const boost::filesystem::path modulePath(moduleDir);
        const auto [schemaDir, xmlDir] = readSettings(modulePath / "settings.json");
        const auto schemaPath = boost::filesystem::absolute(schemaDir, modulePath);
        const auto xmlPath = boost::filesystem::absolute(xmlDir, modulePath);

        auto newSession = std::make_unique<RtcSession>();
        newSession->runtime = std::make_unique<rtcToolsRuntime>(schemaPath.string().c_str(), xmlPath.string().c_str());

        const auto mode = newSession->runtime->getRuntimeSettings()->modeInfo.at(0).mode;
        if (mode != SIMULATE && mode != OPTIMIZE)
        {
            std::stringstream ss;
            ss << "Unsupported mode " << mode << "!";
            const auto message = ss.str();
            piDiagInterface::addLine(1, message);
            throw std::runtime_error(message);
        }

        auto* tensor = newSession->runtime->getTimeSeriesModel()->getTimeSeriesTensor();
        // Scalar indices can be sparse; the cache must cover the highest one.
        int maxIndex = 0;
        for (const auto& entry : tensor->getScalarIDMap())
        {
            if (entry.second > maxIndex)
            {
                maxIndex = entry.second;
            }
        }
        newSession->cache.resize(static_cast<std::size_t>(maxIndex) + 1);
        newSession->dt = tensor->getDT() / 1000.0;
        newSession->runtime->setLastTimeStateExported(tensor->getTime(0) / 1000.0);
        session = std::move(newSession);
    });
}

BMI_API int BMI::finalize()
{
    return exceptionToResult("finalization", [] {
        activeSession();
        const auto finishedSession = std::move(session);
        piDiagInterface::write();
        finishedSession->runtime->finish(finishedSession->step);
    });
}

BMI_API int BMI::update(double dt)
{
    return exceptionToResult("update", [&] {
        auto& current = activeSession();
        auto& runtime = *current.runtime;
        auto* tensor = runtime.getTimeSeriesModel()->getTimeSeriesTensor();
        if (current.step >= tensor->getNTimeStep() - 1)
        {
            throw std::out_of_range("next time step is outside the time series");
        }
        if (dt >= 0)
        {
            piDiagInterface::addLine(1, "BMI update(dt) - error: dt >= 0 - Timestep is provided by RTC-Tools.  Set dt to -1.");
        }

        // Log both explicit and implicit inputs before executing the next step.
        runtime.writeOutput(current.step, false);
        runtime.execute(++current.step);

        const auto currentTime = tensor->getTime(current.step) / 1000.0;
        if (runtime.getStateFileExportTimeStep() > 0 && currentTime >= runtime.getStartExportStateFile() &&
            currentTime < runtime.getEndExportStateFile() &&
            currentTime - runtime.getLastTimeStateExported() >= runtime.getStateFileExportTimeStep())
        {
            runtime.writeStateExport(current.step, true);
            runtime.setLastTimeStateExported(currentTime);
        }
    });
}

BMI_API void BMI::get_var_count(int* count)
{
    exceptionToResult("get_var_count", [&] {
        requireArgument(count, "count");
        const auto& ids = activeSession().runtime->getTimeSeriesModel()->getTimeSeriesTensor()->getScalarIDMap();
        *count = static_cast<int>(ids.size());
    });
}

BMI_API void BMI::get_var_name(int n, char* name)
{
    exceptionToResult("get_var_name", [&] {
        requireArgument(name, "name");
        const auto& ids = activeSession().runtime->getTimeSeriesModel()->getTimeSeriesTensor()->getScalarIDMap();
        if (n < 0 || static_cast<std::size_t>(n) >= ids.size())
        {
            throw std::out_of_range("variable index out of range: " + std::to_string(n));
        }
        std::strncpy(name, std::next(ids.begin(), n)->first.c_str(), MAXSTRINGLEN - 1);
        name[MAXSTRINGLEN - 1] = '\0';
    });
}

BMI_API void BMI::get_var_type(const char* name, char* type)
{
    exceptionToResult("get_var_type", [&] {
        requireArgument(type, "type");
        std::strcpy(type, "double");
    });
}

BMI_API void BMI::get_var_rank(const char* name, int* rank)
{
    exceptionToResult("get_var_rank", [&] {
        requireArgument(rank, "rank");
        *rank = 0; // All variables are scalar.
    });
}

BMI_API void BMI::get_var_shape(const char* name, int* shape)
{
    // Scalar variables have no shape.
}

BMI_API void BMI::get_start_time(double* start_time)
{
    exceptionToResult("get_start_time", [&] {
        requireArgument(start_time, "start time");
        auto& runtime = *activeSession().runtime;
        if (runtime.getRuntimeSettings()->modeInfo.front().mode == OPTIMIZE)
        {
            *start_time = std::numeric_limits<double>::min();
        }
        else
        {
            *start_time = static_cast<double>(runtime.getTimeSeriesModel()->getTimeSeriesTensor()->getStartTime());
        }
    });
}

BMI_API void BMI::get_end_time(double* end_time)
{
    exceptionToResult("get_end_time", [&] {
        requireArgument(end_time, "end time");
        auto& runtime = *activeSession().runtime;
        if (runtime.getRuntimeSettings()->modeInfo.front().mode == OPTIMIZE)
        {
            *end_time = std::numeric_limits<double>::max();
        }
        else
        {
            *end_time = static_cast<double>(runtime.getTimeSeriesModel()->getTimeSeriesTensor()->getEndTime());
        }
    });
}

BMI_API void BMI::get_current_time(double* current_time)
{
    exceptionToResult("get_current_time", [&] {
        requireArgument(current_time, "current time");
        const auto& current = activeSession();
        *current_time = current.step * current.dt;
    });
}

BMI_API void BMI::get_time_step(double* time_step)
{
    exceptionToResult("get_time_step", [&] {
        requireArgument(time_step, "time step");
        *time_step = activeSession().dt;
    });
}

BMI_API void BMI::get_var(const char* name, void** data_ptr)
{
    exceptionToResult("get_var", [&] {
        requireArgument(name, "variable name");
        requireArgument(data_ptr, "data output");
        auto& current = activeSession();
        auto* tensor = current.runtime->getTimeSeriesModel()->getTimeSeriesTensor();
        const int index = tensor->getScalarIndex(name);
        auto& cachedValue = current.cache.at(index);
        cachedValue = tensor->getValue(0, current.step, index);
        *data_ptr = &cachedValue;
    });
}

BMI_API void BMI::set_var(const char* name, const void* data)
{
    exceptionToResult("set_var", [&] {
        requireArgument(name, "variable name");
        requireArgument(data, "data");
        const auto& current = activeSession();
        auto* tensor = current.runtime->getTimeSeriesModel()->getTimeSeriesTensor();
        std::string variableName(name);
        int targetStep = current.step;
        // A trailing asterisk selects the next step for implicit coupling.
        if (!variableName.empty() && variableName.back() == '*')
        {
            variableName.pop_back();
            if (targetStep >= tensor->getNTimeStep() - 1)
            {
                throw std::out_of_range("next time step is outside the time series");
            }
            ++targetStep;
        }
        const int index = tensor->getScalarIndex(variableName);
        tensor->setValue(0, targetStep, index, *static_cast<const double*>(data));
    });
}
