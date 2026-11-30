#pragma once

#include <dflowfm_io_api/dflowfm_io_api.h>

#include <cstdint>
#include <exception>
#include <functional>
#include <string>

#define ENSURE_ARGUMENT_NOT_NULL(arg) \
    do { \
        if (!(arg)) \
        { \
            ::dflowfm_io_api::helpers::last_error = std::string(__func__) + ": invalid argument '" #arg "' is null"; \
            return DFLOWFM_IO_RESULT_ERROR; \
        } \
    } while (0)

#define ENSURE_ARRAY_ARGUMENT_NOT_NULL(arg, size) \
    do { \
        if ((size) != 0 && !(arg)) \
        { \
            ::dflowfm_io_api::helpers::last_error = std::string(__func__) + ": invalid argument '" #arg "' is null"; \
            return DFLOWFM_IO_RESULT_ERROR; \
        } \
    } while (0)

#define ENSURE_ARRAY_ELEMENTS_NOT_NULL(arg, size) \
    do { \
        for (uint64_t i = 0; i < (size); ++i) \
        { \
            if (!(arg)[i]) \
            { \
                ::dflowfm_io_api::helpers::last_error = std::string(__func__) + ": invalid argument '" #arg "[" + std::to_string(i) + "]' is null"; \
                return DFLOWFM_IO_RESULT_ERROR; \
            } \
        } \
    } while (0)

namespace dflowfm_io_api::helpers
{
    // Share error state across translation units while keeping each thread independent.
    inline thread_local std::string last_error;

    inline dflowfm_io_result_t exceptionToResult(const std::function<void()>& func)
    {
        try
        {
            func();
            return DFLOWFM_IO_RESULT_SUCCESS;
        }
        catch (const std::exception& e)
        {
            last_error = e.what();
            return DFLOWFM_IO_RESULT_ERROR;
        }
        catch (...)
        {
            last_error = "unknown error";
            return DFLOWFM_IO_RESULT_ERROR;
        }
    }

} // namespace dflowfm_io_api::helpers
