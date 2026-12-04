#pragma once

#include <dflowfm_io_api/dflowfm_io_api.h>

#include <cstdint>
#include <exception>
#include <functional>
#include <stdexcept>
#include <string>
#include <type_traits>

#define ENSURE_ARGUMENT_NOT_NULL(arg) \
    do { \
        if (::dflowfm_io_api::helpers::exceptionToResult([&, dflowfm_io_caller = __func__]() { \
            ::dflowfm_io_api::helpers::internal::ensureArgumentNotNull((arg), #arg, dflowfm_io_caller); \
        }) != DFLOWFM_IO_RESULT_SUCCESS) return DFLOWFM_IO_RESULT_ERROR; \
    } while (0)

#define ENSURE_ARRAY_ARGUMENT_NOT_NULL(arg, size) \
    do { \
        if (::dflowfm_io_api::helpers::exceptionToResult([&, dflowfm_io_caller = __func__]() { \
            ::dflowfm_io_api::helpers::internal::ensureArrayArgumentNotNull((arg), (size), #arg, dflowfm_io_caller); \
        }) != DFLOWFM_IO_RESULT_SUCCESS) return DFLOWFM_IO_RESULT_ERROR; \
    } while (0)

namespace dflowfm_io_api::helpers
{
    // Share error state across translation units while keeping each thread independent.
    inline thread_local std::string last_error;

    namespace internal
    {
        template<typename T>
        void ensureArgumentNotNull(const T* arg, const char* argumentName, const char* functionName)
        {
            if (!arg) throw std::invalid_argument(std::string(functionName) + ": argument '" + argumentName + "' is null");            
        }

        template<typename T>
            requires (!std::is_pointer_v<T>)
        void ensureArrayArgumentNotNull(const T* arg, uint64_t size, const char* argumentName, const char* functionName)
        {
            if (size != 0) ensureArgumentNotNull(arg, argumentName, functionName);
        }

        template<typename T>
        void ensureArrayArgumentNotNull(T* const* arg, uint64_t size, const char* argumentName, const char* functionName)
        {
            if (size != 0) ensureArgumentNotNull(arg, argumentName, functionName);
            for (uint64_t i = 0; i < size; ++i)
            {
                if (!arg[i])
                {
                    const auto elementName = std::string(argumentName) + "[" + std::to_string(i) + "]";
                    ensureArgumentNotNull(arg[i], elementName.c_str(), functionName);
                }
            }
        }
    } // namespace internal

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
