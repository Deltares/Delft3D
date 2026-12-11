#include <gtest/gtest.h>

#include "ErrorHandling.h"

#include <memory>
#include <stdexcept>
#include <thread>

namespace
{
    dflowfm_io_result_t checkArgument(const char* arg)
    {
        ENSURE_ARGUMENT_NOT_NULL(arg);
        return DFLOWFM_IO_RESULT_SUCCESS;
    }

    dflowfm_io_result_t checkArray(const char* const* arg, uint64_t size)
    {
        ENSURE_ARRAY_ARGUMENT_NOT_NULL(arg, size);
        return DFLOWFM_IO_RESULT_SUCCESS;
    }

    dflowfm_io_result_t checkMutablePointerArray(int* const* arg, uint64_t size)
    {
        ENSURE_ARRAY_ARGUMENT_NOT_NULL(arg, size);
        return DFLOWFM_IO_RESULT_SUCCESS;
    }

    dflowfm_io_result_t checkValueArray(const double* arg, uint64_t size)
    {
        ENSURE_ARRAY_ARGUMENT_NOT_NULL(arg, size);
        return DFLOWFM_IO_RESULT_SUCCESS;
    }

}

namespace dflowfm_io_api::helpers::test
{
    class ErrorHandlingTest : public ::testing::Test
    {
    protected:
        void SetUp() override
        {
            last_error.clear();
        }

        void TearDown() override
        {
            last_error.clear();
        }
    };

    TEST_F(ErrorHandlingTest, EnsureArgumentNotNull_Null_ReportsArgumentAndFunction)
    {
        EXPECT_EQ(checkArgument(nullptr), DFLOWFM_IO_RESULT_ERROR);
        EXPECT_EQ(last_error, "checkArgument: argument 'arg' is null");
    }

    TEST_F(ErrorHandlingTest, EnsureArgumentNotNull_NonNull_Succeeds)
    {
        EXPECT_EQ(checkArgument(""), DFLOWFM_IO_RESULT_SUCCESS);
        EXPECT_TRUE(last_error.empty());
    }

    TEST_F(ErrorHandlingTest, EnsureArrayArgumentNotNull_NonEmptyNullArray_ReportsError)
    {
        EXPECT_EQ(checkArray(nullptr, 1), DFLOWFM_IO_RESULT_ERROR);
        EXPECT_EQ(last_error, "checkArray: argument 'arg' is null");
    }

    TEST_F(ErrorHandlingTest, EnsureArrayArgumentNotNull_EmptyNullArray_Succeeds)
    {
        EXPECT_EQ(checkArray(nullptr, 0), DFLOWFM_IO_RESULT_SUCCESS);
        EXPECT_TRUE(last_error.empty());
    }

    TEST_F(ErrorHandlingTest, EnsureArrayArgumentNotNull_NonNullArray_Succeeds)
    {
        const char* values[] = {"first"};
        EXPECT_EQ(checkArray(values, 1), DFLOWFM_IO_RESULT_SUCCESS);
        EXPECT_TRUE(last_error.empty());
    }

    TEST_F(ErrorHandlingTest, EnsureArrayArgumentNotNull_NullElement_ReportsFirstInvalidIndex)
    {
        const char* values[] = {"first", nullptr, nullptr};
        EXPECT_EQ(checkArray(values, 3), DFLOWFM_IO_RESULT_ERROR);
        EXPECT_EQ(last_error, "checkArray: argument 'arg[1]' is null");
    }

    TEST_F(ErrorHandlingTest, EnsureArrayArgumentNotNull_ValidElements_Succeeds)
    {
        const char* values[] = {"first", ""};
        EXPECT_EQ(checkArray(values, 2), DFLOWFM_IO_RESULT_SUCCESS);
        EXPECT_TRUE(last_error.empty());
    }

    TEST_F(ErrorHandlingTest, EnsureArrayArgumentNotNull_NonEmptyNullValueArray_ReportsError)
    {
        EXPECT_EQ(checkValueArray(nullptr, 1), DFLOWFM_IO_RESULT_ERROR);
        EXPECT_EQ(last_error, "checkValueArray: argument 'arg' is null");
    }

    TEST_F(ErrorHandlingTest, EnsureArrayArgumentNotNull_EmptyNullValueArray_Succeeds)
    {
        EXPECT_EQ(checkValueArray(nullptr, 0), DFLOWFM_IO_RESULT_SUCCESS);
        EXPECT_TRUE(last_error.empty());
    }

    TEST_F(ErrorHandlingTest, EnsureMacros_Success_PreservesLastError)
    {
        last_error = "previous error";
        const char* values[] = {"first", ""};
        EXPECT_EQ(checkArgument(""), DFLOWFM_IO_RESULT_SUCCESS);
        EXPECT_EQ(checkValueArray(nullptr, 0), DFLOWFM_IO_RESULT_SUCCESS);
        EXPECT_EQ(checkArray(values, 2), DFLOWFM_IO_RESULT_SUCCESS);
        EXPECT_EQ(checkArray(nullptr, 0), DFLOWFM_IO_RESULT_SUCCESS);
        EXPECT_EQ(last_error, "previous error");
    }

    TEST_F(ErrorHandlingTest, EnsureArrayArgumentNotNull_EvaluatesArgumentsOnce)
    {
        const char* values[] = {"first", "second"};
        int argumentCalls = 0;
        int sizeCalls = 0;
        const auto getValues = [&]() { ++argumentCalls; return values; };
        const auto getSize = [&]() { ++sizeCalls; return uint64_t{2}; };
        const auto check = [&]() -> dflowfm_io_result_t
        {
            ENSURE_ARRAY_ARGUMENT_NOT_NULL(getValues(), getSize());
            return DFLOWFM_IO_RESULT_SUCCESS;
        };

        EXPECT_EQ(check(), DFLOWFM_IO_RESULT_SUCCESS);
        EXPECT_EQ(argumentCalls, 1);
        EXPECT_EQ(sizeCalls, 1);
        EXPECT_TRUE(last_error.empty());
    }

    TEST_F(ErrorHandlingTest, EnsureArrayArgumentNotNull_NumericZeros_Succeed)
    {
        const double values[] = {0.0, 1.0, 0.0};
        const auto check = [&]() -> dflowfm_io_result_t
        {
            ENSURE_ARRAY_ARGUMENT_NOT_NULL(values, 3);
            return DFLOWFM_IO_RESULT_SUCCESS;
        };

        EXPECT_EQ(check(), DFLOWFM_IO_RESULT_SUCCESS);
        EXPECT_TRUE(last_error.empty());
    }

    TEST_F(ErrorHandlingTest, EnsureArrayArgumentNotNull_MutablePointerElements_ReportsError)
    {
        int value = 0;
        int* values[] = {&value, nullptr};

        EXPECT_EQ(checkMutablePointerArray(values, 2), DFLOWFM_IO_RESULT_ERROR);
        EXPECT_EQ(last_error, "checkMutablePointerArray: argument 'arg[1]' is null");
    }

    TEST_F(ErrorHandlingTest, ExceptionToResult_Success_ExecutesCallbackAndPreservesLastError)
    {
        last_error = "previous error";
        bool called = false;
        EXPECT_EQ(exceptionToResult([&called]() { called = true; }), DFLOWFM_IO_RESULT_SUCCESS);
        EXPECT_TRUE(called);
        EXPECT_EQ(last_error, "previous error");
    }

    TEST_F(ErrorHandlingTest, ExceptionToResult_MoveOnlyCallback_Succeeds)
    {
        bool called = false;
        auto callback = [value = std::make_unique<int>(42), &called]()
        {
            called = *value == 42;
        };

        EXPECT_EQ(exceptionToResult(callback), DFLOWFM_IO_RESULT_SUCCESS);
        EXPECT_TRUE(called);
        EXPECT_TRUE(last_error.empty());
    }

    TEST_F(ErrorHandlingTest, ExceptionToResult_StandardException_ReportsMessage)
    {
        EXPECT_EQ(exceptionToResult([]() { throw std::runtime_error("failure"); }), DFLOWFM_IO_RESULT_ERROR);
        EXPECT_EQ(last_error, "failure");
    }

    TEST_F(ErrorHandlingTest, ExceptionToResult_UnknownException_ReportsUnknownError)
    {
        EXPECT_EQ(exceptionToResult([]() { throw 42; }), DFLOWFM_IO_RESULT_ERROR);
        EXPECT_EQ(last_error, "unknown error");
    }

    TEST_F(ErrorHandlingTest, LastError_IsIsolatedBetweenThreads)
    {
        last_error = "main thread error";
        std::string initialWorkerError;
        std::string workerError;
        std::thread worker([&]()
        {
            initialWorkerError = last_error;
            const auto result = exceptionToResult([]() { throw std::runtime_error("worker error"); });
            EXPECT_EQ(result, DFLOWFM_IO_RESULT_ERROR);
            workerError = last_error;
        });
        worker.join();

        EXPECT_TRUE(initialWorkerError.empty());
        EXPECT_EQ(workerError, "worker error");
        EXPECT_EQ(last_error, "main thread error");
    }

} // namespace dflowfm_io_api::helpers::test
