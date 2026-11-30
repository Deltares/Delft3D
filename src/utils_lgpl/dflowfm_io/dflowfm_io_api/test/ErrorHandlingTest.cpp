#include <gtest/gtest.h>

#include "ErrorHandling.h"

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

    dflowfm_io_result_t checkArrayElements(const char* const* arg, uint64_t size)
    {
        ENSURE_ARRAY_ARGUMENT_NOT_NULL(arg, size);
        ENSURE_ARRAY_ELEMENTS_NOT_NULL(arg, size);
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
        EXPECT_EQ(last_error, "checkArgument: invalid argument 'arg' is null");
    }

    TEST_F(ErrorHandlingTest, EnsureArgumentNotNull_NonNull_Succeeds)
    {
        EXPECT_EQ(checkArgument(""), DFLOWFM_IO_RESULT_SUCCESS);
        EXPECT_TRUE(last_error.empty());
    }

    TEST_F(ErrorHandlingTest, EnsureArrayArgumentNotNull_NonEmptyNullArray_ReportsError)
    {
        EXPECT_EQ(checkArray(nullptr, 1), DFLOWFM_IO_RESULT_ERROR);
        EXPECT_EQ(last_error, "checkArray: invalid argument 'arg' is null");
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

    TEST_F(ErrorHandlingTest, EnsureArrayElementsNotNull_NullElement_ReportsFirstInvalidIndex)
    {
        const char* values[] = {"first", nullptr, nullptr};
        EXPECT_EQ(checkArrayElements(values, 3), DFLOWFM_IO_RESULT_ERROR);
        EXPECT_EQ(last_error, "checkArrayElements: invalid argument 'arg[1]' is null");
    }

    TEST_F(ErrorHandlingTest, EnsureArrayElementsNotNull_ValidElements_Succeeds)
    {
        const char* values[] = {"first", ""};
        EXPECT_EQ(checkArrayElements(values, 2), DFLOWFM_IO_RESULT_SUCCESS);
        EXPECT_TRUE(last_error.empty());
    }

    TEST_F(ErrorHandlingTest, EnsureArrayElementsNotNull_EmptyNullArray_Succeeds)
    {
        EXPECT_EQ(checkArrayElements(nullptr, 0), DFLOWFM_IO_RESULT_SUCCESS);
        EXPECT_TRUE(last_error.empty());
    }

    TEST_F(ErrorHandlingTest, ExceptionToResult_Success_ExecutesCallbackAndPreservesLastError)
    {
        last_error = "previous error";
        bool called = false;
        EXPECT_EQ(exceptionToResult([&called]() { called = true; }), DFLOWFM_IO_RESULT_SUCCESS);
        EXPECT_TRUE(called);
        EXPECT_EQ(last_error, "previous error");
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
