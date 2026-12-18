#pragma once

#include <cstdint>
#include <string>
#include <utility>
#include <vector>

namespace dflowfm_io_api::helpers
{
    // Returned pointers remain valid until the next clearAndStore call or destruction.
    class StringStorage
    {
    public:
        [[nodiscard]] const char* clearAndStore(std::string str)
        {
            stored_strings_.clear();
            stored_strings_.push_back(std::move(str));
            return stored_strings_.front().c_str();
        }

        [[nodiscard]] const char** clearAndStore(std::vector<std::string>&& strings, uint64_t& size_out)
        {
            stored_strings_ = std::move(strings);
            string_ptrs_.clear();
            string_ptrs_.reserve(stored_strings_.size());
            for (const auto& str : stored_strings_)
            {
                string_ptrs_.push_back(str.c_str());
            }
            size_out = string_ptrs_.size();
            return string_ptrs_.data();
        }

    private:
        std::vector<std::string> stored_strings_;
        std::vector<const char*> string_ptrs_;
    };
} // namespace dflowfm_io_api::helpers
