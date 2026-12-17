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
            stored_strings.clear();
            stored_strings.push_back(std::move(str));
            return stored_strings.front().c_str();
        }

        [[nodiscard]] const char** clearAndStore(std::vector<std::string>&& strings, uint64_t& size_out)
        {
            stored_strings = std::move(strings);
            string_ptrs.clear();
            string_ptrs.reserve(stored_strings.size());
            for (const auto& str : stored_strings)
            {
                string_ptrs.push_back(str.c_str());
            }
            size_out = string_ptrs.size();
            return string_ptrs.data();
        }

    private:
        std::vector<std::string> stored_strings;
        std::vector<const char*> string_ptrs;
    };
} // namespace dflowfm_io_api::helpers
