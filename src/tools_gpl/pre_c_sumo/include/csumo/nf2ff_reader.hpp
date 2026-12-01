#ifndef PRE_C_SUMO_INCLUDE_CSUMO_NF2FF_READER_HPP_
#define PRE_C_SUMO_INCLUDE_CSUMO_NF2FF_READER_HPP_

#include <expected>
#include <string_view>

#include "csumo/data.hpp"
#include "utils/io_errors.hpp"

namespace pre_c_sumo::c_sumo
{
    /**
     * @brief Parses NF2FF XML into standalone data without filesystem access.
     */
    class NF2FFReader
    {
    public:
        /**
         * @brief Parses one NF2FF XML document.
         * @param xml Complete NF2FF XML document.
         * @return Parsed near-field data, or a ParseError if the document is invalid.
         */
        [[nodiscard]] static std::expected<NF2FFData, utils::io_errors::ParseError> fromString(std::string_view xml);
    };
} // namespace pre_c_sumo::c_sumo

#endif // PRE_C_SUMO_INCLUDE_CSUMO_NF2FF_READER_HPP_
