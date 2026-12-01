#ifndef PRE_C_SUMO_INCLUDE_CSUMO_DIFFUSER_HPP_
#define PRE_C_SUMO_INCLUDE_CSUMO_DIFFUSER_HPP_

#include <vector>

#include "csumo/data.hpp"

namespace pre_c_sumo::c_sumo
{
    /**
     * @brief Determines whether NF2FF already represents the diffuser as multiple source points.
     * @param diffuser NF2FF result to inspect.
     * @return True when it has multiple sources or no sinks; false when it has one source and at least one sink.
     */
    [[nodiscard]] bool isDiffuserModelled(const NF2FFData& diffuser);

    /**
     * @brief Expand a single NF2FF source into a DESA track using the last sink's position.
     * @dotfile desa_source.dot "DESA source track geometry"
     * @param diffuser NF2FF result containing exactly one source and at least one sink.
     * @return Generated source records distributed across the original source width.
     * @pre The diffuser has exactly one source and at least one sink.
     */
    [[nodiscard]] std::vector<SourceOrSinkData> createDiffuserModel(const NF2FFData& diffuser);
} // namespace pre_c_sumo::c_sumo

#endif // PRE_C_SUMO_INCLUDE_CSUMO_DIFFUSER_HPP_
