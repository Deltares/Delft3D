#ifndef PRE_C_SUMO_INCLUDE_CSUMO_TO_PRECICE_HPP_
#define PRE_C_SUMO_INCLUDE_CSUMO_TO_PRECICE_HPP_

#include <expected>
#include <vector>

#include "csumo/data.hpp"
#include "precice/data.hpp"
#include "precice/source_sink_connections.hpp"

namespace pre_c_sumo
{
    /**
     * @anchor pre_c_sumo_convert_nf_to_source_sink_connections
     * @brief Convert C-SUMO results into preCICE source/sink buffers without communicating.
     *
     * Uses cumulative entrainment differences and normalized source/intake weights for
     * discharge, preserving the reported source velocity. Excess constituents are offset
     * by depth-averaged intake values. C-SUMO positive-down z values become positive-up.
     * Single-source diffusers with sinks are expanded into DESA tracks.
     * Returns an error if an NF2FF result has more constituents than the preCICE data supports.
     * Diffuser settings and NF2FF results must have matching counts. Intake constituent buffers
     * must contain all layers referenced by the corresponding mesh mapping. Active intake flow
     * requires an intake location from NF2FF or the diffuser settings.
     *
     * @param diffuser_settings Settings corresponding by index to @p near_field_data.
     * @param near_field_data NF2FF results to convert.
     * @param mesh_3d Mesh providing the vertical mapping and intake constituent values.
     * @return Aligned source/sink buffers, or an error if the inputs are inconsistent or unsupported.
     */
    [[nodiscard]] std::expected<precice::SourceSinkConnections, precice::SourceSinkConnectionsError>
    convertCSumoToPrecice(const std::vector<c_sumo::DiffuserSettings>& diffuser_settings,
                          const std::vector<c_sumo::NF2FFData>& near_field_data, const precice::Mesh& mesh_3d);
} // namespace pre_c_sumo

#endif // PRE_C_SUMO_INCLUDE_CSUMO_TO_PRECICE_HPP_
