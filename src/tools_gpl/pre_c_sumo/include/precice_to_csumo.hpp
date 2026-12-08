#ifndef PRE_C_SUMO_INCLUDE_PRECICE_TO_CSUMO_HPP_
#define PRE_C_SUMO_INCLUDE_PRECICE_TO_CSUMO_HPP_

#include <cstddef>
#include <expected>
#include <string>
#include <string_view>
#include <vector>

#include "csumo/data.hpp"
#include "precice/data.hpp"

namespace pre_c_sumo
{
    /**
     * @brief Describes why a preCICE/C-SUMO data conversion could not be completed.
     */
    struct MeshConversionError
    {
        std::string message; ///< Error message.
    };

    /**
     * @brief Assembles FF2NF input for one diffuser from its preCICE mesh samples.
     *
     * Rejects inconsistent diffuser mappings or invalid quantity buffers.
     * @param diffuser Settings and locations for the diffuser.
     * @param mapping_index Index of this diffuser's mapping in both mesh forward maps.
     * @param mesh_2d Horizontal preCICE mesh and its received quantities.
     * @param mesh_3d Three-dimensional preCICE mesh and its received quantities.
     * @param current_time_seconds Simulation time represented by the samples [s].
     * @return FF2NF input on success, or a MeshConversionError if the mappings or buffers are invalid.
     */
    [[nodiscard]] std::expected<c_sumo::FF2NFConfig, MeshConversionError> convertPreciceToCSumo(
        const c_sumo::DiffuserSettings& diffuser, std::size_t mapping_index, const precice::Mesh& mesh_2d,
        const precice::Mesh& mesh_3d, double current_time_seconds);

    /**
     * @brief Constructs preCICE coordinates and diffuser mappings from C-SUMO sampling locations.
     * @param csumo_mesh_name Name to assign to the generated preCICE mesh.
     * @param diffusers Diffuser settings whose discharge, intake, and ambient locations define the mesh.
     * @param z_spec Specification of the mesh dimensions and vertical coordinates.
     * @return A mesh with sampling coordinates and a forward mapping for each diffuser.
     */
    [[nodiscard]] precice::Mesh createPreciceMesh(std::string_view csumo_mesh_name,
                                                  const std::vector<c_sumo::DiffuserSettings>& diffusers,
                                                  const precice::ZSpecification& z_spec);
} // namespace pre_c_sumo

#endif // PRE_C_SUMO_INCLUDE_PRECICE_TO_CSUMO_HPP_
