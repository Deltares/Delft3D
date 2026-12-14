#include "precice_to_csumo.hpp"

#include <cstddef>
#include <expected>
#include <format>
#include <limits>
#include <optional>
#include <ranges>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "csumo/data.hpp"
#include "csumo/file_paths.hpp"
#include "precice/data.hpp"
#include "utils/monadic.hpp"

namespace pre_c_sumo
{
    namespace
    {
        /**
         * @brief Checks that a mesh quantity has the expected size and contains the requested samples.
         * @param mesh Mesh containing the quantity buffer.
         * @param id Quantity identifier.
         * @param first Index of the first requested sample.
         * @param count Number of requested samples.
         * @param components Number of values per sample; must be positive.
         * @param node_count Expected number of samples in the complete buffer.
         * @return Success, or an error if the quantity is missing or its buffer is misaligned.
         */
        std::expected<void, MeshConversionError> validateQuantity(const precice::Mesh& mesh, std::string_view id,
                                                                  std::size_t first, std::size_t count,
                                                                  std::size_t components, std::size_t node_count)
        {
            const auto quantity = mesh.quantities.find(id);
            if (quantity == mesh.quantities.end())
            {
                return std::unexpected(MeshConversionError{std::format("Missing preCICE quantity '{}'.", id)});
            }
            const auto available = quantity->second.size() / components;
            if (quantity->second.size() % components != 0 || available != node_count || first > available ||
                count > available - first)
            {
                return std::unexpected(MeshConversionError{
                    std::format("preCICE quantity '{}' is not aligned with the mesh sample range.", id)});
            }
            return {};
        }

        /**
         * @brief Constructs a diffuser's forward mapping to data node indices.
         * @details
         * 3D data of all subgrid models (each subgrid model is related to one diffuser) is stored in a 1D vector:
         *     diffuser 1 (z=0), diffuser 1 (z=1), ..., diffuser 1 (z=n),
         *     intake 1 (z=0), intake 1 (z=1), ..., intake 1 (z=n),               // optional
         *     ambient 1a (z=0), ambient 1a (z=1), ..., ambient 1a (z=n),
         *     ambient 1b (z=0), ambient 1b (z=1), ..., ambient 1b (z=n),
         *     ...
         *     diffuser 2 (z=0), diffuser 2 (z=1), ..., diffuser 2 (z=n),
         *     intake 2 (z=0), intake 2 (z=1), ..., intake 2 (z=n),               // optional
         *     ambient 2a (z=0), ambient 2a (z=1), ..., ambient 2a (z=n),
         *     ambient 2b (z=0), ambient 2b (z=1), ..., ambient 2b (z=n),
         *     ...
         *
         *  2D: number_of_zcoordinates = 1
         * @param diffuser_setting Diffuser settings, including the optional intake.
         * @param diffuser_index Index of the diffuser's first sample in the mesh.
         * @param number_of_zcoordinates Number of vertical samples per horizontal location.
         * @return Mapping for the diffuser, optional intake, and first ambient point.
         */
        precice::DiffuserMapping makeDiffuserMapping(const c_sumo::DiffuserSettings& diffuser_setting,
                                                     const std::size_t diffuser_index,
                                                     const std::size_t number_of_zcoordinates)
        {
            const bool has_intake = diffuser_setting.intake.has_value();
            const std::size_t intake_index = has_intake ? diffuser_index + number_of_zcoordinates : 0;
            const std::size_t first_ambient_point_index =
                has_intake ? diffuser_index + 2 * number_of_zcoordinates : diffuser_index + number_of_zcoordinates;

            const precice::DiffuserMapping diffuser_mapping = {.diffuser_index = diffuser_index,
                                                               .has_intake = has_intake,
                                                               .intake_index = intake_index,
                                                               .first_ambient_point_index = first_ambient_point_index};
            return diffuser_mapping;
        }

        /**
         * @brief Converts one horizontal sample and its consecutive vertical layers.
         *
         * Rejects invalid indices or quantity buffers that do not contain the requested samples.
         * @param index_2d Index of the horizontal sample in @p mesh_2d.
         * @param index_3d Index of the first vertical sample in @p mesh_3d.
         * @param mesh_2d Mesh containing horizontal coordinates and quantities.
         * @param mesh_3d Mesh containing vertically layered coordinates and quantities.
         * @return The converted far-field point, or a MeshConversionError if the buffers or indices are invalid.
         */
        std::expected<c_sumo::FarFieldPoint2D, MeshConversionError> convertPreciceToCSumoPoint(
            const std::size_t index_2d, const std::size_t index_3d, const precice::Mesh& mesh_2d,
            const precice::Mesh& mesh_3d)
        {
            const auto node_count_2d = mesh_2d.coordinates.size() / 2;
            const auto node_count_3d = mesh_3d.coordinates.size() / 3;
            const auto layer_count = mesh_3d.number_of_zcoordinates;
            if (mesh_2d.coordinates.size() % 2 != 0 || mesh_3d.coordinates.size() % 3 != 0 ||
                index_2d >= node_count_2d || layer_count == 0 || index_3d > node_count_3d ||
                layer_count > node_count_3d - index_3d)
            {
                return std::unexpected(MeshConversionError{"preCICE sample coordinates or layer range are invalid."});
            }
            RETURN_IF_ERROR(validateQuantity(mesh_2d, precice::water_levels_id, index_2d, 1, 1, node_count_2d));
            RETURN_IF_ERROR(validateQuantity(mesh_2d, precice::bed_levels_id, index_2d, 1, 1, node_count_2d));
            RETURN_IF_ERROR(
                validateQuantity(mesh_3d, precice::flow_velocities_id, index_3d, layer_count, 3, node_count_3d));
            RETURN_IF_ERROR(validateQuantity(mesh_3d, precice::densities_id, index_3d, layer_count, 1, node_count_3d));
            for (const auto id : precice::constituent_ids)
            {
                RETURN_IF_ERROR(validateQuantity(mesh_3d, id, index_3d, layer_count, 1, node_count_3d));
            }
            for (std::size_t i = 0; i < layer_count; ++i)
            {
                const auto offset = (index_3d + i) * 3;
                if (mesh_3d.coordinates[offset] != mesh_2d.coordinates[index_2d * 2] ||
                    mesh_3d.coordinates[offset + 1] != mesh_2d.coordinates[index_2d * 2 + 1])
                {
                    return std::unexpected(MeshConversionError{"The 2D and 3D preCICE sample coordinates disagree."});
                }
            }

            std::vector<c_sumo::FarFieldLayer> layers;
            for (std::size_t i = 0; i < mesh_3d.number_of_zcoordinates; ++i)
            {
                // Create a lambda to extract constituent values for the current layer
                const auto from_constituent_id_to_value = [&mesh_3d, layer_index = index_3d + i](const auto id) {
                    return mesh_3d.quantities.at(id)[layer_index];
                };
                layers.emplace_back(c_sumo::FarFieldLayer{
                    // 3d.coordinates = (x1, y1, z1, x2, y2, z2, ...): skip "index_3d + i" points, then skip x and y
                    .z_coordinate = -mesh_3d.coordinates[(index_3d + i) * 3 + 2],
                    // 3d.velocities = (vx1, vy1, vz1, vx2, vy2, vz2, ...): skip "index_3d + i" points, then get x and y
                    .x_velocity = mesh_3d.quantities.at(precice::flow_velocities_id)[(index_3d + i) * 3 + 0],
                    .y_velocity = mesh_3d.quantities.at(precice::flow_velocities_id)[(index_3d + i) * 3 + 1],
                    .density = mesh_3d.quantities.at(precice::densities_id)[index_3d + i],
                    .constituents = precice::constituent_ids | std::views::transform(from_constituent_id_to_value) |
                                    std::ranges::to<std::vector>(),
                });
            }
            return c_sumo::FarFieldPoint2D{
                // 2d.coordinates = (x1, y1, x2, y2, ...)
                .position = {mesh_2d.coordinates[index_2d * 2], mesh_2d.coordinates[index_2d * 2 + 1]},
                .water_depth = mesh_2d.quantities.at(precice::water_levels_id)[index_2d] +
                               mesh_2d.quantities.at(precice::bed_levels_id)[index_2d],
                .layers = layers,
            };
        }

    } // namespace

    /**
     * @details Construct both preCICE 2d mesh coordinates and forward mappings from settings.
     * The latter allows us to find the index of values belonging to diffusers, intakes and ambient points
     * in preCICE communication buffers in O(1) time.
     *
     * \image html "preC-SUMO data mapping diagram-2D Mapping.drawio.svg" "2D Data mapping via preCICE" width=1000px
     *
     * \image html "preC-SUMO data mapping diagram-3D Mapping.drawio.svg" "3D Data mapping via preCICE" width=1000px
     *
     *
     */
    precice::Mesh createPreciceMesh(const std::string_view csumo_mesh_name,
                                    const std::vector<c_sumo::DiffuserSettings>& diffusers,
                                    const precice::ZSpecification& z_spec)
    {
        const std::size_t dimensions = z_spec.numberOfDimensions();
        precice::Mesh mesh = {};
        mesh.name = csumo_mesh_name;
        mesh.number_of_zcoordinates = z_spec.numberOfZCoordinates();
        for (const c_sumo::DiffuserSettings& diffuser : diffusers)
        {
            const std::size_t diffuser_index_mapping = mesh.coordinates.size() / dimensions;
            for (std::size_t i = 0; i < mesh.number_of_zcoordinates; ++i)
            {
                mesh.coordinates.emplace_back(diffuser.position.x_coordinate); // diffuser position x
                mesh.coordinates.emplace_back(diffuser.position.y_coordinate); // diffuser position y
                if (!z_spec.is_2d)
                {
                    mesh.coordinates.emplace_back(z_spec.zCoordinateAt(i)); // z coordinate
                }
            }

            if (diffuser.intake.has_value()) // (optional intake)
            {
                for (std::size_t i = 0; i < mesh.number_of_zcoordinates; ++i)
                {
                    mesh.coordinates.emplace_back(diffuser.intake.value().x_coordinate); // intake point x
                    mesh.coordinates.emplace_back(diffuser.intake.value().y_coordinate); // intake point y
                    if (!z_spec.is_2d)
                    {
                        mesh.coordinates.emplace_back(z_spec.zCoordinateAt(i)); // z coordinate
                    }
                }
            }

            for (const c_sumo::Point2D& position : diffuser.ambient_positions)
            {
                for (std::size_t i = 0; i < mesh.number_of_zcoordinates; ++i)
                {
                    mesh.coordinates.emplace_back(position.x_coordinate);
                    mesh.coordinates.emplace_back(position.y_coordinate);
                    if (!z_spec.is_2d)
                    {
                        mesh.coordinates.emplace_back(z_spec.zCoordinateAt(i)); // z coordinate
                    }
                }
            }

            mesh.forward_map.emplace_back(
                makeDiffuserMapping(diffuser, diffuser_index_mapping, mesh.number_of_zcoordinates));
        }

        mesh.number_of_nodes = mesh.coordinates.size() / dimensions;
        mesh.vertex_ids.resize(mesh.number_of_nodes);

        return mesh;
    }

    std::expected<c_sumo::FF2NFConfig, MeshConversionError> convertPreciceToCSumo(
        const c_sumo::DiffuserSettings& diffuser, std::size_t mapping_index, const precice::Mesh& mesh_2d,
        const precice::Mesh& mesh_3d, double current_time_seconds)
    {
        if (mapping_index >= mesh_2d.forward_map.size() || mapping_index >= mesh_3d.forward_map.size() ||
            mapping_index >= static_cast<std::size_t>(std::numeric_limits<int>::max()))
        {
            return std::unexpected(MeshConversionError{"Missing or invalid preCICE diffuser mapping."});
        }
        const auto subgrid_model_nr = static_cast<int>(mapping_index + 1);
        const auto& mapping_2d = mesh_2d.forward_map[mapping_index];
        const auto& mapping_3d = mesh_3d.forward_map[mapping_index];
        if (mapping_2d.has_intake != mapping_3d.has_intake || mapping_2d.has_intake != diffuser.intake.has_value())
        {
            return std::unexpected(MeshConversionError{"The diffuser and preCICE intake mappings disagree."});
        }
        const auto ambient_count = diffuser.ambient_positions.size();
        const auto nodes_2d = mesh_2d.coordinates.size() / 2;
        const auto nodes_3d = mesh_3d.coordinates.size() / 3;
        const auto layers = mesh_3d.number_of_zcoordinates;
        if (ambient_count != 0 && (layers == 0 || mapping_2d.first_ambient_point_index > nodes_2d ||
                                   ambient_count > nodes_2d - mapping_2d.first_ambient_point_index ||
                                   mapping_3d.first_ambient_point_index > nodes_3d ||
                                   ambient_count > (nodes_3d - mapping_3d.first_ambient_point_index) / layers))
        {
            return std::unexpected(MeshConversionError{"preCICE ambient point mappings exceed the mesh."});
        }
        std::vector<c_sumo::FarFieldPoint2D> ambient_points;
        for (std::size_t index = 0; index < ambient_count; ++index)
        {
            ASSIGN_OR_RETURN(auto point, convertPreciceToCSumoPoint(
                                             mapping_2d.first_ambient_point_index + index,
                                             mapping_3d.first_ambient_point_index + index * layers, mesh_2d, mesh_3d));
            ambient_points.emplace_back(std::move(point));
        }
        ASSIGN_OR_RETURN(auto diffuser_point, convertPreciceToCSumoPoint(mapping_2d.diffuser_index,
                                                                         mapping_3d.diffuser_index, mesh_2d, mesh_3d));
        std::optional<c_sumo::FarFieldPoint2D> intake;
        if (mapping_2d.has_intake)
        {
            ASSIGN_OR_RETURN(auto intake_point, convertPreciceToCSumoPoint(mapping_2d.intake_index,
                                                                           mapping_3d.intake_index, mesh_2d, mesh_3d));
            intake = std::move(intake_point);
        }
        return c_sumo::FF2NFConfig{
            .ff2nf_filename = c_sumo::ff2nfFilepath(diffuser, subgrid_model_nr, current_time_seconds).string(),
            .wait_for_file = c_sumo::nf2ffFilepath(diffuser, subgrid_model_nr, current_time_seconds).string(),
            .ff_run_directory = diffuser.ff_run_dir.string(),
            .run_id = "FlowFM",
            .unique_id = "",
            .subgrid_model_nr = subgrid_model_nr,
            .current_time_seconds = current_time_seconds,
            .constituent_names = precice::constituent_ids |
                                 std::views::transform([](const auto id) { return std::string(id); }) |
                                 std::ranges::to<std::vector>(),
            .diffuser = std::move(diffuser_point),
            .intake = std::move(intake),
            .ambient_points = std::move(ambient_points),
            .settings_xml = diffuser.settings_xml,
        };
    }
} // namespace pre_c_sumo
