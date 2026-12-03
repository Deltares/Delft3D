#include "csumo_to_precice.hpp"

#include <algorithm>
#include <cstddef>
#include <expected>
#include <format>
#include <functional>
#include <ranges>
#include <span>
#include <string>
#include <string_view>
#include <vector>

#include "csumo/data.hpp"
#include "csumo/diffuser.hpp"
#include "precice/data.hpp"
#include "precice/source_sink_connections.hpp"
#include "utils/monadic.hpp"

namespace pre_c_sumo
{
    namespace
    {
        /// Intake flows at or below this threshold are inactive [m3/s].
        constexpr double minimum_intake_flow_rate = 1e-12;

        /**
         * @brief Calculates the arithmetic mean of each constituent over the intake's vertical layers.
         * @param mesh_3d Mesh containing the intake mapping and constituent buffers.
         * @param diffuser_index Index of the diffuser in the mesh forward map.
         * @pre The diffuser index must refer to an intake mapping in @p mesh_3d.
         * @return Means in constituent ID order, or an error if layers or quantity data are missing.
         */
        std::expected<std::vector<double>, precice::SourceSinkConnectionsError> getDepthAveragedIntakeConstituents(
            const precice::Mesh& mesh_3d, const std::size_t diffuser_index)
        {
            const auto intake_index = mesh_3d.forward_map[diffuser_index].intake_index;
            const auto number_of_layers = mesh_3d.number_of_zcoordinates;
            if (number_of_layers == 0)
            {
                return std::unexpected(
                    precice::SourceSinkConnectionsError{"The preCICE intake sample has no vertical layers."});
            }
            std::vector<double> averages;
            averages.reserve(precice::constituent_ids.size());
            for (const auto id : precice::constituent_ids)
            {
                const auto quantity = mesh_3d.quantities.find(id);
                if (quantity == mesh_3d.quantities.end())
                {
                    return std::unexpected(
                        precice::SourceSinkConnectionsError{std::format("Missing preCICE quantity '{}'.", id)});
                }
                const std::span<const double> values(quantity->second);
                if (intake_index > values.size() || number_of_layers > values.size() - intake_index)
                {
                    return std::unexpected(precice::SourceSinkConnectionsError{
                        std::format("preCICE quantity '{}' does not contain the intake layer range.", id)});
                }
                const auto intake_layers = values.subspan(intake_index, number_of_layers);
                averages.push_back(std::ranges::fold_left(intake_layers, 0.0, std::plus{}) /
                                   static_cast<double>(number_of_layers));
            }
            return averages;
        }

        /**
         * @brief Sums point weights, using one for omitted weights and a minimum total of one.
         * @tparam T Point type with an optional weight member.
         * @param points Source or intake points whose weights are summed.
         * @return Weight denominator for distributing discharge.
         */
        template <typename T>
        double normalizedWeight(const std::vector<T>& points)
        {
            double total = 0.0;
            for (const auto& point : points)
            {
                total += point.weight.value_or(1.0);
            }
            return std::max(total, 1.0);
        }

        /**
         * @brief Appends entrainment connections between sink increments and source points.
         * @param diffuser NF2FF result containing sinks, source flow, and original source count.
         * @param sources Source points, including any generated diffuser track.
         * @param source_weight_norm Source weight denominator; must be positive.
         * @param connections Output buffers to append to.
         * @return Success, or an error if cumulative sink entrainment decreases.
         * @note Connections appended before an error remain in @p connections.
         */
        std::expected<void, precice::SourceSinkConnectionsError> addEntrainmentConnections(
            const c_sumo::NF2FFData& diffuser, const std::vector<c_sumo::SourceOrSinkData>& sources,
            const double source_weight_norm, precice::SourceSinkConnections& connections)
        {
            const bool single_nf2ff_source = diffuser.sources.size() == 1;
            // Match nearfield entrainment behavior: use sink deltas, so the first sink does
            // not create entrainment discharge by itself.
            const auto& sinks = diffuser.sinks;
            for (std::size_t sink_index = 1; sink_index < sinks.size(); sink_index++)
            {
                const double delta_s = sinks[sink_index].entrainment - sinks[sink_index - 1].entrainment;
                if (delta_s < 0.0)
                {
                    return std::unexpected(precice::SourceSinkConnectionsError{"Negative entrainment factor for sink " +
                                                                               std::to_string(sink_index) + ": " +
                                                                               std::to_string(delta_s)});
                }
                const auto& sink = sinks[sink_index];
                const double sink_z_top = -sink.z_coordinate + sink.half_plume_height;
                const double sink_z_bottom = -sink.z_coordinate - sink.half_plume_height;
                for (const auto& source : sources)
                {
                    const double discharge =
                        delta_s * diffuser.source_flow_rate * source.weight.value_or(1.0) / source_weight_norm;
                    const double source_z_top =
                        single_nf2ff_source ? (-source.z_coordinate + source.half_plume_height) : -source.z_coordinate;
                    const double source_z_bottom =
                        single_nf2ff_source ? (-source.z_coordinate - source.half_plume_height) : -source.z_coordinate;
                    // Momentum is only defined for the source points, not for the entrainment part
                    // Entrainment related momentum should be switched on in D-Flow FM using "NFEntrainmentMomentum = 1"
                    // (not implemented for coupling via preCICE yet)
                    connections.add_entry(sink.x_coordinate, sink.y_coordinate, sink_z_bottom, sink_z_top,
                                          source.x_coordinate, source.y_coordinate, source_z_bottom, source_z_top,
                                          discharge, 0.0, 0.0, {});
                }
            }
            return {};
        }

        /**
         * @brief Gets the intake points, using the settings location when NF2FF has none.
         *
         * The fallback location is only used for active intake flow.
         * @param diffuser NF2FF result containing intake flow and intake points.
         * @param settings Diffuser settings containing the optional fallback intake location.
         * @return Intake points, or an error if no location is available for active intake flow.
         */
        std::expected<std::vector<c_sumo::IntakeData>, precice::SourceSinkConnectionsError> getIntakes(
            const c_sumo::NF2FFData& diffuser, const c_sumo::DiffuserSettings& settings)
        {
            auto intakes = diffuser.intakes;
            // Avoid fallback intake creation for tiny positive numerical noise.
            if (!(diffuser.intake_flow_rate > minimum_intake_flow_rate))
            {
                return intakes;
            }
            if (intakes.empty() && settings.intake.has_value())
            {
                // Match COSUMO_BMI fallback for an omitted NF2FF intake.
                const auto& intake_xy = settings.intake.value();
                intakes.emplace_back(c_sumo::IntakeData{.x_coordinate = intake_xy.x_coordinate,
                                                        .y_coordinate = intake_xy.y_coordinate,
                                                        .z_coordinate = 0.0});
            }
            if (intakes.empty())
            {
                return std::unexpected(precice::SourceSinkConnectionsError{
                    "Active NF2FF intake flow requires an intake location in NF2FF or the diffuser settings."});
            }
            return intakes;
        }

        /**
         * @brief Gets the source constituent values, adding intake values when NF2FF reports excess values.
         * @param diffuser NF2FF result containing intake flow and constituent values.
         * @param intakes Intake points, as returned by @ref getIntakes.
         * @param intake_weight_norm Intake weight denominator; must be positive.
         * @param mesh Mesh containing the intake mapping and constituent buffers.
         * @param diffuser_index Index of the diffuser in the mesh forward map.
         * @return Source constituent values, or an error if required intake samples are unavailable.
         */
        std::expected<std::vector<double>, precice::SourceSinkConnectionsError> getSourceConstituents(
            const c_sumo::NF2FFData& diffuser, const std::vector<c_sumo::IntakeData>& intakes,
            const double intake_weight_norm, const precice::Mesh& mesh, const std::size_t diffuser_index)
        {
            auto constituents = diffuser.constituents;
            if (!(diffuser.intake_flow_rate > minimum_intake_flow_rate) ||
                diffuser.constituents_operator != c_sumo::ConstituentsOperator::Excess)
            {
                return constituents;
            }
            if (diffuser_index >= mesh.forward_map.size() || !mesh.forward_map[diffuser_index].has_intake)
            {
                return std::unexpected(precice::SourceSinkConnectionsError{
                    "NF2FF intake constituents require an intake sample in the preCICE mesh."});
            }
            ASSIGN_OR_RETURN(const auto intake_constituents, getDepthAveragedIntakeConstituents(mesh, diffuser_index));
            for (const auto& intake : intakes)
            {
                for (std::size_t index = 0; index < constituents.size(); index++)
                {
                    constituents[index] +=
                        intake_constituents[index] * intake.weight.value_or(1.0) / intake_weight_norm;
                }
            }
            return constituents;
        }

        /**
         * @brief Appends source-only discharge connections.
         * @param diffuser NF2FF result containing source flow and original source count.
         * @param sources Source points, including any generated diffuser track.
         * @param source_weight_norm Source weight denominator; must be positive.
         * @param constituents Constituent values to assign to each source.
         * @param connections Output buffers to append to.
         */
        void addSourceConnections(const c_sumo::NF2FFData& diffuser,
                                  const std::vector<c_sumo::SourceOrSinkData>& sources, const double source_weight_norm,
                                  const std::vector<double>& constituents, precice::SourceSinkConnections& connections)
        {
            const bool single_nf2ff_source = diffuser.sources.size() == 1;
            // momentum_magnitude must be scaled by weight_fraction^2 to match the behavior of the original
            // DIMR-exchange:
            // - In the FM adapter: source_sinks%area = sources_sinks_discharge / sources_momentum_magnitude_weighted
            // - Comment copied from nearfield.f90::dischargeToSrc, line 828:
            //       Area of this fraction is total area divided by the weight factor:
            //       Qtot**2/Atot must be conserved when dividing it over multiple cells (where we can choose a1, a2,
            //       ...):
            //                  Qtot**2/Atot                         = (Qtot*w1)**2/a1 + (Qtot*w2)**2/a2 + ...
            //       Since w1+w2+...=1.0, we can write this as:
            //               w1*Qtot**2/Atot + w2*Qtot**2/Atot + ... = (Qtot*w1)**2/a1 + (Qtot*w2)**2/a2 + ...
            //       =>
            //               wi*Qtot**2/Atot  = (Qtot*wi)**2/ai
            //       =>
            //               ai = Atot / wi
            for (const auto& source : sources)
            {
                const double weight_fraction = source.weight.value_or(1.0) / source_weight_norm;
                const double discharge = diffuser.source_flow_rate * weight_fraction;
                const double source_z_top =
                    single_nf2ff_source ? (-source.z_coordinate + source.half_plume_height) : -source.z_coordinate;
                const double source_z_bottom =
                    single_nf2ff_source ? (-source.z_coordinate - source.half_plume_height) : -source.z_coordinate;
                const double source_moment_magnitude_weighted =
                    source.velocity ? source.velocity->magnitude * (weight_fraction * weight_fraction) : 0.0;
                const double source_moment_direction = source.velocity ? source.velocity->direction : 0.0;
                connections.add_entry(0.0, 0.0, 0.0, 0.0, source.x_coordinate, source.y_coordinate, source_z_bottom,
                                      source_z_top, discharge, source_moment_magnitude_weighted,
                                      source_moment_direction, constituents);
            }
        }

        /**
         * @brief Appends intake-only discharge connections when intake flow is active.
         * @param diffuser NF2FF result containing intake flow.
         * @param intakes Intake points, as returned by @ref getIntakes.
         * @param intake_weight_norm Intake weight denominator; must be positive.
         * @param connections Output buffers to append to.
         */
        void addIntakeConnections(const c_sumo::NF2FFData& diffuser, const std::vector<c_sumo::IntakeData>& intakes,
                                  const double intake_weight_norm, precice::SourceSinkConnections& connections)
        {
            if (!(diffuser.intake_flow_rate > minimum_intake_flow_rate))
            {
                return;
            }
            for (const auto& intake : intakes)
            {
                const double discharge = diffuser.intake_flow_rate * intake.weight.value_or(1.0) / intake_weight_norm;
                connections.add_entry(intake.x_coordinate, intake.y_coordinate, -intake.z_coordinate,
                                      -intake.z_coordinate, 0.0, 0.0, 0.0, 0.0, discharge, 0.0, 0.0, {});
            }
        }

        /**
         * @brief Converts one diffuser's NF2FF result into source/sink connections.
         *
         * Appends entrainment, source, then intake connections.
         * @param settings Diffuser settings containing the optional fallback intake.
         * @param diffuser NF2FF result to convert.
         * @param mesh Mesh providing intake constituent samples.
         * @param diffuser_index Index of the diffuser in the mesh forward map.
         * @param connections Output buffers to append to.
         * @return Success, or an error for invalid source, entrainment, constituent, or intake data.
         * @note Connections appended before an error remain in @p connections.
         */
        std::expected<void, precice::SourceSinkConnectionsError> convertDiffuser(
            const c_sumo::DiffuserSettings& settings, const c_sumo::NF2FFData& diffuser, const precice::Mesh& mesh,
            const std::size_t diffuser_index, precice::SourceSinkConnections& connections)
        {
            if (diffuser.sources.empty())
            {
                return std::unexpected(precice::SourceSinkConnectionsError{"NF2FF must contain at least one source."});
            }
            if (diffuser.constituents.size() > precice::constituent_ids.size())
            {
                return std::unexpected(precice::SourceSinkConnectionsError{
                    "NF2FF contains more constituents than the preCICE source/sink data supports."});
            }
            // Expand an unmodelled diffuser before using its sources in either stage.
            const auto sources =
                c_sumo::isDiffuserModelled(diffuser) ? diffuser.sources : c_sumo::createDiffuserModel(diffuser);
            // Keep the denominators at least one so underspecified weights do not amplify discharge.
            const double source_weight_norm = normalizedWeight(sources);
            RETURN_IF_ERROR(addEntrainmentConnections(diffuser, sources, source_weight_norm, connections));
            ASSIGN_OR_RETURN(const auto intakes, getIntakes(diffuser, settings));
            const double intake_weight_norm = normalizedWeight(intakes);
            ASSIGN_OR_RETURN(const auto constituents,
                             getSourceConstituents(diffuser, intakes, intake_weight_norm, mesh, diffuser_index));
            addSourceConnections(diffuser, sources, source_weight_norm, constituents, connections);
            addIntakeConnections(diffuser, intakes, intake_weight_norm, connections);
            return {};
        }
    } // namespace

    std::expected<precice::SourceSinkConnections, precice::SourceSinkConnectionsError> convertCSumoToPrecice(
        const std::vector<c_sumo::DiffuserSettings>& diffuser_settings,
        const std::vector<c_sumo::NF2FFData>& near_field_data, const precice::Mesh& csumo_3d_mesh)
    {
        if (diffuser_settings.size() != near_field_data.size())
        {
            return std::unexpected(precice::SourceSinkConnectionsError{
                "The number of C-SUMO diffuser settings and NF2FF results must match."});
        }
        precice::SourceSinkConnections source_sink_connections{};
        for (std::size_t diffuser_index = 0; diffuser_index < near_field_data.size(); diffuser_index++)
        {
            RETURN_IF_ERROR(convertDiffuser(diffuser_settings[diffuser_index], near_field_data[diffuser_index],
                                            csumo_3d_mesh, diffuser_index, source_sink_connections));
        }

        return source_sink_connections;
    }

} // namespace pre_c_sumo
