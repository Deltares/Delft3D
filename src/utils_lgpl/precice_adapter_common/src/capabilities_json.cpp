/** @file capabilities_json.cpp
 *  @brief Serialize adapter capability declarations using nlohmann_json.
 */
#include "capabilities_json.h"

#include <nlohmann/json.hpp>

#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <exception>
#include <new>
#include <stdexcept>
#include <string>

/** @brief Serialize a capability snapshot without propagating C++ exceptions across the C ABI. */
int precice_capabilities_to_json(const char *participant, size_t participant_length,
                                const char *version, size_t version_length,
                                const precice_mesh_json *meshes, size_t mesh_count,
                                const precice_quantity_json *quantities, size_t quantity_count,
                                char **output, size_t *output_length, char *error, size_t error_size)
{
    if (output == nullptr || output_length == nullptr || error == nullptr || error_size == 0) {
        return -1;
    }
    *output = nullptr;
    *output_length = 0;
    error[0] = '\0';
    try {
        if (participant == nullptr || version == nullptr ||
            (mesh_count != 0 && meshes == nullptr) || (quantity_count != 0 && quantities == nullptr)) {
            throw std::invalid_argument("Invalid preCICE capability input.");
        }
        using json = nlohmann::ordered_json;
        json document = {{"format_version", 1},
                         {"participant", std::string(participant, participant_length)},
                         {"version", std::string(version, version_length)},
                         {"meshes", json::array()},
                         {"quantities", json::array()}};
        for (size_t i = 0; i < mesh_count; ++i) {
            const auto &mesh = meshes[i];
            if (mesh.name_length > sizeof(mesh.name)) {
                throw std::invalid_argument("preCICE mesh name is too long.");
            }
            document["meshes"].push_back({{"name", std::string(mesh.name, mesh.name_length)},
                                           {"dimensions", mesh.dimensions},
                                           {"provided", mesh.provided != 0},
                                           {"is_active", mesh.is_active != 0}});
        }
        for (size_t i = 0; i < quantity_count; ++i) {
            const auto &quantity = quantities[i];
            if (quantity.name_length > sizeof(quantity.name) || quantity.mesh_length > sizeof(quantity.mesh) ||
                quantity.direction_length > sizeof(quantity.direction)) {
                throw std::invalid_argument("preCICE quantity identifier is too long.");
            }
            document["quantities"].push_back({{"name", std::string(quantity.name, quantity.name_length)},
                                               {"mesh", std::string(quantity.mesh, quantity.mesh_length)},
                                               {"direction", std::string(quantity.direction, quantity.direction_length)},
                                               {"is_active", quantity.is_active != 0}});
        }
        const std::string serialized = document.dump(2);
        auto *buffer = static_cast<char *>(std::malloc(serialized.size() + 1));
        if (buffer == nullptr) {
            throw std::bad_alloc();
        }
        std::memcpy(buffer, serialized.c_str(), serialized.size() + 1);
        *output = buffer;
        *output_length = serialized.size();
        return 0;
    } catch (const std::exception &exception) {
        std::snprintf(error, error_size, "%s", exception.what());
    } catch (...) {
        std::snprintf(error, error_size, "%s", "Unknown error serializing preCICE capabilities.");
    }
    return -1;
}

/** @brief Release the buffer allocated by precice_capabilities_to_json. */
void precice_free_json(char *output)
{
    std::free(output);
}
