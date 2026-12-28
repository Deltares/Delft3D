/** @file capabilities_json.cpp
 *  @brief Serialize and parse adapter capability declarations using nlohmann_json.
 */
#include "capabilities_json.h"

#include <nlohmann/json.hpp>

#include <cstdio>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <exception>
#include <limits>
#include <memory>
#include <new>
#include <stdexcept>
#include <string>
#include <unordered_set>
#include <vector>

struct precice_capabilities_json {
    std::string participant;
    std::string version;
    std::vector<precice_mesh_json> meshes;
    std::vector<precice_quantity_json> quantities;
};

namespace {
using json = nlohmann::json;

const json &required_field(const json &object, const char *name, const std::string &context)
{
    if (!object.is_object() || !object.contains(name)) {
        throw std::invalid_argument(context + " requires field '" + name + "'.");
    }
    return object.at(name);
}

std::string read_string(const json &object, const char *name, const std::string &context)
{
    const auto &field = required_field(object, name, context);
    if (!field.is_string()) {
        throw std::invalid_argument(context + "." + name + " must be a string.");
    }
    return field.get<std::string>();
}

void read_fixed_string(const json &object, const char *name, const std::string &context,
                       char *buffer, size_t capacity, size_t &length)
{
    const auto value = read_string(object, name, context);
    if (value.size() > capacity) {
        throw std::invalid_argument(context + "." + name + " exceeds the supported length.");
    }
    length = value.size();
    std::memcpy(buffer, value.data(), length);
}

bool read_boolean(const json &object, const char *name, const std::string &context)
{
    const auto &field = required_field(object, name, context);
    if (!field.is_boolean()) {
        throw std::invalid_argument(context + "." + name + " must be a boolean.");
    }
    return field.get<bool>();
}

int read_integer(const json &object, const char *name, const std::string &context)
{
    const auto &field = required_field(object, name, context);
    if (!field.is_number_integer()) {
        throw std::invalid_argument(context + "." + name + " must be an integer.");
    }
    if (field.is_number_unsigned()) {
        const auto value = field.get<std::uint64_t>();
        if (value > static_cast<std::uint64_t>(std::numeric_limits<int>::max())) {
            throw std::invalid_argument(context + "." + name + " exceeds the supported integer range.");
        }
        return static_cast<int>(value);
    }
    const auto value = field.get<std::int64_t>();
    if (value < std::numeric_limits<int>::min() || value > std::numeric_limits<int>::max()) {
        throw std::invalid_argument(context + "." + name + " exceeds the supported integer range.");
    }
    return static_cast<int>(value);
}
} // namespace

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

/** @brief Parse a snapshot and return borrowed views without propagating C++ exceptions. */
int precice_parse_capabilities(const char *input, size_t input_length, precice_capabilities_json **output,
                               precice_capabilities_view *view, char *error, size_t error_size)
{
    if (output == nullptr || view == nullptr || error == nullptr || error_size == 0) {
        return -1;
    }
    *output = nullptr;
    *view = {};
    error[0] = '\0';
    try {
        if (input == nullptr) {
            throw std::invalid_argument("JSON input is null.");
        }
        std::vector<std::unordered_set<std::string>> object_keys;
        const auto check_keys = [&object_keys](int, json::parse_event_t event, json &value) {
            if (event == json::parse_event_t::object_start) {
                object_keys.emplace_back();
            } else if (event == json::parse_event_t::key) {
                const auto key = value.get<std::string>();
                if (!object_keys.back().insert(key).second) {
                    throw std::invalid_argument("Duplicate JSON key '" + key + "'.");
                }
            } else if (event == json::parse_event_t::object_end) {
                object_keys.pop_back();
            }
            return true;
        };
        const auto document = json::parse(input, input + input_length, check_keys);
        if (read_integer(document, "format_version", "snapshot") != 1) {
            throw std::invalid_argument("Unsupported preCICE capability format version.");
        }
        auto snapshot = std::make_unique<precice_capabilities_json>();
        snapshot->participant = read_string(document, "participant", "snapshot");
        snapshot->version = read_string(document, "version", "snapshot");
        const auto &meshes = required_field(document, "meshes", "snapshot");
        const auto &quantities = required_field(document, "quantities", "snapshot");
        if (!meshes.is_array() || !quantities.is_array()) {
            throw std::invalid_argument("Snapshot meshes and quantities must be arrays.");
        }
        snapshot->meshes.reserve(meshes.size());
        for (size_t i = 0; i < meshes.size(); ++i) {
            const auto context = "meshes[" + std::to_string(i) + "]";
            precice_mesh_json mesh{};
            read_fixed_string(meshes[i], "name", context, mesh.name, sizeof(mesh.name), mesh.name_length);
            mesh.dimensions = read_integer(meshes[i], "dimensions", context);
            mesh.provided = read_boolean(meshes[i], "provided", context);
            mesh.is_active = read_boolean(meshes[i], "is_active", context);
            snapshot->meshes.push_back(mesh);
        }
        snapshot->quantities.reserve(quantities.size());
        for (size_t i = 0; i < quantities.size(); ++i) {
            const auto context = "quantities[" + std::to_string(i) + "]";
            precice_quantity_json quantity{};
            read_fixed_string(quantities[i], "name", context, quantity.name, sizeof(quantity.name), quantity.name_length);
            read_fixed_string(quantities[i], "mesh", context, quantity.mesh, sizeof(quantity.mesh), quantity.mesh_length);
            read_fixed_string(quantities[i], "direction", context, quantity.direction, sizeof(quantity.direction),
                              quantity.direction_length);
            quantity.is_active = read_boolean(quantities[i], "is_active", context);
            snapshot->quantities.push_back(quantity);
        }
        view->participant = snapshot->participant.data();
        view->participant_length = snapshot->participant.size();
        view->version = snapshot->version.data();
        view->version_length = snapshot->version.size();
        view->meshes = snapshot->meshes.data();
        view->mesh_count = snapshot->meshes.size();
        view->quantities = snapshot->quantities.data();
        view->quantity_count = snapshot->quantities.size();
        *output = snapshot.release();
        return 0;
    } catch (const std::exception &exception) {
        std::snprintf(error, error_size, "%s", exception.what());
    } catch (...) {
        std::snprintf(error, error_size, "%s", "Unknown error parsing preCICE capabilities.");
    }
    return -1;
}

/** @brief Release a parsed snapshot and its borrowed views. */
void precice_free_capabilities(precice_capabilities_json *snapshot)
{
    delete snapshot;
}
