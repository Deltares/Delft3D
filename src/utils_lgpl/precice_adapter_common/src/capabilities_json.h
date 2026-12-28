#ifndef PRECICE_ADAPTER_CAPABILITIES_JSON_H
#define PRECICE_ADAPTER_CAPABILITIES_JSON_H

#include <stddef.h>

#ifdef __cplusplus
extern "C" {
#endif

/** @brief C-compatible mesh declaration; character arrays are length-delimited UTF-8. */
typedef struct {
    char name[50];       /**< Mesh name, not necessarily NUL-terminated. */
    size_t name_length;  /**< Number of bytes used in name, at most 50. */
    int dimensions;      /**< Number of spatial dimensions. */
    int provided;        /**< Nonzero if this participant provides the mesh. */
    int is_active;       /**< Nonzero if the mesh is active. */
} precice_mesh_json;

/** @brief C-compatible directional exchange declaration; strings are length-delimited UTF-8. */
typedef struct {
    char name[50];           /**< Quantity name, not necessarily NUL-terminated. */
    char mesh[50];           /**< Mesh name, not necessarily NUL-terminated. */
    char direction[5];       /**< Exchange direction, not necessarily NUL-terminated. */
    size_t name_length;      /**< Number of bytes used in name, at most 50. */
    size_t mesh_length;      /**< Number of bytes used in mesh, at most 50. */
    size_t direction_length; /**< Number of bytes used in direction, at most 5. */
    int is_active;           /**< Nonzero if the exchange is active. */
} precice_quantity_json;

/** @brief Borrowed views into a parsed snapshot, valid until its handle is freed. */
typedef struct {
    const char *participant;                 /**< Participant bytes. */
    size_t participant_length;               /**< Participant length in bytes. */
    const char *version;                     /**< Version bytes. */
    size_t version_length;                   /**< Version length in bytes. */
    const precice_mesh_json *meshes;          /**< Mesh declarations. */
    size_t mesh_count;                       /**< Number of meshes. */
    const precice_quantity_json *quantities; /**< Exchange declarations. */
    size_t quantity_count;                   /**< Number of exchanges. */
} precice_capabilities_view;

/** @brief Opaque owner of a parsed snapshot and its borrowed views. */
typedef struct precice_capabilities_json precice_capabilities_json;

/**
 * @brief Serialize a capability snapshot as UTF-8 JSON.
 *
 * Participant and version are non-null, length-delimited strings. Mesh and
 * quantity arrays may be null only when their respective counts are zero.
 * The output, output_length and error pointers must be non-null, and
 * error_size must be positive.
 *
 * @param[in] participant Participant name.
 * @param[in] participant_length Participant name length in bytes.
 * @param[in] version Engine version.
 * @param[in] version_length Version length in bytes.
 * @param[in] meshes Mesh declarations.
 * @param[in] mesh_count Number of mesh declarations.
 * @param[in] quantities Exchange declarations.
 * @param[in] quantity_count Number of exchange declarations.
 * @param[out] output On success, a NUL-terminated buffer owned by the caller;
 *                    release it with precice_free_json.
 * @param[out] output_length JSON byte count, excluding the terminating NUL.
 * @param[out] error NUL-terminated diagnostic on failure; may be truncated.
 * @param[in] error_size Size of the diagnostic buffer in bytes.
 * @return 0 on success, -1 on failure. With valid output and error arguments,
 *         failure leaves output null and output_length zero.
 */
int precice_capabilities_to_json(const char *participant, size_t participant_length,
                                const char *version, size_t version_length,
                                const precice_mesh_json *meshes, size_t mesh_count,
                                const precice_quantity_json *quantities, size_t quantity_count,
                                char **output, size_t *output_length, char *error, size_t error_size);

/** @brief Release a buffer returned by precice_capabilities_to_json; null is allowed. */
void precice_free_json(char *output);

/**
 * @brief Parse and validate a format-version-1 capability snapshot.
 *
 * Strings are length-delimited UTF-8. The input, output, view and error must
 * be non-null and error_size must be positive. On success, view points into
 * output and remains valid until precice_free_capabilities is called.
 *
 * @param[in] input JSON bytes.
 * @param[in] input_length Number of JSON bytes.
 * @param[out] output Owned snapshot handle.
 * @param[out] view Borrowed snapshot data.
 * @param[out] error NUL-terminated diagnostic on failure; may be truncated.
 * @param[in] error_size Diagnostic buffer size in bytes.
 * @return 0 on success; -1 on failure. With valid output arguments, failure
 *         leaves output null and view empty.
 */
int precice_parse_capabilities(const char *input, size_t input_length, precice_capabilities_json **output,
                               precice_capabilities_view *view, char *error, size_t error_size);

/** @brief Release a parsed snapshot and invalidate its borrowed views; null is allowed. */
void precice_free_capabilities(precice_capabilities_json *snapshot);

#ifdef __cplusplus
}
#endif

#endif
