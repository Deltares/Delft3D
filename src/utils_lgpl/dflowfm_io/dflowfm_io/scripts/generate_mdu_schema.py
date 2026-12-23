import argparse
import json
import os
import sys

# Maps the JSON "value_type" strings to the C++ ValueType enum names.
VALUE_TYPE_MAP = {
    "string": "String",
    "int": "Int",
    "float": "Float",
    "intbool": "IntBool",
    "path": "Path",
    "enum": "StringEnum",
    "intenum": "IntEnum",
    "list[path]": "PathList",
    "list[string]": "StringList",
    "list[float]": "FloatList",
    "datetime": "DateTime",
}

# Maps the JSON "format" strings to the C++ FormatType enum names.
FORMAT_TYPE_MAP = {
    "general": "General",
    "fixed": "Fixed",
    "scientific": "Scientific",
    "date": "Date",
    "datetime": "DateTime",
}

# Maps the JSON "status" strings to the C++ StatusType enum names.
STATUS_TYPE_MAP = {
    "GA": "Available",
    "research": "Research",
    "deprecated": "Deprecated",
    "obsolete": "Obsolete",
}

# Template for the generated C++ source. Literal braces are doubled so the
# string can be filled in with str.format(description=..., body=...).
CPP_TEMPLATE = """\
#include "MduSchema.h"

// This file is generated from mdu.json. Manual edits will be lost.

namespace dflowfm_io
{{
    /// @brief Builds an @ref MduSchema from the MDU specification.
    inline MduSchema buildMduSchema()
    {{
        return MduSchema {{
            {description},
            {{
{body}
            }}
        }};
    }}

}} // namespace dflowfm_io
"""


def cpp_string_literal(value):
    """Encode text as a C++ string literal, preserving its contents."""
    escapes = {
        "\\": "\\\\",
        '"': '\\"',
        "\n": "\\n",
        "\r": "\\r",
        "\t": "\\t",
    }
    escaped = "".join(escapes.get(char, char) for char in str(value))
    return f'"{escaped}"'


def render_default_value(prop):
    """Render the C++ initializer for ``.default_value`` or None if unsupported."""
    value = prop["default_value"]
    value_type = prop["value_type"]

    if value_type == "string":
        return f"std::string{{{cpp_string_literal(value)}}}"
    if value_type == "int":
        return str(value)
    if value_type == "float":
        return str(float(value))
    if value_type == "intbool":
        return "true" if value != 0 else "false"
    if value_type == "path":
        return f"std::filesystem::path{{{cpp_string_literal(value)}}}"
    if value_type == "enum":
        return f"StringEnumValue{{{cpp_string_literal(value)}}}"
    if value_type == "intenum":
        return f"IntEnumValue{{{value}}}"
    if value_type == "list[string]":
        items = ", ".join(cpp_string_literal(v) for v in value)
        return f"std::vector<std::string>{{{items}}}"
    if value_type == "list[path]":
        items = ", ".join(cpp_string_literal(v) for v in value)
        return f"std::vector<std::filesystem::path>{{{items}}}"
    if value_type == "list[float]":
        items = ", ".join(str(float(v)) for v in value)
        return f"std::vector<double>{{{items}}}"
    if value_type == "datetime":
        optional_type = "std::optional<std::chrono::system_clock::time_point>"
        if not value:
            return f"{optional_type}{{}}"
        year, month, day = int(value[0:4]), int(value[4:6]), int(value[6:8])
        time_point = f"std::chrono::sys_days{{std::chrono::year{{{year}}} / {month} / {day}}}"
        if len(value) > 8:
            hour, minute, second = int(value[8:10]), int(value[10:12]), int(value[12:14])
            time_point += (f" + std::chrono::hours{{{hour}}} + std::chrono::minutes{{{minute}}}"
                           f" + std::chrono::seconds{{{second}}}")
        return f"{optional_type}{{{time_point}}}"
    return None


def get_enum_entries(prop):
    """Return an ordered list of (value, status) tuples for an enum property."""
    enum_values = prop.get("enum_values", {})
    entries = []
    for (key, entry) in enum_values.items():
        status = entry.get("status", {}) if isinstance(entry, dict) else {}
        entries.append((key, status))
    return entries


def render_status(status, indent):
    """Render the Status block."""
    inner = " " * (indent + 4)
    status_type = STATUS_TYPE_MAP[status["value"]]
    comment = status.get("comment", "")
    since_release = status.get("since_release", "")
    sub_width = len(".comment") if comment else len(".type")

    def status_field(name, val):
        return f"{inner}{name.ljust(sub_width)} = {val}"

    status_lines = [status_field(".type", f"StatusType::{status_type}")]
    if comment:
        status_lines.append(status_field(".comment", cpp_string_literal(comment)))
    if since_release:
        status_lines.append(status_field(".since", cpp_string_literal(since_release)))
    body = ",\n".join(status_lines)
    return f"{{\n{body}\n{' ' * indent}}}"


def render_enum_value(value, status, indent):
    """Render a single EnumValueSchema block."""
    pad = " " * indent
    inner = " " * (indent + 4)
    width = len(".status") if status else len(".value")

    def field(name, val):
        return f"{inner}{name.ljust(width)} = {val}"

    field_blocks = [field(".value", cpp_string_literal(value))]
    if status:
        field_blocks.append(field(".status", render_status(status, indent + 4)))

    body = ",\n".join(field_blocks)
    return f"{pad}EnumValueSchema {{\n{body}\n{pad}}}"


def render_property(prop, indent, default_float_format):
    """Render a single PropertySchema block."""
    pad = " " * indent
    inner = " " * (indent + 4)
    width = len(".default_value") if "default_value" in prop else len(".description")

    required = bool(prop.get("validation", {}).get("is_required", False))
    value_type = VALUE_TYPE_MAP[prop["value_type"]]
    enum_entries = get_enum_entries(prop)
    status = prop.get("status", {})

    def field(name, val):
        return f"{inner}{name.ljust(width)} = {val}"

    field_blocks = [field(".key", cpp_string_literal(prop["key"]))]
    field_blocks.append(field(".value_type", f"ValueType::{value_type}"))
    default_value = render_default_value(prop)
    if default_value is not None:
        field_blocks.append(field(".default_value", default_value))

    format_key = prop.get("format")
    if format_key is None and prop["value_type"] in ("float", "list[float]"):
        format_key = default_float_format
    if format_key is not None:
        format_type = FORMAT_TYPE_MAP[format_key]
        field_blocks.append(field(".format", f"FormatType::{format_type}"))
        
    field_blocks.append(field(".description", cpp_string_literal(prop.get("description", ""))))

    if required:
        field_blocks.append(field(".required", "true"))
    if status:
        field_blocks.append(field(".status", render_status(status, indent + 4)))
    if enum_entries:
        enum_blocks = [render_enum_value(v, st, indent + 8) for v, st in enum_entries]
        enum_body = ",\n".join(enum_blocks)
        field_blocks.append(field(".enum_values", f"{{\n{enum_body}\n{inner}}}"))

    body = ",\n".join(field_blocks)
    return f"{pad}PropertySchema {{\n{body}\n{pad}}}"


def render_section(section, indent, default_float_format):
    """Render a single SectionSchema block."""
    pad = " " * indent
    inner = " " * (indent + 4)
    properties = section.get("ini_properties", [])
    status = section.get("status", {})

    # A section is required when it contains at least one required property.
    required = any(
        p.get("validation", {}).get("is_required", False) for p in properties
    )

    width = len(".description")

    def field(name, value):
        return f"{inner}{name.ljust(width)} = {value}"

    field_blocks = [field(".name", cpp_string_literal(section["name"]))]
    if required:
        field_blocks.append(field(".required", "true"))
    field_blocks.append(field(".description", cpp_string_literal(section.get("description", ""))))
    if status:
        field_blocks.append(field(".status", render_status(status, indent + 4)))

    prop_blocks = [render_property(p, indent + 8, default_float_format) for p in properties]
    props_body = ",\n".join(prop_blocks)
    field_blocks.append(field(".properties", f"{{\n{props_body}\n{inner}}}"))

    body = ",\n".join(field_blocks)
    return f"{pad}SectionSchema {{\n{body}\n{pad}}}"


def generate_schema_file(spec):
    """Generate the full C++ source from the parsed JSON specification."""
    sections = spec.get("ini_sections", [])
    default_float_format = spec.get("default_float_format", "general")
    section_blocks = [render_section(s, 16, default_float_format) for s in sections]

    description = cpp_string_literal(spec.get("description", ""))
    body = ",\n".join(section_blocks)

    return CPP_TEMPLATE.format(description=description, body=body)


def main():
    parser = argparse.ArgumentParser(description="Generate the C++ MDU schema source from mdu.json.")
    parser.add_argument("input", help="Path to the mdu.json specification.")
    parser.add_argument("output", help="Path of the C++ source file to generate.")
    args = parser.parse_args()

    with open(args.input, "r", encoding="utf-8") as f:
        spec = json.load(f)

    source = generate_schema_file(spec)

    output_dir = os.path.dirname(os.path.abspath(args.output))
    os.makedirs(output_dir, exist_ok=True)

    with open(args.output, "w", encoding="utf-8", newline="\n") as f:
        f.write(source)

    print(f"Generated {os.path.normpath(args.output)} from {os.path.normpath(args.input)}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
