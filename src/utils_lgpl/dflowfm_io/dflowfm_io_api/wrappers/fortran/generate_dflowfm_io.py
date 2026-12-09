"""Generate m_dflowfm_io_generated.f90 in the current working directory."""

import json
import re
from pathlib import Path


MODULE_TEMPLATE = """\
! Generated from mdu.json by generate_dflowfm_io.py. Do not edit.
module m_dflowfm_io_generated
   use, intrinsic :: iso_fortran_env, only: int64, real64
   use m_dflowfm_io_core, only: MduModelCore
{imports}
   implicit none(type, external)
   private

   type, extends(MduModelCore), public :: MduModel
   contains
{bindings}
   end type MduModel

contains

{accessors}
end module m_dflowfm_io_generated
"""

ACCESSOR_TEMPLATE = """\
   !> Gets the value of {key}.
   function get_{name}(model) result({value})
      class(MduModel), intent(in) :: model
      {result_type} :: {value}
      call mdu_get_{routine}_core(model, "{literal}", {value})
   end function get_{name}

   !> Sets the value of {key}.
   subroutine set_{name}(model, {value})
      class(MduModel), intent(in) :: model
      {input_type}, intent(in) :: {value}
      call mdu_set_{routine}_core(model, "{literal}", {value})
   end subroutine set_{name}
"""

NULLABLE_ACCESSOR_TEMPLATE = """\
   !> Gets the value of {key}.
   function get_{name}(model, has_value) result({value})
      class(MduModel), intent(in) :: model
      logical, intent(out) :: has_value
      {result_type} :: {value}
      call mdu_get_{routine}_core(model, "{literal}", {value}, has_value)
   end function get_{name}

   !> Sets the value of {key}.
   subroutine set_{name}(model, {value}, has_value)
      class(MduModel), intent(in) :: model
      {input_type}, intent(in) :: {value}
      logical, intent(in) :: has_value
      call mdu_set_{routine}_core(model, "{literal}", {value}, has_value)
   end subroutine set_{name}
"""


# Schema type: (core routine suffix, getter result, setter input)
TYPES = {
    "string": ("string", "character(len=:), allocatable", "character(len=*)"),
    "enum": ("string_enum", "character(len=:), allocatable", "character(len=*)"),
    "path": ("path", "character(len=:), allocatable", "character(len=*)"),
    "intbool": ("bool", "logical", "logical"),
    "int": ("int", "integer", "integer"),
    "intenum": ("int_enum", "integer", "integer"),
    "float": ("double", "real(kind=real64)", "real(kind=real64)"),
    "list[string]": ("string_list", "character(len=:), dimension(:), allocatable", "character(len=*), dimension(:)"),
    "list[path]": ("path_list", "character(len=:), dimension(:), allocatable", "character(len=*), dimension(:)"),
    "list[float]": ("double_list", "real(kind=real64), dimension(:), allocatable", "real(kind=real64), dimension(:)"),
    "datetime": ("datetime", "integer(kind=int64)", "integer(kind=int64)"),
}


def is_obsolete(entry):
    return entry.get("status", {}).get("value") == "obsolete"


def is_nullable(value_type):
    return value_type == "datetime"


def generate(schema):
    properties = {}
    for section in schema["ini_sections"]:
        if is_obsolete(section):
            continue
        for prop in section["ini_properties"]:
            if is_obsolete(prop):
                continue
            key = f"{section['name']}.{prop['key']}"
            name = re.sub(r"[^a-z0-9_]+", "_", key.lower())
            if len(name) > 59 or name in properties:  # Allow four characters for get_ / set_.
                raise ValueError(f"Invalid or duplicate Fortran procedure name for {key}")
            properties[name] = (key, prop)

    routines = sorted({TYPES[prop["value_type"]][0] for _, prop in properties.values()})
    imports = [
        f"   use m_dflowfm_io_core, only: mdu_get_{routine}_core, mdu_set_{routine}_core"
        for routine in routines
    ]
    bindings = [
        f"      procedure :: {action}_{name}"
        for action in ("get", "set")
        for name in properties
    ]
    accessors = [render_accessors(name, key, prop["value_type"]) for name, (key, prop) in properties.items()]
    return MODULE_TEMPLATE.format(
        imports="\n".join(imports),
        bindings="\n".join(bindings),
        accessors="\n".join(accessors),
    )


def render_accessors(name, key, value_type):
    routine, result_type, input_type = TYPES[value_type]
    template = NULLABLE_ACCESSOR_TEMPLATE if is_nullable(value_type) else ACCESSOR_TEMPLATE
    value = "epoch" if value_type == "datetime" else "values" if value_type.startswith("list[") else "value"
    return template.format(
        name=name,
        key=key,
        literal=key.replace('"', '""'),
        routine=routine,
        result_type=result_type,
        input_type=input_type,
        value=value,
    )


if __name__ == "__main__":
    schema_path = Path(__file__).resolve().parents[3] / "json" / "mdu.json"
    schema = json.loads(schema_path.read_text(encoding="utf-8"))
    Path("m_dflowfm_io_generated.f90").write_text(generate(schema), encoding="utf-8")
