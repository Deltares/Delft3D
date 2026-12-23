import os
import re
import tempfile
import unittest
import warnings
from pathlib import Path

import generate


TEMPLATES = Path(__file__).resolve().parents[2].joinpath("packages", "dflowfm_lib", "templates")


class AliasGenerationTest(unittest.TestCase):
    def generate(self, source):
        with tempfile.TemporaryDirectory() as directory:
            directory = Path(directory)
            fortran_file = directory.joinpath("input.f90")
            fortran_file.write_text(source)
            file_list = directory.joinpath("files.txt")
            file_list.write_text(str(fortran_file))
            previous_directory = os.getcwd()
            try:
                os.chdir(directory)
                generate.main([str(file_list)], str(TEMPLATES))
                return {path.name: path.read_text() for path in directory.glob("*.inc")}
            finally:
                os.chdir(previous_directory)

    def case(self, output, name):
        return output.split(f'case("{name}")', 1)[1].split("case(", 1)[0]

    def test_unit_parsing_without_regex_warning(self):
        re.purge()
        with warnings.catch_warnings():
            warnings.simplefilter("error", FutureWarning)
            output = self.generate(
                'real :: length !< [m] Length {}\n'
                'real :: density !< [kg m-3] Density {}\n'
            )
        self.assertIn("[m] Length", self.case(output["bmi_get_var.inc"], "length"))
        self.assertIn("[kg m-3] Density", self.case(output["bmi_get_var.inc"], "density"))

    def test_aliases_inherit_metadata_and_target(self):
        output = self.generate(
            'real :: field(:) !< [m] Field '
            '{"location": "edge", "type": "double", "internal": "storage%field", '
            '"aliases": ["legacy", "older"], "writable": true}\n'
            '!$BMIEXPORT real :: existing(:) !< [m] Field '
            '{"type": "double", "shape": ["n"], "internal": "storage%field", "writable": true}\n'
        )
        self.assertIn("var_count = 4", output["bmi_get_var_count.inc"])
        for name in ("field", "legacy", "older", "existing"):
            self.assertIn(f'var_name = "{name}"', output["bmi_get_var_name.inc"])
            self.assertIn("c_loc(storage%field)", self.case(output["bmi_get_var.inc"], name))
            self.assertIn("storage%field(:) = ", self.case(output["bmi_set_var.inc"], name))
            self.assertIn("storage%field(c_start(1)", self.case(output["bmi_set_var_slice.inc"], name))
            self.assertIn("rank = 1", self.case(output["bmi_get_var_rank.inc"], name))
            self.assertIn('type_name = "double"', self.case(output["bmi_get_var_type.inc"], name))
        for name in ("field", "legacy", "older"):
            self.assertIn('location_name = "edge"', self.case(output["bmi_get_var_location.inc"], name))
            self.assertIn("size(storage%field, 1)", self.case(output["bmi_get_var_shape.inc"], name))
        self.assertIn("shape(1) = n", self.case(output["bmi_get_var_shape.inc"], "existing"))

    def test_rejects_invalid_aliases(self):
        for aliases in ('"legacy"', '[""]', '[1]', '["bad\\"name"]', '["bad\\nname"]'):
            with self.subTest(aliases=aliases):
                source = f'real :: field !< [m] Field {{"aliases": {aliases}}}\n'
                with self.assertLogs(level="ERROR") as logs:
                    with self.assertRaisesRegex(ValueError, r"Errors were encountered .* \(1 in total\)"):
                        self.generate(source)
                self.assertRegex(
                    logs.output[0],
                    r"Variable field has invalid BMI aliases\. File: .*input\.f90, line 1\.",
                )

    def test_rejects_alias_collisions(self):
        for source in (
            'real :: field !< [m] Field {"aliases": ["field"]}\n',
            'real :: field !< [m] Field {"aliases": ["legacy", "legacy"]}\n',
            'real :: field !< [m] Field {"aliases": ["legacy"]}\n'
            'real :: legacy !< [m] Legacy {}\n',
        ):
            with self.subTest(source=source):
                with self.assertRaisesRegex(ValueError, "Duplicate BMI"):
                    self.generate(source)

    def test_real_kind_maps_to_bmi_type(self):
        output = self.generate(
            'real :: plain !< [m] Plain {}\n'
            'real(sp) :: single !< [m] Single {}\n'
            'real(kind=hp), dimension(:) :: high !< [m] High {"shape": ["n"]}\n'
            'real(kind = dp) :: double !< [m] Double {}\n'
            'real(KIND=fp) :: flex !< [m] Flex {}\n'
            'REAL :: uppercase !< [m] Uppercase {}\n'
            'Double Precision :: uppercaselegacy !< [m] Uppercase legacy {}\n'
            'double precision :: legacy !< [m] Legacy {}\n'
        )
        expected = {"plain": "float", "single": "float", "high": "double",
                    "double": "double", "flex": "double", "uppercase": "float",
                    "uppercaselegacy": "double", "legacy": "double"}
        for name, bmi_type in expected.items():
            with self.subTest(name=name):
                self.assertIn(f'type_name = "{bmi_type}"', self.case(output["bmi_get_var_type.inc"], name))
        self.assertIn("x_1d_double_ptr", self.case(output["bmi_set_var.inc"], "high"))

    def test_rejects_unknown_real_kind(self):
        with self.assertLogs(level="ERROR") as logs:
            with self.assertRaisesRegex(ValueError, r"Errors were encountered .* \(1 in total\)"):
                self.generate('real(kind=qp) :: field !< [m] Field {}\n')
        self.assertRegex(
            logs.output[0],
            r"Invalid bmi type found for variable field: real \(kind: qp\)\. File: .*input\.f90, line 1\.",
        )

    def test_turbulence_declaration_exports_both_names(self):
        source_lines = TEMPLATES.parents[1].joinpath(
            "dflowfm_kernel", "src", "dflowfm_data", "m_turbulence.f90"
        ).read_text().splitlines()
        source = "\n".join(line for line in source_lines if ":: turbulent_kinetic_energy_wu " in line)
        output = self.generate(source)
        for name in ("turbulent_kinetic_energy_wu", "turkin1"):
            self.assertIn(f'var_name = "{name}"', output["bmi_get_var_name.inc"])
            self.assertIn("c_loc(turbulent_kinetic_energy_wu)", self.case(output["bmi_get_var.inc"], name))
            self.assertIn('location_name = "edge"', self.case(output["bmi_get_var_location.inc"], name))
            self.assertIn("shape(1) = lnkx", self.case(output["bmi_get_var_shape.inc"], name))
            self.assertIn("turbulent_kinetic_energy_wu(:) = ", self.case(output["bmi_set_var.inc"], name))


if __name__ == "__main__":
    unittest.main()
