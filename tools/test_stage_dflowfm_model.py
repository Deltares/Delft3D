import argparse
import io
import json
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from unittest.mock import patch

from stage_dflowfm_model import (
    ModelCollector,
    copy_file,
    file_inventory,
    main,
    parse_file_size,
    stage_model,
)


class ModelCollectorTest(unittest.TestCase):
    def test_parse_file_size(self) -> None:
        for value, expected in (
            ("0", 0),
            ("100", 100),
            ("1KB", 1000),
            ("1KiB", 1024),
            ("500MB", 500_000_000),
            (" 1.5 gib ", 3 * 1024**3 // 2),
            ("5GiB", 5 * 1024**3),
            ("2TB", 2 * 1000**4),
        ):
            with self.subTest(value=value):
                self.assertEqual(expected, parse_file_size(value))
        for value in ("-1", "nan", "inf", "5GBjunk", "0.1B", "", "2XB"):
            with self.subTest(value=value):
                with self.assertRaises(argparse.ArgumentTypeError):
                    parse_file_size(value)

    def test_size_limit_excludes_only_files_strictly_over_limit(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            source = root / "source"
            destination = root / "local"
            source.mkdir()
            mdu = source / "model.mdu"
            mdu.write_text("NetFile = exact.nc large.nc\n", encoding="utf-8")
            (source / "exact.nc").write_bytes(b"x" * 100)
            large = source / "large.nc"
            large.write_bytes(b"x" * 101)

            collector, _ = stage_model(mdu, destination, max_file_size=100)

            self.assertTrue((destination / "exact.nc").is_file())
            self.assertFalse((destination / "large.nc").exists())
            self.assertEqual({large: 101}, collector.oversized_files)
            self.assertNotIn(large, collector.files)
            self.assertEqual(2, collector.copied_files)
            self.assertEqual(mdu.stat().st_size + 100, collector.copied_bytes)
            self.assertEqual(mdu.read_bytes(), (destination / "model.mdu").read_bytes())
            manifest = json.loads((destination / "stage_manifest.json").read_text())
            self.assertEqual(100, manifest["max_file_size"])
            self.assertEqual(
                [{"path": str(large), "size": 101}], manifest["oversized_files"]
            )
            self.assertFalse(collector.missing)

    def test_size_limit_still_discovers_dependencies_of_oversized_container(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            source = root / "source"
            destination = root / "local"
            source.mkdir()
            mdu = source / "model.mdu"
            mdu.write_text("ExtForceFile = large.ext\n", encoding="utf-8")
            container = source / "large.ext"
            container.write_text("forcingFile = child.bc\n" + "#" * 100, encoding="utf-8")
            (source / "child.bc").write_bytes(b"forcing")

            collector, _ = stage_model(mdu, destination, max_file_size=100)

            self.assertIn(container, collector.oversized_files)
            self.assertFalse((destination / "large.ext").exists())
            self.assertEqual(b"forcing", (destination / "child.bc").read_bytes())

    def test_size_limit_does_not_remove_existing_destination_file(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            source = root / "source"
            destination = root / "local"
            source.mkdir()
            destination.mkdir()
            mdu = source / "model.mdu"
            mdu.write_text("NetFile = large.nc\n", encoding="utf-8")
            (source / "large.nc").write_bytes(b"x" * 101)
            (destination / "large.nc").write_bytes(b"existing")

            stage_model(mdu, destination, max_file_size=100, overwrite=True)

            self.assertEqual(b"existing", (destination / "large.nc").read_bytes())

    def test_cli_reports_oversized_files_for_dry_run_and_unattended_copy(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            source = root / "source"
            source.mkdir()
            mdu = source / "model.mdu"
            mdu.write_text("NetFile = large.nc\n", encoding="utf-8")
            (source / "large.nc").write_bytes(b"x" * 101)
            for mode in ("--dry-run", "--yes"):
                with self.subTest(mode=mode):
                    destination = root / mode.lstrip("-")
                    output = io.StringIO()
                    with patch("sys.argv", [
                        "stage_dflowfm_model.py", str(mdu), str(destination),
                        "--max-file-size", "100B", "--no-progress", mode,
                    ]), redirect_stdout(output):
                        self.assertEqual(0, main())
                    self.assertIn("Excluded by file-size limit: 1 files", output.getvalue())
                    self.assertIn("model references are unchanged", output.getvalue())
                    self.assertFalse((destination / "large.nc").exists())
                    if mode == "--dry-run":
                        self.assertFalse(destination.exists())
                    else:
                        self.assertTrue((destination / "model.mdu").exists())

    def test_negative_size_limit_is_rejected(self) -> None:
        with self.assertRaisesRegex(ValueError, "non-negative"):
            stage_model(Path("model.mdu"), Path("destination"), max_file_size=-1)

    def test_repeated_references_are_queued_and_resolved_only_once(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            mdu = root / "model.mdu"
            forcing = root / "forcing.ext"
            boundary = root / "shared.bc"
            mdu.write_text(
                "forcingFile = shared.bc\nExtForceFileNew = forcing.ext\n",
                encoding="utf-8",
            )
            forcing.write_text(
                "forcingFile = shared.bc\n" * 1000
                + "ExtForceFile = model.mdu\n",
                encoding="utf-8",
            )
            boundary.write_text("[Forcing]\n", encoding="utf-8")
            scans: list[tuple[int, int, Path]] = []
            collector = ModelCollector(
                mdu, on_scan=lambda found, queued, path: scans.append((found, queued, path))
            )
            with patch.object(Path, "resolve", autospec=True, side_effect=Path.resolve) as resolve:
                files = collector.collect()

            self.assertEqual({mdu, forcing, boundary}, files)
            self.assertEqual(3, len(scans))
            self.assertLessEqual(max(queued for _, queued, _ in scans), 1)
            boundary_resolutions = [
                call for call in resolve.call_args_list if call.args[0] == boundary
            ]
            self.assertEqual(1, len(boundary_resolutions))

    def test_shapefile_sidecars_are_collected_only_once(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            mdu = root / "model.mdu"
            shape = root / "boundary.shp"
            index = root / "boundary.shx"
            mdu.write_text(
                "ShapeFile = boundary.shp\nIndexFile = boundary.shx\n",
                encoding="utf-8",
            )
            shape.write_bytes(b"shape")
            index.write_bytes(b"index")
            scanned: list[Path] = []
            collector = ModelCollector(
                mdu, on_scan=lambda _found, _queued, path: scanned.append(path)
            )

            self.assertEqual({mdu, shape, index}, collector.collect())
            self.assertEqual(3, len(scanned))

    def test_collects_backslash_continued_file_list(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            run = root / "run"
            geometry = root / "geometry"
            run.mkdir()
            geometry.mkdir()
            mdu = run / "model.mdu"
            mdu.write_text(
                "CrsFile = ../geometry/first.pli \\ # first cross section\n"
                "          ../geometry/second.pli \\\n"
                "          local.pli # local addition\n",
                encoding="utf-8",
            )
            (geometry / "first.pli").write_text("first", encoding="utf-8")
            (geometry / "second.pli").write_text("second", encoding="utf-8")
            (run / "local.pli").write_text("local", encoding="utf-8")

            collector = ModelCollector(mdu)
            files = collector.collect()

            self.assertEqual(4, len(files))
            self.assertFalse(collector.missing)

    def test_confirmed_plan_copies_without_another_scan(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            source = root / "source"
            destination = root / "local"
            source.mkdir()
            mdu = source / "model.mdu"
            data = source / "data.nc"
            mdu.write_text("NetFile = data.nc\n", encoding="utf-8")
            data.write_bytes(b"data")
            confirmations: list[set[Path]] = []

            collector, _ = stage_model(
                mdu,
                destination,
                confirm_copy=lambda plan, _root: confirmations.append(set(plan.files)) or True,
            )

            self.assertEqual([collector.files], confirmations)
            self.assertFalse(collector.cancelled)
            self.assertEqual(b"data", (destination / "data.nc").read_bytes())

    def test_declined_plan_changes_nothing(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            source = root / "source"
            destination = root / "local"
            source.mkdir()
            mdu = source / "model.mdu"
            mdu.write_text("[General]\n", encoding="utf-8")

            collector, _ = stage_model(
                mdu, destination, confirm_copy=lambda _plan, _root: False
            )

            self.assertTrue(collector.cancelled)
            self.assertFalse(destination.exists())

    def test_arl_file_is_collected_without_scanning_its_contents(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            mdu = root / "model.mdu"
            distribution = root / "trachytopes.arl"
            mdu.write_text("TrtL = trachytopes.arl\n", encoding="utf-8")
            distribution.write_text(
                "1 1 100 0.5\nFILENAME = must_not_be_followed.dat\n",
                encoding="utf-8",
            )

            collector = ModelCollector(mdu)
            files = collector.collect()

            self.assertEqual({mdu.resolve(), distribution.resolve()}, files)
            self.assertFalse(collector.missing)

    def test_bc_file_is_collected_without_scanning_its_contents(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            mdu = root / "model.mdu"
            forcing = root / "large.bc"
            mdu.write_text("forcingFile = large.bc\n", encoding="utf-8")
            forcing.write_text(
                "[Forcing]\nFILENAME = must_not_be_followed.nc\n",
                encoding="utf-8",
            )

            collector = ModelCollector(mdu)
            files = collector.collect()

            self.assertEqual({mdu.resolve(), forcing.resolve()}, files)
            self.assertFalse(collector.missing)

    def test_collects_file_valued_structure_parameter(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            mdu = root / "model.mdu"
            structures = root / "structures.ini"
            timeseries = root / "gate.tim"
            mdu.write_text("StructureFile = structures.ini\n", encoding="utf-8")
            structures.write_text(
                "[structure]\n"
                "CrestLevel = -5.85\n"
                "GateLowerEdgeLevel = gate.tim\n",
                encoding="utf-8",
            )
            timeseries.write_text("0 0\n", encoding="utf-8")

            collector = ModelCollector(mdu)
            files = collector.collect()

            self.assertEqual({mdu.resolve(), structures.resolve(), timeseries.resolve()}, files)
            self.assertFalse(collector.missing)

    def test_rerun_skips_matching_file_and_repairs_wrong_size(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            source = root / "source"
            destination = root / "local"
            source.mkdir()
            destination.mkdir()
            mdu = source / "model.mdu"
            data = source / "data.nc"
            mdu.write_text("NetFile = data.nc\n", encoding="utf-8")
            data.write_bytes(b"correct data")
            (destination / "model.mdu").write_text(
                "NetFile = data.nc\n", encoding="utf-8"
            )
            (destination / "data.nc").write_bytes(b"bad")
            mdu_timestamp = (destination / "model.mdu").stat().st_mtime_ns

            collector, _ = stage_model(mdu, destination)

            self.assertEqual(mdu_timestamp, (destination / "model.mdu").stat().st_mtime_ns)
            self.assertEqual(b"correct data", (destination / "data.nc").read_bytes())
            self.assertEqual(1, collector.copied_files)
            self.assertEqual(len(b"correct data"), collector.copied_bytes)
            self.assertEqual(1, collector.skipped_files)

    def test_collects_space_separated_relative_file_list(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            run = root / "run"
            geometry = root / "geometry"
            run.mkdir()
            geometry.mkdir()
            mdu = run / "model.mdu"
            mdu.write_text(
                "ThinDamFile = ../geometry/first.pli ../geometry/second.pli "
                "../geometry/third.pli\n",
                encoding="utf-8",
            )
            for name in ("first.pli", "second.pli", "third.pli"):
                (geometry / name).write_text(name, encoding="utf-8")

            collector = ModelCollector(mdu)
            files = collector.collect()

            self.assertEqual(4, len(files))
            self.assertFalse(collector.missing)

    def test_scan_callback_visits_every_collected_file(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            mdu = root / "model.mdu"
            child = root / "child.ext"
            mdu.write_text("ExtForceFile = child.ext\n", encoding="utf-8")
            child.write_text("[Boundary]\n", encoding="utf-8")
            scanned: list[Path] = []

            collector = ModelCollector(
                mdu, on_scan=lambda _found, _queued, path: scanned.append(path)
            )
            files = collector.collect()

            self.assertEqual(files, set(scanned))

    def test_copy_file_reports_all_copied_bytes(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            source = root / "source.dat"
            target = root / "target.dat"
            content = b"test data" * 1024
            source.write_bytes(content)
            reported_bytes: list[int] = []

            copy_file(source, target, reported_bytes.append)

            self.assertEqual(content, target.read_bytes())
            self.assertEqual(len(content), sum(reported_bytes))

    def test_excluded_reference_is_recorded_and_not_staged(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            source = root / "source"
            destination = root / "local"
            source.mkdir()
            (source / "model.mdu").write_text(
                "ExtForceFile = forcing.ext\n", encoding="utf-8"
            )
            (source / "forcing.ext").write_text(
                "FILENAME = meteo/large.nc\n", encoding="utf-8"
            )
            (source / "meteo").mkdir()
            (source / "meteo" / "large.nc").write_bytes(b"large")

            collector, _ = stage_model(
                source / "model.mdu",
                destination,
                exclude_patterns=["*/meteo/*"],
            )

            self.assertEqual(2, len(collector.files))
            self.assertEqual(1, len(collector.excluded))
            self.assertFalse((destination / "meteo" / "large.nc").exists())

    def test_file_inventory_is_largest_first(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            small = root / "small.dat"
            large = root / "large.dat"
            small.write_bytes(b"a" * 10)
            large.write_bytes(b"b" * 2048)

            inventory = file_inventory([small, large])

            self.assertIn("2.00 KiB", inventory[0])
            self.assertIn(str(large), inventory[0])
            self.assertIn("10.00 B", inventory[1])
            self.assertIn(str(small), inventory[1])

    def test_collects_nested_references_from_run_directory(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            run = root / "computations" / "case"
            inputs = root / "inputs"
            run.mkdir(parents=True)
            inputs.mkdir()
            (run / "model.mdu").write_text(
                "[General]\nPathsRelativeToParent = 0\n"
                "[geometry]\nNetFile = grid_net.nc\n"
                "[external forcing]\nExtForceFileNew = ../../inputs/forcing.ext\n",
                encoding="utf-8",
            )
            (run / "grid_net.nc").write_bytes(b"netcdf")
            (inputs / "forcing.ext").write_text(
                "[Boundary]\nlocationFile = ../../inputs/boundary.pli\n"
                "forcingFile = ../../inputs/water level.bc\n",
                encoding="utf-8",
            )
            (inputs / "boundary.pli").write_text("boundary\n", encoding="utf-8")
            (inputs / "water level.bc").write_text("[Forcing]\n", encoding="utf-8")

            collector = ModelCollector(run / "model.mdu")
            files = collector.collect()

            self.assertEqual(5, len(files))
            self.assertFalse(collector.missing)

    def test_staging_preserves_parent_relative_structure(self) -> None:
        with tempfile.TemporaryDirectory() as temporary_directory:
            root = Path(temporary_directory)
            source = root / "source"
            run = source / "run"
            forcing = source / "forcing"
            destination = root / "local"
            run.mkdir(parents=True)
            forcing.mkdir()
            (run / "model.mdu").write_text(
                "PathsRelativeToParent = 1\nExtForceFileNew = ../forcing/input.ext\n",
                encoding="utf-8",
            )
            (forcing / "input.ext").write_text("forcingFile = data.bc\n", encoding="utf-8")
            (forcing / "data.bc").write_text("[Forcing]\n", encoding="utf-8")

            collector, source_root = stage_model(run / "model.mdu", destination)

            self.assertEqual(source, source_root)
            self.assertEqual(3, len(collector.files))
            self.assertTrue((destination / "run" / "model.mdu").is_file())
            self.assertTrue((destination / "forcing" / "data.bc").is_file())
            self.assertTrue((destination / "stage_manifest.json").is_file())


if __name__ == "__main__":
    unittest.main()