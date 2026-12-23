"""Negative controls for the PR smoke gate and the coverage listing check."""

import argparse
import io
import json
import shutil
import stat
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from unittest.mock import patch

import builtin_oracles as runner


class GateTests(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.root = Path(work.name)
        (self.root / "targets").mkdir()
        (self.root / "targets/control.roc").write_text("app [target] {}")
        self.row = "control targets/control.roc ff\n"
        self.inventory = self.root / "inventory.txt"
        self.inventory.write_text(self.row)
        self.report = {
            "format": "roc-star-quality/2", "target": "control", "command": "check",
            "outcome": "passed",
            "examples": [{
                "name": "boundary", "outcome": "passed", "metric_valid": True,
                "trace_rules_passed": True,
                "observations": [{"name": "op", "complete": True}],
            }],
            "goals": {
                "status": "reached", "required": True, "declared": 2,
                "inventory": [{"name": "boundary", "reached": True},
                              {"name": "mutant:truncated", "reached": True}],
            },
        }

    def test_control(self):
        self.assertEqual(list(runner.inventory(self.root)), ["control"])
        runner.validate(self.report, "control", "check")

    def test_missing_or_duplicate_target(self):
        for rows in ["", self.row * 2]:
            self.inventory.write_text(rows)
            with self.assertRaises(ValueError):
                runner.inventory(self.root)

    def test_unavailable_or_invalid_archive(self):
        with patch.object(runner, "ROOT", self.root), patch.object(runner, "CACHE", self.root):
            with self.assertRaises(FileNotFoundError):
                runner.dependencies()
            vendor = self.root / "vendor"
            vendor.mkdir()
            (vendor / (runner.PACKAGES[0][2] + ".tar.zst")).write_bytes(b"wrong bytes")
            with self.assertRaisesRegex(ValueError, "SHA-256"):
                runner.dependencies()

    def test_empty_examples(self):
        self.report["examples"] = []
        with self.assertRaises(ValueError):
            runner.validate(self.report, "control", "check")

    def test_invalid_observations(self):
        for key, value in [("metric_valid", False), ("trace_rules_passed", False),
                           ("outcome", "rejected"), ("observations", []),
                           ("observations", [{"complete": False}])]:
            with self.subTest(key=key), patch.dict(self.report["examples"][0], {key: value}):
                with self.assertRaises(ValueError):
                    runner.validate(self.report, "control", "check")

    def test_unreached_goal_or_absent_mutation_check(self):
        goals = self.report["goals"]
        for change in [{"status": "unreached"}, {"required": False},
                       {"inventory": goals["inventory"][:1], "declared": 1}]:
            with patch.dict(goals, change), self.assertRaises(ValueError):
                runner.validate(self.report, "control", "check")

    def test_requires_user_measure_except_allowlist(self):
        with patch.dict(self.report["examples"][0], {"observations": [{"name": "$property", "complete": True}]}):
            with self.assertRaisesRegex(ValueError, "Star.measure!"):
                runner.validate(self.report, "control", "check")
            with patch.dict(self.report, {"target": "convNumeral"}):
                runner.validate(self.report, "convNumeral", "check")

    def test_explore_validation(self):
        explore_report = {
            "format": "roc-star-quality/2", "target": "control", "command": "explore",
            "outcome": "passed",
            "examples": [],
            "exploration": {"status": "passed"},
            "goals": self.report["goals"],
        }
        runner.validate(explore_report, "control", "explore")
        with patch.dict(explore_report, {"exploration": {"status": "finding"}}):
            with self.assertRaises(ValueError):
                runner.validate(explore_report, "control", "explore")

    def test_bench_detection_via_imports(self):
        (self.root / "targets/Helper.roc").write_text("Helper :: {}.\nbench = Bench.workload({})\n")
        (self.root / "targets/with_bench.roc").write_text("app [target] {}\nimport Helper\n")
        (self.root / "targets/no_bench.roc").write_text("app [target] {}\n")
        targets = {
            "with_bench": (self.root / "targets/with_bench.roc", b"\x00"),
            "no_bench": (self.root / "targets/no_bench.roc", b"\x00"),
        }
        self.assertEqual(runner.bench_targets(self.root, targets), ["with_bench"])

    def test_repro_command_is_mode_aware(self):
        crash = self.root / "explore" / "failures" / "crash-1"
        crash.parent.mkdir(parents=True)
        crash.write_bytes(b"123")
        args = argparse.Namespace(
            opt="dev", specialize="no", fuzz=True, bench=False, replay=None,
            time=12, fail_on=None, scale=None, sizes=None, crash_probes="reexec",
        )
        repro = runner.repro_command(Path("roc"), "control", args, self.root)
        self.assertIn("--opt dev", repro)
        self.assertIn("--specialize no", repro)
        self.assertIn("--fuzz --time 12 control", repro)
        self.assertIn("--crash-probes reexec --replay", repro)
        self.assertIn("crash-1", repro)
        smoke_args = argparse.Namespace(
            opt="speed", specialize=None, fuzz=False, bench=False, replay=None,
            time=None, fail_on=None, scale=None, sizes=None, crash_probes="fork",
        )
        smoke_repro = runner.repro_command(Path("roc"), "control", smoke_args, self.root)
        self.assertIn("--crash-probes fork --smoke control", smoke_repro)
        self.assertNotIn("--roc-star", smoke_repro)

    def test_repro_command_with_roc_star(self):
        crash = self.root / "explore" / "failures" / "crash-1"
        crash.parent.mkdir(parents=True)
        crash.write_bytes(b"123")
        local_platform = Path("../roc-fuzz/platform/main.roc")
        fuzz_args = argparse.Namespace(
            opt="dev", specialize="no", fuzz=True, bench=False, replay=None,
            time=12, fail_on=None, scale=None, sizes=None, crash_probes=None,
            roc_star=local_platform,
        )
        fuzz_repro = runner.repro_command(Path("roc"), "control", fuzz_args, self.root)
        lines = fuzz_repro.splitlines()
        self.assertEqual(len(lines), 2)
        self.assertTrue(lines[0].startswith("Reproduce: "))
        self.assertIn(f"--roc-star {local_platform}", lines[0])
        self.assertTrue(lines[1].startswith("Replay artifact: "))
        self.assertIn(f"--roc-star {local_platform}", lines[1])

        smoke_args = argparse.Namespace(
            opt="speed", specialize=None, fuzz=False, bench=False, replay=None,
            time=None, fail_on=None, scale=None, sizes=None, crash_probes=None,
            roc_star=local_platform,
        )
        smoke_repro = runner.repro_command(Path("roc"), "control", smoke_args, self.root)
        self.assertIn(f"--roc-star {local_platform}", smoke_repro)

        none_args = argparse.Namespace(
            opt="speed", specialize=None, fuzz=False, bench=False, replay=None,
            time=None, fail_on=None, scale=None, sizes=None, crash_probes=None,
            roc_star=None,
        )
        self.assertNotIn("--roc-star", runner.repro_command(Path("roc"), "control", none_args, self.root))

    def test_dependencies_with_roc_star_override(self):
        platform_dir = self.root / "local-roc-star"
        platform_dir.mkdir()
        platform_main = platform_dir / "main.roc"
        platform_main.write_text("platform {}")

        empty_dir = self.root / "empty-dir"
        empty_dir.mkdir()

        vendor = self.root / "vendor"
        vendor.mkdir()
        cache = self.root / "cache"
        rocsat_project, rocsat_ver, rocsat_digest, rocsat_sha = runner.PACKAGES[1]
        rocstar_project, rocstar_ver, rocstar_digest, _ = runner.PACKAGES[0]
        rocsat_archive_name = f"{rocsat_digest}.tar.zst"
        rocsat_url = f"https://github.com/lukewilliamboswell/{rocsat_project}/releases/download/{rocsat_ver}/{rocsat_archive_name}"
        rocstar_url = f"https://github.com/lukewilliamboswell/{rocstar_project}/releases/download/{rocstar_ver}/{rocstar_digest}.tar.zst"

        real_rocsat = runner.ROOT / "vendor" / rocsat_archive_name
        shutil.copyfile(real_rocsat, vendor / rocsat_archive_name)

        with patch.object(runner, "ROOT", self.root), patch.object(runner, "CACHE", cache):
            # Missing or incomplete roc-star path fails strictly
            with self.assertRaises(FileNotFoundError):
                runner.dependencies(roc_star=self.root / "missing.roc")
            with self.assertRaises(FileNotFoundError):
                runner.dependencies(roc_star=empty_dir)

            # File path override skips roc-star vendor archive while unpacking/verifying rocsat
            flags_file = runner.dependencies(roc_star=platform_main)
            self.assertEqual(
                flags_file,
                [
                    "--replace-dep", rocstar_url, str(platform_main.resolve(strict=True)),
                    "--replace-dep", rocsat_url, str((cache / rocsat_sha / "main.roc").resolve(strict=True)),
                ],
            )

            # Directory path resolves main.roc strictly
            flags_dir = runner.dependencies(roc_star=platform_dir)
            self.assertEqual(flags_dir, flags_file)

            # rocsat is still SHA-256 verified from vendor even with --roc-star
            (vendor / rocsat_archive_name).write_bytes(b"corrupt")
            with self.assertRaisesRegex(ValueError, "SHA-256"):
                runner.dependencies(roc_star=platform_main)

    def test_select_targets_deep_filtering(self):
        (self.root / "targets/fast.roc").write_text("app [target] {}\nBench.workload({})\n")
        (self.root / "targets/stressDeep.roc").write_text("app [target] {}\nBench.workload({})\n")
        targets = {
            "fast": (self.root / "targets/fast.roc", b"\x00"),
            "stressDeep": (self.root / "targets/stressDeep.roc", b"\x01"),
        }
        for mode_flags in [
            {"fuzz": False, "bench": False},
            {"fuzz": True, "bench": False},
            {"fuzz": False, "bench": True},
        ]:
            with self.subTest(mode=mode_flags):
                default_args = argparse.Namespace(targets=[], **mode_flags)
                self.assertEqual(runner.select_targets(targets, default_args, root=self.root), ["fast"])

                false_deep = argparse.Namespace(targets=[], deep=False, **mode_flags)
                self.assertEqual(runner.select_targets(targets, false_deep, root=self.root), ["fast"])

                true_deep = argparse.Namespace(targets=[], deep=True, **mode_flags)
                self.assertEqual(
                    runner.select_targets(targets, true_deep, root=self.root),
                    ["fast", "stressDeep"],
                )

        explicit_args = argparse.Namespace(targets=["stressDeep"], deep=False, fuzz=False, bench=False)
        self.assertEqual(runner.select_targets(targets, explicit_args, root=self.root), ["stressDeep"])

    def test_repro_command_with_deep(self):
        crash = self.root / "explore" / "failures" / "crash-1"
        crash.parent.mkdir(parents=True)
        crash.write_bytes(b"123")
        fuzz_deep_args = argparse.Namespace(
            opt="speed", specialize=None, fuzz=True, bench=False, replay=None,
            time=None, fail_on=None, scale=None, sizes=None, crash_probes=None,
            deep=True,
        )
        fuzz_repro = runner.repro_command(Path("roc"), "stressDeep", fuzz_deep_args, self.root)
        lines = fuzz_repro.splitlines()
        self.assertEqual(len(lines), 2)
        self.assertIn("--deep", lines[0])
        self.assertIn("--deep", lines[1])

        smoke_no_deep = argparse.Namespace(
            opt="speed", specialize=None, fuzz=False, bench=False, replay=None,
            time=None, fail_on=None, scale=None, sizes=None, crash_probes=None,
            deep=False,
        )
        self.assertNotIn("--deep", runner.repro_command(Path("roc"), "control", smoke_no_deep, self.root))

    def test_main_writes_timings_tsv_quietly(self):
        roc = self.root / "roc"
        roc.write_text("#!/bin/sh\necho 'Roc compiler version test-0'\n")
        roc.chmod(roc.stat().st_mode | stat.S_IXUSR)
        (self.root / "targets/stressDeep.roc").write_text("app [target] {}")
        self.inventory.write_text(
            "control targets/control.roc ff\n"
            "stressDeep targets/stressDeep.roc ee\n"
        )
        out_dir = self.root / "out"

        def fake_run_target(roc_bin, flags, name, source, seed, directory, args, staged_root=None, timings=None):
            if timings is not None:
                timings.update({"build_s": 0.125, "check_s": 0.250, "replay_s": 0.050, "total_s": 0.425})
            return "passed"

        stdout = io.StringIO()
        argv = [
            "builtin_oracles.py",
            "--roc", str(roc),
            "--out", str(out_dir),
            "--smoke",
            "--jobs", "1",
        ]
        with (
            patch.object(runner, "ROOT", self.root),
            patch.object(runner, "dependencies", return_value=[]),
            patch.object(runner, "run_target", side_effect=fake_run_target),
            patch.object(sys, "argv", argv),
            redirect_stdout(stdout),
        ):
            runner.main()

        report_dirs = [p for p in out_dir.iterdir() if p.is_dir()]
        self.assertEqual(len(report_dirs), 1)
        report_dir = report_dirs[0]
        timings_text = (report_dir / "timings.tsv").read_text()
        lines = timings_text.splitlines()
        self.assertEqual(lines, [
            "target\tstatus\tbuild_s\tcheck_s\treplay_s\ttotal_s",
            "control\tpassed\t0.125\t0.250\t0.050\t0.425",
        ])
        self.assertNotIn("build_s", stdout.getvalue())
        self.assertNotIn("timings.tsv", stdout.getvalue())


class PolicyStagingTests(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.root = Path(work.name) / "repo"
        (self.root / "targets" / "sub").mkdir(parents=True)
        (self.root / "set-model").mkdir(parents=True)
        self.in_repo_policy = (
            "OraclePolicy :: {}.{\n"
            "\tenforce_lss_budgets : Bool\n"
            "\tenforce_lss_budgets = Bool.True\n"
            "\tin_place_list_map : Bool\n"
            "\tin_place_list_map = Bool.True\n"
            "\tboxy_closures : Bool\n"
            "\tboxy_closures = Bool.False\n"
            "\tdev_capture_prefix : U64\n"
            "\tdev_capture_prefix = 0\n"
            "\tmeasured_allocations : U64 -> U64\n"
            "\tmeasured_allocations = |count| if (enforce_lss_budgets) count else 0\n"
            "}\n"
        )
        (self.root / "targets" / "OraclePolicy.roc").write_text(self.in_repo_policy)
        (self.root / "targets" / "sub" / "OraclePolicy.roc").write_text(self.in_repo_policy)
        self.source = self.root / "targets" / "sub" / "foo.roc"
        self.source.write_text("app [target] {}\nimport OraclePolicy\n")
        (self.root / "set-model" / "Model.roc").write_text("Model :: {}.{}\n")
        self.run_dir = Path(work.name) / "run"

    def test_oracle_policy_matrix(self):
        cases = [
            ("speed", None, False, {"enforce_lss_budgets": True, "in_place_list_map": True, "boxy_closures": False, "dev_capture_prefix": 0}),
            ("speed", "yes", False, {"enforce_lss_budgets": True, "in_place_list_map": True, "boxy_closures": False, "dev_capture_prefix": 0}),
            ("speed", "no", True, {"enforce_lss_budgets": False, "in_place_list_map": True, "boxy_closures": True, "dev_capture_prefix": 0}),
            ("dev", None, True, {"enforce_lss_budgets": False, "in_place_list_map": True, "boxy_closures": True, "dev_capture_prefix": 16}),
            ("dev", "no", True, {"enforce_lss_budgets": False, "in_place_list_map": True, "boxy_closures": True, "dev_capture_prefix": 16}),
            ("dev", "yes", True, {"enforce_lss_budgets": False, "in_place_list_map": False, "boxy_closures": False, "dev_capture_prefix": 16}),
            ("size", None, True, {"enforce_lss_budgets": False, "in_place_list_map": True, "boxy_closures": True, "dev_capture_prefix": 0}),
            ("size", "yes", True, {"enforce_lss_budgets": False, "in_place_list_map": True, "boxy_closures": False, "dev_capture_prefix": 0}),
        ]
        for opt, spec, staged, expected in cases:
            with self.subTest(opt=opt, spec=spec):
                self.assertEqual(runner.needs_policy_staging(opt, spec), staged)
                self.assertEqual(runner.oracle_policy(opt, spec), expected)

    def test_speed_uses_in_repo_source_without_staging(self):
        args = argparse.Namespace(
            opt="speed", specialize=None, fuzz=False, bench=False, replay=None,
            time=None, fail_on=None, scale=None, sizes=None, crash_probes=None,
        )
        seen_builds = []
        seen_runs = []

        def fake_run(cmd, **kwargs):
            if cmd[0].endswith("roc"):
                seen_builds.append(cmd)
            else:
                seen_runs.append(cmd)
                mode = next(arg.split("=", 1)[1] for arg in cmd if arg.startswith("--report-dir="))
                report_dir = kwargs["cwd"] / mode
                report_dir.mkdir(parents=True, exist_ok=True)
                report = {
                    "format": "roc-star-quality/2", "target": "foo", "command": mode,
                    "outcome": "passed",
                    "examples": [{
                        "name": "boundary", "outcome": "passed", "metric_valid": True,
                        "trace_rules_passed": True,
                        "observations": [{"name": "op", "complete": True}],
                    }],
                    "goals": {
                        "status": "reached", "required": True, "declared": 2,
                        "inventory": [{"name": "boundary", "reached": True},
                                      {"name": "mutant:x", "reached": True}],
                    },
                }
                (report_dir / "report.json").write_text(json.dumps(report))

        with patch.object(runner, "ROOT", self.root), patch.object(runner.subprocess, "run", side_effect=fake_run):
            timings = {}
            status = runner.run_target(Path("/bin/roc"), [], "foo", self.source, b"\x00", self.run_dir, args, timings=timings)
        self.assertEqual(status, "passed")
        self.assertEqual(set(timings), {"build_s", "check_s", "replay_s", "total_s"})
        self.assertTrue(all(v >= 0.0 for v in timings.values()))
        self.assertIn(str(self.source), seen_builds[0])
        self.assertFalse((self.run_dir / "src").exists())
        self.assertEqual(len(seen_runs), 2)
        for cmd in seen_runs:
            self.assertIn("--require-crash-probes", cmd)
            self.assertIn("--max-crash-probes=256", cmd)
            self.assertFalse(any(arg.startswith("--crash-probes") for arg in cmd))

    def test_crash_probes_forwarded_to_check_replay_not_explore(self):
        seen_runs = []

        def fake_run(cmd, **kwargs):
            if cmd[0].endswith("roc"):
                return
            seen_runs.append(cmd)
            mode = next(arg.split("=", 1)[1] for arg in cmd if arg.startswith("--report-dir="))
            report_dir = kwargs["cwd"] / mode
            report_dir.mkdir(parents=True, exist_ok=True)
            if mode == "explore":
                report = {
                    "format": "roc-star-quality/2", "target": "foo", "command": "explore",
                    "outcome": "passed", "examples": [], "exploration": {"status": "passed"},
                    "goals": {
                        "status": "reached", "required": True, "declared": 2,
                        "inventory": [{"name": "boundary", "reached": True},
                                      {"name": "mutant:x", "reached": True}],
                    },
                }
            else:
                report = {
                    "format": "roc-star-quality/2", "target": "foo", "command": mode,
                    "outcome": "passed",
                    "examples": [{
                        "name": "boundary", "outcome": "passed", "metric_valid": True,
                        "trace_rules_passed": True,
                        "observations": [{"name": "op", "complete": True}],
                    }],
                    "goals": {
                        "status": "reached", "required": True, "declared": 2,
                        "inventory": [{"name": "boundary", "reached": True},
                                      {"name": "mutant:x", "reached": True}],
                    },
                }
            (report_dir / "report.json").write_text(json.dumps(report))

        self.run_dir.mkdir()
        with patch.object(runner, "ROOT", self.root), patch.object(runner.subprocess, "run", side_effect=fake_run):
            smoke_args = argparse.Namespace(
                opt="speed", specialize=None, fuzz=False, bench=False, replay=None,
                time=None, fail_on=None, scale=None, sizes=None, crash_probes="reexec",
            )
            runner.run_target(Path("/bin/roc"), [], "foo", self.source, b"\x00", self.run_dir / "smoke", smoke_args)
            replay_file = self.run_dir / "saved.bin"
            replay_file.write_bytes(b"\x01")
            replay_args = argparse.Namespace(
                opt="speed", specialize=None, fuzz=False, bench=False, replay=replay_file,
                time=None, fail_on=None, scale=None, sizes=None, crash_probes="fork",
            )
            runner.run_target(Path("/bin/roc"), [], "foo", self.source, b"\x00", self.run_dir / "replay", replay_args)
            fuzz_args = argparse.Namespace(
                opt="speed", specialize=None, fuzz=True, bench=False, replay=None,
                time=1, fail_on=None, scale=None, sizes=None, crash_probes="reexec",
            )
            runner.run_target(Path("/bin/roc"), [], "foo", self.source, b"\x00", self.run_dir / "fuzz", fuzz_args)

        self.assertEqual(len(seen_runs), 4)
        self.assertIn("--crash-probes=reexec", seen_runs[0])
        self.assertIn("--require-crash-probes", seen_runs[0])
        self.assertIn("--max-crash-probes=256", seen_runs[0])
        self.assertIn("--crash-probes=reexec", seen_runs[1])
        self.assertIn("--require-crash-probes", seen_runs[1])
        self.assertIn("--crash-probes=fork", seen_runs[2])
        self.assertIn("--require-crash-probes", seen_runs[2])
        explore_cmd = seen_runs[3]
        self.assertIn("explore", explore_cmd)
        self.assertNotIn("--require-crash-probes", explore_cmd)
        self.assertFalse(any(arg.startswith("--crash-probes") for arg in explore_cmd))
        self.assertFalse(any(arg.startswith("--max-crash-probes") for arg in explore_cmd))

    def test_dev_and_size_and_boxy_stage_oracle_policy(self):
        for opt, spec, expected_lines in [
            ("dev", "yes", [
                "enforce_lss_budgets = Bool.False",
                "in_place_list_map = Bool.False",
                "boxy_closures = Bool.False",
                "dev_capture_prefix = 16",
            ]),
            ("dev", None, [
                "enforce_lss_budgets = Bool.False",
                "in_place_list_map = Bool.True",
                "boxy_closures = Bool.True",
                "dev_capture_prefix = 16",
            ]),
            ("speed", "no", [
                "enforce_lss_budgets = Bool.False",
                "in_place_list_map = Bool.True",
                "boxy_closures = Bool.True",
                "dev_capture_prefix = 0",
            ]),
            ("size", None, [
                "enforce_lss_budgets = Bool.False",
                "in_place_list_map = Bool.True",
                "boxy_closures = Bool.True",
                "dev_capture_prefix = 0",
            ]),
        ]:
            with self.subTest(opt=opt, spec=spec):
                target_dir = self.run_dir / f"{opt}_{spec}"
                args = argparse.Namespace(
                    opt=opt, specialize=spec, fuzz=False, bench=False, replay=None,
                    time=None, fail_on=None, scale=None, sizes=None, crash_probes=None,
                )
                staged_source = runner.resolve_build_source(self.source, target_dir, args, root=self.root)
                self.assertNotEqual(staged_source, self.source)
                self.assertTrue(staged_source.exists())
                self.assertTrue((target_dir / "src" / "set-model" / "Model.roc").exists())
                for policy_path in [
                    target_dir / "src" / "targets" / "OraclePolicy.roc",
                    target_dir / "src" / "targets" / "sub" / "OraclePolicy.roc",
                ]:
                    text = policy_path.read_text()
                    self.assertNotIn("if (", text)
                    for line in expected_lines:
                        self.assertIn(line, text)
                self.assertEqual((self.root / "targets" / "OraclePolicy.roc").read_text(), self.in_repo_policy)


class CoverageTests(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.root = Path(work.name)
        (self.root / "targets").mkdir()
        for name in ["alpha", "beta"]:
            (self.root / f"targets/{name}.roc").write_text("app [target] {}")
        (self.root / "inventory.txt").write_text("alpha targets/alpha.roc ff\nbeta targets/beta.roc ff\n")
        (self.root / "coverage").mkdir()
        self.public = {"Str.concat", "U8.plus", "Crypto.SHA256.Digest.to_hex", "Try.map_ok!"}
        self.write("a.txt", "# A comment names Nothing.real and no-target.\n"
                            "Str.concat alpha,beta\n"
                            "U8.plus - a concrete reason\n"
                            "context:loop alpha\n")
        self.write("b.txt", "Crypto.SHA256.Digest.to_hex beta\n"
                            "Try.map_ok! alpha\n"
                            "Str.concat beta\n")

    def write(self, name, text):
        (self.root / "coverage" / name).write_text(text)

    def problems(self):
        return runner.coverage_problems(self.root, self.public)

    def assert_problem(self, line, message):
        self.write("c.txt", line + "\n")
        problems = self.problems()
        self.assertEqual(len(problems), 1, problems)
        self.assertIn(message, problems[0])

    def test_control(self):
        self.assertEqual(self.problems(), [])

    def test_unlisted_public_function(self):
        self.public.add("List.append")
        self.assertEqual(self.problems(), ["List.append is listed in no coverage file"])

    def test_unknown_target(self):
        self.assert_problem("Str.concat alpha,gamma", "gamma is not a target in inventory.txt")
        self.assert_problem("context:loop gamma", "gamma is not a target in inventory.txt")

    def test_name_that_is_not_a_public_function(self):
        for name in ["Str.concatt", "Num.U8.plus", "Encoding.JsonEncoding.parse_str", "Str"]:
            with self.subTest(name=name):
                self.assert_problem(f"{name} alpha", f"{name} is not a public builtin function")
        self.assert_problem("Iter.step - a record field", "Iter.step is not a public builtin function")

    def test_malformed_line(self):
        for line in ["Str.concat", "Str.concat ", "", " Str.concat alpha", "Str.concat  alpha",
                     "Str.concat alpha beta", "Str.concat alpha, beta", "Str.concat alpha,",
                     "Str.concat ,alpha", "Str.concat alpha,,beta", "Str.concat\talpha"]:
            with self.subTest(line=line):
                self.assert_problem(line, runner.MALFORMED)

    def test_exclusion_without_reason(self):
        for line in ["U8.plus -", "U8.plus - ", "U8.plus -   "]:
            with self.subTest(line=line):
                self.assert_problem(line, "U8.plus is excluded without a reason")

    def test_duplicate_in_one_file(self):
        self.assert_problem("Str.concat alpha\nStr.concat - covered above", "listed twice in this file")

    def test_public_builtins_from_docs(self):
        roc = self.root / "roc"
        roc.write_text(f"""#!{sys.executable}
import pathlib, sys
out = pathlib.Path(sys.argv[3].removeprefix("--output="))
assert sys.argv[1:3] == ["docs", "--builtins"], sys.argv
pages = {{
    "Str": '<article class="entry entry-value" id="concat">'
           '<article class="entry entry-type" id="Utf8Problem">'
           '<article class="entry entry-value" id="Utf8Problem.is_eq">',
    "Num": '<article class="entry entry-type" id="U8"><article class="entry entry-value" id="U8.plus">',
    "Try": '<article class="entry entry-value" id="map_ok!">',
}}
for page, text in pages.items():
    (out / page).mkdir(parents=True)
    (out / page / "index.html").write_text(text)
(out / "index.html").write_text('<article class="entry entry-value" id="stray">')
""")
        roc.chmod(roc.stat().st_mode | stat.S_IXUSR)
        self.assertEqual(runner.public_builtins(roc, self.root / "docs"),
                         {"Str.concat", "Str.Utf8Problem.is_eq", "U8.plus", "Try.map_ok!"})
        roc.write_text(f"#!{sys.executable}\n")
        with self.assertRaisesRegex(ValueError, "documented no values"):
            runner.public_builtins(roc, self.root / "empty")


if __name__ == "__main__":
    unittest.main()
