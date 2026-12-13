#!/usr/bin/env python3
"""Run the vendored roc-star applications with the compiler under test."""

import argparse
from concurrent.futures import ThreadPoolExecutor
import hashlib
import json
import os
from pathlib import Path
import shlex
import subprocess
import sys
import tempfile

ROOT = Path("test/builtin-oracles")
CACHE = Path(".zig-cache/builtin-oracles")
PACKAGES = (
    ("roc-star", "0.10.0", "HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp",
     "bf21eefded900c498ec7f57747d5677945eb7962887f0917b776ed1a697fbb28"),
    ("rocsat", "0.0.2", "3vAUWAXKSUvBxELd63BG4FjmGjgrJoHscu2GVFQTHhu",
     "14d4b5b9b1bffba544a21f841addeaf7854a919953c033ee927248d931a4d757"),
)


def dependencies():
    """Verify published bytes even on a warm run. Publish extractions atomically."""
    CACHE.mkdir(parents=True, exist_ok=True)
    flags = []
    for project, version, digest, sha in PACKAGES:
        archive = ROOT / "vendor" / f"{digest}.tar.zst"
        if hashlib.sha256(archive.read_bytes()).hexdigest() != sha:
            raise ValueError(f"SHA-256 mismatch for {archive}")
        url = f"https://github.com/lukewilliamboswell/{project}/releases/download/{version}/{archive.name}"
        directory = CACHE / sha
        if not directory.is_dir():
            with tempfile.TemporaryDirectory(dir=CACHE) as work:
                unpack = Path(work) / "package"
                unpack.mkdir()
                subprocess.run(["tar", "-xf", archive, "-C", unpack], check=True)
                try:
                    unpack.rename(directory)
                except OSError:
                    if not directory.is_dir():
                        raise
        flags.extend(["--replace-dep", url, str((directory / "main.roc").resolve(strict=True))])
    return flags


def inventory(root):
    targets = {}
    files = set()
    for line in (root / "inventory.txt").read_text().splitlines():
        name, path, seed = line.split()
        source = root / path
        if name in targets or source in files or not name.isalnum():
            raise ValueError(f"invalid or duplicate target: {line}")
        targets[name] = (source, bytes.fromhex(seed))
        files.add(source)
    apps = {p for p in (root / "targets").rglob("*.roc") if p.read_text().startswith("app ")}
    if apps != files or not apps:
        raise ValueError(f"inventory and applications disagree: {apps ^ files}")
    return targets


def validate(report, name, command):
    if (report["format"] != "roc-star-quality/2" or report["target"] != name
            or report["command"] != command or report["outcome"] != "passed"):
        raise ValueError(f"{name}: unexpected {command} report")
    examples = report["examples"]
    if not examples or (command == "replay" and len(examples) != 1):
        raise ValueError(f"{name}: invalid {command} example count")
    for case in examples:
        if (case["outcome"] != "passed" or case["metric_valid"] is not True
                or case["trace_rules_passed"] is not True or not case["observations"]
                or not all(obs["complete"] for obs in case["observations"])):
            raise ValueError(f"{name}: failed or unmeasured example {case['name']}")
    if command == "check":
        goals = report["goals"]
        labels = {goal["name"] for goal in goals["inventory"] if goal["reached"]}
        mutants = {label for label in labels if label.startswith("mutant:")}
        if (not goals["required"] or goals["status"] != "reached"
                or len(labels) != goals["declared"] or not mutants or not labels - mutants):
            raise ValueError(f"{name}: missing coverage or mutation evidence: {goals}")


def run_target(roc, flags, name, source, seed, directory, args):
    directory.mkdir()
    binary = directory / name
    build = [str(roc), "build", "--opt=speed", *flags, str(source), f"--output={binary}"]
    if args.bench:
        build.append("--debug")
    (directory / "build.txt").write_text(shlex.join(build) + "\n")
    with (directory / "build.log").open("w") as log:
        subprocess.run(build, stdout=log, stderr=subprocess.STDOUT, check=True, timeout=240)
    if args.bench:
        subprocess.run([f"./{name}", "bench"], cwd=directory, check=True, timeout=1800)
        return
    (directory / "seed.bin").write_bytes(seed)
    commands = [["check"], ["replay", "seed.bin"]]
    if args.replay:
        commands = [["replay", str(args.replay.resolve(strict=True))]]
    for command in commands:
        mode = command[0]
        subprocess.run([f"./{name}", f"--target={name}", *command, f"--report-dir={mode}"],
                       cwd=directory, check=True, timeout=180)
        validate(json.loads((directory / mode / "report.json").read_text()), name, mode)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--roc", type=Path, default=Path("zig-out/bin/roc"))
    parser.add_argument("--out", type=Path, default=CACHE / "reports")
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--smoke", action="store_true", help="check all examples, goals and original seeds")
    mode.add_argument("--replay", type=Path, help="replay a saved input against one target")
    mode.add_argument("--bench", action="store_true", help="run a target's growth workloads locally")
    parser.add_argument("--jobs", type=int, default=os.cpu_count(), help="targets to run concurrently")
    parser.add_argument("targets", nargs="*")
    args = parser.parse_args()
    targets = inventory(ROOT)
    if args.replay and len(args.targets) != 1 or args.bench and not args.targets:
        parser.error("specify targets for --bench and exactly one for --replay")
    selected = args.targets or list(targets)
    if len(set(selected)) != len(selected) or set(selected) - targets.keys():
        parser.error("duplicate or unknown target")
    if args.jobs < 1:
        parser.error("--jobs must be positive")
    if args.bench:
        args.jobs = 1  # Concurrent targets would disturb each other's measurements.
    roc = args.roc.resolve(strict=True)
    flags = dependencies()
    args.out.mkdir(exist_ok=True, parents=True)
    results = Path(tempfile.mkdtemp(dir=args.out))
    revision = subprocess.check_output(["git", "rev-parse", "HEAD"], text=True).strip()
    version = subprocess.check_output([roc, "version"], text=True).strip()
    (results / "build.txt").write_text(f"{revision}\n{roc}\n{version}\n--opt=speed\n{PACKAGES}\n")
    print(f"{version}, {revision}, reports in {results}", flush=True)

    def attempt(name):
        directory = results / name
        try:
            run_target(roc, flags, name, *targets[name], directory, args)
            return name, None
        except (OSError, ValueError, KeyError, subprocess.SubprocessError) as err:
            logs = [path.read_text(errors="replace")[-4000:]
                    for path in [directory / "build.log", *sorted(directory.glob("*/run.log"))] if path.exists()]
            return name, "\n".join([f"{name}: {err}", *logs,
                                     f"Reproduce: python3 ci/builtin_oracles.py --roc {roc} --smoke {name}"])
        finally:
            (directory / name).unlink(missing_ok=True)

    failed = []
    with ThreadPoolExecutor(max_workers=args.jobs) as pool:
        for name, failure in pool.map(attempt, selected):
            if failure:
                print(failure, file=sys.stderr, flush=True)
                failed.append(name)
            else:
                print(f"{name}: passed", flush=True)
    print(f"{len(selected) - len(failed)}/{len(selected)} passed")
    if failed:
        sys.exit(f"Failed: {', '.join(failed)}")


if __name__ == "__main__":
    main()
