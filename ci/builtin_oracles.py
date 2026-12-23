#!/usr/bin/env python3
"""Run the vendored roc-star applications with the compiler under test."""

import argparse
from concurrent.futures import ThreadPoolExecutor
import hashlib
import html
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import sys
import tempfile
import time

ROOT = Path("test/builtin-oracles")
CACHE = Path(".zig-cache/builtin-oracles")
UNMEASURED_TARGETS = frozenset({"convNumeral"})
LOCAL_IMPORT = re.compile(r"^\s*import\s+([A-Za-z0-9_.]+)", re.MULTILINE)
PACKAGES = (
    ("roc-star", "0.11.0", "CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc",
     "062b30e89ef8d36ed7ac94ba7409ec05f77ee12ae6c8c7170f9fabbf2bd0eab1"),
    ("rocsat", "0.1.0", "GYFo1gp8RhQ5ZU8Txu1TPKahaKGhVeDwLcWst7SFHfFc",
     "d251763e809f7d46c6b6b3254fc0bf53fa3d30b220535969f6d55c4545bc24c8"),
)


def resolve_roc_star(roc_star: Path) -> Path:
    resolved = roc_star.resolve(strict=True)
    if resolved.is_dir():
        resolved = (resolved / "main.roc").resolve(strict=True)
    if not resolved.is_file():
        raise ValueError(f"--roc-star is not a file: {resolved}")
    return resolved


def dependencies(roc_star: Path | None = None):
    """Verify published bytes even on a warm run. Publish extractions atomically."""
    CACHE.mkdir(parents=True, exist_ok=True)
    resolved_roc_star = resolve_roc_star(roc_star) if roc_star is not None else None
    flags = []
    for project, version, digest, sha in PACKAGES:
        archive = ROOT / "vendor" / f"{digest}.tar.zst"
        url = f"https://github.com/lukewilliamboswell/{project}/releases/download/{version}/{archive.name}"
        if project == "roc-star" and resolved_roc_star is not None:
            flags.extend(["--replace-dep", url, str(resolved_roc_star)])
            continue
        if hashlib.sha256(archive.read_bytes()).hexdigest() != sha:
            raise ValueError(f"SHA-256 mismatch for {archive}")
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


VALUE_ENTRY = re.compile(r'<article class="entry entry-value" id="([^"]+)">')
MALFORMED = "expected `Qualified.name target1,target2` or `Qualified.name - reason`"


def public_builtins(roc, directory):
    """The public builtin values as the compiler documents them. `roc docs
    --builtins` gives each public namespace a page and each value a value
    entry whose id is its path within the page. Internal types and the
    helpers declared outside the Builtin type get no entry. Roc code names
    the types on the Num page without `Num.`, so the listing does too."""
    subprocess.run([str(roc), "docs", "--builtins", f"--output={directory}"],
                   check=True, stdout=subprocess.DEVNULL, timeout=120)
    names = set()
    for page in directory.glob("*/index.html"):
        prefix = "" if page.parent.name == "Num" else page.parent.name + "."
        names.update(prefix + html.unescape(path) for path in VALUE_ENTRY.findall(page.read_text()))
    if not names:
        raise ValueError(f"roc docs --builtins documented no values in {directory}")
    return names


def coverage_problems(root, public):
    """Every way coverage/*.txt fails to list each public builtin function
    exactly as `Qualified.name target1,target2` or `Qualified.name - reason`.
    `#` lines are comments. A `context:name targets` line records the targets
    that compose a delivery context, which is not a function."""
    targets = inventory(root)
    problems = []
    listed = set()
    for path in sorted((root / "coverage").glob("*.txt")):
        seen = set()
        for number, line in enumerate(path.read_text().splitlines(), 1):
            if line.startswith("#"):
                continue
            where = f"{path}:{number}"
            name, _, rest = line.partition(" ")
            if not name or not rest:
                problems.append(f"{where}: {MALFORMED}: {line!r}")
                continue
            if name in seen:
                problems.append(f"{where}: {name} is listed twice in this file")
            seen.add(name)
            if rest == "-" or rest.startswith("- "):
                if not rest[2:].strip():
                    problems.append(f"{where}: {name} is excluded without a reason")
            elif " " in rest or "" in rest.split(","):
                problems.append(f"{where}: {MALFORMED}: {line!r}")
            else:
                problems.extend(f"{where}: {target} is not a target in inventory.txt"
                                for target in rest.split(",") if target not in targets)
            if name.startswith("context:"):
                if not name[len("context:"):].isidentifier():
                    problems.append(f"{where}: invalid context name {name!r}")
            elif name in public:
                listed.add(name)
            else:
                problems.append(f"{where}: {name} is not a public builtin function")
    problems.extend(f"{name} is listed in no coverage file" for name in sorted(public - listed))
    return problems


def check_coverage(roc):
    with tempfile.TemporaryDirectory() as work:
        public = public_builtins(roc, Path(work) / "docs")
    problems = coverage_problems(ROOT, public)
    for problem in problems:
        print(problem, file=sys.stderr)
    if problems:
        sys.exit(f"{len(problems)} coverage listing problems; see test/builtin-oracles/README.md")
    print(f"coverage lists all {len(public)} public builtin functions")


def _has_bench_workload(path, seen):
    if path in seen or not path.exists():
        return False
    seen.add(path)
    text = path.read_text()
    if "Bench." in text:
        return True
    for match in LOCAL_IMPORT.finditer(text):
        module = match.group(1)
        if module.startswith(("pf.", "sat.")):
            continue
        parts = module.split(".")
        candidate = path.parent.joinpath(*parts[:-1], f"{parts[-1]}.roc")
        if _has_bench_workload(candidate, seen):
            return True
    return False


def bench_targets(root, targets):
    return [name for name, (source, _) in targets.items() if _has_bench_workload(source, set())]


def validate(report, name, command):
    if (report["format"] != "roc-star-quality/2" or report["target"] != name
            or report["command"] != command or report["outcome"] != "passed"):
        raise ValueError(f"{name}: unexpected {command} report")
    if command == "explore":
        if report.get("exploration", {}).get("status") != "passed":
            raise ValueError(f"{name}: exploration did not pass")
    else:
        examples = report["examples"]
        if not examples or (command == "replay" and len(examples) != 1):
            raise ValueError(f"{name}: invalid {command} example count")
        for case in examples:
            observations = case["observations"]
            if (case["outcome"] != "passed" or case["metric_valid"] is not True
                    or case["trace_rules_passed"] is not True or not observations
                    or not all(obs["complete"] for obs in observations)):
                raise ValueError(f"{name}: failed or unmeasured example {case['name']}")
            if name not in UNMEASURED_TARGETS and not any(obs.get("name") != "$property" for obs in observations):
                raise ValueError(f"{name}: example {case['name']} has no Star.measure! observation")
    if command in ("check", "explore"):
        goals = report["goals"]
        labels = {goal["name"] for goal in goals["inventory"] if goal["reached"]}
        mutants = {label for label in labels if label.startswith("mutant:")}
        if (not goals["required"] or goals["status"] != "reached"
                or len(labels) != goals["declared"] or not mutants or not labels - mutants):
            raise ValueError(f"{name}: missing coverage or mutation evidence: {goals}")


def effective_specialize(opt, specialize):
    if specialize is not None:
        return specialize
    return "yes" if opt == "speed" else "no"


def oracle_policy(opt, specialize):
    """Mirror `src/cli/lowering_policy.zig` and `src/cli/main.zig`."""
    spec = effective_specialize(opt, specialize)
    boxy = spec == "no"
    return {
        "enforce_lss_budgets": opt == "speed" and not boxy,
        "in_place_list_map": boxy or opt != "dev",
        "boxy_closures": boxy,
        "dev_capture_prefix": 16 if opt == "dev" else 0,
    }


def needs_policy_staging(opt, specialize):
    return opt != "speed" or effective_specialize(opt, specialize) != "yes"


def render_oracle_policy(opt, specialize):
    policy = oracle_policy(opt, specialize)
    roc_bool = lambda b: "Bool.True" if b else "Bool.False"
    strict = policy["enforce_lss_budgets"]
    measured = "|count| count" if strict else "|_| 0"
    lss_violated = "|failed| failed" if strict else "|_| Bool.False"
    lss_ok = "|ok| ok" if strict else "|_| Bool.True"
    when_lss = "|strict, _| strict" if strict else "|_, relaxed| relaxed"
    check_lss_pure = "|action| action({})" if strict else "|_| {}"
    check_lss = "|action!| action!({})" if strict else "|_| {}"
    branch_lss = "|strict!, _| strict!({})" if strict else "|_, relaxed!| relaxed!({})"
    allows_in_place = "|_| Bool.True" if policy["in_place_list_map"] else "|non_map| non_map"
    when_boxy = "|boxy, _| boxy" if policy["boxy_closures"] else "|_, non_boxy| non_boxy"
    check_non_boxy = "|_| {}" if policy["boxy_closures"] else "|action!| action!({})"
    return (
        "OraclePolicy :: {}.{\n"
        "\tenforce_lss_budgets : Bool\n"
        f"\tenforce_lss_budgets = {roc_bool(strict)}\n"
        "\n"
        "\tin_place_list_map : Bool\n"
        f"\tin_place_list_map = {roc_bool(policy['in_place_list_map'])}\n"
        "\n"
        "\tboxy_closures : Bool\n"
        f"\tboxy_closures = {roc_bool(policy['boxy_closures'])}\n"
        "\n"
        "\tdev_capture_prefix : U64\n"
        f"\tdev_capture_prefix = {policy['dev_capture_prefix']}\n"
        "\n"
        "\tmeasured_allocations : U64 -> U64\n"
        f"\tmeasured_allocations = {measured}\n"
        "\n"
        "\tlss_violated : Bool -> Bool\n"
        f"\tlss_violated = {lss_violated}\n"
        "\n"
        "\tlss_ok : Bool -> Bool\n"
        f"\tlss_ok = {lss_ok}\n"
        "\n"
        "\twhen_lss : a, a -> a\n"
        f"\twhen_lss = {when_lss}\n"
        "\n"
        "\tcheck_lss : ({} -> {}) -> {}\n"
        f"\tcheck_lss = {check_lss_pure}\n"
        "\n"
        "\tcheck_lss! : ({} => {}) => {}\n"
        f"\tcheck_lss! = {check_lss}\n"
        "\n"
        "\tbranch_lss! : ({} => a), ({} => a) => a\n"
        f"\tbranch_lss! = {branch_lss}\n"
        "\n"
        "\tallows_in_place : Bool -> Bool\n"
        f"\tallows_in_place = {allows_in_place}\n"
        "\n"
        "\twhen_boxy : a, a -> a\n"
        f"\twhen_boxy = {when_boxy}\n"
        "\n"
        "\tcheck_non_boxy! : ({} => {}) => {}\n"
        f"\tcheck_non_boxy! = {check_non_boxy}\n"
        "}\n"
    )


def stage_sources(root, dest, opt, specialize):
    """Stage targets (and set-model if present) into `dest` with policy-matched OraclePolicy.roc."""
    targets_src = root / "targets"
    targets_dest = dest / "targets"
    shutil.copytree(targets_src, targets_dest)
    set_model_src = root / "set-model"
    if set_model_src.is_dir():
        shutil.copytree(set_model_src, dest / "set-model")
    policy_text = render_oracle_policy(opt, specialize)
    policy_paths = set(targets_dest.rglob("OraclePolicy.roc"))
    policy_paths.add(targets_dest / "OraclePolicy.roc")
    for path in sorted(policy_paths):
        path.write_text(policy_text)
    return dest


def resolve_build_source(source, directory, args, root=ROOT, staged_root=None):
    if not needs_policy_staging(args.opt, args.specialize):
        return source
    if staged_root is None:
        staged_root = stage_sources(root, directory / "src", args.opt, args.specialize)
    rel = source.relative_to(root)
    staged_source = staged_root / rel
    policy_file = staged_source.parent / "OraclePolicy.roc"
    if not policy_file.exists():
        policy_file.write_text(render_oracle_policy(args.opt, args.specialize))
    return staged_source


def build_command(roc, flags, source, binary, args):
    build = [str(roc), "build", f"--opt={args.opt}"]
    if args.specialize is not None:
        build.append(f"--specialize={args.specialize}")
    if args.bench:
        build.append("--debug")
    if args.fuzz:
        build.append("--fuzz")
    build.extend([*flags, str(source), f"--output={binary}"])
    return build


def repro_command(roc, name, args, directory):
    cmd = ["python3", "ci/builtin_oracles.py", "--roc", str(roc)]
    roc_star = getattr(args, "roc_star", None)
    if roc_star is not None:
        cmd.extend(["--roc-star", str(roc_star)])
    deep = getattr(args, "deep", False)
    if deep:
        cmd.append("--deep")
    if args.opt != "speed":
        cmd.extend(["--opt", args.opt])
    if args.specialize is not None:
        cmd.extend(["--specialize", args.specialize])
    if args.fuzz:
        cmd.append("--fuzz")
        if args.time is not None:
            cmd.extend(["--time", str(args.time)])
    elif args.bench:
        cmd.append("--bench")
        if args.fail_on:
            cmd.extend(["--fail-on", args.fail_on])
        if args.scale:
            cmd.extend(["--scale", args.scale])
        if args.sizes:
            cmd.extend(["--sizes", args.sizes])
        if args.time is not None:
            cmd.extend(["--time", str(args.time)])
    elif args.replay:
        if args.crash_probes is not None:
            cmd.extend(["--crash-probes", args.crash_probes])
        cmd.extend(["--replay", str(args.replay)])
    else:
        if args.crash_probes is not None:
            cmd.extend(["--crash-probes", args.crash_probes])
        cmd.append("--smoke")
    cmd.append(name)
    lines = [f"Reproduce: {shlex.join(cmd)}"]
    if args.fuzz:
        failures = sorted((directory / "explore" / "failures").glob("*"))
        for failure in failures:
            if failure.is_file():
                replay_cmd = ["python3", "ci/builtin_oracles.py", "--roc", str(roc)]
                if roc_star is not None:
                    replay_cmd.extend(["--roc-star", str(roc_star)])
                if deep:
                    replay_cmd.append("--deep")
                if args.opt != "speed":
                    replay_cmd.extend(["--opt", args.opt])
                if args.specialize is not None:
                    replay_cmd.extend(["--specialize", args.specialize])
                if args.crash_probes is not None:
                    replay_cmd.extend(["--crash-probes", args.crash_probes])
                replay_cmd.extend(["--replay", str(failure), name])
                lines.append(f"Replay artifact: {shlex.join(replay_cmd)}")
    return "\n".join(lines)


def select_targets(targets, args, root=ROOT):
    if args.targets:
        return list(args.targets)
    candidates = bench_targets(root, targets) if args.bench else list(targets)
    if getattr(args, "deep", False):
        return candidates
    return [name for name in candidates if not name.endswith("Deep")]


def run_target(roc, flags, name, source, seed, directory, args, staged_root=None, timings=None):
    total_start = time.monotonic()
    if timings is not None:
        timings.setdefault("build_s", 0.0)
        timings.setdefault("check_s", 0.0)
        timings.setdefault("replay_s", 0.0)
        timings.setdefault("total_s", 0.0)
    try:
        directory.mkdir()
        binary = directory / name
        build_source = resolve_build_source(source, directory, args, staged_root=staged_root)
        build = build_command(roc, flags, build_source, binary, args)
        (directory / "build.txt").write_text(shlex.join(build) + "\n")
        build_start = time.monotonic()
        with (directory / "build.log").open("w") as log:
            subprocess.run(build, stdout=log, stderr=subprocess.STDOUT, check=True, timeout=240)
        if timings is not None:
            timings["build_s"] = time.monotonic() - build_start
        if args.bench:
            listed = subprocess.run([f"./{name}", "--list-targets"], cwd=directory, check=True,
                                    capture_output=True, text=True, timeout=30)
            if not any("\tbench " in line for line in listed.stdout.splitlines()):
                return "skipped (no Bench workloads)"
            bench_out = (args.output / name) if args.output else (directory / "bench")
            bench_out.mkdir(parents=True, exist_ok=True)
            cmd = [f"./{name}", "bench", f"--output={bench_out.resolve()}", "--agent"]
            if args.fail_on:
                cmd.append(f"--fail-on={args.fail_on}")
            if args.scale:
                cmd.append(f"--scale={args.scale}")
            if args.sizes:
                cmd.append(f"--sizes={args.sizes}")
            if args.time is not None:
                cmd.append(f"--time={args.time}")
            log_dir = directory / "bench"
            log_dir.mkdir(exist_ok=True)
            with (log_dir / "run.log").open("w") as log:
                subprocess.run(cmd, cwd=directory, stdout=log, stderr=subprocess.STDOUT, check=True, timeout=1800)
            return "passed"
        if args.fuzz:
            corpus = directory / "corpus"
            corpus.mkdir()
            (corpus / "seed.bin").write_bytes(seed)
            seconds = args.time if args.time is not None else 60
            cmd = [
                f"./{name}",
                f"--target={name}",
                "explore",
                "corpus",
                f"--time={seconds}",
                "--timeout=10",
                "--memory-limit=2048",
                "--report-dir=explore",
                "--agent",
            ]
            subprocess.run(cmd, cwd=directory, check=True, timeout=max(seconds + 120, 300))
            validate(json.loads((directory / "explore" / "report.json").read_text()), name, "explore")
            return "passed"
        (directory / "seed.bin").write_bytes(seed)
        commands = [["check"], ["replay", "seed.bin"]]
        if args.replay:
            commands = [["replay", str(args.replay.resolve(strict=True))]]
        probe_flags = ["--require-crash-probes", "--max-crash-probes=256"]
        if args.crash_probes is not None:
            probe_flags.append(f"--crash-probes={args.crash_probes}")
        for command in commands:
            mode = command[0]
            cmd_start = time.monotonic()
            subprocess.run([f"./{name}", f"--target={name}", *probe_flags, *command, f"--report-dir={mode}"],
                           cwd=directory, check=True, timeout=180)
            validate(json.loads((directory / mode / "report.json").read_text()), name, mode)
            if timings is not None:
                timings[f"{mode}_s"] = time.monotonic() - cmd_start
        return "passed"
    finally:
        if timings is not None:
            timings["total_s"] = time.monotonic() - total_start


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--roc", type=Path, default=Path("zig-out/bin/roc"))
    parser.add_argument("--roc-star", type=Path, default=None,
                        help="path to local roc-star platform main.roc or directory (overrides vendored roc-star)")
    parser.add_argument("--out", type=Path, default=CACHE / "reports")
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--smoke", action="store_true", help="check all examples, goals and original seeds")
    mode.add_argument("--replay", type=Path, help="replay a saved input against one target")
    mode.add_argument("--bench", action="store_true", help="run Bench workloads locally (defaults to all Bench targets)")
    mode.add_argument("--fuzz", action="store_true", help="run coverage-guided fuzz exploration against targets")
    mode.add_argument("--coverage", action="store_true", help="check coverage/*.txt lists every public builtin")
    parser.add_argument("--opt", choices=("speed", "size", "dev"), default="speed",
                        help="compiler optimization mode (default: speed)")
    parser.add_argument("--specialize", choices=("yes", "no"), default=None,
                        help="compiler specialization mode (yes or no)")
    parser.add_argument("--crash-probes", choices=("auto", "fork", "reexec"), default=None,
                        help="crash-probe isolation mode forwarded to check and replay")
    parser.add_argument("--time", type=int, default=None,
                        help="campaign seconds for --fuzz (default: 60) or per-case seconds for --bench")
    parser.add_argument("--fail-on", default=None, help="bench growth failure policy (max-growth, super-linear, none)")
    parser.add_argument("--scale", default=None, help="bench size multiplier passed to roc-star bench")
    parser.add_argument("--sizes", default=None, help="bench sizes override passed to roc-star bench")
    parser.add_argument("--output", type=Path, default=None, help="bench output root directory")
    parser.add_argument("--keep-binaries", action="store_true", help="retain compiled target binaries in report directory")
    parser.add_argument("--deep", action="store_true", default=False,
                        help="include *Deep stress targets when selecting targets automatically")
    parser.add_argument("--jobs", type=int, default=os.cpu_count(), help="targets to run concurrently")
    parser.add_argument("targets", nargs="*")
    args = parser.parse_args()
    if args.coverage:
        if args.targets:
            parser.error("--coverage takes no targets")
        check_coverage(args.roc.resolve(strict=True))
        return
    targets = inventory(ROOT)
    if args.replay and len(args.targets) != 1:
        parser.error("specify exactly one target for --replay")
    if args.time is not None and args.time < 0:
        parser.error("--time must be non-negative")
    selected = select_targets(targets, args, root=ROOT)
    if len(set(selected)) != len(selected) or set(selected) - targets.keys():
        parser.error("duplicate or unknown target")
    if args.jobs < 1:
        parser.error("--jobs must be positive")
    if args.bench:
        args.jobs = 1  # Concurrent targets would disturb each other's measurements.
    roc = args.roc.resolve(strict=True)
    roc_star = resolve_roc_star(args.roc_star) if args.roc_star is not None else None
    flags = dependencies(roc_star)
    args.out.mkdir(exist_ok=True, parents=True)
    results = Path(tempfile.mkdtemp(dir=args.out))
    revision = subprocess.check_output(["git", "rev-parse", "HEAD"], text=True).strip()
    version = subprocess.check_output([roc, "version"], text=True).strip()
    mode_name = "fuzz" if args.fuzz else "bench" if args.bench else "replay" if args.replay else "smoke"
    spec_text = args.specialize if args.specialize is not None else "default"
    roc_star_text = str(roc_star) if roc_star is not None else "vendored"
    deep_text = "true" if getattr(args, "deep", False) else "false"
    (results / "build.txt").write_text(
        f"{revision}\n{roc}\n{version}\nmode={mode_name}\n--opt={args.opt}\n--specialize={spec_text}\ndeep={deep_text}\nroc_star={roc_star_text}\n{PACKAGES}\n"
    )
    staged_root = None
    if needs_policy_staging(args.opt, args.specialize):
        staged_root = stage_sources(ROOT, results / "_staged", args.opt, args.specialize)
    print(f"{version}, {revision}, reports in {results}", flush=True)

    def attempt(name):
        directory = results / name
        timings = {}
        try:
            status = run_target(roc, flags, name, *targets[name], directory, args,
                                staged_root=staged_root, timings=timings)
            return name, status, None, timings
        except (OSError, ValueError, KeyError, subprocess.SubprocessError) as err:
            logs = [path.read_text(errors="replace")[-4000:]
                    for path in [directory / "build.log", *sorted(directory.glob("*/run.log"))] if path.exists()]
            repro = repro_command(roc, name, args, directory)
            return name, "failed", "\n".join([f"{name}: {err}", *logs, repro]), timings
        finally:
            if not args.keep_binaries:
                (directory / name).unlink(missing_ok=True)

    failed = []
    summary_lines = [
        f"version: {version}",
        f"revision: {revision}",
        f"mode: {mode_name}",
        f"opt: {args.opt}",
        f"specialize: {spec_text}",
        f"deep: {deep_text}",
        f"selected: {len(selected)}",
        "",
    ]
    timing_lines = ["target\tstatus\tbuild_s\tcheck_s\treplay_s\ttotal_s"]
    with ThreadPoolExecutor(max_workers=args.jobs) as pool:
        for name, status, failure, timings in pool.map(attempt, selected):
            timing_lines.append(
                f"{name}\t{status}\t{timings.get('build_s', 0.0):.3f}\t"
                f"{timings.get('check_s', 0.0):.3f}\t{timings.get('replay_s', 0.0):.3f}\t"
                f"{timings.get('total_s', 0.0):.3f}"
            )
            if failure:
                print(failure, file=sys.stderr, flush=True)
                failed.append(name)
                summary_lines.append(f"FAIL {name}")
                summary_lines.append(repro_command(roc, name, args, results / name))
            else:
                print(f"{name}: {status}", flush=True)
                summary_lines.append(f"PASS {name} ({status})")
    summary_lines.append("")
    summary_lines.append(f"{len(selected) - len(failed)}/{len(selected)} passed")
    (results / "timings.tsv").write_text("\n".join(timing_lines) + "\n")
    (results / "summary.txt").write_text("\n".join(summary_lines) + "\n")
    print(f"{len(selected) - len(failed)}/{len(selected)} passed")
    if failed:
        sys.exit(f"Failed: {', '.join(failed)}")


if __name__ == "__main__":
    main()
