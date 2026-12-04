"""Run the matched profile on one runner using the workflow's workload launcher."""

import csv
import os
import shlex
import subprocess
import sys
import time
from pathlib import Path
from typing import NamedTuple


class Workload(NamedTuple):
    name: str
    source: str
    command: tuple[str, ...]
    required: bool = False
    log: str = ""


WORKLOADS = (
    Workload(
        "report", "bin/profile-master",
        ("./bin/profile-master", "--heads", "100,1000,10000", "--movers", "0,8",
         "--workers", "1,2", "--warmup", "40", "--samples", "120", "--output", "{report}"),
        required=True, log="run.log",
    ),
    Workload(
        "subscribers", "bin/profile-subscribers",
        ("./bin/profile-subscribers", "--heads", "1000,10000", "--clients", "0,1,4",
         "--movers", "8", "--workers", "2", "--warmup", "40", "--samples", "120",
         "--period-ms", "25", "--output", "{report}"),
        required=True, log="subscribers.log",
    ),
    Workload(
        "multirate-quality", "dev/tolglow/perf/multirate_quality.clj",
        ("lein", "run", "-m", "tolglow.perf.multirate-quality", "{report}", "1024",
         "64", "80", "160", "cpu"),
    ),
    Workload(
        "transient-scheduling", "dev/tolglow/perf/transient_scheduling.clj",
        ("lein", "run", "-m", "tolglow.perf.transient-scheduling", "{report}"),
    ),
    Workload(
        "compound-layers", "dev/tolglow/perf/compound_layers.clj",
        ("lein", "with-profile", "+benchmark", "run", "-m", "tolglow.perf.compound-layers"),
    ),
    Workload(
        "pixel-modifiers", "dev/tolglow/perf/pixel_modifiers.clj",
        ("lein", "with-profile", "+benchmark", "run", "-m", "tolglow.perf.pixel-modifiers",
         "40", "120"),
    ),
    Workload(
        "movers", "bin/profile-movers",
        ("./bin/profile-movers", "--heads", "64,128", "--workers", "1,2", "--warmup", "40",
         "--samples", "120", "--output", "{report}"),
        required=True, log="movers.log",
    ),
)


def write_report(archive, arms, selected, missing, complete, started_at, provisioning_seconds):
    with (archive / "workload-wall-clock.tsv").open(encoding="utf-8") as journal:
        timings = {row["workload"]: row for row in csv.DictReader(journal, delimiter="\t")}

    def result(name):
        row = timings.get(name)
        if not row:
            return "pending"
        return row["elapsed_seconds"] if row["event"] == "completed" else row["event"]

    def revision(repo, baseline):
        path = archive / f"baseline-{repo}-commit.txt"
        if not baseline or not path.exists():
            path = archive / f"{repo}-commit.txt"
        return path.read_text().strip()

    text = [
        "# Same-host profile comparison", "",
        f"Status **{'complete' if complete else 'incomplete'}**. Times are wall-clock seconds.", "",
        f"- Provisioning and cache restore took {provisioning_seconds:.1f} s before dependency resolution.",
        f"- Elapsed through report generation was {time.time() - started_at:.1f} s.", "",
        "| Arm | Tolglow | Afterglow | Report directory |", "| --- | --- | --- | --- |",
    ]
    for label, _, _, output in arms:
        tolglow = revision("tolglow", label == "baseline")
        afterglow = revision("afterglow", label == "baseline")
        text.append(f"| {label} | `{tolglow}` | `{afterglow}` | `{output.relative_to(archive)}` |")
    text.extend(("", "| Dependency resolution | Candidate (s) | Baseline (s) |", "| --- | ---: | ---: |"))
    for profile in ("default", "benchmark"):
        text.append(f"| {profile} | {result(f'dependencies/candidate/{profile}')} | "
                    f"{result(f'dependencies/baseline/{profile}')} |")
    text.extend(("", "| Workload report | Candidate (s) | Baseline (s) | Repeat (s) |",
                 "| --- | ---: | ---: | ---: |"))
    for workload in selected:
        cells = " | ".join(result(f"{arm}/{workload.name}") for arm, _, _, _ in arms)
        text.append(f"| `{workload.name}.edn` | {cells} |")
    text.extend(("", "## Shared workload commands", ""))
    for workload in selected:
        text.append(f"- `{shlex.join(workload.command)}`")
    for workload, absent in missing:
        availability = "Missing required launcher" if workload.required else "Excluded from every arm"
        text.append(f"- {availability} `{workload.source}` ({' and '.join(absent)}).")
    contents = "\n".join(text) + "\n"
    (archive / "comparison-report.md").write_text(contents, encoding="utf-8")
    if "GITHUB_STEP_SUMMARY" in os.environ:
        with open(os.environ["GITHUB_STEP_SUMMARY"], "a", encoding="utf-8") as summary:
            summary.write(contents)


def main():
    workspace = Path(os.environ["GITHUB_WORKSPACE"])
    archive = workspace / "performance-artifact"
    started_at = int(os.environ["PROFILE_STARTED_AT"])
    provisioning_seconds = time.time() - started_at
    candidate_source, candidate_companion = workspace / "tolglow", workspace / "afterglow"
    baseline_source, baseline_companion = (
        workspace / "tolglow-baseline", workspace / "afterglow-baseline"
    )
    if not baseline_source.is_dir():
        baseline_source = candidate_source
    if not baseline_companion.is_dir():
        baseline_companion = candidate_companion
    arms = (
        ("candidate", candidate_source, candidate_companion, archive),
        ("baseline", baseline_source, baseline_companion, archive / "baseline"),
        ("candidate-repeat", candidate_source, candidate_companion, archive / "candidate-repeat"),
    )

    def launch(name, arguments, source, companion, stdout=None):
        print(f"Running {name}", flush=True)
        subprocess.run(arguments, cwd=source, env={**os.environ, "AFTERGLOW_ROOT": str(companion)},
                       stdout=stdout, check=True)

    selected = []
    missing = []
    complete = False
    try:
        for workload in WORKLOADS:
            absent = [label for label, source in (
                ("candidate", candidate_source), ("baseline", baseline_source)
            ) if not (source / workload.source).is_file()]
            if absent:
                missing.append((workload, absent))
            else:
                selected.append(workload)
        if any(workload.required for workload, _ in missing):
            raise RuntimeError("A required comparison launcher is absent; see comparison-report.md")

        # Resolve the same profiles used by the suite before timing the first arm.
        for arm, source, companion, _ in arms[:2]:
            for profile, arguments in (
                ("default", ("lein", "deps")),
                ("benchmark", ("lein", "with-profile", "+benchmark", "deps")),
            ):
                name = f"dependencies/{arm}/{profile}"
                launch(name, (sys.executable, workspace / "profile-workload", name, *arguments),
                       source, companion)

        for arm, source, companion, output in arms:
            output.mkdir(exist_ok=True)
            for workload in selected:
                report = output / f"{workload.name}.edn"
                name = f"{arm}/{workload.name}"
                command = (
                    sys.executable, workspace / "profile-workload", name,
                    *(str(report) if arg == "{report}" else arg for arg in workload.command),
                )
                if workload.log:
                    launch(name, ("bash", "-o", "pipefail", "-c", '"$@" 2>&1 | tee "$0"',
                                  output / workload.log, *command), source, companion)
                elif "{report}" in workload.command:
                    launch(name, command, source, companion)
                else:
                    with report.open("w", encoding="utf-8") as stream:
                        launch(name, command, source, companion, stdout=stream)
                if not report.is_file() or not report.stat().st_size:
                    raise RuntimeError(f"{name} completed without a report")
        complete = True
    except subprocess.CalledProcessError as error:
        sys.exit(error.returncode)
    finally:
        write_report(archive, arms, selected, missing, complete, started_at, provisioning_seconds)


if __name__ == "__main__":
    main()
