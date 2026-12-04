"""Run the stock capture and two bracketed timing pairs in fresh JVMs."""

import argparse
import hashlib
import json
import os
import platform
import subprocess
import time
from pathlib import Path


def run_arm(runner, repos, output, label, arm, mode):
    samples = []
    data = output / (label + ".edn")
    with data.open("xb") as stdout, (output / (label + ".log")).open("xb") as stderr:
        command = [str(runner), *map(str, repos), arm, mode]
        started = time.time()
        samples.append([started, os.getloadavg()[0]])
        with subprocess.Popen(command, stdout=stdout, stderr=stderr) as process:
            while True:
                try:
                    status = process.wait(timeout=2)
                except subprocess.TimeoutExpired:
                    samples.append([time.time(), os.getloadavg()[0]])
                else:
                    break
    samples.append([time.time(), os.getloadavg()[0]])
    receipt = {
        "arm": arm, "workload": mode, "exit": status,
        "platform": platform.system(), "arch": platform.machine(),
        "unix_time_and_one_minute_load": samples,
        "edn_sha256": hashlib.sha256(data.read_bytes()).hexdigest(),
    }
    (output / (label + ".json")).write_text(json.dumps(receipt, indent=2) + "\n")
    print(f"{label}: exit {status}, max sampled load {max(point[1] for point in samples):.2f}", flush=True)
    if status:
        raise SystemExit(status)


def read_reports(evidence, directory, mode, labels):
    cache = Path(os.environ["TOLGLOW_918_MAVEN_CACHE"]).resolve()
    jars = (evidence / "maven-classpath.txt").read_text().splitlines()
    # This JVM only reads EDN after the measured processes have stopped.
    command = [os.environ.get("TOLGLOW_918_JAVA", "java"), "-Xmx128m",
               "-cp", os.pathsep.join(str(cache / jar) for jar in jars),
               "clojure.main", str(evidence / "verify.clj"), mode]
    subprocess.run(command + [str(directory / (label + ".edn")) for label in labels], check=True)


def verify_receipt(directory, label, arm, mode):
    log = (directory / (label + ".log")).read_text().splitlines()
    receipt = json.loads((directory / (label + ".json")).read_text())
    data = (directory / (label + ".edn")).read_bytes()
    blob = {"baseline": "00c6ebe93b9b51712402f4f5fb05a12f5b534ef6",
            "picker": "925972e08872c5d02c995bd9038f11c72d9bed58"}[arm]
    header = (f"Arm {arm}, workload {mode}, Tolglow 4416ca0063fae640e8730d7d3017e634a8ae5bf4, "
              f"Afterglow 8c4cb0646dbf185c70d39b3b1cd267f87eb602e9, targets blob {blob}")
    if (header not in log or receipt["arm"] != arm or receipt["workload"] != mode
            or receipt["exit"] != 0 or receipt["edn_sha256"] != hashlib.sha256(data).hexdigest()):
        raise ValueError(f"{label}: source, run status or EDN checksum mismatch")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("tolglow", type=Path)
    parser.add_argument("afterglow", type=Path)
    parser.add_argument("results", type=Path, help="new private results directory")
    parser.add_argument("--verify-only", action="store_true", help="read a completed comparison again")
    args = parser.parse_args()
    os.umask(0o077)
    evidence = Path(__file__).resolve().parent
    runner = evidence / "run.sh"
    repos = [args.tolglow.resolve(), args.afterglow.resolve()]
    pairs = (("A1", "baseline"), ("B1", "picker"), ("B2", "picker"), ("A2", "baseline"))
    if not args.verify_only:
        args.results.mkdir(mode=0o700)
    captures = []
    for mode in ("capture", "selector-capture"):
        for arm in ("baseline", "picker"):
            label = f"{arm}-{mode}"
            captures.append(label)
            if not args.verify_only:
                run_arm(runner, repos, args.results, label, arm, mode)
            verify_receipt(args.results, label, arm, mode)
    read_reports(evidence, args.results, "captures", captures)
    for label, arm in pairs:
        if not args.verify_only:
            run_arm(runner, repos, args.results, label, arm, "timings")
        verify_receipt(args.results, label, arm, "timings")
    read_reports(evidence, args.results, "timings", [label for label, arm in pairs])


if __name__ == "__main__":
    main()
