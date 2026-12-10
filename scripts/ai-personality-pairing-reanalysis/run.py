"""Reproduce the benchmark, primary fit, sensitivities, tables and figures."""

import argparse
from concurrent.futures import ThreadPoolExecutor
import os
from pathlib import Path
import subprocess
import sys

ROOT = Path(__file__).resolve().parent


def run(script, *args, core=None):
    command = [sys.executable, str(ROOT / script), *map(str, args)]
    env = {**os.environ, "OPENBLAS_NUM_THREADS": "1", "OMP_NUM_THREADS": "1"}
    if core is not None:
        env["PAIRING_CHAIN_CPU"] = str(core)
    subprocess.run(command, cwd=ROOT, env=env, check=True)


if __name__ == "__main__":
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument(
        "--jobs",
        type=int,
        choices=range(1, 5),
        default=1,
        help="Concurrent chains, 1–4",
    )
    args = p.parse_args()
    cores = sorted(os.sched_getaffinity(0)) if hasattr(os, "sched_getaffinity") else []
    run("benchmark.py")
    for scale, fixed in [("0.3", False), ("0.1", False), ("0.3", True)]:

        def chain(index):
            extra = ["--fixed-scale"] if fixed else []
            core = cores[index % min(args.jobs, len(cores))] if cores else None
            run("fit.py", "--chain", index, "--scale", scale, *extra, core=core)

        with ThreadPoolExecutor(max_workers=args.jobs) as pool:
            list(pool.map(chain, range(4)))
        run("summarize.py", "--scale", ("fixed-" if fixed else "") + scale)
    run("figures.py")
