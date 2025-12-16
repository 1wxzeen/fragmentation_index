#!/usr/bin/env python3
import argparse
import csv
import json
import re
import shutil
import subprocess
import sys
import tarfile
import urllib.request
from pathlib import Path
from datetime import datetime

PAX_H_INDEX = "https://ftp.cdc.gov/pub/pax_h/"
PAX_H_FILE  = "https://ftp.cdc.gov/pub/pax_h/{pid}.tar.bz2"

def fetch_participant_ids():
    html = urllib.request.urlopen(PAX_H_INDEX).read().decode("utf-8", errors="ignore")
    # matches things like 73557.tar.bz2
    ids = sorted(set(re.findall(r">(\d+)\.tar\.bz2<", html)))
    return ids

def load_state(state_path: Path):
    if state_path.exists():
        return json.loads(state_path.read_text())
    return {"done": [], "failed": []}

def save_state(state_path: Path, state: dict):
    state_path.write_text(json.dumps(state, indent=2, sort_keys=True))

def download(url: str, dst: Path):
    dst.parent.mkdir(parents=True, exist_ok=True)
    urllib.request.urlretrieve(url, dst)

def extract_tar_bz2(tar_path: Path, out_dir: Path):
    out_dir.mkdir(parents=True, exist_ok=True)
    with tarfile.open(tar_path, mode="r:bz2") as tf:
        tf.extractall(path=out_dir)

def pick_input_dir(raw_pid_dir: Path) -> Path:
    sensor_files = list(raw_pid_dir.rglob("*.sensor.csv"))
    if not sensor_files:
        raise RuntimeError(f"No *.sensor.csv found under {raw_pid_dir}")
    # pick the directory that contains the most sensor files
    counts = {}
    for f in sensor_files:
        counts[f.parent] = counts.get(f.parent, 0) + 1
    best = max(counts.items(), key=lambda kv: kv[1])[0]
    return best

def run_rscript(cmd, log_path: Path):
    log_path.parent.mkdir(parents=True, exist_ok=True)
    with log_path.open("w") as lf:
        p = subprocess.run(cmd, stdout=lf, stderr=subprocess.STDOUT, text=True)
    return p.returncode

def count_valid_days(per_day_csv: Path, min_minutes_per_day: int) -> int:
    if not per_day_csv.exists():
        return 0
    valid = 0
    with per_day_csv.open("r", newline="") as f:
        reader = csv.DictReader(f)
        for row in reader:
            try:
                mins = int(float(row.get("n_minutes", "0")))
            except ValueError:
                mins = 0
            if mins >= min_minutes_per_day:
                valid += 1
    return valid

def append_master(master_csv: Path, row: dict):
    master_csv.parent.mkdir(parents=True, exist_ok=True)
    write_header = not master_csv.exists()
    with master_csv.open("a", newline="") as f:
        w = csv.DictWriter(f, fieldnames=list(row.keys()))
        if write_header:
            w.writeheader()
        w.writerow(row)

def read_first_row(csv_path: Path) -> dict:
    with csv_path.open("r", newline="") as f:
        reader = csv.DictReader(f)
        return next(reader)

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--root", required=True, help="Root folder for nhanes_autorun workspace")
    ap.add_argument("--scripts_dir", required=True, help="Folder containing 01_minutes_from_hours.r and 02_arctools_FI.r")
    ap.add_argument("--n", type=int, default=25, help="How many participants to process")
    ap.add_argument("--start_at", type=int, default=0, help="Start index in the FTP listing (for sampling)")
    ap.add_argument("--min_minutes_per_day", type=int, default=600, help="Valid-day threshold (minutes/day)")
    ap.add_argument("--min_valid_days", type=int, default=4, help="Require at least this many valid days")
    ap.add_argument("--tz_local", default="America/Chicago")
    ap.add_argument("--fi_counts", default="Axis1")
    args = ap.parse_args()

    root = Path(args.root).expanduser().resolve()
    scripts = Path(args.scripts_dir).expanduser().resolve()

    s01 = scripts / "01_minutes_from_hours.r"
    s02 = scripts / "02_arctools_FI.r"
    if not s01.exists() or not s02.exists():
        raise SystemExit(f"Could not find scripts at {s01} and {s02}")

    work = root / "work"
    downloads = work / "downloads"
    raw = work / "raw"
    derived = work / "derived"
    out = work / "out"
    logs = work / "logs"
    results = root / "results"
    state_path = results / "run_state.json"
    master_csv = results / "nhanes_fi_master.csv"

    ids = fetch_participant_ids()
    ids = ids[args.start_at : args.start_at + args.n]

    state = load_state(state_path)
    done = set(state.get("done", []))
    failed = set(state.get("failed", []))

    for pid in ids:
        if pid in done:
            continue

        tar_path = downloads / f"{pid}.tar.bz2"
        raw_pid = raw / pid
        derived_pid = derived / pid
        out_pid = out / pid

        try:
            url = PAX_H_FILE.format(pid=pid)
            print(f"[00] {pid}: downloading {url}")
            download(url, tar_path)

            print(f"[00] {pid}: extracting")
            if raw_pid.exists():
                shutil.rmtree(raw_pid)
            extract_tar_bz2(tar_path, raw_pid)

            inputdir = pick_input_dir(raw_pid)

            # Stage 01
            log01 = logs / f"{pid}_01.log"
            cmd01 = [
                "Rscript", str(s01),
                "--inputdir", str(inputdir),
                "--deriveddir", str(derived_pid),
                "--file_glob", "*.sensor.csv",
                "--tz_local", args.tz_local,
                "--epoch", "60"
            ]
            rc = run_rscript(cmd01, log01)
            if rc != 0:
                raise RuntimeError(f"Stage 01 failed (see {log01})")

            # Stage 02
            log02 = logs / f"{pid}_02.log"
            cmd02 = [
                "Rscript", str(s02),
                "--deriveddir", str(derived_pid),
                "--outdir", str(out_pid),
                "--id", pid,
                "--fi_counts", args.fi_counts,
                "--tz_local", args.tz_local,
                "--file_glob", "min_*.sensor.csv"
            ]
            rc = run_rscript(cmd02, log02)
            if rc != 0:
                raise RuntimeError(f"Stage 02 failed (see {log02})")

            per_day = out_pid / f"per_day_wear_{pid}.csv"
            valid_days = count_valid_days(per_day, args.min_minutes_per_day)

            fi_csv = out_pid / f"fi_summary_{pid}.csv"
            if not fi_csv.exists():
                raise RuntimeError(f"Missing fi_summary output: {fi_csv}")

            fi_row = read_first_row(fi_csv)

            # append master row (keep it small but informative)
            master_row = {
                "participant_id": pid,
                "run_timestamp": datetime.now().isoformat(timespec="seconds"),
                "fi_counts": args.fi_counts,
                "tz_local": args.tz_local,
                "valid_days_ge_threshold": valid_days,
                "min_minutes_per_day": args.min_minutes_per_day,
                "meets_min_valid_days": int(valid_days >= args.min_valid_days),
                **fi_row
            }
            append_master(master_csv, master_row)

            # Mark done
            state["done"] = sorted(set(state.get("done", [])) | {pid})
            save_state(state_path, state)

        except Exception as e:
            print(f"[00] {pid}: FAIL -> {e}", file=sys.stderr)
            state["failed"] = sorted(set(state.get("failed", [])) | {pid})
            save_state(state_path, state)

        finally:
            # cleanup to save space
            if tar_path.exists():
                tar_path.unlink()
            if raw_pid.exists():
                shutil.rmtree(raw_pid, ignore_errors=True)
            if derived_pid.exists():
                shutil.rmtree(derived_pid, ignore_errors=True)
            # keep out_pid (small-ish) so you can audit per_day/qc/fi_summary if needed

    print(f"[00] Done. Master: {master_csv}")
    print(f"[00] State:  {state_path}")

if __name__ == "__main__":
    main()
