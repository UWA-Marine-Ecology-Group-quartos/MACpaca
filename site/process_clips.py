#!/usr/bin/env python3
"""Turn raw BRUV highlight clips into small looping web videos for the website.

1. Copy a raw clip from the project's Working > video analysis > Cool Clips folder
   into clips-raw/ in this repo (clips-raw/ is git-ignored, so raw files are never pushed).
2. Point the park at it in site/parks.yml:

       video:
         raw: clips-raw/GB-BV-005_C__auratus_36_1m.mp4
         caption: Pink snapper        # common name shown on the card
         start: 0                     # optional: seconds into the clip to start from

3. Run from the repo root:   python site/process_clips.py
4. Commit the new files in images/parks/clips/ and push.

Each clip becomes an 8-second, silent, 960 px wide MP4 (about 0.3-0.5 MB) plus a
still frame (.jpg). Clips that are already up to date are skipped; use --force to redo them.

Requires: pyyaml, and ffmpeg (on your PATH, or `pip install imageio-ffmpeg`).
"""
from __future__ import annotations

import argparse
import shutil
import subprocess
import sys
from pathlib import Path

import yaml

sys.path.insert(0, str(Path(__file__).resolve().parent))
from build_site import ROOT, SITE_SRC, clip_output  # noqa: E402

LENGTH_SECONDS = 8
WIDTH = 960


def find_ffmpeg() -> str:
    exe = shutil.which("ffmpeg")
    if exe:
        return exe
    try:
        import imageio_ffmpeg  # bundled ffmpeg, works on Windows without installing anything else
        return imageio_ffmpeg.get_ffmpeg_exe()
    except ImportError:
        sys.exit("ffmpeg not found. Install it, or run:  pip install imageio-ffmpeg")


def run(cmd: list[str]) -> None:
    result = subprocess.run(cmd, capture_output=True, text=True)
    if result.returncode != 0:
        sys.exit(f"ffmpeg failed:\n{result.stderr[-2000:]}")


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--force", action="store_true", help="re-process clips even if they are up to date")
    args = parser.parse_args()

    cfg = yaml.safe_load((SITE_SRC / "parks.yml").read_text(encoding="utf-8"))
    ffmpeg = find_ffmpeg()
    done = skipped = missing = 0

    for park in cfg.get("parks") or []:
        vid = park.get("video") or {}
        if not vid.get("raw"):
            continue
        raw = ROOT / vid["raw"]
        out = ROOT / clip_output(vid)
        poster = out.with_suffix(".jpg")
        if not raw.is_file():
            print(f"  missing  {vid['raw']}  ({park['name']}) - copy it into clips-raw/ first")
            missing += 1
            continue
        if not args.force and out.is_file() and poster.is_file() and out.stat().st_mtime >= raw.stat().st_mtime:
            print(f"  up to date  {out.relative_to(ROOT).as_posix()}")
            skipped += 1
            continue

        out.parent.mkdir(parents=True, exist_ok=True)
        start = str(vid.get("start", 0))
        # -ss/-t after -i: decode from the real start, so clips (especially .avi) never open on a glitchy frame
        run([ffmpeg, "-v", "error", "-y", "-i", str(raw), "-ss", start, "-t", str(LENGTH_SECONDS),
             "-an", "-vf", f"scale={WIDTH}:-2,fps=25",
             "-c:v", "libx264", "-preset", "veryfast", "-crf", "30", "-profile:v", "high",
             "-pix_fmt", "yuv420p", "-movflags", "+faststart", str(out)])
        run([ffmpeg, "-v", "error", "-y", "-ss", "1", "-i", str(out), "-frames:v", "1", "-q:v", "4", str(poster)])
        size_mb = out.stat().st_size / 1e6
        print(f"  made  {out.relative_to(ROOT).as_posix()}  ({size_mb:.1f} MB)  for {park['name']}")
        done += 1

    print(f"\n{done} made, {skipped} already up to date, {missing} missing raw files.")
    if done:
        print("Now commit images/parks/clips/ and push to update the website.")
    return 1 if missing else 0


if __name__ == "__main__":
    sys.exit(main())
