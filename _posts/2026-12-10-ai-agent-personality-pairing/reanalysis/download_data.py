#!/usr/bin/env python3
"""Download the original public OSF archive and verify its recorded SHA-256.

No third-party Python packages are needed for this step. The downloaded archive
and participant-level data are deliberately excluded from the published bundle.
"""
from __future__ import annotations

import argparse
import hashlib
from pathlib import Path, PurePosixPath
import shutil
import stat
import urllib.request
import zipfile

ROOT = Path(__file__).resolve().parent
URL = "https://osf.io/download/cyh46/"
SHA256 = "75c2928eca3781c2c99ff5eb6f62f1237f49436ed4cf56db63eb040f80447576"
ARCHIVE = ROOT / "research" / "personality-pairing-osf.zip"
DESTINATION = ROOT / "research" / "osf"
PREFIX = "personality-pairing-osf"


def sha256(path):
    result = hashlib.sha256()
    with path.open("rb") as source:
        for chunk in iter(lambda: source.read(1024 * 1024), b""):
            result.update(chunk)
    return result.hexdigest()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--archive", type=Path,
                        help="Use an already downloaded archive, still checking its SHA-256")
    args = parser.parse_args()
    archive = args.archive.resolve() if args.archive else ARCHIVE
    if not archive.exists():
        if args.archive:
            raise FileNotFoundError(archive)
        archive.parent.mkdir(parents=True, exist_ok=True)
        temporary = archive.with_suffix(".zip.part")
        request = urllib.request.Request(URL, headers={"User-Agent": "Personality-pairing-reanalysis/1.0"})
        try:
            with urllib.request.urlopen(request, timeout=60) as response, temporary.open("wb") as target:
                shutil.copyfileobj(response, target)
            if sha256(temporary) != SHA256:
                raise ValueError("OSF archive checksum differs from the analyzed version; no data extracted")
            temporary.replace(archive)
        finally:
            if temporary.exists():
                temporary.unlink()
    actual = sha256(archive)
    if actual != SHA256:
        raise ValueError(f"Archive checksum mismatch: expected {SHA256}, got {actual}; no data extracted")

    contents = []
    with zipfile.ZipFile(archive) as source:
        for info in source.infolist():
            path = PurePosixPath(info.filename)
            if path.is_absolute() or ".." in path.parts or not path.parts or path.parts[0] != PREFIX:
                raise ValueError(f"Unexpected archive path: {info.filename}")
            if stat.S_ISLNK(info.external_attr >> 16):
                raise ValueError(f"Unexpected symbolic link: {info.filename}")
            if info.is_dir():
                continue
            data = source.read(info)
            target = DESTINATION.joinpath(*path.parts)
            if target.exists() and target.read_bytes() != data:
                raise ValueError(f"Existing data differ; refusing to overwrite: {target}")
            contents.append((target, data))
        names = {path.name for path, _ in contents}
        if not {"participants.csv", "submissions.csv", "ad_ratings.csv"} <= names:
            raise ValueError("The archive lacks a required analysis file")
        # All archive paths and existing contents were checked before writing.
        for target, data in contents:
            target.parent.mkdir(parents=True, exist_ok=True)
            if not target.exists():
                target.write_bytes(data)
    print(f"Verified SHA-256: {actual}")
    print(f"Data available: {DESTINATION / PREFIX} ({len(contents)} files)")


if __name__ == "__main__":
    main()
