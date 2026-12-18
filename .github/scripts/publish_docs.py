"""Publish a documentation build without removing existing storage objects."""

import argparse
import filecmp
import os
from pathlib import Path
import shutil
import subprocess
from tempfile import TemporaryDirectory


PHASES = (
    "resources",
    "pages",
    "compatibility",
    "redirects",
    "markdown",
    "indexes",
)


def plan_uploads(dist):
    """Keep every relative object key, and publish redirect targets first."""
    files = sorted(path.relative_to(dist) for path in dist.rglob("*") if path.is_file())
    if not files:
        raise ValueError(f"Empty documentation build: {dist}")

    compatibility = {
        path for path in files
        if path.suffix == ".html"
        and path.parts[3:5] == ("develop", "_legacy")
    }
    redirects = set()
    for path in compatibility:
        old = Path(*path.parts[:4], *path.parts[5:])
        if not (dist / old).is_file() or not filecmp.cmp(
            dist / old, dist / path, shallow=False
        ):
            raise ValueError(f"Missing or mismatched legacy redirect: {old}")
        redirects.add(old)

    plan = {phase: [] for phase in PHASES}
    for path in files:
        if path in redirects:
            phase = "redirects"
        elif path in compatibility:
            phase = "compatibility"
        elif path.suffix == ".html":
            phase = "pages"
        elif path.suffix == ".md":
            phase = "markdown"
        elif (
            path.name == "hashmap.json"
            or path.name == "llms.txt"
            or path.name.startswith("sitemap")
            or (path.parts[0] == "api"
                and path.name.endswith(("_directory.json", "_versions.json")))
        ):
            phase = "indexes"
        else:
            phase = "resources"
        plan[phase].append(path)

    return plan


def upload_command(destination, phase, coscli, error_path):
    if destination.startswith("s3://"):
        return ["aws", "s3", "cp", "--recursive", "./", destination]
    if destination.startswith("cos://"):
        command = [
            coscli, "cp", "-r", "--disable-log", "--process-log=false",
            "--routines", "20", "--fail-output=true",
            "--fail-output-path", str(error_path),
        ]
        if phase == "markdown":
            command.extend(["--meta", "Content-Type:text/markdown; charset=utf-8"])
        return command + ["./", destination]
    raise ValueError(f"Unsupported storage destination: {destination}")


def publish(dist, destination, coscli="/tmp/coscli", check_only=False):
    dist = Path(dist).resolve()
    plan = plan_uploads(dist)
    for phase, files in plan.items():
        print(f"{phase}: {len(files)} files", flush=True)
    if check_only:
        return
    if not destination or not destination.endswith("/"):
        raise ValueError("Upload destination must be a bucket URL ending in /")

    with TemporaryDirectory(prefix="docs-publish-", dir=dist.parent) as tmp:
        workspace = Path(tmp)
        (workspace / "errors").mkdir()
        for phase, paths in plan.items():
            if not paths:
                continue
            stage = workspace / phase
            for relative in paths:
                source = dist / relative
                target = stage / relative
                target.parent.mkdir(parents=True, exist_ok=True)
                try:
                    if source.is_symlink():
                        shutil.copy2(source, target)
                    else:
                        os.link(source, target)
                except OSError:
                    shutil.copy2(source, target)

            # Both clients copy the contents of ./ to the bucket root.
            # A failed phase raises before any later phase can be uploaded.
            subprocess.run(
                upload_command(destination, phase, coscli, workspace / "errors"),
                cwd=stage,
                check=True,
            )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("dist", type=Path)
    parser.add_argument("destination", nargs="?")
    parser.add_argument("--coscli", default="/tmp/coscli")
    parser.add_argument("--check", action="store_true", help="Validate the upload plan only")
    args = parser.parse_args()
    publish(args.dist, args.destination, args.coscli, args.check)


if __name__ == "__main__":
    main()
