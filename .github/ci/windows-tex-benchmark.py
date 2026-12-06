"""Benchmark the pinned official Windows TinyTeX-2 bundle."""
import hashlib
import json
import os
from pathlib import Path
import platform
import shutil
import sys
import time

from check import manual_probe, run_windows_tex

ASSET_URL = "https://api.github.com/repos/rstudio/tinytex-releases/releases/assets/835102962"
ASSET_SIZE = 1709447905
ASSET_SHA256 = "1d962bc84dfbc2d7417c314d73ce6fcdb6e103ce0cb1ebad178397821c4aacd5"
EXTRACTION_FREE_BYTES = 5_800_000_000
MIN_FREE_BYTES = ASSET_SIZE + EXTRACTION_FREE_BYTES


def benchmark(source, work, archive):
    evidence = work / "evidence"
    evidence.mkdir(parents=True, exist_ok=True)
    timing = evidence / "stage-times.txt"

    def record(label, action):
        started = time.monotonic()
        status = "failed"
        try:
            value = action()
            status = "OK"
            return value
        finally:
            entry = f"{label}: {status}, {time.monotonic() - started:.2f}s"
            with timing.open("a", encoding="utf-8") as stream:
                print(entry, file=stream)
            print(entry, flush=True)

    def run(label, command, seconds):
        log = evidence / f"{label}.log"
        code = run_windows_tex(command, work, log, time.monotonic() + seconds, os.environ)
        if code:
            raise SystemExit(f"{label} failed with exit {code}. See {log.name}")
        return log.read_text(encoding="utf-8", errors="replace")

    env = {
        "platform": platform.platform(), "machine": platform.machine(),
        "image_os": os.environ.get("ImageOS"), "image_version": os.environ.get("ImageVersion"),
        "workspace_free_bytes": shutil.disk_usage(work).free,
        "minimum_initial_free_bytes": MIN_FREE_BYTES,
        "distribution_asset": ASSET_URL, "expected_size": ASSET_SIZE, "expected_sha256": ASSET_SHA256,
    }
    (evidence / "runner.txt").write_text(json.dumps(env, indent=2), encoding="utf-8")
    if archive is None:
        if env["workspace_free_bytes"] < MIN_FREE_BYTES:
            raise SystemExit("Insufficient space for the download, extracted TeX tree and diagnostics")
        archive = work / "TinyTeX-2-windows.exe"
        record("download", lambda: run("download", [
            "curl.exe", "--fail", "--location", "--silent", "--show-error",
            "--proto", "=https", "--proto-redir", "=https", "-H", "Accept: application/octet-stream",
            "--output", str(archive), ASSET_URL,
        ], 900))

    def verify_archive():
        digest = hashlib.sha256()
        with archive.open("rb") as stream:
            for block in iter(lambda: stream.read(1024 * 1024), b""):
                digest.update(block)
        size = archive.stat().st_size
        result = {"size": size, "sha256": digest.hexdigest(), "free_bytes": shutil.disk_usage(work).free}
        (evidence / "archive-integrity.txt").write_text(json.dumps(result, indent=2), encoding="utf-8")
        if size != ASSET_SIZE or result["sha256"] != ASSET_SHA256:
            raise SystemExit("Archive does not match the publisher's asset size and SHA-256")

    record("integrity verification", verify_archive)
    if shutil.disk_usage(work).free < EXTRACTION_FREE_BYTES:
        raise SystemExit("Insufficient space for the verified archive to expand")
    unpack = work / "distribution"
    unpack.mkdir()
    record("extraction", lambda: run("extraction", [str(archive), "-y", f"-o{unpack}"], 900))

    def configure():
        tex = unpack / "TinyTeX"
        bin_dir = tex / "bin" / "windows"
        if not bin_dir.is_dir():
            raise SystemExit("The extracted archive did not contain TinyTeX/bin/windows")
        for key in ("TEXMFCNF", "TEXMFROOT", "TEXMFDIST", "TEXMFSYSVAR", "TEXMFSYSCONFIG"):
            os.environ.pop(key, None)
        for key in ("TEXMFHOME", "TEXMFVAR", "TEXMFCONFIG"):
            directory = work / key.lower()
            directory.mkdir()
            os.environ[key] = str(directory)
        return tex, bin_dir

    tex, bin_dir = record("configuration", configure)

    def register_path():
        os.environ["PATH"] = str(bin_dir) + os.pathsep + os.environ["PATH"]
        (evidence / "tex-path.txt").write_text(f"{bin_dir}\n", encoding="utf-8")

    record("process-local PATH", register_path)

    def verify_executables():
        for name in ("kpsewhich", "pdflatex", "makeindex"):
            exe = shutil.which(f"{name}.exe")
            if not exe or Path(exe).resolve() != (bin_dir / f"{name}.exe").resolve():
                raise SystemExit(f"PATH did not resolve isolated {name}.exe")
        run("kpsewhich-version", ["kpsewhich.exe", "--version"], 20)
        run("pdflatex-version", ["pdflatex.exe", "--version"], 20)

    record("executable verification", verify_executables)

    def verify_fonts():
        for metric in ("pcrr8t.tfm", "pcrr8c.tfm"):
            output = run(metric, ["kpsewhich.exe", metric], 20)
            resolved = [Path(line.strip()) for line in output.splitlines() if line.strip().endswith(metric)]
            if len(resolved) != 1 or not resolved[0].is_file() or not resolved[0].resolve().is_relative_to(tex.resolve()):
                raise SystemExit(f"{metric} did not resolve within the isolated tree")

    record("font resource verification", verify_fonts)
    r = shutil.which("R.exe")
    rscript = shutil.which("Rscript.exe")
    if not r or not rscript:
        raise SystemExit("R.exe or Rscript.exe unavailable")
    record("R version", lambda: run("r-version", [r, "--version"], 20))
    record("R resource resolution and indexed document", lambda: run(
        "tex-probe", [rscript, "--vanilla", str(source / ".github/ci/tex-probe.R")], 180))
    record("indexed R CMD Rd2pdf", lambda: manual_probe(r, source, work, evidence))
    with (evidence / "runner.txt").open("a", encoding="utf-8") as stream:
        print(f"\nFree bytes after benchmark: {shutil.disk_usage(work).free}", file=stream)


if __name__ == "__main__":
    work = Path(os.environ["RUNNER_TEMP"]) / "cmcstatr-diagnostics"
    archive = Path(sys.argv[1]).resolve() if len(sys.argv) == 2 else None
    benchmark(Path.cwd(), work, archive)
