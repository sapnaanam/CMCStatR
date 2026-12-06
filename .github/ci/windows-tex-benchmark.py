"""Verify the dated Windows TeX Live media and the indexed R manual."""
import hashlib
import json
import os
import platform
import re
import shutil
import struct
import sys
import threading
import time
from pathlib import Path

from pypdf import PdfReader

from check import require_index, run_windows_tex

NAME = "texlive2026-20260301.iso"
URL = "https://ctan.math.illinois.edu/systems/texlive/Images/" + NAME
SIZE = 6_784_798_720
# Publisher's signed SHA-512 and the independently retained SHA-256.
SHA512 = "4a9071bb567c3bdd6443378dedc8e485aea4a2f1203ec8ed7c17f6787093b9c37636a037032c0be63352e3d0bf98cf5616dab19fdcd7cb83f766b3e085b620ff"
SHA256 = "a143d17759f08344b916ae38829b71e1ea5a2f7029e87798242a588c918469d2"
PACKAGES = "xkeyval latex-bin makeindex courier psnfss times helvetic symbol zapfding inconsolata rsfs jknapltx amsfonts amsmath tools url hyperref xcolor graphics".split()
RESOURCES = ("pcrr8t.tfm", "pcrr8c.tfm", "xkeyval.sty")
SOURCE = Path.cwd()
WORK = Path(os.environ["RUNNER_TEMP"]) / "cmcstatr-diagnostics"
EVIDENCE = WORK / "evidence"
ROOT = WORK / "texlive"
BIN = ROOT / "bin" / "windows"
ISO = WORK / NAME
AUX = {"TEXMFLOCAL": "texmf-local", "TEXMFSYSVAR": "texmf-var",
       "TEXMFSYSCONFIG": "texmf-config", "TEXMFHOME": "texmf-home",
       "TEXMFVAR": "texmf-var-user", "TEXMFCONFIG": "texmf-config-user"}
ENV = os.environ.copy()


def note(name, message):
    with (EVIDENCE / name).open("a", encoding="utf-8") as stream:
        print(message, file=stream, flush=True)


def checked(command, name, deadline, cwd=WORK):
    args = list(map(str, command))
    note("commands.txt", json.dumps(args))
    log = EVIDENCE / (name + ".log")
    rc = run_windows_tex(args, cwd, log, deadline, ENV)
    if rc:
        raise RuntimeError(f"{name} exited {rc}; see {log.name}")
    return log.read_text(encoding="utf-8", errors="replace").rsplit("\nExit: ", 1)[0].strip()


def stage(name, seconds, operation):
    start = time.monotonic()
    note("timings.txt", f"Starting {name}")
    try:
        value = operation(start + seconds)
        if time.monotonic() > start + seconds:
            raise TimeoutError(name)
        return value
    except Exception as exc:
        note("timings.txt", f"Failed {name}: {exc}")
        raise
    finally:
        note("timings.txt", f"{name}: {time.monotonic() - start:.3f} seconds")


def storage(stop):
    while True:
        note("storage.txt", f"{time.time():.3f} free={shutil.disk_usage(WORK).free} "
             f"iso={ISO.stat().st_size if ISO.exists() else 0}")
        if stop.wait(5):
            return


def acquire(deadline):
    if ISO.exists() or shutil.disk_usage(WORK).free < SIZE + 3 * 1024**3:
        raise RuntimeError("Existing ISO or insufficient working-volume space")
    checked(["curl.exe", "--disable", "--fail", "--silent", "--show-error",
             "--proto", "=https", "--connect-timeout", "30", "--speed-limit", "32768",
             "--speed-time", "90", "--max-time", "2690", "--max-filesize", str(SIZE),
             "--output", ISO, URL], "download", deadline)


def integrity(deadline):
    hashes = [hashlib.sha512(), hashlib.sha256()]
    size = ISO.stat().st_size
    note("integrity.txt", f"bytes={size} expected={SIZE}")
    if size != SIZE:
        raise ValueError("ISO size mismatch")
    with ISO.open("rb") as source:
        for block in iter(lambda: source.read(8 * 1024**2), b""):
            if time.monotonic() >= deadline:
                raise TimeoutError("ISO hashing")
            for digest in hashes:
                digest.update(block)
    actual = [h.hexdigest() for h in hashes]
    note("integrity.txt", f"SHA512={actual[0]}\nSHA256={actual[1]}")
    if actual != [SHA512, SHA256]:
        raise ValueError("ISO digest mismatch")
    note("integrity.txt", "Both full-file digests matched")


def ps(script, name, deadline):
    return checked(["pwsh", "-NoLogo", "-NoProfile", "-NonInteractive", "-Command",
                    "$ErrorActionPreference='Stop'; " + script], name, deadline)


def install(deadline):
    start = time.monotonic()
    ENV["BENCHMARK_ISO"] = str(ISO)
    mount = ps("$i=Mount-DiskImage -ImagePath $env:BENCHMARK_ISO -Access ReadOnly "
               "-StorageType ISO -PassThru; ($i | Get-Volume).DriveLetter", "mount", deadline)
    if not re.fullmatch("[A-Za-z]", mount):
        raise RuntimeError("No unique mounted drive letter")
    media = Path(mount + ":/")
    note("timings.txt", f"Read-only mount: {time.monotonic() - start:.3f} seconds")
    if not (media / "tlpkg/texlive.tlpdb").is_file() or ROOT.exists():
        raise RuntimeError("Unexpected media layout or existing installation root")
    if shutil.disk_usage(WORK).free < 3 * 1024**3:
        raise RuntimeError("Insufficient installation space")
    ROOT.resolve().relative_to(WORK.resolve())
    scratch = WORK / "scratch"
    scratch.mkdir()
    for key in list(ENV):
        if key.startswith(("TEXMF", "TEXLIVE_INSTALL_", "MIKTEX", "TEXINPUTS", "TFMFONTS",
                           "T1FONTS", "TEXFORMATS", "R_RD4PDF", "R_TEXI2DVICMD")):
            ENV.pop(key)
    ENV.update(TMP=str(scratch), TEMP=str(scratch), TMPDIR=str(scratch),
               LANG="C", LC_ALL="C", LC_CTYPE="C")
    ENV["PATH"] = os.pathsep.join(p for p in ENV["PATH"].split(os.pathsep)
                                 if not any(t in p.lower() for t in ("tinytex","texlive","miktex","w32tex")))
    profile = ["selected_scheme scheme-basic", "TEXDIR " + ROOT.as_posix(), "binary_windows 1",
               "instopt_portable 1", "instopt_adjustrepo 0", "instopt_adjustpath 0",
               "tlpdbopt_install_docfiles 0", "tlpdbopt_install_srcfiles 0",
               "tlpdbopt_desktop_integration 0", "tlpdbopt_file_assocs 0",
               "tlpdbopt_w32_multi_user 0", "tlpdbopt_autobackup 0", "tlpdbopt_create_formats 1"]
    for key, subdir in AUX.items():
        dest = (ROOT / subdir).resolve()
        dest.relative_to(ROOT.resolve())
        profile.append(key + " " + dest.as_posix())
        ENV["TEXLIVE_INSTALL_" + key] = dest.as_posix()
    path = EVIDENCE / "texlive-profile.txt"
    path.write_text("\n".join(profile) + "\n", encoding="ascii")
    checked([media / "install-tl-windows.bat", "-no-gui", "-profile", path,
             "-repository", media.as_posix()], "offline-basic", deadline)
    for key in ["TEXMFLOCAL", "TEXMFSYSVAR", "TEXMFSYSCONFIG", "TEXMFDIST", "TEXMFROOT"]:
        value = checked([BIN / "kpsewhich.exe", "-var-value="+key], key, deadline)
        Path(value).resolve(strict=True).relative_to(ROOT.resolve())
    checked([BIN / "tlmgr.bat", "--repository", media.as_posix(), "install", *PACKAGES],
            "offline-manual-dependencies", deadline)
    for key in ("TEXMFHOME", "TEXMFVAR", "TEXMFCONFIG"):
        path = scratch / key.lower()
        path.mkdir()
        ENV[key] = str(path)
    ENV["PATH"] = str(BIN) + os.pathsep + ENV["PATH"]


def read_pdf(path):
    doc = PdfReader(path, strict=True)
    pages = [(page.extract_text() or "").strip() for page in doc.pages]
    if not pages or not all(pages) or "Index" not in pages[-1]:
        raise ValueError(f"Unreadable text or missing final index: {path.name}")
    note("pdf-results.txt", f"{path.name}: {len(pages)} text-readable pages, index on last page")


def verify(deadline):
    for name in ["pdflatex", "kpsewhich", "makeindex"]:
        exe = BIN / (name + ".exe")
        if Path(shutil.which(name, path=ENV["PATH"]) or "").resolve() != exe.resolve():
            raise RuntimeError(f"Incorrect executable: {name}")
        with exe.open("rb") as stream:
            stream.seek(60)
            offset = struct.unpack("<I", stream.read(4))[0]
            stream.seek(offset)
            if stream.read(6) != b"PE\0\0\x64\x86":
                raise ValueError(f"Expected AMD64 binary: {name}")
        if name != "makeindex":
            checked([exe, "--version"], name+"-version", deadline)
    for name in RESOURCES:
        value = checked([BIN / "kpsewhich.exe", name], "resolve-"+name, deadline)
        found = Path(value).resolve(strict=True)
        found.relative_to(ROOT.resolve())
        if found.name != name:
            raise ValueError(f"Wrong resource: {found}")
    ENV["BENCHMARK_ROOT"] = str(ROOT)
    rscript = shutil.which("Rscript", path=ENV["PATH"])
    r = shutil.which("R", path=ENV["PATH"])
    rcheck = WORK / "verify.R"
    rcheck.write_text('stopifnot(as.character(getRversion()) == "4.6.2")\n'
        'a <- Sys.which(c("pdflatex","makeindex","kpsewhich"))\n'
        'b <- sapply(c("pcrr8t.tfm","pcrr8c.tfm","xkeyval.sty"), function(f) '
        'system2(a[["kpsewhich"]],f,stdout=TRUE))\n'
        'paths <- normalizePath(c(a,b),winslash="/",mustWork=TRUE)\nprint(paths)\n'
        'root <- normalizePath(Sys.getenv("BENCHMARK_ROOT"),winslash="/")\n'
        'stopifnot(all(startsWith(tolower(paths),paste0(tolower(root),"/"))))\n', encoding="ascii")
    checked([rscript, "--vanilla", rcheck], "r-paths", deadline)
    probe = (SOURCE / ".github/ci/tex-probe.R").read_text(encoding="utf-8")
    probe, count = re.subn(r'scratch <- tempfile\([^\n]+', 'scratch <- Sys.getenv("PROBE_OUTPUT")', probe)
    if count != 1:
        raise ValueError("Unexpected probe source")
    ENV["PROBE_OUTPUT"] = str(WORK / "probe")
    script = WORK / "indexed.R"
    script.write_text(probe, encoding="utf-8")
    checked([rscript, "--vanilla", script], "indexed-document", deadline)
    read_pdf(WORK / "probe/probe.pdf")
    manual = WORK / "manual"
    manual.mkdir()
    pdf = manual / "CMCStatR-indexed-manual.pdf"
    checked([r, "CMD", "Rd2pdf", "--no-clean", "--no-preview",
             "--build-dir="+str(manual/"tex-work"), "--output="+str(pdf), SOURCE],
            "indexed-manual", deadline, manual)
    tex = manual / "tex-work"
    require_index((tex/"Rd2.log").read_text(encoding="utf-8", errors="replace"))
    if not (tex/"Rd2.ind").stat().st_size:
        raise ValueError("Empty manual index")
    read_pdf(pdf)


def collect():
    for folder, names in [(WORK/"probe", ["probe.pdf","probe.log","probe.idx","probe.ind","probe.ilg"]),
                          (WORK/"manual", ["CMCStatR-indexed-manual.pdf"]),
                          (WORK/"manual/tex-work", ["Rd2.log","Rd2.tex","Rd2.idx","Rd2.ind","Rd2.ilg"])]:
        for name in names:
            source = folder/name
            if source.is_file():
                dest = name+".txt" if source.suffix in (".idx",".ind",".ilg") else name
                shutil.copyfile(source,EVIDENCE/dest)
    log = EVIDENCE/"Rd2.log"
    if log.is_file():
        warnings = [line for line in log.read_text(errors="replace").splitlines()
                    if re.search(r"warning\b|overfull|underfull", line, re.I)]
        note("compiler-warnings.txt", "\n".join(warnings))
    note("storage.txt", f"final free={shutil.disk_usage(WORK).free}")


def main():
    EVIDENCE.mkdir(parents=True, exist_ok=True)
    stop = threading.Event()
    monitor = threading.Thread(target=storage, args=(stop,), daemon=True)
    monitor.start()
    try:
        note("runner.txt", json.dumps({k: os.getenv(k) for k in
             ["RUNNER_OS","RUNNER_ARCH","ImageOS","ImageVersion","GITHUB_SHA","GITHUB_RUN_ID"]}))
        note("runner.txt", platform.platform())
        checked(["Rscript","--vanilla","-e",'print(R.version.string); stopifnot(as.character(getRversion())=="4.6.2")'],
                "r-version", time.monotonic()+20)
        stage("ISO acquisition", 2700, acquire)
        stage("Complete hash verification", 235, integrity)
        stage("Mount and installation", 475, install)
        stage("Resources and indexed PDFs", 295, verify)
    finally:
        stop.set()
        monitor.join(3)
        collect()
        if "BENCHMARK_ISO" in ENV:
            ps("if ((Get-DiskImage -ImagePath $env:BENCHMARK_ISO).Attached) "
               "{ Dismount-DiskImage -ImagePath $env:BENCHMARK_ISO | Out-Null }",
               "dismount", time.monotonic()+30)


if __name__ == "__main__":
    main()
