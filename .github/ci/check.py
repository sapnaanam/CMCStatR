"""Run the full R CMD check and preserve bounded diagnostics."""
import os
import hashlib
import tarfile
import re
import shutil
import signal
import subprocess
import sys
import time
from pathlib import Path

def require_ok(text, returncode):
    statuses = re.findall(r"(?m)^Status:[^\r\n]*", text)
    issues = re.findall(r"(?m)^\* checking [^\r\n]* (?:ERROR|WARNING|NOTE)\s*$", text)
    if returncode or statuses != ["Status: OK"] or issues:
        raise ValueError(f"R CMD check exit={returncode}, raw status={statuses!r}, issue lines={issues!r}")

def run(command, cwd, log):
    print(f"Running {Path(command[0]).name} {' '.join(command[1:3])}", flush=True)
    seconds = {"check-console.log": 1200, "scientific-runtime.log": 480,
               "build.log": 360}.get(log.name, 300)
    started = time.monotonic()
    if sys.platform == "win32":
        return run_windows_tex(command, cwd, log, started + seconds, os.environ)
    with log.open("wb") as stream:
        try:
            with subprocess.Popen(command, cwd=cwd, stdout=stream, stderr=subprocess.STDOUT,
                                  start_new_session=True) as process:
                try:
                    code = process.wait(timeout=seconds)
                except subprocess.TimeoutExpired:
                    os.killpg(process.pid, signal.SIGKILL)
                    process.wait()
                    stream.write(b"Stage timed out and process group was terminated.\n")
                    code = 124
        except OSError as error:
            stream.write(str(error).encode("utf-8", errors="replace"))
            code = 127
        stream.write(f"\nExit: {code}; elapsed: {time.monotonic()-started:.1f}s\n".encode())
        return code

def collect(source, work, target, include):
    for path in source.rglob("*"):
        if path.is_file() and include(path):
            if path.suffix.lower() == ".pdf":
                from pypdf import PdfReader
                try:
                    if not PdfReader(path, strict=True).pages:
                        raise ValueError("PDF has no pages")
                except Exception:
                    marker = target / "artifact-selection.txt"
                    with marker.open("a", encoding="utf-8") as out:
                        print(f"Omitted unreadable PDF: {path.name}", file=out)
                    continue
            dest = target / path.relative_to(work)
            dest.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(path, dest)

def diagnostics(work, evidence):
    with (evidence / "renderer-tools.txt").open("w", encoding="utf-8") as out:
        for key in ("R_HOME", "R_LIBS_USER", "TEMP", "TMP", "TMPDIR"):
            print(key, os.environ.get(key, ""), file=out)
        print("Scratch directory and write access:", work, os.access(work, os.W_OK), file=out)
        for tool in ("R", "pdflatex", "latex", "makeindex", "kpsewhich", "tlmgr", "texi2dvi"):
            exe = shutil.which(tool)
            print(tool, exe or "not on PATH", file=out)
            if exe:
                try:
                    result = subprocess.run([exe, "--version"], capture_output=True,
                                            text=True, errors="replace", timeout=20)
                    print(result.stdout or result.stderr, file=out)
                except (OSError, subprocess.TimeoutExpired) as error:
                    print(error, file=out)
        kpse = shutil.which("kpsewhich")
        if kpse:
            for name in ("Rd.sty", "inconsolata.sty", "hyperref.sty", "makeidx.sty", "times.sty"):
                result = subprocess.run([kpse, name], capture_output=True, text=True, timeout=20)
                print(name, result.stdout.strip() or "(not on default TeX search path)", file=out)

def run_windows_tex(command, work, log, deadline, env):
    print(f"Running {Path(command[0]).name} {' '.join(command[1:])}", flush=True)
    started = time.monotonic()
    with log.open("wb") as stream:
        try:
            if started >= deadline:
                raise subprocess.TimeoutExpired(command, 0)
            with subprocess.Popen(command, cwd=work, env=env, stdin=subprocess.DEVNULL,
                                  stdout=stream, stderr=subprocess.STDOUT,
                                  creationflags=subprocess.CREATE_NO_WINDOW) as process:
                try:
                    code = process.wait(timeout=max(0, deadline - time.monotonic()))
                except subprocess.TimeoutExpired:
                    taskkill = Path(os.environ["SystemRoot"]) / "System32" / "taskkill.exe"
                    try:
                        cleanup = subprocess.run([str(taskkill), "/PID", str(process.pid), "/T", "/F"],
                                       stdin=subprocess.DEVNULL, stdout=stream, stderr=subprocess.STDOUT,
                                       timeout=20, creationflags=subprocess.CREATE_NO_WINDOW)
                        stream.write(f"Process-tree cleanup exit: {cleanup.returncode}\n".encode())
                    finally:
                        if process.poll() is None:
                            process.kill()
                    raise
        except subprocess.TimeoutExpired:
            code = 124
            stream.write(b"Windows TeX command exceeded its deadline; process-tree termination requested.\n")
        except OSError as error:
            code = 127
            stream.write(str(error).encode("utf-8", errors="replace"))
        stream.write(f"\nExit: {code}; elapsed: {time.monotonic() - started:.1f}s\n".encode())
    return code


def provision_tex(source, work, evidence, rscript):
    if sys.platform == "win32":
        # The dated-media step has completed the offline install and R probes.
        expected = work / "texlive" / "bin" / "windows"
        for name in ("pdflatex.exe", "makeindex.exe", "kpsewhich.exe"):
            if Path(shutil.which(name) or "").resolve() != (expected / name).resolve():
                raise SystemExit(f"Windows release check resolved the wrong {name}")
        return
    tlmgr = shutil.which("tlmgr")
    if not tlmgr:
        raise SystemExit("TinyTeX setup did not expose tlmgr on PATH")
    packages = ["courier", "makeindex"]
    started = time.monotonic()
    inventory = evidence / "tex-package-inventory.txt"
    install = run([tlmgr, "install", *packages], work, evidence / "tex-install.log")
    if install:
        raise SystemExit(f"tlmgr install courier makeindex failed (exit {install})")
    info = run([tlmgr, "info", "--only-installed", "--list", *packages], work, inventory)
    (evidence / "tex-provisioning-duration.txt").write_text(
        f"Explicit package provisioning and inventory: {time.monotonic() - started:.1f}s\n",
        encoding="utf-8")
    if info:
        raise SystemExit(f"Could not read the installed TeX Live package list (exit {info})")
    listing = inventory.read_text(encoding="utf-8", errors="replace")
    for name in ("courier", "makeindex"):
        if not re.search(rf"(?m)^package:[ \t]+{name}[ \t]*$", listing):
            raise SystemExit(f"tlmgr did not confirm {name} is installed")
    for resource in ("pcrr8t.tfm", "pcrr8c.tfm"):
        if resource not in listing:
            raise SystemExit(f"TeX Live installed package listing lacks {resource}")
    command = [rscript, "--vanilla", str(source / ".github/ci/tex-probe.R")]
    log = evidence / "tex-probe.log"
    probe = run(command, work, log)
    if probe:
        raise SystemExit(f"R TeX prerequisite probe failed (exit {probe}); see tex-probe.log")


def manual_probe(r, source, work, evidence):
    from pypdf import PdfReader

    manual = work / "manual-probe"
    manual.mkdir()
    pdf = manual / "diagnostic-manual.pdf"
    command = [r, "CMD", "Rd2pdf", "--no-clean", "--no-preview",
               f"--build-dir={manual / 'tex-work'}", f"--output={pdf}", str(source)]
    log = evidence / "rd2pdf-indexed.log"
    if sys.platform == "win32":
        code = run_windows_tex(command, manual, log, time.monotonic() + 300, os.environ)
    else:
        code = run(command, manual, log)
    collect(manual, work, evidence, lambda p: p.suffix in {".tex", ".log", ".pdf"})
    if code or not pdf.is_file():
        raise SystemExit(f"Pre-check indexed R CMD Rd2pdf failed (exit {code}); see {log.name}")
    doc = PdfReader(pdf, strict=True)
    compile_log = "\n".join(p.read_text(encoding="utf-8", errors="replace")
                            for p in (manual / "tex-work").rglob("Rd2.log"))
    require_index(compile_log)
    tex = manual / "tex-work"
    for name in ("Rd2.ind", "Rd2.ilg", "Rd2.idx"):
        shutil.copyfile(tex / name, evidence / (name + ".txt"))
    if "entries accepted" not in (tex / "Rd2.ilg").read_text(errors="replace"):
        raise SystemExit("Missing MakeIndex execution evidence")
    if "Index" not in (doc.pages[-1].extract_text() or ""):
        raise SystemExit("Final manual page has no readable index")
    if not doc.pages or not any((page.extract_text() or "").strip() for page in doc.pages):
        raise SystemExit("Pre-check indexed R CMD Rd2pdf produced no readable text")
    with log.open("a", encoding="utf-8") as stream:
        print(f"Pre-check indexed R CMD Rd2pdf: {len(doc.pages)} readable pages.", file=stream)


def require_index(text):
    if "Rfn.mc.Rul.run.Rul.one.Rul.simulation" in "".join(text.splitlines()):
        raise SystemExit("Internal Monte Carlo helper destination warning remains")
    if not re.search(r"\([^()\r\n]*\bRd2\.ind\b", text):
        raise SystemExit("Manual compiler did not record reading the generated Rd2.ind index")
    if re.search(r"makeindex[^\r\n]*(?:failed|not found)", text, re.I):
        raise SystemExit("Manual compiler recorded a MakeIndex failure")


def scientific_exports(rscript, source, library, work, evidence, stage):
    from pypdf import PdfReader

    output = work / stage
    code = run([rscript, "--vanilla", str(source / ".github/ci/runtime.R"),
                str(library), str(output)], work, evidence / (stage + ".log"))
    collect(output, work, evidence, lambda path: path.name in {
        "CMCStatR_report.pdf", "CMCStatR_report.log", "report_rendering_note.txt"})
    if code:
        return code
    doc = PdfReader(output / "CMCStatR_report.pdf", strict=True)
    pages = [page.extract_text() or "" for page in doc.pages]
    text = " ".join(" ".join(pages).lower().split())
    if not all(page.strip() for page in pages) or not all(
            label in text for label in ("segmented regression", "bootstrap summary", "model comparison")):
        raise SystemExit("Scientific PDF failed its text and table checks")
    return 0


def main():
    source = Path.cwd()
    work = Path(os.environ["RUNNER_TEMP"]) / "cmcstatr-diagnostics"
    evidence = work / "evidence"
    evidence.mkdir(parents=True, exist_ok=True)
    r, rscript = shutil.which("R"), shutil.which("Rscript")
    provision_tex(source, work, evidence, rscript)
    diagnostics(work, evidence)
    manual_probe(r, source, work, evidence)
    rc = run([r, "CMD", "build", "--user=CMCStatR-Build", str(source)], work, evidence / "build.log")
    archives = list(work.glob("CMCStatR_*.tar.gz"))
    if rc or len(archives) != 1:
        raise SystemExit(f"R CMD build failed (exit {rc}, archives {len(archives)})")
    # Retain the identity of this platform's test input without uploading the tarball.
    archive = archives[0]
    with tarfile.open(archive, "r:gz") as package, (evidence / "archive-sha256.txt").open(
            "w", encoding="utf-8") as manifest:
        print(hashlib.sha256(archive.read_bytes()).hexdigest(), archive.name, file=manifest)
        for member in package.getmembers():
            if member.isfile():
                data = package.extractfile(member).read()
                if member.name == "CMCStatR/DESCRIPTION" and not re.search(
                        rb"(?m)^Packaged: [^\r\n]+; CMCStatR-Build\r?$", data):
                    raise SystemExit("Hosted archive build identity mismatch")
                print(hashlib.sha256(data).hexdigest(), member.name, file=manifest)
    if sys.platform == "win32":
        library = work / "report-library"
        library.mkdir()
        if run([r, "CMD", "INSTALL", f"--library={library}", str(archive)],
               work, evidence / "report-install.log"):
            raise SystemExit("Installation for Windows scientific report readiness failed")
        if scientific_exports(rscript, source, library, work, evidence, "report-readiness"):
            raise SystemExit("Windows scientific report readiness failed")
        run([str(work / "texlive/bin/windows/tlmgr.bat"), "list", "--only-installed"],
            work, evidence / "installed-tex-packages.txt")
    check = work / "check"
    check.mkdir()
    rc = run([r, "CMD", "check", str(archives[0])], check, evidence / "check-console.log")
    checkdir = check / "CMCStatR.Rcheck"
    collect(checkdir, work, evidence, lambda p: p.name in {
        "00check.log", "00install.out", "Rdlatex.log", "CMCStatR-manual.pdf",
        "testthat.Rout", "testthat.Rout.fail", "build_vignettes.log",
    })
    smoke = scientific_exports(rscript, source, checkdir, work, evidence, "scientific-runtime")
    raw = checkdir / "00check.log"
    try:
        require_ok(raw.read_text(encoding="utf-8", errors="replace") if raw.is_file() else "", rc)
    except ValueError as error:
        (evidence / "raw-status.txt").write_text(str(error) + "\n", encoding="utf-8")
        raise SystemExit(str(error))
    tests = checkdir / "tests/testthat.Rout"
    results = tests.read_text(encoding="utf-8", errors="replace") if tests.is_file() else ""
    if not re.search(r"\[ FAIL 0 \| WARN \d+ \| SKIP 0 \| PASS [1-9]\d* \]", results):
        raise SystemExit("Missing passing testthat summary with zero failures and skips")
    if smoke:
        raise SystemExit(f"Scientific runtime verification failed (exit {smoke})")
    from pypdf import PdfReader
    pdf = checkdir / "CMCStatR-manual.pdf"
    if not pdf.is_file() or not pdf.stat().st_size:
        raise SystemExit("Missing or empty PDF reference manual")
    doc = PdfReader(pdf, strict=True)
    if not doc.pages or not any((page.extract_text() or "").strip() for page in doc.pages):
        raise SystemExit("Reference manual has no readable text")
    latex = checkdir / "Rdlatex.log"
    latex_text = latex.read_text(encoding="utf-8", errors="replace") if latex.is_file() else ""
    require_index(latex_text)
    (evidence / "raw-status.txt").write_text(
        f"R CMD check exit=0; Status: OK; readable indexed reference manual: "
        f"{len(doc.pages)} pages, {pdf.stat().st_size} bytes.\n", encoding="utf-8")
    print((evidence / "raw-status.txt").read_text(), end="")

if __name__ == "__main__":
    main()
