"""Run the full R CMD check and preserve bounded diagnostics."""
import os
import re
import shutil
import subprocess
import sys
from pathlib import Path

def require_ok(text, returncode):
    statuses = re.findall(r"(?m)^Status:[^\r\n]*", text)
    issues = re.findall(r"(?m)^\* checking [^\r\n]* (?:ERROR|WARNING|NOTE)\s*$", text)
    if returncode or statuses != ["Status: OK"] or issues:
        raise ValueError(f"R CMD check exit={returncode}, raw status={statuses!r}, issue lines={issues!r}")

def run(command, cwd, log):
    print(f"Running {Path(command[0]).name} {' '.join(command[1:3])}", flush=True)
    with log.open("wb") as stream:
        try:
            return subprocess.run(command, cwd=cwd, stdout=stream, stderr=subprocess.STDOUT).returncode
        except OSError as error:
            stream.write(str(error).encode("utf-8", errors="replace"))
            return 127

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

def provision_tex(source, work, evidence, rscript):
    tlmgr = shutil.which("tlmgr")
    if not tlmgr:
        raise SystemExit("TinyTeX setup did not expose tlmgr on PATH")
    packages = ["courier", "makeindex"]
    install = run([tlmgr, "install", *packages], work, evidence / "tex-install.log")
    if install:
        raise SystemExit(f"tlmgr install courier makeindex failed (exit {install})")
    inventory = evidence / "tex-package-inventory.txt"
    info = run([tlmgr, "info", "--only-installed", "--list", *packages], work, inventory)
    listing = inventory.read_text(encoding="utf-8", errors="replace")
    for name in ("courier", "makeindex"):
        if not re.search(rf"(?m)^package:[ \t]+{name}[ \t]*$", listing):
            raise SystemExit(f"tlmgr did not confirm {name} is installed")
    for resource in ("pcrr8t.tfm", "pcrr8c.tfm"):
        if resource not in listing:
            raise SystemExit(f"TeX Live installed package listing lacks {resource}")
    if info:
        raise SystemExit(f"Could not read the installed TeX Live package list (exit {info})")
    probe = run([rscript, "--vanilla", str(source / ".github/ci/tex-probe.R")],
                work, evidence / "tex-probe.log")
    if probe:
        raise SystemExit(f"R TeX prerequisite probe failed (exit {probe}); see tex-probe.log")


def main():
    source = Path.cwd()
    work = Path(os.environ["RUNNER_TEMP"]) / "cmcstatr-diagnostics"
    evidence = work / "evidence"
    evidence.mkdir(parents=True, exist_ok=True)
    r, rscript = shutil.which("R"), shutil.which("Rscript")
    provision_tex(source, work, evidence, rscript)
    diagnostics(work, evidence)
    rc = run([r, "CMD", "build", str(source)], work, evidence / "build.log")
    archives = list(work.glob("CMCStatR_*.tar.gz"))
    if rc or len(archives) != 1:
        raise SystemExit(f"R CMD build failed (exit {rc}, archives {len(archives)})")
    check = work / "check"
    check.mkdir()
    rc = run([r, "CMD", "check", str(archives[0])], check, evidence / "check-console.log")
    checkdir = check / "CMCStatR.Rcheck"
    collect(checkdir, work, evidence, lambda p: p.name in {
        "00check.log", "00install.out", "Rdlatex.log", "CMCStatR-manual.pdf",
        "testthat.Rout", "testthat.Rout.fail", "build_vignettes.log",
    })
    if sys.platform == "win32":
        for mode in ("indexed", "no-index"):
            manual = work / mode
            manual.mkdir()
            command = [r, "CMD", "Rd2pdf", "--no-clean", "--no-preview",
                       f"--build-dir={manual / 'tex-work'}", f"--output={manual / 'diagnostic-manual.pdf'}"]
            if mode == "no-index":
                command.append("--no-index")
            code = run(command + [str(source)], manual, evidence / f"rd2pdf-{mode}.log")
            with (evidence / f"rd2pdf-{mode}.log").open("a") as out:
                print(f"\nRd2pdf exit: {code}", file=out)
            collect(manual, work, evidence, lambda p: p.suffix in {".tex", ".log", ".pdf"})
            if code == 0 and rc == 0:
                break
    smoke = run([rscript, "--vanilla", str(source / ".github/ci/runtime.R"), str(checkdir)],
                work, evidence / "scientific-runtime.log")
    raw = checkdir / "00check.log"
    try:
        require_ok(raw.read_text(encoding="utf-8", errors="replace") if raw.is_file() else "", rc)
    except ValueError as error:
        (evidence / "raw-status.txt").write_text(str(error) + "\n", encoding="utf-8")
        raise SystemExit(str(error))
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
    if not re.search(r"\([^()\r\n]*\bRd2\.ind\b", latex_text):
        raise SystemExit("The full check did not record reading the generated Rd2.ind index")
    if re.search(r"makeindex[^\r\n]*(?:failed|not found)", latex_text, re.I):
        raise SystemExit("The full check recorded an indexing failure in Rdlatex.log")
    (evidence / "raw-status.txt").write_text(
        f"R CMD check exit=0; Status: OK; readable indexed reference manual: "
        f"{len(doc.pages)} pages, {pdf.stat().st_size} bytes.\n", encoding="utf-8")
    print((evidence / "raw-status.txt").read_text(), end="")

if __name__ == "__main__":
    main()
