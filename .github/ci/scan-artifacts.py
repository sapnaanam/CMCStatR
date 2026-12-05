"""Check the allowlisted bundle before making its diagnostics public."""
import os
import re
from pathlib import Path
from pypdf import PdfReader

root = Path(os.environ["RUNNER_TEMP"]) / "cmcstatr-diagnostics" / "evidence"
if not root.is_dir():
    raise SystemExit("No diagnostic bundle was created")
allowed = {".log", ".out", ".rout", ".fail", ".txt", ".tex", ".pdf"}
secret = re.compile(
    r"-----BEGIN [A-Z ]*PRIVATE KEY-----|gh[pousr]_[A-Za-z0-9]{20,}|"
    r"github_pat_[A-Za-z0-9_]{20,}|AKIA[A-Z0-9]{16}|"
    r"(?:authorization\s*[:=]\s*(?:bearer|basic)\s+)[a-z0-9+/=_-]{16,}", re.I
)
local = re.compile(r"(?:/Users/|/home/|[A-Z]:[\\/]+Users[\\/]+)([^/\\\s\"']+)", re.I)
email = re.compile(r"[A-Z0-9._%+-]+@[A-Z0-9.-]+\.[A-Z]{2,}", re.I)
public_email = "sapnaanam46@gmail.com"
records = re.compile(r"CMCStatR_Project|example_CMC_original|Phase_[147]_.*Records", re.I)
for path in sorted(root.rglob("*")):
    if not path.is_file():
        continue
    if path.is_symlink() or path.suffix.lower() not in allowed:
        raise SystemExit(f"Unexpected artifact type: {path.name}")
    text = path.read_bytes().decode("utf-8", errors="replace")
    if path.suffix.lower() == ".pdf":
        doc = PdfReader(path, strict=True)
        text += "\n" + str(doc.metadata) + "\n"
        text += "\n".join(page.extract_text() or "" for page in doc.pages)
    if secret.search(text) or records.search(text):
        raise SystemExit(f"Potential private material in {path.name}; upload blocked")
    if path.suffix.lower() == ".pdf":
        if any(m.group().lower() != public_email for m in email.finditer(text)):
            raise SystemExit(f"Unexpected email in {path.name}; upload blocked")
    else:
        clean = email.sub(lambda m: m.group() if m.group().lower() == public_email
                          else "[email redacted]", text)
        if clean != text:
            path.write_text(clean, encoding="utf-8", newline="\n")
    if any(not m.group(1).lower().startswith(("runner", "vsts")) for m in local.finditer(text)):
        raise SystemExit(f"Unexpected home directory path in {path.name}; upload blocked")
print("Allowlisted diagnostics cleared credential, private path and co-author email checks.")
