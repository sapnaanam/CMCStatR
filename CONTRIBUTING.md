# Contributing to CMCStatR

Thank you for considering a contribution. CMCStatR is scientific software, so
clarity, reproducibility, and traceability take priority over feature count.

## Before opening an issue or pull request

- Search existing issues and documentation first.
- Use the bundled example workbook or a minimal reproducible example.
- Include the package version, R version, operating system, and full error
  message when reporting a problem.

## Scope and scientific safeguards

Changes to segmented regression, CMC estimation, Davies' test, bootstrap
procedures, confidence intervals, diagnostics, and reported scientific outputs
require a separate methodological proposal, independent validation, and an
appropriate version change. Do not mix such changes with documentation or user
interface improvements.

## Pull requests

Keep pull requests focused. Explain the user-facing reason for the change,
update documentation where needed, and ensure `R CMD check` passes. Do not
commit local output folders, `.Rcheck` directories, package archives, or
personal data files.
