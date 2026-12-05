
# CMCStatR

### Critical Micelle Concentration Analysis from UV-Visible Data

![Language](https://img.shields.io/badge/Language-R-276DC3?logo=r)
![Research](https://img.shields.io/badge/Research-Physical%20Chemistry-blue)
![Status](https://img.shields.io/badge/Status-Research%20Validation-orange)
![Development](https://img.shields.io/badge/Development-Active-brightgreen)

## Overview

CMCStatR is an R-based scientific software package designed to support reproducible statistical estimation of critical micelle concentration (CMC) from UV-Visible spectroscopic data.

The project integrates physical chemistry, chemometrics, statistical modelling, scientific programming, and reproducible research to provide a structured framework for investigating surfactant micellization and related physicochemical phenomena.

## Research Objectives

- Improve the reproducibility of critical micelle concentration estimation.
- Reduce dependence on subjective graphical breakpoint identification.
- Integrate statistical diagnostics and uncertainty assessment.
- Support transparent and auditable experimental data analysis.
- Facilitate reproducible scientific reporting.

## Statistical Methodology

The developed computational framework incorporates:

- Segmented regression for breakpoint estimation.
- Exhaustive two-line residual sum of squares (RSS) estimation.
- Davies' test for statistical evidence of a breakpoint.
- Bootstrap percentile and bias-corrected and accelerated (BCa) intervals for the two-line RSS estimator.
- Leave-one-out sensitivity analysis.
- Statistical model comparison and diagnostic evaluation.
- Breakpoint estimation using linear concentration values.

## Key Features

| Component | Functionality |
|---|---|
| Data Import | Structured Excel-based experimental data intake |
| Statistical Modelling | Segmented regression and two-line RSS estimation |
| Uncertainty Analysis | Bootstrap and leave-one-out sensitivity assessment |
| Diagnostics | Statistical model evaluation |
| Data Visualization | Scientific plots and graphical summaries |
| Automated Reporting | Excel and Markdown research reports |
| Reproducibility | Input auditing, SHA-256 checksums and session information |
| User Interface | Interactive R Shiny application |

## Computational Workflow

| Stage | Scientific Process |
|:---:|---|
| 01 | UV-Visible Experimental Data |
| 02 | Data Import and Validation |
| 03 | Input Audit and Reproducibility |
| 04 | Statistical Breakpoint Modelling |
| 05 | Statistical Diagnostics |
| 06 | Uncertainty and Sensitivity Analysis |
| 07 | CMC Estimation and Interpretation |
| 08 | Scientific Visualization and Reporting |

## Research Applications

Potential research applications include:

- Physical and colloidal chemistry
- Surfactant micellization
- Drug-surfactant interactions
- Micellar drug solubilization
- UV-Visible spectroscopic data analysis
- Pharmaceutical and formulation research
- Chemometrics
- Reproducible computational research

## Technologies

- R programming
- R Shiny
- ggplot2
- Segmented regression
- Statistical computing
- Bootstrap resampling
- Scientific data visualization
- Reproducible reporting

## Development and Validation Status

CMCStatR is currently under active research development and scientific validation.

The software framework incorporates statistical modelling, diagnostic procedures, uncertainty assessment, reproducibility controls, and automated reporting.

Simulation-based evaluation and experimental validation form part of the ongoing research programme. Statistical performance, including interval coverage, remains under evaluation.

This repository serves as a public academic project showcase. The complete development source code and unpublished experimental datasets are not currently distributed through this repository.

A formal software release and associated scientific manuscript are planned following completion of validation and release preparation.

## Developer

**Sapna Anam**

- M.Phil Physical Chemistry — CGPA 4.00/4.00
- BS Chemistry — Silver Medalist and Second Position Holder
- Scientific Software Developer
- Research interests: Physical Chemistry, Colloidal Chemistry, Chemometrics, Scientific Computing and Reproducible Research

**GitHub:** [sapnaanam](https://github.com/sapnaanam)

## Academic Collaboration

Academic research collaboration and scientific discussion concerning statistical methodology, surfactant chemistry, spectroscopic analysis, and computational research are welcome.

## Citation and Availability

Formal software citation, versioned release information, and persistent research identifiers will be provided following release preparation.

## Disclaimer

CMCStatR is research software undergoing scientific validation. Its outputs require appropriate statistical and physicochemical interpretation.

---

**CMCStatR | Physical Chemistry · Chemometrics · Scientific Computing · Reproducible Research**
