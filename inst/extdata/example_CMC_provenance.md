# Synthetic CMCStatR demonstration workbook

The workbook contains 24 entirely synthetic observations on one worksheet,
Sheet1. Concentration is in mol/L and Absorbance is in absorbance units (AU).
No experimental measurements enter the generator.

- Concentration grid: 24 equally spaced points from 0.001 to 0.012 mol/L.
- Mean response: 0.08 + 15 c - 12 max(c - 0.0065, 0), with c in mol/L.
- Simulated slope change: 0.0065 mol/L, with slopes of 15 and 3 AU per mol/L.
- Noise: independent, zero-mean Gaussian draws with standard deviation 0.001 AU.
- RNG: Mersenne-Twister with Inversion normals and Rejection sampling.
- Seed: 20261205, chosen from the preparation date before inspecting output.
- Both columns are rounded to 12 decimal places before writing.

With openxlsx installed, run the following from the script directory, choosing
an output filename that does not already exist.

    Rscript generate_example_CMC.R example_CMC_regenerated.xlsx

Compare the numeric cells rather than the workbook file bytes. XLSX containers
can differ in metadata and ZIP encoding. The simulated slope change illustrates
the workflow. Chemical micellization requires experimental evidence.
