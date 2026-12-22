# Meal affordability, food consumption frequency and health care cost burden in Türkiye

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.23653714.svg)](https://doi.org/10.5281/zenodo.23653714)

Analysis code, written analysis plan and aggregated outputs for a cross-sectional study of the 2025 Income and Living Conditions Survey (ILCS; the Turkish implementation of EU-SILC) of the Turkish Statistical Institute (TurkStat).

The study compares households that can and cannot afford a meal with meat, chicken, fish or a vegetarian equivalent every second day. It examines how often adults eat meat, chicken or fish, fruit and vegetables, and whether the household finds medical care or medicine costs a heavy burden, among older adults, adults with chronic illness and adults with activity limitation (25,835 households; 57,899 adults aged 18 years or older).

## What is here

| Folder | Content |
|---|---|
| `Codes/` | R and Python scripts for data preparation, validation checks, models, household bootstrap, simulation, latent class analysis, tables and figures |
| `AnalysisPlan/` | `analysis_plan.md`: the written analysis plan and the dated record of its amendments |
| `Results/` | Aggregated outputs: main and supplementary tables (csv and docx), machine-readable results (`sayilar.json`, `tablolar_tumu.xlsx`), covariate selection and model protocol records, validation checks, published Eurostat tables used for context (`eurostat/`), the data behind every figure (`figur_verileri/`), session and package information |
| `Figures/` | Main and supplementary figures (PNG and PDF) with captions |

## What is not here

The ILCS microdata are owned by TurkStat and are released to researchers under a microdata user agreement. Under Statistical Law No. 5429 they cannot be transferred to third parties or reproduced. No microdata, no unit-level derived file and no bootstrap replicate file is in this repository. All numbers are survey-weighted aggregates or unweighted counts, and cells with fewer than 20 observations or events are not shown. The microdata can be requested from TurkStat (https://www.tuik.gov.tr).

## How to reproduce

1. Obtain the 2023, 2024 and 2025 ILCS cross-sectional microdata sets from TurkStat, combine them into one workbook named `GYKA_2023_2025_birlesik.xlsx` with the sheets `veri` (data), `sozluk` (dictionary), `kodlar` (codes) and `dogrulama` (validation), and place it in the root folder, next to `Codes/`. The estimates in the tables and figures refer to 2025.
2. Use R 4.6.1 and Python 3.13 with the package versions listed in `Results/sessionInfo.txt` and `Results/python_ortam.txt`. The R script calls Python through the environment variable `PYTHON` (default `python3`).
3. Run `Rscript Codes/analiz.R` from the root folder. The script prepares the data, runs the validation checks, fits all models with the household bootstrap, calls the latent class analysis and the simulation, and writes the tables and `Results/sayilar.json`. Seeds are set in the scripts.
4. Run `python Codes/figurler.py` to draw the figures. They are drawn from the files in `Results/figur_verileri/` and can therefore be reproduced without the microdata.

## Source acknowledgement

Source of the data: Turkish Statistical Institute (TurkStat), Income and Living Conditions Survey, 2023, 2024 and 2025 cross-sectional microdata sets. Context tables: Eurostat, `hlth_dm030` and `ilc_hch21`.

## Licenses

Code is released under the MIT License (see `LICENSE`). Text, tables, figures and other outputs are released under CC BY 4.0.

## Authors

- Salim Yılmaz (corresponding author), Department of Healthcare Management, Acibadem Mehmet Ali Aydinlar University, Istanbul, Türkiye. ORCID: 0000-0003-2405-5084. Email: salim.yilmaz@acibadem.edu.tr
- Ahmet Murat Günal, Department of Nutrition and Dietetics, Haliç University, Istanbul, Türkiye. ORCID: 0000-0001-9109-1080

## How to cite

See `CITATION.cff`. The Zenodo DOI for all versions is https://doi.org/10.5281/zenodo.23653714.
