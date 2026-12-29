> **Repository reorganization:** For this guide, the project root is `academic_baseline/`. See [DATA_SETUP.md](DATA_SETUP.md) to restore missing large census inputs. The download and full workflow have not yet been verified from a clean checkout. The `supplementary_research/` directory mentioned below is not included in this repository snapshot.

# Aging Demographics and Senior Rental Housing: Clarington, ON

This project examines how an aging population may relate to demand for independent rental housing in Clarington, with Durham Region as context. It combines 2021 Ontario census-subdivision analysis, a quadratic-income regression and sensitivity checks, illustrative older-household scenarios, an affordability screen and a hypothetical development-economics model. Findings are exploratory and conditional: they do not establish causal effects, project-specific demand, or the viability of an actual development.





## Contents

The submission folder is the **project root**. It contains `src/`, `raw_data/`, `processed_data/`, `outputs/` and `supplementary_research/`.



`src/run_all.Rmd` is the consolidated workflow; the four numbered `.R` files are its source scripts. Raw and manually prepared inputs are described in the opening of the R Markdown file. Existing outputs are provided for review and matching output files are overwritten when the workflow is run.





## Requirements

* R 4.6.1 was used for this project. RStudio is recommended; R Markdown rendering also needs Pandoc (included with RStudio).
* Install the following packages once if needed, using the R console:

```r
install.packages(c(
  "readr", "dplyr", "tidyr", "readxl", "ggplot2", "scales",
  "sandwich", "lmtest", "clubSandwich", "knitr", "rmarkdown"
))
```

Internet access is needed to install packages. The analysis itself reads local files. Extract the submission ZIP completely before running it; allow sufficient memory, disk space and time for the large census files. Exact byte-for-byte output can vary with package versions, operating system, and graphics device. Do not run inside the ZIP viewer.





## Reproduce the analysis

1. Open `src/run_all.Rmd` in RStudio. Set the working directory to the **project root**, the folder containing `raw_data`, `processed_data`, `outputs` and `src`. Do not set it to `src` for the numbered scripts.
2. Restart R for a clean session. Run all R Markdown chunks in order, using **Run All Chunks**, or **Knit** to produce an HTML document. The setup chunk also recognizes the `src` directory as a starting location and sets the project root. Review the opening instructions in `run_all.Rmd` for the exact required files.
3. The four sections run in order: **01** prepares and joins census data; **02** produces descriptive summaries and plots; **03** fits and checks regression models; **04** runs the demographic, affordability and illustrative economics screen. Section 04 reads regression exports from section 03, so do not skip or reorder sections.
4. Review regenerated files in `outputs/eda/`, `outputs/regression/` and `outputs/scenarios_and_economics/`. Preparation also overwrites generated files in `processed_data/`; the manually prepared `.xlsx` inputs must already be present. Existing files with matching names are replaced; make a backup first if you need to preserve prior versions.



For a full raw-data run, the large census tenure CSV must already be extracted into its specified folder, the census-profile ZIP must remain available, and the extracted geographic-attribute CSV must be present. The workflow does not download missing data. Knit may also create an HTML file and R Markdown support files; the analysis exports use the `outputs/` folders above.





## Interpretation and sources

The older-maintainer household counts are illustrative stock scenarios, not project demand or prospective tenants. Economic results depend on stated assumptions about costs, financing, rent, occupancy and charges; the 2026-dollar economic screen is not a 2035 forecast. The report and source notes identify data sources, assumptions and limitations; supporting documents are in `supplementary\\\_research/`.

