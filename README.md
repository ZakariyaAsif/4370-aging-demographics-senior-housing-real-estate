# Aging Demographics and Senior Rental Housing: Clarington, Ontario

This repository contains a completed ADMS 4370 academic baseline and a planned extension. The extension investigates the potential links between demographics, geographic market conditions, development economics, and commercial real estate lending risk. It is in research design; extension results and a professional report are not yet available.

## Academic baseline

The baseline combines Ontario 2021 census subdivision data, exploratory regression and diagnostics, illustrative older-household scenarios, an affordability screen, and a static development and financing screen. Results are associations and conditional scenarios, not causal effects, property-specific demand, lender approval or an appraisal.

The quadratic-income model used 231 eligible municipalities; its in-sample R² was approximately 0.674 and held-out RMSE 5.52 percentage points in one seeded 10-fold split. Clarington had 1,325 renter households among 8,825 older-maintainer households in the 2021 baseline. A 2035 illustrative scenario estimated approximately 2,435 older-maintainer renter households. This is a household stock, not estimated absorption.

The lower-cost conditional-charge scenario estimated development cost of approximately $15.67 million, yield on cost 4.59%, and debt-service coverage 0.98×. Assumptions and limitations, including unverified charge eligibility, are in the academic report.

## Navigation and reproduction

- [academic_baseline/](academic_baseline/) contains the report, scripts, processed inputs and prior outputs.
- [extension/](extension/) is reserved for the separate extension.
- [Baseline reproduction guide](academic_baseline/README.md) describes the original pipeline; run it with `academic_baseline/` as the working root.
- [Large-input setup](academic_baseline/DATA_SETUP.md) describes acquiring omitted census inputs.

The large-input setup and relocated workflow have not yet been verified in a clean R environment. Existing outputs are provided for review and will be overwritten by a run. R is the primary language; task-specific Python may be used where justified, with a documented interface.

## Sources and limitations

The baseline report documents data sources, assumptions and limitations. Primary sources include Statistics Canada census data, the Clarington Housing Needs Assessment and Ontario population projections. The baseline is cross-sectional and exploratory; it does not establish individual choice or causal effects. Development and financing figures are illustrative. The extension is not a lender's underwriting or an appraisal.
