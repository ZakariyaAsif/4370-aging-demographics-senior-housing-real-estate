# Restoring omitted census inputs

Run from the `academic_baseline/` directory. The repository excludes large extracted census files. With internet access and enough disk space, run:

```r
source("src/download_large_inputs.R")
```

The script downloads the 2021 tenure table and Geographic Attribute File archives from Statistics Canada, checks their MD5 against the local copies used in the baseline, and extracts required files. It does not overwrite existing extracted files. The tenure CSV is approximately 2.77 GB and the geographic CSV approximately 299 MB; allow additional space for downloads and analysis. The 2021 Census Profile ZIP and two manually prepared spreadsheets are included in the repository. The CPI and Bank of Canada CSV inputs are also included.

If an archive is revised upstream, the checksum check stops rather than silently using a different version. Locate the matching historical copy or investigate the change; do not bypass the mismatch without documenting and assessing it. The download process and the full analysis have not yet been tested from a clean checkout. Follow the baseline README for package setup and execution after restoring inputs.

Statistics Canada sources: [Table 98-10-0232-01](https://doi.org/10.25318/9810023201-eng) and [2021 Geographic Attribute File](https://www150.statcan.gc.ca/n1/en/catalogue/92-151-X2021001).
