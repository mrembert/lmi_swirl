# NASWA LMI Foundations (`lmi_swirl`)

An interactive [`swirl`](https://swirlstats.com/) course developed for the **NASWA R User Group** to help state Labor Market Information (LMI) analysts with zero prior R experience build hands-on skills between monthly Foundations track sessions.

Rather than teaching abstract programming examples, every lesson uses real public LMI workflows: basic Extract-Transform-Load (ETL) in the `tidyverse`, public data retrieval with `BLSloadR` and `tidycensus`, and data visualization with `ggplot2`.

## Quick Start (Installation)

Requires **R ≥ 4.1.0** (for native pipe `|>` and `BLSloadR` compatibility).

> **IDE Note (RStudio vs. Positron):** Run `swirl()` in **RStudio** or in a standard R session inside **Positron's integrated Terminal** (`R`). Positron's built-in R Console has a known upstream incompatibility with `swirl` commands like `skip()`, `info()`, and `bye()` ([posit-dev/positron#12192](https://github.com/posit-dev/positron/issues/12192)).

First, install the required CRAN packages if you do not already have them:

```r
install.packages(c("swirl", "tidyverse", "BLSloadR", "tidycensus"))
```

### Option A: Install directly from GitHub (open networks)

```r
library(swirl)
install_course_github("mrembert", "lmi_swirl", branch = "main")
swirl()
```

### Option B: Offline `.swc` install (firewalled state agency laptops)

If your agency blocks direct GitHub downloads from R:

1. Download [`dist/lmi_swirl.swc`](dist/lmi_swirl.swc) (or grab the copy shared in NASWA Teams / email).
2. In RStudio, run:

```r
library(swirl)
install_course()   # Select the downloaded lmi_swirl.swc file when prompted
swirl()
```

> **Note on network & API keys:** Core exercises run cleanly offline using bundled county LAUS and ACS snapshots. In Lesson 3, live calls to `BLSloadR::get_laus()` and `tidycensus::get_acs()` are demonstrated with automatic fallback to bundled data if your agency network blocks external downloads or you have not yet configured a free Census API key (`tidycensus::census_api_key("YOUR_KEY", install = TRUE)`).

## Prototype Lessons (Ready for Cochair Testing)

| Lesson | Folder | Focus | Est. Time |
| --- | --- | --- | --- |
| **1** | `01_R_Basics_and_First_ETL` | R objects (`<-`), `glimpse()`, native pipe `|>`, `filter()`, `select()`, `mutate()`, `arrange()` on bundled county LAUS data | 20–30 min |
| **2** | `02_Reading_CSV_and_Excel_Files` | `readr::read_csv()` (`col_types` for FIPS leading zeros, `na` for suppressed `"*"` and blank values), `readxl::excel_sheets()`, `read_excel()` (`sheet`, `skip`) | 20–30 min |
| **3** | `03_Pulling_and_Joining_LMI_Data` | `BLSloadR::get_laus()`, `tidycensus::get_acs()`, 5-digit county FIPS extraction, `left_join()`, `group_by()` + `summarize()`, `write_csv()` | 20–30 min |

*Note: All answer tests accept both the modern native pipe `|>` and the classic `magrittr` pipe `%>%`.*

## Planned Full Curriculum (7 Lessons)

1. **R Basics & First Tidyverse ETL** *(Prototype — included)*
2. **Reading CSV and Excel Files (`readr` + `readxl`)** *(Prototype — included)*
3. **Pulling & Joining Public LMI Data (`BLSloadR` + `tidycensus`)** *(Prototype — included)*
4. **Reshaping & Cleaning Messy LMI Tables (`tidyr` & `stringr`)**
5. **Multi-Program BLS Extraction (`get_ces()`, `get_oews()`, `get_qcew()`)**
6. **Visualizing Labor Market Trends with `ggplot2`**
7. **Capstone: Repeatable State LMI Brief Pipeline (CSV + PNG export)**

## Cochair Testing Checklist

When testing Lessons 1–3 on your state agency laptop, please note:

1. Whether CRAN installation of `swirl`, `tidyverse`, `BLSloadR`, and `tidycensus` succeeded cleanly.
2. Whether Option A (GitHub) or Option B (`.swc` file) worked on your agency network.
3. Whether live data pulls (`fetch_laus_safe("OH", allow_live = TRUE)`) worked or fell back cleanly to the bundled data.
4. Whether prompt wording and pacing feel approachable for a zero-R beginner (~15–20 minutes per lesson).
5. Whether any agency security software flagged `swirl`'s temporary files or CSV export.

## Maintainer Scripts

```bash
Rscript scripts/build_sample_data.R   # Regenerate bundled LAUS & ACS .rds snapshots
Rscript scripts/test_lessons.R        # Validate all YAML prompts, initLesson.R, and customTests.R
Rscript scripts/pack_course.R         # Rebuild dist/lmi_swirl.swc
```
