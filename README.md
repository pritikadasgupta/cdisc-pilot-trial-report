# Safety and efficacy tables for the CDISC pilot study, in R

[![build-and-check](https://github.com/pritikadasgupta/cdisc-pilot-trial-report/actions/workflows/check.yml/badge.svg)](https://github.com/pritikadasgupta/cdisc-pilot-trial-report/actions/workflows/check.yml)

I rebuilt the main tables and figures of a clinical study report from its
public analysis datasets, in R. Every number is checked against the
published report by an automated test.

**Read the report:** <https://pritikadasgupta.github.io/cdisc-pilot-trial-report/>

**Author:** Golapri Rose  
**Code license:** MIT  
**Data:** CDISC SDTM/ADaM Pilot Project (see [Data](#data))

---

## What it shows

The CDISC pilot study (CDISCPILOT01) tested a xanomeline skin patch in 254
people with mild to moderate Alzheimer's disease. CDISC publishes the study
report and the datasets so that people can practice clinical reporting.

| Output | What it is | Program |
| --- | --- | --- |
| Table 14-1.01 | Analysis populations and completion | `R/table_demographics.R` |
| Table 14-2.01 | Demographic and baseline characteristics | `R/table_demographics.R` |
| Table 14-3.01 | Primary efficacy: ADAS-Cog (11), ANCOVA with a test of dose response | `R/table_primary.R` |
| Table 14-5.01, extract | Common adverse events with risk differences from placebo | `R/table_adverse_events.R` |
| Figure 14-1 | Time to first dermatologic event (Kaplan-Meier) | `R/plot_km.R` |
| Adverse event dot plot | Percent with each event, and difference from placebo with 95% CI | `R/plot_ae_risk.R` |
| eDISH plot | Peak ALT against peak bilirubin, to screen for liver injury | `R/plot_edish.R` |

![Kaplan-Meier curves of time to first dermatologic event. The two xanomeline arms rise much faster than placebo.](outputs/figs/f14-1_time_to_dermatologic_event.png)

![Dot plot of common adverse events by arm, with risk differences from placebo.](outputs/figs/adverse_event_risk_difference.png)

---

## How the numbers are checked

Clinical tables are normally programmed twice, by two people, and compared.
Here the second programmer is the published record.

| Display | Checked against |
| --- | --- |
| Populations | Study report, Table 14-1.01 |
| Demographics | Demographics table of the R Consortium's [R Submission Pilot 1](https://github.com/RConsortium/submissions-pilot1) |
| Primary efficacy | Primary table of R Submission Pilot 1: summary statistics, the dose-response p-value, and all pairwise differences |
| Adverse events | Study report, Table 12-1: all 21 common events in every arm |
| Time to dermatologic event | Study report, section 12.3.3: events, medians and 95% intervals |
| Risk difference intervals | Worked example in Newcombe (1998) |
| Liver tests | Study report, Table 14-6.06 |

The tests live in `tests/testthat/`. GitHub Actions rebuilds everything and
runs them on every push.

---

## Repository structure

```
R/                          # Reusable function libraries
  config_theme.R            # CONFIG, bundled fonts, apply_trial_theme()
  commons.R                 # Table helpers, copied from my biomed-commons repo
  data_builders.R           # build_*() analysis-ready data frames
  stats_helpers.R           # Risk difference intervals and number formats
  table_*.R                 # build_*_table() functions
  plot_*.R                  # plot_*() functions
  export.R                  # export_*() helpers and write_html_table()

scripts/
  build_all.R               # Rebuilds every table and figure
  update_traceability.R     # Rebuilds sap/traceability.csv with sapkit

sap/
  cdiscpilot01.yml          # The analysis plan, as a sapkit specification
  traceability.csv          # Which script carries out which planned analysis

tests/testthat/             # Checks against the published values
outputs/figs/               # Figures (PNG)
outputs/tables/             # Tables (CSV)
index.qmd, styles.css       # The report page
docs/                       # The rendered report, served by GitHub Pages
```

---

## Run it

```r
# install.packages("pak")
pak::local_install_deps()   # installs the packages listed in DESCRIPTION
```

```sh
Rscript scripts/build_all.R   # write the tables and figures to outputs/
Rscript tests/testthat.R      # compare the numbers with the published values
quarto render                 # rebuild the report page in docs/
```

The fonts are bundled in `fonts/`, so figures look the same on every
machine.

---

## The plan is code too

`sap/cdiscpilot01.yml` is the analysis plan for this report, written for my
[sapkit](https://github.com/pritikadasgupta/sapkit) package. Each analysis
script starts with a `# sapkit:` header that names the planned analysis it
carries out. sapkit reads the plan and the headers and writes
`sap/traceability.csv`.

## Not covered yet

- Table 14-3.02, the second primary endpoint (CIBIC+).
- Table 14-3.11, the repeated measures (MMRM) analysis of ADAS-Cog (11).
- Table 14-3.12, the NPI-X secondary endpoint.
- Laboratory shift tables.
- Deriving the analysis datasets from the SDTM data with `admiral`.

---

## Style

Functions are verbs in `snake_case`. Layout follows Google's R style:
2-space indent, `<-` for assignment, about 80 characters per line, and `#`
comments with `Args:` and `Returns:` for functions. This is the same style
as my [substack-visualizations](https://github.com/pritikadasgupta/substack-visualizations)
and [biomed-commons](https://github.com/pritikadasgupta/biomed-commons)
repositories, and the theme and export helpers started there.

---

## Data

The data come from the CDISC SDTM/ADaM Pilot Project, study CDISCPILOT01.
CDISC provides them as test data for public use, and asks for attribution
and that the data are not changed. This repository stores no data files. The
code reads the datasets from the
[safetyData](https://cran.r-project.org/package=safetyData) R package and
only filters and labels them.

This is a programming exercise on public test data. It is not a clinical
finding, and it is not a product of CDISC or of the original sponsor.

Sources:

- CDISC, [SDTM/ADaM Pilot Project](https://github.com/cdisc-org/sdtm-adam-pilot-project): study report and datasets.
- R Consortium, [R Submission Pilot 1](https://github.com/RConsortium/submissions-pilot1): reference tables.
- Newcombe RG. Interval estimation for the difference between independent proportions: comparison of eleven methods. *Statistics in Medicine* 1998;17:873-890.
- Amit O, Heiberger RM, Lane PW. Graphical approaches to the analysis of safety data from clinical trials. *Pharmaceutical Statistics* 2008;7:20-35.

Fonts: Open Sans and Montserrat, under the SIL Open Font License (see
`fonts/`).
