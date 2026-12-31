# Not all zeros are equal: Tax aversion at zero additional cost

Benjamin Kirchler and Erich Kirchler

Data, code and LaTeX files for the paper. We analyse a hypothetical referendum on cleaner public transport
with 18,037 respondents in 31 European countries and compare opposition to tax and fare financing.

## Data

The raw data come from the international survey of the ECHOES project and are published on Zenodo:
**https://doi.org/10.5281/zenodo.3524917**

> Reichl, J. et al. (2019). *International survey of the ECHOES project*. Zenodo. Data set.
> https://doi.org/10.5281/zenodo.3524917. Licence: [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).

The original archive is included unchanged as `data/raw/echoes_international_survey/international_survey.zip`
(md5 `43a3383614602c2e6699946813137550`). It contains the data, the codebook and the questionnaire.
Please cite the Zenodo record when you use the data.

Two points to know before you use the data:

- **Names of the two votes.** The variable names in the archived codebook are the wrong way round. `Q21a_1` is the
  vote on the **fare** (codebook: `monthly_vote`) and `Q21b_2` the vote on the **tax** (codebook: `pertrip_vote`).
  The question texts in the codebook, the questionnaire and the SPSS file are correct, and we follow them.
- **Payment levels.** Every country has exactly six fare/tax pairs. We rank the fare and the tax amounts within each
  country. In Poland, Romania and Sweden one amount belongs to two pairs, so the two ranks differ for 989 respondents.
  The travel-frequency analysis (Section 3.3) uses respondents with equal ranks. Of the 18,037 respondents it leaves out
  273 without local public transport and 964 others with unequal ranks, so 16,800 remain.

## Reproduce the results

Open `echoes.Rproj` in RStudio, or work from the repository root, and run:

```r
source("masterfile.R")
```

| Script | Purpose | Output |
|---|---|---|
| `R/00_setup.R` | Loads all packages, creates the folders | |
| `R/01_data.R` | Prepares the raw survey data | `data/processed/echoes_votes.rds` |
| `R/02_descriptives.R` | Descriptives and all figures | Tables A1 and A2, Figures 2 and 3 |
| `R/03_analysis.R` | Regressions, model checks and tests | Tables 1 and 2 |

Packages are loaded only in `R/00_setup.R`. To run a single script, run `R/00_setup.R` first.

`masterfile.R` also saves the R and package versions of the run in `session_info.txt`.

Tables are written to `output/tables/` (not committed), figures to `paper/figures/`. Model checks and tests are shown in the R console.
The tables in the manuscript are typed into the LaTeX files, so update them by hand if an output changes.
Figure 1 is drawn in LaTeX (`paper/figures/referendum_design.tex`).

The analysis is exploratory and was not preregistered.

## Manuscript

`main.tex` builds the paper and `online_appendix.tex` the Online Appendix (Appendices A and B).
`latexmkrc` tells Overleaf to compile with XeLaTeX.
Build with Overleaf (XeLaTeX) or locally with `tectonic -X compile main.tex`.

## Licence

The R code is available under the MIT licence (see `LICENSE`). The licence does not cover the manuscript text and figures.
The ECHOES data and questionnaire are published by their authors under CC BY 4.0.
