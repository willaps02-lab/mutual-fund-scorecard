# Mutual Fund Scorecard

An R Shiny app that answers one question: **is an active mutual fund worth its fee, or would a cheap S&P 500 index fund do just as well?**

For each actively managed U.S. stock fund, the app shows whether it beat the S&P 500 after fees and, more strictly, its **skill after fees** (alpha: the return left over after removing market, size, value, and momentum exposures that an index fund could give you cheaply). It shows how strong the evidence is, whether the edge has lasted across the last 3, 5, 10, and 15 years, and how the fund did against the S&P 500 year by year.

FIN 2121 Final Project, Villanova University. Will Aprahamian (solo).

## The user and the decision

**Users:** college students and 401(k) investors. Most own mutual funds through a retirement plan but never check whether the fee buys them anything.

**Decision:** pick a cheap index fund, or pay more for an active fund? Trailing returns mix skill with market and style exposure. The app separates the two, shows how sure we can be, and gives a plain answer.

## Main findings (real CRSP data, 2000-2025)

| Period | Funds scored | Beat the S&P 500 after fees | Strong skill (t >= 2) |
|---|---|---|---|
| Last 3 years | 1,423 | 20% | 24 |
| Last 5 years | 1,409 | 9% | 11 |
| Last 10 years | 1,359 | 15% | 12 |
| Last 15 years | 1,270 | 14% | 3 |

Past winners (top fifth by 5-year skill) had positive skill over the next 3 years 37% of the time, vs. 27% for all funds. **Recommendation:** default to a low-cost index fund, and pay for an active fund only when it shows Good or Strong evidence of skill that has lasted.

## What's in the app

| Tab | What it shows |
|---|---|
| Scorecard | Pick a period (last 3, 5, 10, or 15 years), evidence level, style, and size. Two headline boxes (funds that pass; share that beat the S&P 500 after fees), a ranked table with return vs. the S&P 500, skill after fees, evidence, consistency across periods, fee, and notes (Edge fading, Style drift, Closed). CSV download and a chart of the top 20. Factor model, minimum fund size, and maximum fee are under Advanced. |
| Check a fund | Search by name or ticker. A verdict ("Likely / Maybe / Probably not worth the fee"), a "Has its edge lasted?" table by period, a breakdown of the average return (cash, market, tilts, skill, fees), year-by-year bars vs. the S&P 500, rolling 36-month skill ("Has it kept winning?"), growth of $10,000, and style drift. |
| How it works | How to read the app, the factor models, the data, and the limitations, in short bullets. |

Inputs that change the computation: period, evidence level, style, size, factor model, minimum fund size, maximum fee, and the fund search. "Share these settings" creates a bookmark link.

**Why standard periods?** Letting users pick any start and end year gave unstable answers (a fund could pass 2004-2020 but fail 2006-2020). Like Morningstar, every result uses the last 3, 5, 10, or 15 years ending at the latest month of data.

## User testing

| Tester | Feedback | Change made |
|---|---|---|
| Brother, wealth manager | The Scorecard was too confusing; he wanted a clear picture. | Cut the main filters to four and moved the rest under Advanced, replaced t-stats with plain evidence labels, added two headline boxes and a purpose line on every tab, and shortened How it works. |
| Roommate, college student | Wanted to search for a fund and see how its skill changed over time. | Built Check a fund: search by name or ticker, a verdict, a table by period, and a rolling 36-month skill chart. |

## Run it locally

```r
# From the project folder, in R or RStudio
renv::restore()     # installs the exact package versions in renv.lock
shiny::runApp()
```

Start it with `shiny::runApp()` or the **Run App** button. Running `app.R` line by line will fail because Shiny only loads the `R/` folder when it starts the app.

Without the real data file, the app opens on **simulated demo data** (`data/demo_data.rds`) and shows a yellow banner. Once `data/scorecard_data.rds` exists, the app uses the real data automatically.

## Build the real data

1. Copy `.Renviron.example` to `.Renviron` and set `WRDS_USER`. Put your WRDS password in your pgpass file ([WRDS R guide](https://wrds-www.wharton.upenn.edu/pages/support/programming-wrds/programming-r/r-from-your-computer/)).
2. Run from the project root:

```bash
Rscript data-raw/01_pull_wrds.R            # CRSP extracts -> data-raw/cache/
Rscript data-raw/02_build_scorecard_data.R # cleaned data  -> data/scorecard_data.rds
```

The full pipeline has been run on live WRDS data: 5,507 funds, 765,606 fund-months, 2000-2025.

## Data sources

| Source | Fields | Frequency | Coverage | Known gaps |
|---|---|---|---|---|
| CRSP Survivor-Bias-Free US Mutual Fund Database (WRDS): `crsp.fund_summary2`, `crsp.monthly_tna_ret_nav` | Monthly net return, TNA, expense ratio, Lipper class, index and ETF flags, portfolio id, fund name, ticker | Monthly | 2000-2025 | Some share classes have no portfolio id; about 266 ambiguous name matches were left as they are |
| Benchmark: Vanguard 500 Index Fund (from the same CRSP data) | Monthly total return net of its small fee | Monthly | 312 months | The CRSP S&P 500 index file (`crsp.msp500`) was not available to Villanova; `crsp.msi` `sprtrn` is price-only, so it is not used |
| Kenneth R. French Data Library (via `frenchdata`) | Mkt-RF, SMB, HML, RMW, CMA, RF, Momentum | Monthly | 1963 onward | None relevant |

## Method

* **Skill after fees (alpha):** OLS of monthly fund excess returns on the chosen factors (CAPM, FF3, Carhart (default), FF5, or FF5 + momentum). Alpha is the intercept times 12. CRSP returns are net of fees, so this is after-fee alpha.
* **Evidence:** Newey-West standard errors (3 lags). t below 1 = Weak, 1-1.5 = Some, 1.5-2 = Good, 2 or more = Strong.
* **Periods:** last 3, 5, 10, and 15 years. A fund needs at least 75% of the period (and 24 months) to be scored.
* **Edge fading:** 10-year skill positive but 3- and 5-year skill both negative.
* **Style drift:** change in size or value loading between the first and second half of the window. Flagged above 0.3.
* **Did winners keep winning:** every year since 2004, the top fifth of funds by 5-year skill is followed for 3 years; closed funds count as not winning. Precomputed in the data build.
* **Data cleaning:** share classes combined by lagged asset weight; ETFs and insurance or annuity funds dropped; incubation bias handled by dropping months before a fund reaches $15M and its first 12 months; monthly returns beyond plus or minus 60% dropped.

## Validation

* S&P 500 index funds should show skill close to minus their fee: median skill is -0.54% a year vs. a median fee of 0.24%.
* Tests check that the regression recovers known alphas and betas on noiseless data, and that the 95% interval covers the true alpha about 95% of the time.

## Tests

```r
testthat::test_dir("tests/testthat")
```

28 tests (82 checks), all passing. They cover the regression, annualising, standard periods, the minimum-history rule, consistency, the verdict, rolling skill, the winners summary, the return breakdown, the S&P 500 comparison, shortlist filters, style drift, the no-look-ahead persistence window, and edge cases.

## Project structure

```
app.R                     UI and server
R/                        Plain R functions (loaded automatically by Shiny)
  alpha.R                 Factor models, Newey-West regression, annualising
  scorecard.R             Data prep, scoring every fund, shortlist, summary
  periods.R               Standard periods, consistency, rolling skill, winners summary
  persistence.R           Out-of-sample persistence test
  fund_detail.R           Return breakdown, verdict, growth of $10,000
  mod_fund_detail.R       Shiny module for the Check a fund tab
  simulate.R              Simulated demo data (also used by tests)
  data_io.R, utils.R      Loading and helpers
data/demo_data.rds        Simulated data shipped with the app
data-raw/                 Scripts that rebuild every data file from scratch
tests/testthat/           Unit tests
renv.lock                 Package versions
```

## Deployment and licensing

CRSP data is licensed to Villanova for academic use. `data/scorecard_data.rds`, `data-raw/cache/`, and `.Renviron` are in `.gitignore` and are never committed. The hosted app runs on simulated demo data; real results appear in the write-up and live demo.

Deployed on **Posit Connect Cloud** (shinyapps.io stops taking new apps after December 31, 2026).
Live app: https://01a253c5-26b9-ca78-b0b6-0311a2118d9b.share.connect.posit.cloud/

## Team roles

Solo project. Will Aprahamian chose the question, pulled and cleaned the WRDS data, built and tested the app, ran the user tests, and wrote the findings.

## AI use

Claude (Anthropic) was used as a coding and writing assistant. It helped write and debug the R code for the data pipeline, factor models, Shiny app, and tests, and helped draft the slides and write-up. I directed the design, chose the methods and benchmark, ran everything on real CRSP data, checked the results, and made the final decisions.

## References

Carhart (1997), "On Persistence in Mutual Fund Performance," *Journal of Finance*. Fama and French (1993, 2015). Fama and French (2010), "Luck versus Skill in the Cross-Section of Mutual Fund Returns." Newey and West (1987). Evans (2010), "Mutual Fund Incubation," *Journal of Finance*.
