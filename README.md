# Two Prices of French Sovereign Risk: Bond Spreads, CDS and the October 2026 Episode

<img src="docs/figures/cover.png" align="right" width="230" alt="Cover of the research note">

A descriptive and price-discovery study of French sovereign risk, comparing the France–Germany 10-year yield differential with the France 5-year CDS, from November 2004 to 13 November 2026. The whole analysis is built in R as a reproducible pipeline, from raw downloads to a finished research note.

📄 **Read the note:** [docs/Lamprou_French_Sovereign_Risk_Nov2026.pdf](docs/Lamprou_French_Sovereign_Risk_Nov2026.pdf)

**Questions**
1. How unusual is the October 2026 spread, once data errors are handled?
2. Which leg of the spread moved: French yields or German yields?
3. Do bonds and CDS move together, and does either market move first?

<br clear="right">

## Key findings (November edition, data to 13 November 2026)

| | Finding |
|---|---|
| **Level** | The spread peaked at **174.6 bp on 22 Oct 2026**. Excluding one-day data reversals, it has been higher only on 15–16 Nov 2011 (182.1 and 175.0 bp). The raw sample maximum (225.1 bp, 17 Nov 2011) is a one-day reversal. |
| **Anatomy** | 60 trading days to each peak: in **2011** French yields rose 88 bp while Bund yields **fell** 33 bp (flight to safety). In **2026** French yields rose 117 bp and Bund yields **rose** 20 bp. The 2026 widening is mainly a repricing of French debt. |
| **Event** | On the first trading day after Moody's kept France at Aa3 (announced after the close on 23 Oct), the spread narrowed **15.4 bp** and the CDS fell 7.9 bp. |
| **Co-movement** | In the reliable CDS sample (2025–26), weekly changes have a correlation of **0.83**. A 1 bp CDS move comes with about **1.4 bp** in the bond spread (Newey–West s.e. 0.04). |
| **Lead–lag** | No robust lead of either market. Weekly CDS changes predict spread changes only at raw p = 0.09, and not after Holm adjustment (p = 0.46). With data to 23 October the result looked significant; it faded as more data arrived. No cointegration (Johansen). |
| **Data quality** | The free CDS quote was unchanged on **48–74% of days in 2020–24**, so lead–lag tests use only 2025–26. Five one-day reversals in the bond spread are flagged and reported both ways. |
| **Real economy** | French industrial output edged down 0.5% in September (manufacturing +0.6%) and was 1.2% lower over the latest three months than the previous three. The spread eased to 151.8 bp by 13 Nov 2026. |

<p align="center">
  <img src="docs/figures/f1_spread_history.png" width="85%" alt="France–Germany 10-year spread since 2004">
</p>
<p align="center">
  <img src="docs/figures/f2_episode_anatomy.png" width="49%" alt="Spread decomposition 2011 vs 2026">
  <img src="docs/figures/f4_cds_staleness.png" width="49%" alt="Share of unchanged CDS quotes by year">
</p>
<p align="center">
  <img src="docs/figures/f3_spread_vs_cds.png" width="49%" alt="Spread and CDS levels">
  <img src="docs/figures/f7_rolling_beta.png" width="49%" alt="Rolling beta and correlation">
</p>

## December 2026 update: ratings, recession risk and the spread

*Data to 7 December 2026. The November findings above are kept as published; this section adds the events since.*

Between September and November 2026, France received a downgrade from Scope, a review without action from Moody's, and negative outlooks from Fitch and S&P, while GDP fell in two of the first three quarters. The update asks: **did the spread react to these announcements, or had markets already moved?**

| Event (effective date) | Spread, 5 days before | Day 0 | 5 days after | CDS, day 0 |
|---|---:|---:|---:|---:|
| Scope: downgrade to A+ (21 Sep) | +7.0 bp | +2.3 | +8.6 | +3.6 |
| Moody's: no action (26 Oct) | +34.4 | **−15.4** | −12.8 | −7.9 |
| INSEE: Q3 GDP flash −0.1% (30 Oct) | −21.2 | +5.6 | −5.2 | +6.7 |
| Fitch: outlook to negative (2 Nov) | −12.8 | +0.9 | −5.1 | −3.4 |
| INSEE: Q3 GDP revised to −0.2% (27 Nov) | −0.9 | −4.4 | −20.2 | −3.9 |
| S&P: outlook to negative (30 Nov) | −10.3 | **−6.0** | −12.3 | −2.0 |

**What it shows**
- **Markets moved before the agencies.** The spread rose by about 100 bp between July and its 174.6 bp peak on 22 October, mostly while only one agency had acted.
- **The largest reaction was to a non-event.** The spread widened 34 bp ahead of Moody's review, then fell 15 bp when Moody's did not downgrade.
- **The last outlook changes met a falling spread.** S&P completed a negative outlook at all three large agencies on 27 November; on the next trading day the spread narrowed 6 bp, and by 7 December it stood at 126.9 bp, 48 bp below the peak.
- **New growth news mattered more than expected rating news.** The Q3 flash moved the spread +5.6 bp on the day; the later revision to −0.2%, once weakness was known, coincided with a narrowing.
- **Bonds and CDS, updated.** In the active-quote sample (2025–26), weekly changes have a correlation of 0.84. Lagged CDS changes help predict daily spread changes (Holm-adjusted p < 0.001), but the regression residuals fail Ljung–Box tests and the weekly test is not significant after the Holm correction (p = 0.11). There is still no cointegration.

**Caveat:** each window contains all the news of those days (in late November: a presidential-race poll, weak US labour data and foreign buying of French bonds). Six events document timing; they do not estimate an average rating effect.

<p align="center">
  <img src="docs/figures/f8_dec_update_events_gdp.png" width="85%" alt="Spread in 2026 with rating actions and GDP releases, and quarterly GDP">
</p>

### Real effects: does France-specific stress precede weaker activity?

A companion script (`macro/france_spread_followup_v4.r`) estimates local projections on monthly data, October 2004 – September 2026 (Eurostat yields extended with ECB data, industrial production `sts_inpr_m`, HICP `ei_cphi_m`). Joint estimate of the average response of industrial production over months 6–11 to a one-standard-deviation (7.4 bp) monthly spread widening:

| Variant | Average response, months 6–11 | p-value |
|---|---:|---:|
| French spread, baseline | −0.42% | 0.23 |
| French spread, holding the Italian spread fixed | **−0.74%** | **0.04** |
| … excluding 2020 | −0.60% | 0.02 |
| Placebo: Italian spread | −0.03% | 0.94 |

France-specific widening is followed by lower industrial production 6–11 months later; the Italian placebo shows nothing, and there is no comparable effect on inflation. This is an association, not a causal estimate, and the 2026 episode is too recent to contribute: the sample ends before the October peak. Results are in `macro/output_spread_v4/`.

## Method

- **Data audit before analysis.** Isolated one-day reversals (≥ 15 bp, reversed the next day) are flagged rather than deleted. CDS quote staleness is measured by year, and the "active-quote" sample is chosen by a rule fixed in advance (every following year below 25% unchanged days).
- **Decomposition.** The spread change is split exactly into the French and German yield changes over 5, 20, 60 and 250 observations.
- **Co-movement.** Weekly changes (end-of-week observations); OLS of spread changes on CDS changes with Newey–West standard errors; 26-week rolling beta and correlation.
- **Lead–lag.** Two-variable VAR in weekly changes, lag order by BIC, Granger tests with HAC covariance, Holm correction across all tests, Ljung–Box residual checks. Two robustness checks: excluding Sep–Oct 2026, and sampling CDS one day before bonds (timing).
- **Long run.** Johansen trace test; a VECM and Gonzalo–Granger shares are estimated only if cointegration is found.
- **Event study.** Changes around dated events in bp and in units of trailing 250-day volatility.
- **Real economy.** French industrial production (Eurostat, `sts_inpr_m`) as descriptive context only.

All test parameters are set in `scripts/00_config.R` before any results are computed.

## Repository structure

```
├── scripts/
│   ├── 00_config.R               settings, cut-off date, events, shared helpers
│   ├── 01_import.R               raw files -> validated datasets
│   ├── 02_market_analysis.R      snapshot, 2011 comparison, decomposition, charts
│   ├── 03_event_study.R          reactions around dated events
│   ├── 04_production_update.R    Eurostat industrial production
│   ├── 05_sovereign_risk_study.R audit, co-movement, lead-lag, cointegration, figures
│   ├── 06_research_note.Rmd      research note (all numbers read from results)
│   ├── 07_macro_update.R         December update: spread, events and GDP chart
│   └── run_all.R                 runs everything in order
├── macro/
│   ├── france_spread_followup_v4.r   monthly local projections (spread -> output, inflation)
│   └── output_spread_v4/             its results (CSV) and session info
├── data/            raw files go in data/raw/ (not committed; see data/README.md);
│                    data/macro/ holds INSEE GDP with vintages
├── docs/            research note (PDF), figures, December event table
└── output/          generated by the pipeline (not committed)
```

## How to run

1. Download the three raw files listed in [data/README.md](data/README.md) into `data/raw/`.
2. Set the research cut-off date `AS_OF` in `scripts/00_config.R`.
3. Open `French-Sovereign-Risk-Bond-Spreads-and-CDS.Rproj` (or set the working directory to the repository root) and run:

```r
source("scripts/run_all.R")
```

The note is written to `output/study/research_note_<AS_OF>.html`, and a log to `output/run_log.txt`. Packages used: `readxl`, `zoo`, `ggplot2`, `plotly`, `htmlwidgets`, `eurostat`, `sandwich`, `lmtest`, `urca`, `tseries`, `rmarkdown`, `knitr` (installed automatically if missing). Rendering the note requires pandoc, which comes with RStudio.

The monthly local projections run separately and download their own data from Eurostat and the ECB:

```r
source("macro/france_spread_followup_v4.r")   # results in macro/output_spread_v4/
```

The Bundesbank now exports the German yield with metadata lines at the top; keep only the date and value columns, saved as `bbk.csv` with the header `TIME_PERIOD,OBS_VALUE`.

## Limitations

- The spread combines two sources (Banque de France TEC10, Bundesbank) with different methods and observation times.
- The CDS is a free 5-year USD quote; the bond spread is a 10-year EUR measure against Germany. The gap between them is not a tradable basis.
- The reliable CDS sample is short (under two years of weekly data).
- Data are the currently revised history, not real-time vintages. Industrial production in this edition runs to September 2026.

## References

- Blanco, R., Brennan, S. and Marsh, I. W. (2005). An empirical analysis of the dynamic relation between investment-grade bonds and credit default swaps. *Journal of Finance*, 60(5), 2255–2281.
- Fontana, A. and Scheicher, M. (2016). An analysis of euro area sovereign CDS and their relation with government bonds. *Journal of Banking & Finance*, 62, 126–140.
- Gonzalo, J. and Granger, C. W. J. (1995). Estimation of common long-memory components in cointegrated systems. *Journal of Business & Economic Statistics*, 13(1), 27–35.
- Gyntelberg, J., Hördahl, P., Ters, K. and Urban, J. (2013). Intraday dynamics of euro area sovereign CDS and bonds. BIS Working Paper No. 423.
- Johansen, S. (1991). Estimation and hypothesis testing of cointegration vectors in Gaussian vector autoregressive models. *Econometrica*, 59(6), 1551–1580.
- Newey, W. K. and West, K. D. (1987). A simple, positive semi-definite, heteroskedasticity and autocorrelation consistent covariance matrix. *Econometrica*, 55(3), 703–708.
- Palladini, G. and Portes, R. (2011). Sovereign CDS and bond pricing dynamics in the euro-area. NBER Working Paper No. 17586.

## Author

**Nikolaos Lamprou**, PMO Financial and Operations Analyst, National Bank of Greece · MSc Business Economics with Analytical Methods, Athens University of Economics and Business.

The CDS side of this project builds on my bachelor's thesis, *Credit Default Swaps in the US and the EU* (AUEB, 2025).

> **Disclaimer.** Independent personal analysis, prepared in a personal capacity outside my role at National Bank of Greece. The views and any errors are my own and do not represent National Bank of Greece or its affiliates. Public data only. Not investment advice.

Code: MIT licence. Data: subject to the terms of the original providers.
