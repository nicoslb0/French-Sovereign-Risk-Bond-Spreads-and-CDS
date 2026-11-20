# Data

Raw files are not included in this repository. Download them and place them in `data/raw/` with the file names below.

| File | Series | Source |
|---|---|---|
| `Webstat_Export_en_FM.D.FR.EUR.FR2.BB.FRMOYTEC10.HSTA.xlsx` | French 10-year constant-maturity yield (TEC10), daily | [Banque de France, Webstat](https://webstat.banque-france.fr/en/catalog/fm/FM.D.FR.EUR.FR2.BB.FRMOYTEC10.HSTA) (export as Excel; columns `time_period`, `obs_value`) |
| `bbk.csv` | Yield of the current 10-year Federal bond, daily (`BBSSY.D.REN.EUR.A630.000000WT1010.A`) | [Deutsche Bundesbank](https://api.statistiken.bundesbank.de/rest/data/BBSSY/D.REN.EUR.A630.000000WT1010.A?format=sdmx_csv) (SDMX-CSV; columns `TIME_PERIOD`, `OBS_VALUE`) |
| `FRGV5YUSAC Overview.csv` | France 5-year sovereign CDS, USD, daily | [Investing.com](https://www.investing.com/rates-bonds/france-cds-5-years-usd-historical-data) (historical data export; columns `Date`, `Price`) |
| `italy_10y.csv` *(optional)* | Italy 10-year yield, daily | Investing.com (same layout as the CDS file) |

French industrial production is downloaded automatically from Eurostat (`sts_inpr_m`) by `scripts/04_production_update.R`.

Investing.com data may not be redistributed, which is why no raw data are committed. Banque de France, Bundesbank and Eurostat data are publicly available under their providers' terms; please cite the source when reusing them.
