# Predicting late or cancelled trains on the Dutch rail network

BM04BIM Big Data Management and Analytics, Group Project Part B (RSM, December 2026)
Group 11: Olha Tiugaieva, Esme Ji, Sohyeon Kim, Carla Porteret, Adina Tarbasanu

Can we predict, using only information known before departure, whether an NS train
will arrive at its final stop 5 or more minutes late, or be cancelled?

## Contents

| Path | What it is |
|---|---|
| `Group 11_Part B_Script.R` | Full analysis: loading, cleaning, features, models, evaluation, figures |
| `data/processed/services-YYYY-MM.csv.gz` | One row per train service, January 2025 to October 2026 (22 files, 3,921,934 services before cleaning) |
| `data/disruptions-2025.csv` | NS-announced disruptions in 2025 (used for the June 2025 strike analysis) |
| `data/etmgeg_260.txt.gz` | KNMI daily weather, station 260 De Bilt |
| `data/processed/model_data_10pct_sample.csv.gz` | The 10% modelling sample with all features (213,281 services in 2025, 178,909 in 2026), written by the script |

The processed files are the exact data used in the report. They are compressed with gzip;
R reads them directly, so there is no need to unzip them.

## How to run

1. Clone or download this repository (green **Code** button, then **Download ZIP**) and unzip it.
2. Open RStudio and start a fresh session (Session > Restart R).
3. Set the working directory to the repository folder, the folder that contains `data/`
   (Session > Set Working Directory > Choose Directory).
4. Open `Group 11_Part B_Script.R` and run the whole script (Cmd/Ctrl + Shift + Enter).
   Missing packages (plyr, ggplot2, scales, stargazer, rpart, ranger, pROC) are installed
   automatically at the top of the script.

Tested with R 4.6.2. The forest tuning in step 7 trains nine random forests and can take
20 to 40 minutes on a laptop. Results of `ranger` can differ in the third decimal on another
machine, because it runs on several threads; all other results are identical.

## Raw data (not in this repository)

The raw monthly files (one row per stop, about 280 MB each) are too large for GitHub.
They are only needed to rebuild `data/processed/` from scratch:

- Rijden de Treinen, train archive: https://www.rijdendetreinen.nl/en/open-data/train-archive
  (download `services-2025-01.csv` to `services-2026-10.csv`, unzip them into `data/`
  and delete `data/processed/`; the script then rebuilds it)
- Rijden de Treinen, disruptions: https://www.rijdendetreinen.nl/en/open-data/disruptions
- KNMI daily weather: https://www.knmi.nl/nederland-nu/klimatologie/daggegevens

All data is published under CC BY 4.0.
