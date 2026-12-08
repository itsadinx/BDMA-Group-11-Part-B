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

The processed files are the exact data used in the report. They are compressed with gzip;
R reads them directly, so there is no need to unzip them.

## How to run

1. Clone or download this repository.
2. Install the packages once:
   `install.packages(c("plyr", "ggplot2", "stargazer", "rpart", "ranger", "pROC"))`
3. Set the working directory to the repository folder (the folder that contains `data/`)
   and run `Group_Project_Part_B_final.R` from top to bottom.

The forest tuning in step 7 trains nine random forests and can take 20 to 40 minutes on a laptop.
Results of `ranger` can differ in the third decimal on another machine.

## Raw data (not in this repository)

The raw monthly files (one row per stop, about 280 MB each) are too large for GitHub.
They are only needed to rebuild `data/processed/` from scratch:

- Rijden de Treinen, train archive: https://www.rijdendetreinen.nl/en/open-data/train-archive
  (download `services-2025-01.csv` to `services-2026-10.csv`, unzip them into `data/`
  and delete `data/processed/`; the script then rebuilds it)
- Rijden de Treinen, disruptions: https://www.rijdendetreinen.nl/en/open-data/disruptions
- KNMI daily weather: https://www.knmi.nl/nederland-nu/klimatologie/daggegevens

All data is published under CC BY 4.0.
