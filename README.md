# STAT 139 Final Project

## About

This project studies whether economic deterioration is followed by internal armed
conflict in Latin America, with Argentina, Peru, and Mexico as case studies.

## Files

- `project.Rmd`: the shared R notebook. It loads the datasets, runs basic checks,
  and makes initial exploratory graphs.
- `data/`: all datasets used in the project (already included; nothing to download).
- `download_data.R`: the script originally used to fetch the data. Sources and
  checksums are recorded in `data/sources.csv`.

## Getting started

Open `finalproj_139.Rproj` in RStudio, then open and run `project.Rmd`.

## Data sources

| Data | Source | License |
|---|---|---|
| GDP per capita, population, inflation | [World Bank, World Development Indicators](https://databank.worldbank.org/source/world-development-indicators) | CC BY 4.0 |
| Armed conflict | [UCDP/PRIO Armed Conflict Dataset 26.1](https://ucdp.uu.se/downloads/) | CC BY 4.0 |
| Democracy indicators | [V-Dem v16](https://doi.org/10.23696/vdemds26) | CC BY-SA 4.0 |
| Collective victimhood | [Kljajić, Shelef & vanderWilden (2025)](https://doi.org/10.7910/DVN/UTPGMN) | CC0 1.0 |
