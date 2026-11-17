# STAT 139 final project

Open `finalproj_139.Rproj` in RStudio, then **`project.Rmd`**.
The notebook loads the data, checks missing values, and makes basic distribution
graphs. No modeling is included.

Run `source("download_data.R")` once from the project root, then run the notebook
chunks in order. Install the packages listed in its first chunk if needed.
Downloads go in `data/`; failures are reported explicitly. The notebook displays
file availability and skips graphs when their data are missing.

The main plots use 20 Latin American countries, including Argentina, Peru, and
Mexico, from 1960 through 2025. The country list is visible in the notebook.
World Bank and UCDP source files retain worldwide observations.

| Data | Source | License |
|---|---|---|
| GDP per capita, constant 2015 US$ | [World Bank NY.GDP.PCAP.KD](https://data.worldbank.org/indicator/NY.GDP.PCAP.KD) | CC BY 4.0 |
| Population | [World Bank SP.POP.TOTL](https://data.worldbank.org/indicator/SP.POP.TOTL) | CC BY 4.0 |
| CPI inflation, annual % | [World Bank FP.CPI.TOTL.ZG](https://data.worldbank.org/indicator/FP.CPI.TOTL.ZG) | CC BY 4.0 |
| Armed Conflict Dataset 26.1 | [UCDP/PRIO](https://ucdp.uu.se/downloads/) | CC BY 4.0 |
| Country-year dataset v16 (optional) | [V-Dem official release](https://github.com/vdeminstitute/vdemdata/releases/tag/V16) | CC BY-SA 4.0 |
| Collective victimhood replication (optional) | [Harvard Dataverse](https://doi.org/10.7910/DVN/UTPGMN) | CC0 1.0 |

Sources checked 2026-11-17. Successful downloads create `data/sources.csv` with
URLs, retrieval dates, and checksums. Victimhood study-level tables stay separate
until their collection-country/year fields and codebook have been checked.

Cite World Bank, *World Development Indicators*, with the series and retrieval
date; Davies, Pettersson & Öberg (2026),
[“Organized violence 1989–2025, and violent political protests”](https://doi.org/10.1093/jopres/xjag046),
and Gleditsch et al. (2002), “Armed Conflict 1946–2001: A New Dataset,” for UCDP;
Coppedge et al. (2026), [V-Dem v16](https://doi.org/10.23696/vdemds26), and Pemstein
et al. (2026), *The V-Dem Measurement Model*, Working Paper 21, 11th edition, for
V-Dem; and Kljajić, Shelef & vanderWilden (2025),
[replication data](https://doi.org/10.7910/DVN/UTPGMN), for victimhood.
Retain V-Dem's attribution and share-alike terms when redistributing it.

The GitHub repository should be **private**. `.gitignore` keeps the proposal,
instructions, R session files, and generated HTML local. Put any other private
course materials in `private/`. Commit the `.Rmd` source, pull before editing,
and coordinate notebook sections to avoid merge conflicts.
