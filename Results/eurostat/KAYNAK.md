# Eurostat source tables

| Table | Title (Eurostat) | DOI | Last update (Eurostat) | Downloaded |
|---|---|---|---|---|
| hlth_dm030 | Inability to afford a meal with meat, chicken, fish (or vegetarian equivalent) every second day by level of disability (activity limitation), sex and age | 10.2908/HLTH_DM030 | 2026-10-20 | 2026-12-13 18:47 +0300 |
| ilc_hch21 | Persons with financial burden of health care by sex, age, level of disability (activity limitation), type of health care and level of difficulty | 10.2908/ILC_HCH21 | 2026-10-20 | 2026-12-13 18:47 +0300 |

Query (Eurostat dissemination API, JSON-stat 2.0):

- `https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/hlth_dm030?geo=TR&geo=EU27_2020&sex=T&unit=PC`
- `https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/ilc_hch21?geo=TR&geo=EU27_2020&sex=T&unit=PC`

Files: `*_TR_EU27.json` (as downloaded), `*_TR_EU27.csv` (all cells, flattened), `eurostat_secilen_satirlar.csv` (rows used: persons aged 16 years or older, both sexes, percent; activity limitation NONE, SOME, SEV; for ilc_hch21 level of difficulty HIGH, medical care and medicines).

Notes: ilc_hch21 shares exclude persons in households without the expenditure. Values are published estimates and are shown next to the local estimates; they are not adjusted or combined.
