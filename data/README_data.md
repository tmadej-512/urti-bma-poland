# Data

This folder is intentionally empty of raw data. The analysis combines two data sources with different access conditions.

## Outcome data (not included)

Annual counts of upper respiratory tract infection (URTI) diagnoses, by ICD-10 subgroup, voivodeship, and year (2015–2019), were obtained from the National Health Fund (Narodowy Fundusz Zdrowia, NFZ) primary care (POZ) registry. These data contain aggregated but potentially re-identifiable patient information and are **not publicly available**. An anonymised version may be requested from the Agency for Health Technology Assessment and Tariff System in Poland (Agencja Oceny Technologii Medycznych i Taryfikacji, AOTMiT).

Researchers wishing to reproduce the analysis should request access and place the resulting file at:

```
data/urti_poland_2015_2019.csv
```

with one row per voivodeship × year × ICD-10 subgroup, containing at minimum the columns: `WOJ`, `YEAR`, `POZ_gr_icd10_glowne` (ICD-10 subgroup code), `observed` (diagnosis count), `expected` (indirectly standardised expected count), and the 20 candidate predictor variables listed in `R/00_variable_dictionary.R`.

## Predictor data (publicly available)

The 20 candidate variables (socioeconomic, demographic, healthcare resource, air pollution, climate, and land use) are derived from publicly available sources:

| Domain | Source | Portal |
|---|---|---|
| Socioeconomics, demography, education, healthcare resources, land use | Statistics Poland (Główny Urząd Statystyczny, GUS) | https://stat.gov.pl |
| Air pollution (SO₂, NO₂, PM10, PM2.5, O₃) | Chief Inspectorate of Environmental Protection (Główny Inspektorat Ochrony Środowiska, GIOŚ) | https://powietrze.gios.gov.pl |
| Mean annual temperature | Institute of Meteorology and Water Management (Instytut Meteorologii i Gospodarki Wodnej, IMGW) | https://dane.imgw.pl |

Full operational definitions, units, and transformations for every variable are documented in the manuscript's Supplementary Methods and in `R/00_variable_dictionary.R`.

## Shapefile

The voivodeship boundary shapefile used for the choropleth maps (Figure 1, Figure S1, Figure S2) is publicly available from Statistics Poland's geospatial data portal and should be placed at:

```
data/voivodeships_shapefile/wojewodztwa.shp
```

(plus the accompanying `.dbf`, `.shx`, and `.prj` files).

## No individual-level data

No individual-level or patient-level data are used or included anywhere in this repository. All analyses operate on voivodeship-year aggregates (n = 80 observations).
