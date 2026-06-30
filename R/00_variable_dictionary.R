# --- Inputs (as before) ---
main_var <- "observed"
vars_dict <- c(
  "CASES","DENS","DINC","DOCS","GREEN","HIGH","INC","NURS","PKB",
  "TEMP","CDD","HDD","URB",
  "PROP_OLD","PROP_SEX","(Intercept)","Intercept","YEAR",
  "PM10","PM10_HIGH","PM25","PM25_HIGH","NO2","NO2_HIGH",
  "SO2","SO2_HIGH","O3","O3_HIGH",
  "FOREST","RECR",
  "BIG_CITY","SMALL_CITY","CITY_RURAL","RURAL", "CITY",
  "ENT_SIZE", "POP"
)
term <- c(main_var, vars_dict)

# --- Full labels (EN) ---  (as you specified)
vars_lab_en <- c(
  "Age-standardized incidence rate (per 100,000 population)",
  "Annual incidence rate (per 100,000 population)",
  "Population density (persons per km²)",
  "Mean annual disposable income (PLN per capita)",
  "Physicians density (per 1,000,000 population)",
  "Urban green space share (%)",
  "Higher education attainment (%)",
  "Mean annual gross earnings (PLN per capita)",
  "Nurses density (per 1,000,000 population)",
  "Gross domestic product (PLN per capita)",
  "Mean annual temperature (°C)",
  "Annual cooling degree days",
  "Annual heating degree days",
  "Urban population density (persons per km²)",
  "Population aged 65 years and older (%)",
  "Male-to-female ratio (%)",
  "Intercept",
  "Intercept",
  "Year",
  "Mean annual PM10 concentration (µg/m³)",
  "Annual PM10 concentration-days",
  "Mean annual PM2.5 concentration (µg/m³)",
  "Annual PM2.5 concentration-days",
  "Mean annual NO₂ concentration (µg/m³)",
  "Annual NO₂ concentration-days",
  "Mean annual SO₂ concentration (µg/m³)",
  "Annual SO₂ concentration-days",
  "Mean annual O₃ concentration (µg/m³)",
  "Annual O₃ concentration-days",
  "Forest cover (%)",
  "Urban recreational areas (%)",
  "Primary care practices in large cities (%)",
  "Primary care practices in small cities (%)",
  "Primary care practices in urban–rural areas (%)",
  "Primary care practices in rural areas (%)",
  "Primary care practices in urban areas (%)",
  "Mean size of primary care practice (patients)",
  "Total population"
)

# --- Scales (EN) ---  (variable scale, not effect scale)
scale_lab_en <- c(
  "per 100k people",       # SIR
  "per 100k people",       # CASES
  "people per km²",        # DENS
  "PLN per capita",        # DINC
  "per 1M people",         # DOCS
  "percent (%)",           # GREEN
  "percent (%)",           # HIGH
  "PLN per capita",        # INC
  "per 1M people",         # NURS
  "PLN per capita",        # PKB
  "temperature (°C)",      # TEMP
  "°C × time",             # CDD
  "°C × time",             # HDD
  "people per km²",        # URB
  "percent (%)",           # PROP_OLD
  "percent (%)",           # PROP_SEX
  "intercept",             # (Intercept)
  "intercept",             # Intercept
  "year (time/ordinal)",   # YEAR
  "µg/m³",                 # PM10
  "µg/m³ × time",          # PM10_HIGH
  "µg/m³",                 # PM25
  "µg/m³ × time",          # PM25_HIGH
  "µg/m³",                 # NO2
  "µg/m³ × time",          # NO2_HIGH
  "µg/m³",                 # SO2
  "µg/m³ × time",          # SO2_HIGH
  "µg/m³",                 # O3
  "µg/m³ × time",          # O3_HIGH
  "percent (%)",           # FOREST
  "percent (%)",           # RECR
  "percent (%)",           # BIG_CITY
  "percent (%)",           # SMALL_CITY
  "percent (%)",           # CITY_RURAL
  "percent (%)",           # RURAL
  "percent (%)",           # CITY
  
  "patients",       # ENT_SIZE
  "persons"                # POP
)

# --- Short labels WITH units (EN) ---
short_lab_en <- c(
  "SIR (per 100k)",        # observed
  "IR (per 100k)",         # CASES
  "Pop dens (per km²)",    # DENS
  "Disp inc (PLN/cap·yr)", # DINC  (mean annual)
  "Physicians (per 1M)",   # DOCS
  "Green space (%)",       # GREEN
  "Higher edu (%)",        # HIGH
  "Gross pay (PLN/cap·yr)",# INC   (mean annual)
  "Nurses (per 1M)",       # NURS
  "GDP (PLN/cap)",         # PKB
  "Temp (°C·yr mean)",     # TEMP  (mean annual)
  "CDD (°C·day·yr)",       # CDD   (annual)
  "HDD (°C·day·yr)",       # HDD   (annual)
  "Urban dens (per km²)",  # URB
  "Age 65+ (%)",           # PROP_OLD
  "M/F (%)",               # PROP_SEX
  "Intercept",             # (Intercept)
  "Intercept",             # Intercept
  "Year",                  # YEAR
  "PM10 (µg/m³·yr mean)",  # PM10
  "PM10 (cd·yr)",          # PM10_HIGH
  "PM2.5 (µg/m³·yr mean)", # PM25
  "PM2.5 (cd·yr)",         # PM25_HIGH
  "NO2 (µg/m³·yr mean)",   # NO2
  "NO2 (cd·yr)",           # NO2_HIGH
  "SO2 (µg/m³·yr mean)",   # SO2
  "SO2 (cd·yr)",           # SO2_HIGH
  "O3 (µg/m³·yr mean)",    # O3
  "O3 (cd·yr)",            # O3_HIGH
  "Forest (%)",            # FOREST
  "Recreation (%)",        # RECR
  "PC large city (%)",     # BIG_CITY
  "PC small city (%)",     # SMALL_CITY
  "PC urban–rural (%)",    # CITY_RURAL
  "PC rural (%)",          # RURAL
  "PC urban (%)",          # URBAN
  "PC size (patients)",    # ENT_SIZE
  "Population"             # POP
)

domain <- c(
  "Outcome",                      # observed
  "Outcome",                      # CASES
  "Demography & urban form",      # DENS
  "Socioeconomics",               # DINC
  "Healthcare resources",         # DOCS
  "Land use & green",             # GREEN
  "Education",                    # HIGH
  "Socioeconomics",               # INC
  "Healthcare resources",         # NURS
  "Socioeconomics",               # PKB
  "Climate",                      # TEMP
  "Climate",                      # CDD
  "Climate",                      # HDD
  "Demography & urban form",      # URB
  "Demographics",                 # PROP_OLD
  "Demographics",                 # PROP_SEX
  "Model term",                   # (Intercept)
  "Model term",                   # Intercept
  "Model term",                   # YEAR
  "Air pollution",                # PM10
  "Air pollution",                # PM10_HIGH
  "Air pollution",                # PM25
  "Air pollution",                # PM25_HIGH
  "Air pollution",                # NO2
  "Air pollution",                # NO2_HIGH
  "Air pollution",                # SO2
  "Air pollution",                # SO2_HIGH
  "Air pollution",                # O3
  "Air pollution",                # O3_HIGH
  "Land use & green",             # FOREST
  "Land use & green",             # RECR
  "Healthcare resources",         # BIG_CITY
  "Healthcare resources",         # SMALL_CITY
  "Healthcare resources",         # CITY_RURAL
  "Healthcare resources",         # RURAL
  "Healthcare resources",         # URBAN
  "Healthcare resources",         # ENT_SIZE
  "Demographics"                  # POP
)
# --- Build the table ---
stopifnot(
  length(term) == length(vars_lab_en),
  length(term) == length(scale_lab_en),
  length(term) == length(short_lab_en),
  length(term) == length(domain)
)

labels_df_en <- data.frame(
  term      = term,
  full_lab  = vars_lab_en,
  short_lab = short_lab_en,
  scale_lab = scale_lab_en,
  domain    = domain,
  stringsAsFactors = FALSE
)

labels_df_en$domain <- factor(
  labels_df_en$domain,
  levels = c(
    "Outcome","Air pollution","Climate","Land use & green",
    "Demography & urban form","Demographics","Socioeconomics",
    "Education","Healthcare resources","Settlement type","Model term"
  )
)

short_by_term  <- setNames(labels_df_en$short_lab,  labels_df_en$term)
domain_by_term <- setNames(labels_df_en$domain,     labels_df_en$term)

icd_dict <- c("H65_H66", "J00_J06", "J01", "J02_J03", "J04_J05", "J09_J10_J11", "TOTAL")
icd_lab <- c("Otitis media", "Indeterminate URTIs", "Sinusitis","Pharyngitis and tonsillitis","Laryngitis and tracheitis",
             "Influenza","Total URTIs")
icd_df <- data.frame(icd_dict, icd_lab)