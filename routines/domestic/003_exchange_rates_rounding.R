# Load required packages
library(MDstats)
library(MD3)
library(tidyr)

# Set data directory
data_dir   <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'
loaded_dir <- data_dir   # the loading pipeline writes everything to data/filled; data/loaded is deprecated

# Load data
aall=readRDS(file.path(data_dir, 'intermediate_domestic_data_files/aall_qsa_assumptions.rds'))
aaF3_STO=readRDS(file.path(loaded_dir, 'eurostat_f3_stocks.rds'))
aaF3_FLO=readRDS(file.path(loaded_dir, 'eurostat_f3_flows.rds'))
fxpppQ=readRDS(file.path(loaded_dir, 'imf_ecb_exchange_rates.rds'))

# Purpose: Calculate exchange rates between national currencies and euro using debt securities data,
# then use these rates to convert all financial instruments from national currency to euro.
# Primary source: Eurostat (EUR per unit of national currency = MIO_EUR / MIO_NAC).
# First gap filler: IMF file provided by Stefan (national currency per USD), converted to EUR per
# national currency as (EUR per USD) / (NAC per USD) using the EA row of the same file.
# Second gap filler: ECB EXR spot rates (units of currency per EUR, inverted), for the remaining gaps.

# SECTION 1: Calculate Exchange Rates for Stocks (end of period)
xrates_STO=aaF3_STO[".MIO_EUR."]/aaF3_STO[".MIO_NAC."]

# Verification checks for specific countries and periods
xrates_STO['IT.2020']  # Verify Italy's exchange rate for 2020
xrates_STO['RO.']      # Verify Romania's complete time series

# Save stock exchange rates for future use
saveRDS(xrates_STO, file.path(data_dir, 'xrates_sto_1.rds'))

# SECTION 2: FLOW EXCHANGE RATES (period average)
xrates_FLO=aaF3_FLO[".MIO_EUR."]/aaF3_FLO[".MIO_NAC."]

# Verification checks
xrates_FLO['DK.2020']  # Verify Denmark's rate for 2020
xrates_FLO['RO.']      # Verify Romania's complete time series

# Save flow exchange rates
saveRDS(xrates_FLO, file.path(data_dir, 'xrates_flo.rds'))

############ FILL GAPS USING DATA PROVIDED BY STEFAN (national currency per USD)

# Transform data from wide to long format
# Each row will contain: country, indicator (XRE = end of period, XRA = period average), time, rate
fxpppQ_long <- fxpppQ %>%
  pivot_longer(
    cols = starts_with("X"),  # Columns starting with X contain time periods
    names_to = "TIME",        # Name of the new time column
    values_to = "EXCHANGE_RATE"  # Name of the new value column
  )

# Clean time column by removing 'X' prefix from period identifiers
fxpppQ_long$TIME <- gsub("X", "", fxpppQ_long$TIME)

# Convert to data.table format
fxpppQ_dt <- as.data.table(fxpppQ_long)

# Remove rows with NA keys or NA values, so that empty observations do not enter the md3 object
fxpppQ_dt <- fxpppQ_dt[!is.na(COUNTRY) & !is.na(INDICATOR) & !is.na(TIME) & !is.na(EXCHANGE_RATE)]

# Convert to EUR per unit of national currency: (EUR per USD) / (NAC per USD)
# The EA row of the IMF file is the euro series (EUR per USD)
fxpppQ_dt <- merge(fxpppQ_dt, fxpppQ_dt[COUNTRY=='EA', .(INDICATOR, TIME, EUR_USD=EXCHANGE_RATE)], by=c('INDICATOR','TIME'))
fxpppQ_dt[, EXCHANGE_RATE := EUR_USD/EXCHANGE_RATE]
fxpppQ_dt[, EUR_USD := NULL]
setcolorder(fxpppQ_dt, c('COUNTRY','INDICATOR','TIME','EXCHANGE_RATE'))

# Create structure for dimensions
dim_struct <- list(
  COUNTRY = unique(fxpppQ_dt$COUNTRY),
  INDICATOR = unique(fxpppQ_dt$INDICATOR),
  TIME = sort(unique(fxpppQ_dt$TIME))  # Sort time periods
)

# Create md3 object with explicit dimension structure
fxppmd3 <- as.md3(
  fxpppQ_dt,
  id.vars = 1:3,
  dcstruct = dim_struct,
  timeid = "TIME",  # Explicitly specify time dimension
  na.rm = TRUE
)

# Split end-of-period (XRE) and average (XRA) rates, both now in EUR per unit of national currency
fxppXRE=fxppmd3[,2,]
fxppXRA=fxppmd3[,1,]

# Standardize dimension names across all arrays to ensure compatibility
names(dimnames(xrates_STO))[[1]] = 'REF_AREA'
names(dimnames(xrates_FLO))[[1]] = 'REF_AREA'
names(dimnames(fxppXRE))[[1]] = 'REF_AREA'
names(dimnames(fxppXRA))[[1]] = 'REF_AREA'

# Eurostat empty-with-flag observations are read as Inf (e.g. IE before 2002, CZ 2004q1 flows):
# turn them into NA so that the fillers below (onlyna=TRUE) can replace them
dx=as.data.table(xrates_STO, .simple=TRUE, na.rm=TRUE)
ddn=attr(dx,'dcstruct')
dx=dx[is.finite(obs_value)]
attr(dx,'dcstruct')=ddn
xrates_STO=as.md3(dx)
dx=as.data.table(xrates_FLO, .simple=TRUE, na.rm=TRUE)
ddn=attr(dx,'dcstruct')
dx=dx[is.finite(obs_value)]
attr(dx,'dcstruct')=ddn
xrates_FLO=as.md3(dx)

# Get common dimensions between datasets to ensure proper alignment
common_countries <- dimcodes(xrates_STO)$REF_AREA$code
common_times <- dimcodes(xrates_STO)$TIME
common_countries_F <- dimcodes(xrates_FLO)$REF_AREA$code
common_times_F <- dimcodes(xrates_FLO)$TIME

# Subsets of the IMF-derived rates matching the dimensions of the Eurostat rates
fxppXRE_subset <- fxppXRE[common_countries, common_times]
fxppXRA_subset <- fxppXRA[common_countries_F, common_times_F]

# Fill NA values in the Eurostat rates with the IMF-derived rates (Eurostat remains primary)
xrates_STO[., usenames=TRUE, onlyna=TRUE] = fxppXRE_subset[.]
xrates_FLO[., usenames=TRUE, onlyna=TRUE] = fxppXRA_subset[.]

############ FILL REMAINING GAPS WITH ECB EXR (spot rates, euro as denominator)

# Non-euro currencies of the countries in aall; EXR gives units of currency per EUR, we need EUR per unit
# Download rule (14 Nov 2026), as in the cross-border 008 and 001: up to three attempts; a successful download is
# saved to disk; if all three fail the saved copy is used, with a warning; with no saved copy the script stops.
exr_file = file.path(data_dir, 'exr_domestic_q.rds')
exr = NULL
for (attempt in 1:3) {
  exr = tryCatch(mds('ECB/EXR/Q.GBP+BGN+CZK+DKK+HUF+PLN+RON+SEK+HRK.EUR.SP00.A+E'), error = function(e) NULL)
  if (!is.null(exr)) break
  Sys.sleep(30)
}
if (!is.null(exr)) {
  saveRDS(exr, exr_file)
} else if (file.exists(exr_file)) {
  warning('ECB EXR download failed three times: using the saved copy of ', format(file.mtime(exr_file), '%F %H:%M'))
  exr = readRDS(exr_file)
} else {
  stop('ECB EXR download failed three times and no saved copy exists: ', exr_file)
}
exr = 1/exr

# End-of-period (E) for stocks, average (A) for flows
exrE = exr[".E."]
exrA = exr[".A."]

# Currency codes to the country codes used in the Eurostat objects (EL/UK convention)
exrE["UK."] = exrE["GBP."]; exrA["UK."] = exrA["GBP."]
exrE["BG."] = exrE["BGN."]; exrA["BG."] = exrA["BGN."]
exrE["CZ."] = exrE["CZK."]; exrA["CZ."] = exrA["CZK."]
exrE["DK."] = exrE["DKK."]; exrA["DK."] = exrA["DKK."]
exrE["HU."] = exrE["HUF."]; exrA["HU."] = exrA["HUF."]
exrE["PL."] = exrE["PLN."]; exrA["PL."] = exrA["PLN."]
exrE["RO."] = exrE["RON."]; exrA["RO."] = exrA["RON."]
exrE["SE."] = exrE["SEK."]; exrA["SE."] = exrA["SEK."]
exrE["HR."] = exrE["HRK."]; exrA["HR."] = exrA["HRK."]
names(dimnames(exrE))[[1]] = 'REF_AREA'
names(dimnames(exrA))[[1]] = 'REF_AREA'

exr_countries = c('UK','BG','CZ','DK','HU','PL','RO','SE','HR')
exrE_subset = exrE[exr_countries, common_times]
exrA_subset = exrA[exr_countries, common_times_F]

xrates_STO[paste(exr_countries, collapse='+') %&% ".", usenames=TRUE, onlyna=TRUE] = exrE_subset[.]
xrates_FLO[paste(exr_countries, collapse='+') %&% ".", usenames=TRUE, onlyna=TRUE] = exrA_subset[.]

# Verification checks
xrates_STO[BG.]  # Check Bulgaria's stock rates
xrates_FLO[BG.]  # Check Bulgaria's flow rates
xrates_STO[UK.]  # Check UK stock rates (Eurostat to 2020q2, IMF to 2024q3, EXR afterwards)

# Add 'STO' dimension: 'LE' for stock rates, 'F' for flow rates
xrates_STO_new <- add.dim(xrates_STO, .dimname = "STO", .dimcodes = "LE")
xrates_STO_new["F.."]<-NA
xrates_FLO_new <- add.dim(xrates_FLO, .dimname = "STO", .dimcodes = "F")
xrates_STO_new["F.."]<-xrates_FLO_new

# Euro area aggregates are already in EUR
xrates_STO_new[".EA18+EA19+EA20+EA21."]<-1

# Eurostat/IMF country codes to ECB codes used in aall: EL -> GR, UK -> GB
xrates_STO_new[".GR."] = xrates_STO_new[".EL."]
xrates_STO_new[".GB."] = xrates_STO_new[".UK."]

# Periods present in aall but not in the exchange rate sources take the last available rate
missing_times = setdiff(as.character(dimnames(aall)$TIME), as.character(dimnames(xrates_STO_new)$TIME))
last_time = as.character(max(dimnames(xrates_STO_new)$TIME))
if (length(missing_times)) xrates_STO_new[".." %&% paste(missing_times, collapse='+')] = xrates_STO_new[".." %&% last_time]

xrates<-xrates_STO_new

# Verification checks
xrates["LE.GB+GR+BG+IE+HU."]
as.data.table(xrates, .simple=TRUE, na.rm=TRUE)[is.infinite(obs_value)]   # must be empty

# Clear memory
gc()

# Check specific value before conversion
aall[F3..S1.S0.LE._T.2008q4]

saveRDS(xrates, file.path(data_dir, 'xrates_final.rds'))

aall1=copy(aall)
# Apply exchange rates to all values
aall=aall1*xrates

# Verify conversion
aall1[F3..S1.S0.LE._T.2008q4]
aall[F3..S1.S0.LE._T.2008q4]
aall["F3.GB.S1.S0.LE._T.2020q2+2020q3"]

# Clear memory and save converted data
gc()
saveRDS(aall, file.path(data_dir, 'intermediate_domestic_data_files/aall_xrates.rds'))

################## 
# ROUNDING SECTION
# Due to memory constraints, rounding needs to be done in chunks

# Rounds values for specified sectors while maintaining all other dimensions
process_sector_chunk <- function(aall1, sectors) {
  # Dimensions order: INSTR, REF_AREA, REF_SECTOR, COUNTERPART_SECTOR, STO, CUST_BREAKDOWN, TIME
  aall[TRUE, TRUE, sectors, TRUE, TRUE, TRUE, TRUE] = round(aall[TRUE, TRUE, sectors, TRUE, TRUE, TRUE, TRUE])
  gc()
  return(aall)
}

# Get list of all unique reference sectors
ref_sectors <- dimcodes(aall)$REF_SECTOR$code

# Set chunk processing parameters
chunk_size <- 2
n_chunks <- ceiling(length(ref_sectors) / chunk_size)

# Process data in chunks
for(i in 1:n_chunks) {
  start_idx <- (i-1)*chunk_size + 1
  end_idx <- min(i*chunk_size, length(ref_sectors))
  sector_chunk <- ref_sectors[start_idx:end_idx]
  gc()
  aall <- process_sector_chunk(aall, sector_chunk)
  cat("Processed sectors:", paste(sector_chunk, collapse=", "), "\n")
}

# Final memory cleanup
gc()

# Verify results
aall[F2M..S1.S0.LE._T.2008q4]
aall[F6.EA19...LE._T.2018q4]
# Save final rounded data
saveRDS(aall, file.path(data_dir, 'intermediate_domestic_data_files/aall_rounded.rds'))