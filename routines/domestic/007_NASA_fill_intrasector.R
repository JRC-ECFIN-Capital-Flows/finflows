# Load required packages
library(MDstats)
library(MD3)
library(data.table)

# Set data directory
data_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

# Load consolidated data
lc = readRDS(file.path(data_dir, "domestic_loading_data_files/nasa_consolidated_stocks_assets.rds"))
lct = readRDS(file.path(data_dir, "domestic_loading_data_files/nasa_consolidated_flows_assets.rds"))
aall=readRDS(file.path(data_dir, "intermediate_domestic_data_files/aall_NASA_S0.rds"))

# Load processed quarterly data
la_q= readRDS(file.path(data_dir, 'intermediate_domestic_data_files/la_q.rds'))
lat_q= readRDS(file.path(data_dir, 'intermediate_domestic_data_files/lat_q.rds'))
#lal_q= readRDS(file.path(data_dir, 'intermediate_domestic_data_files/lal_q.rds'))
#lall_q= readRDS(file.path(data_dir, 'intermediate_domestic_data_files/latl_q.rds'))

### PROCESS CONSOLIDATED DATA (NO NEED FOR LIABILITIES AS WE ARE LOOKING AT INTRASECTOR WHERE ASSETS==LIABILITIES!)
dimnames(lc)
dimnames(lct)
names(dimnames(lc))[[3]] = names(dimnames(lct))[[3]] = 'REF_AREA'
names(dimnames(lc))[[2]] = names(dimnames(lct))[[2]] = 'INSTR'
names(dimnames(lc))[[1]] = names(dimnames(lct))[[1]] = 'REF_SECTOR'

# Eurostat country codes to the codes of aall (23 Nov 2026, decided by Stefano): EL to GR (and EU27_2020 to EU27),
# as in 006, whose objects la_q and lat_q read above already carry the new codes. A code ccode does not know keeps
# its name (leaveifNA)
dimnames(lc)$REF_AREA = ccode(dimnames(lc)$REF_AREA, 2, 'iso2m', leaveifNA=TRUE)
dimnames(lct)$REF_AREA = ccode(dimnames(lct)$REF_AREA, 2, 'iso2m', leaveifNA=TRUE)

####### RENAME SECTORS AND INSTRUMENTS!

# Sector mappings
dimnames(lc)$REF_SECTOR[dimnames(lc)$REF_SECTOR=='S14_S15'] = dimnames(lct)$REF_SECTOR[dimnames(lct)$REF_SECTOR=='S14_S15'] = 'S1M'
dimnames(lc)$REF_SECTOR[dimnames(lc)$REF_SECTOR=='S121_S122_S123'] = dimnames(lct)$REF_SECTOR[dimnames(lct)$REF_SECTOR=='S121_S122_S123'] = 'S12K'
dimnames(lc)$REF_SECTOR[dimnames(lc)$REF_SECTOR=='S122_S123'] = dimnames(lct)$REF_SECTOR[dimnames(lct)$REF_SECTOR=='S122_S123'] = 'S12T'
dimnames(lc)$REF_SECTOR[dimnames(lc)$REF_SECTOR=='S128_S129'] = dimnames(lct)$REF_SECTOR[dimnames(lct)$REF_SECTOR=='S128_S129'] = 'S12Q'
dimnames(lc)$REF_SECTOR[dimnames(lc)$REF_SECTOR=='S125_S126_S127'] = dimnames(lct)$REF_SECTOR[dimnames(lct)$REF_SECTOR=='S125_S126_S127'] = 'S12O'

# Financial instrument mappings
dimnames(lc)$INSTR[dimnames(lc)$INSTR=='F63_F64_F65'] = dimnames(lct)$INSTR[dimnames(lct)$INSTR=='F63_F64_F65'] = 'F6M'
dimnames(lc)$INSTR[dimnames(lc)$INSTR=='F31'] = dimnames(lct)$INSTR[dimnames(lct)$INSTR=='F31'] = 'F3S'
dimnames(lc)$INSTR[dimnames(lc)$INSTR=='F32'] = dimnames(lct)$INSTR[dimnames(lct)$INSTR=='F32'] = 'F3L'
dimnames(lc)$INSTR[dimnames(lc)$INSTR=='F41'] = dimnames(lct)$INSTR[dimnames(lct)$INSTR=='F41'] = 'F4S'
dimnames(lc)$INSTR[dimnames(lc)$INSTR=='F42'] = dimnames(lct)$INSTR[dimnames(lct)$INSTR=='F42'] = 'F4L'

#### sums now:
lc[.F51M..]<-lc[.F512..]+lc[.F519..]
lc[.F2M..]<-lc[.F22..]+lc[.F29..]
lc[.F6N..]<-lc[.F62..]+lc[.F6M..]

lct[.F51M..]<-lct[.F512..]+lct[.F519..]
lct[.F2M..]<-lct[.F22..]+lct[.F29..]
lct[.F6N..]<-lct[.F62..]+lct[.F6M..]

### quarterly
lc_q=copy(lc); frequency(lc_q)='Q'
lct_q=copy(lct); frequency(lct_q)='Q'


##############################################################################
# ALIGN DIMENSIONS BEFORE SUBTRACTION
# The arrays may have the same elements in each dimension but in different order.
# Arithmetic operations work by position, so we must reorder to match.

### Stefano: I do not think this is necessary
##############################################################################
# 
# # Align lc_q dimensions to match la_q
# lc_q_aligned = lc_q[dimnames(la_q)$REF_AREA, dimnames(la_q)$INSTR, dimnames(la_q)$REF_SECTOR, dimnames(la_q)$TIME]
# 
# # Align lct_q dimensions to match lat_q
# lct_q_aligned = lct_q[dimnames(lat_q)$REF_AREA, dimnames(lat_q)$INSTR, dimnames(lat_q)$REF_SECTOR, dimnames(lat_q)$TIME]

# Calculate intrasector stocks and flows (unconsolidated - consolidated)
intra_stock_assets <- la_q - lc_q
intra_flows_assets <- lat_q - lct_q

##############################################################################
# NON-COMPILED SUB-SECTOR CONSOLIDATION (equity family): zero -> NA
# A zero difference NCO - CO can mean "no intra-sector position" or "consolidation not compiled for
# this sector and instrument". A sector x instrument cell counts as normally compiled when at least
# 60% of the EU countries reporting it (and at least 10 countries) show a non-zero difference in at
# least one year. On such a cell:
#  - a country whose difference is zero in every year has not compiled it: NA on the whole series
#  - a country whose difference is zero for the first 5+ years and then non-zero in at least half of
#    the following years started compiling it later: NA on the initial stretch only
# Flags are computed on the stocks (annual values, on Q4) and applied to stocks and flows alike.
##############################################################################
equity_instr = 'F5+F51+F511+F512+F519+F52+F51M'
# Greece is GR since 23 Nov 2026 (country codes converted above)
eu27 = c('AT','BE','BG','CY','CZ','DE','DK','EE','GR','ES','FI','FR','HR','HU','IE','IT','LT','LU','LV','MT','NL','PL','PT','RO','SE','SI','SK')

# dimensions of the slice: REF_SECTOR, INSTR, REF_AREA, TIME
dstk = as.data.table(intra_stock_assets[paste0('.', equity_instr, '..')], .simple = TRUE)
dstk[, yr := as.integer(substr(as.character(TIME), 1, 4))]

ann = dstk[grepl('q4', as.character(TIME)) & !is.na(obs_value) & REF_AREA %in% eu27]
ann[, is_zero := abs(obs_value) < 0.5]
setorder(ann, REF_AREA, INSTR, REF_SECTOR, yr)
ser = ann[, {
  nz = yr[!is_zero]
  first_nz = if (length(nz)) min(nz) else NA_integer_
  .(n_years = .N, n_zero = sum(is_zero), first_nonzero = first_nz,
    init_zero_len = if (is.na(first_nz)) .N else sum(yr < first_nz),
    share_nz_after = if (is.na(first_nz)) NA_real_ else mean(!is_zero[yr >= first_nz]))
}, by = .(REF_AREA, INSTR, REF_SECTOR)]
peer = ser[, .(n_countries = .N, share_nonzero = mean(n_zero < n_years)), by = .(INSTR, REF_SECTOR)]
ser = merge(ser, peer, by = c('INSTR', 'REF_SECTOR'))
ser[, normally_compiled := share_nonzero >= 0.6 & n_countries >= 10]
ser[, not_compiled := normally_compiled & n_zero == n_years]
ser[, compiled_from := fifelse(normally_compiled & !not_compiled & init_zero_len >= 5 & share_nz_after >= 0.5, first_nonzero, NA_integer_)]
flags = ser[not_compiled | !is.na(compiled_from), .(REF_AREA, INSTR, REF_SECTOR, not_compiled, compiled_from)]

# MD3 assignment never writes NA into a cell (an NA in the input means "leave as is"), so the flagged cells
# cannot be blanked in place: the objects are rebuilt from a table without those rows, and the missing
# combinations come back as NA

# stocks
dall = as.data.table(intra_stock_assets, .simple = TRUE)[, .(REF_SECTOR, INSTR, REF_AREA, TIME, obs_value)]
dall[, yr := as.integer(substr(as.character(TIME), 1, 4))]
dall = merge(dall, flags, by = c('REF_AREA', 'INSTR', 'REF_SECTOR'), all.x = TRUE)
dall = dall[!(not_compiled %in% TRUE | (!is.na(compiled_from) & yr < compiled_from))]
# Euro area aggregates, whole economy towards whole economy (S1 towards S1), stocks and flows (25 Nov 2026, decided by Stefano).
# For EA20 and EA21 the Eurostat annual accounts are the plain sum of the member states (unconsolidated and
# consolidated alike, every sector and instrument: check_domestic_007_aggregates_2.R, 25 Nov 2026), so their
# difference is what each country holds on its own residents and leaves out the positions between member states,
# which for the area are resident. End 2025, all instruments (MEUR): 120,796,139 from this step, against a total of
# 191,435,376 and 36,114,284 towards the rest of the world. A later step of the chain writes the same cell as
# "towards all minus towards the rest of the world" on the quarters where it is empty (014 for F51M, then F51 and F5
# as sums; 015, 016, 017 for F81, F89, F6), so the year-end written here stood out from the other quarters
# (EA20, F5, 2024q3 to 2025q1: 52,221,481, 39,450,117, 53,015,279). For these instruments the cell of EA20 and
# EA21 is no longer written here, and the later step fills the year-end with the rule of the other quarters.
# F512 and F519 are in the list because 014 rebuilds F51M as F512 + F519 (its COMPONENT SUMS block) before its
# residual: on the first run of 25 Nov 2026, with F512 and F519 still written here, F51M at year-end came out
# unchanged (EA20 2025q4: 19,562,776.5 + 9,475,123.8 = 29,037,900.3) and F51 and F5 kept half of the step.
# The same cells are no longer written for the flows (block below): what is done for the stocks is done for the flows.
dall = dall[!(REF_SECTOR == 'S1' & REF_AREA %in% c('EA20', 'EA21') & INSTR %in% c('F5', 'F51', 'F51M', 'F512', 'F519', 'F81', 'F89', 'F6'))]
# Euro area aggregates, deposits (F2M) of the central bank towards itself (S121 towards S121) and of banks plus central
# bank towards themselves (S12K towards S12K), stocks and flows (26 Nov 2026, decided by Stefano). The year-end written
# here is the sum of the member states (what each central bank holds on itself), while 011_fill_CP.R writes the other
# quarters from the quarterly counterpart file cpq_new.rds, which has the figure of the area (positions between the
# central banks of the area included), on the empty cells only. So the cell jumped at every year-end (EA20, MEUR,
# 2024q3 / 2024q4 / 2025q1: S121 3,757,518 / 12,017 / 3,729,611; S12K 12,853,994 / 7,110,859 / 12,906,551), and
# cpq_new.rds holds the year-end too (2024q4: 3,589,278 and 12,650,178; file of 12 Nov 2026). For EA20 and EA21 the
# two cells are no longer written here, and 011 fills the year-end with the source of the other quarters.
# Cells left empty by this (decided by Stefano: never written here, also where the quarterly file has nothing):
# S121 towards S121 at the year-ends up to 2014 (cpq_new.rds starts in 2015q1 for that cell) and, for EA20, at 2025q4
# (the EA20 series of that cell ends in 2025q3 in the file of 12 Nov 2026). S12K towards S12K is covered from 1999q1.
dall = dall[!(REF_SECTOR %in% c('S121', 'S12K') & REF_AREA %in% c('EA20', 'EA21') & INSTR == 'F2M')]
intra_stock_assets = as.md3(dall[, .(REF_SECTOR, INSTR, REF_AREA, TIME, obs_value)])

# flows, same flags
dall = as.data.table(intra_flows_assets, .simple = TRUE)[, .(REF_SECTOR, INSTR, REF_AREA, TIME, obs_value)]
dall[, yr := as.integer(substr(as.character(TIME), 1, 4))]
dall = merge(dall, flags, by = c('REF_AREA', 'INSTR', 'REF_SECTOR'), all.x = TRUE)
dall = dall[!(not_compiled %in% TRUE | (!is.na(compiled_from) & yr < compiled_from))]
# euro area aggregates, whole economy towards whole economy: same instruments as for the stocks above (25 Nov 2026)
dall = dall[!(REF_SECTOR == 'S1' & REF_AREA %in% c('EA20', 'EA21') & INSTR %in% c('F5', 'F51', 'F51M', 'F512', 'F519', 'F81', 'F89', 'F6'))]
# euro area aggregates, deposits of S121 and of S12K towards themselves: same cells as for the stocks above (26 Nov 2026)
dall = dall[!(REF_SECTOR %in% c('S121', 'S12K') & REF_AREA %in% c('EA20', 'EA21') & INSTR == 'F2M')]
intra_flows_assets = as.md3(dall[, .(REF_SECTOR, INSTR, REF_AREA, TIME, obs_value)])

rm(dall, dstk, ann, ser, peer, flags, equity_instr, eu27)
gc()

# Get sector dimensions
dim_sa=dimnames(intra_stock_assets)
sa_sectors<-dim_sa[["REF_SECTOR"]]

# Process stock assets
stock_assets<-intra_stock_assets
temp=add.dim(stock_assets, .dimname = 'COUNTERPART_SECTOR', .dimcodes = c(sa_sectors), .fillall = FALSE)


temp[S1....]<-NA

# Apply the same logic to all sectors in the list
sectors_list <- c('S1', 'S11', 'S121', 'S12K', 'S122', 'S12T', 'S123', 'S124', 'S125', 'S12O', 'S126', 'S127', 'S128', 'S12Q', 'S129', 'S13', 'S14', 'S1M', 'S15', 'S2', 'S21', 'S2I')

for (sector in sectors_list) {
  temp[paste0(sector, '.', sector, '...')] <- intra_stock_assets[paste0(sector, '...')]
}

intra_stock_assets<-temp
gc()

# Process flows assets
dim_fa=dimnames(intra_flows_assets)
fa_sectors<-dim_fa[["REF_SECTOR"]]
flows_assets <- intra_flows_assets
temp = add.dim(flows_assets, .dimname = 'COUNTERPART_SECTOR', .dimcodes = c(sa_sectors), .fillall = FALSE)

# same line as in the stock block above (added 16 Nov 2026). Without it the flow block also wrote the cells
# 'holder sector vis-a-vis S1' (issuer S1, off the diagonal) with the intra-sector flow of the holder sector, on
# every Q4 where the cell was empty: 371,627 cells for 35 reporters, 93,728 of them not zero
# (check_domestic_zero_rules.R, section B). The step writes the intra-sector diagonal only, for stocks and flows.
temp[S1....]<-NA

for (sector in sectors_list) {
  temp[paste0(sector, '.', sector, '...')] <- intra_flows_assets[paste0(sector, '...')]
}

intra_flows_assets <- temp
gc()

# Fill aall with intrasector data
aall[....LE._T.,onlyna=TRUE]<-intra_stock_assets["....1999q4:"]
aall[....F._T.,onlyna=TRUE]<-intra_flows_assets["....1999q4:"]

saveRDS(aall, file.path(data_dir, 'intermediate_domestic_data_files/aall_NASA_intrasector.rds'))

## TO DO (25 Nov 2026)
## - Euro area aggregates: only the whole economy cell of EA20 and EA21, stocks and flows, for F5, F51, F51M, F512, F519,
##   F81, F89, F6 is left to the later steps. Still written here with the sum of the member states, to be decided: the
##   other instruments of the whole economy cell (13 at end 2025, the total of all instruments among them: no later
##   step fills them), the cells "sector towards itself" of the single sectors (280 per aggregate at end 2025) and the
##   whole of EU27 (378 cells, no other source).
## - F512 and F519, whole economy cell of EA20 and EA21: no later step is known to write them, so they are expected to
##   stay empty at year-end (they are empty on the other quarters). To be filled, with the flows of F5, F51, F51M.
## - F81 and F89 (seen on the run of 25 Nov 2026): 015 and 016 now write the cell as towards all minus towards the rest
##   of the world, stocks and flows, but the rest of the world figure of the aggregates in the domestic chain equals the
##   Eurostat consolidated figure, which is the sum of the member states (EA20 2025q4: 1,352,594 for F81, 1,479,400 for
##   F89), not the extra euro area figure. Part of the TO DO on the rest of the world of the aggregates in the domestic
##   chain (cross-border 002).
## - Steps 008 to 013 read on 25 Nov 2026: none of them reads the whole economy cell of the aggregates; the annual
##   counterpart file of 011 has no EA20 nor EA21.
## - Countries: the year-end written here and the quarters written by 014 differ for some countries (France, F5, 2024q3
##   to 2025q1: 13,040,867, 11,527,533, 12,962,618; Sweden 2024q4). The concept is the right one for a country, the two
##   sources of the rest of the world piece differ. To be decided.
## - NEXT ROUND (26 Nov 2026, asked by Stefano: to find smart ways to deal with it). EA20, EA21, EU27, the cells
##   'sector towards itself' of the single sectors written here (EA20, unlisted equity of firms, F51M S11 towards S11,
##   2024q4: 7,863,954) are the sum of the member states and leave out the positions between member states. Left as
##   they are for this round. The cross-border 013_eu_ea_agg.R cannot build them today: between two different EA20
##   members the data with a single sector on both sides exist only for the banks (BSI, F2M and F4) and for portfolio
##   securities (at most 64 pairs of members of 380, grouped sectors), nothing for F51M, F512, F519, F81, F89, F6, F7
##   (check_domestic_007_009_origin.R, part C, on aa_iip_score.rds of 13 Nov 2026).
## - 26 Nov 2026, decided by Stefano: the flows of the whole economy cell of EA20 and EA21 for F5, F51, F51M, F512,
##   F519 stay empty (not put back); for the countries the year-end written here is the valid figure and
##   014_fill_unlisted_equity_domestic.R no longer writes the other quarters of that cell (see 014).
## - 26 Nov 2026 (afternoon), decided by Stefano: for EA20 and EA21 the deposits (F2M) of S121 towards S121 and of S12K
##   towards S12K are no longer written here, stocks and flows; 011_fill_CP.R fills them from cpq_new.rds. To look at in
##   the next round: S121 towards S121 is empty at the year-ends up to 2014 and, for EA20, at 2025q4 (why the EA20
##   series of the quarterly counterpart file ends in 2025q3 while EA21 goes on to 2026q2 is not known); the other
##   year-end only values written here for the banks of the aggregates (F2M and F4 of S12T towards S12T, F4 of S12K
##   towards S12K) stay, as part of the NEXT ROUND item above.