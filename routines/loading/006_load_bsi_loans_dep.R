# ==============================================================================
# 006_load_bsi_loans_dep.R
# Consolidated loading of BSI loans (A20) and deposits (L20) data
# Broad download (all counterpart areas, all maturities A+F+K)
# Loading both domestic and cross-border
# Country-code harmonisation applied to domestic subset only
#
# 2 Nov 2026: monthly -> quarterly aggregation by data type: stocks (DATA_TYPE 1)
# take the end-of-quarter month, transactions (DATA_TYPE 4) are summed over the
# three months, NA if any month is missing (na.rm = FALSE). Dimension renames by
# name. Explicit paths.
#
# Dimension order of the raw monthly download, printed 2 Nov 2026 (the positional
# query strings below rely on it):
#   REF_AREA | BS_ITEM | MATURITY_ORIG | DATA_TYPE | COUNT_AREA | BS_COUNT_SECTOR | TIME
# After renaming (bbsi):
#   REF_AREA | INSTR | MATURITY | STO | COUNTERPART_AREA | COUNTERPART_SECTOR | TIME
# ==============================================================================

library(MDstats)
library(MD3)

data_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

#### BSI LOADING OF BILATERAL LOANS AND DEPOSITS. S12T IS THE REFERENCE SECTOR

# ==============================================================================
# DOWNLOAD: quarterly and monthly (separating Q and M because of widely
# different elements that are filled)
# ==============================================================================

bbsirawq=mds('ECB/BSI/Q..N.A.A20+L20.A+F+K.1+4...Z01.E',labels=TRUE, ccode = NULL)
bbsirawm=mds('ECB/BSI/M..N.A.A20+L20.A+F+K.1+4...Z01.E',labels=FALSE, ccode = NULL)

gc()

# ==============================================================================
# AGGREGATE MONTHLY TO QUARTERLY, BY DATA TYPE
# stocks (1): last month of the quarter
# transactions (4): sum of the three months, NA if any month is missing
# ==============================================================================

bbsiraw = aggregate(bbsirawm, 'Q', FUN = end)
bbsiraw_sum = aggregate(bbsirawm, 'Q', FUN = sum, na.rm = FALSE)

stopifnot(identical(names(dimnames(bbsiraw)), names(dimnames(bbsiraw_sum))))
stopifnot(names(dimnames(bbsiraw))[4] == 'DATA_TYPE')

bbsiraw[...4..., usenames = TRUE] <- bbsiraw_sum[...4...]

rm(bbsiraw_sum)
gc()

# ==============================================================================
# PROCESSING: merge quarterly into monthly, enrich labels, apply dictionary
# ==============================================================================

# Sector dictionary (BSI numeric codes -> ESA2010 sector codes)
dictbsisec= c('2260'='S124','0000'='S1','1000'='S12K','2220'='S12Q','2270'='S12O',
              '2100'='S13','2240'='S11','1100'='S121','1210'='S122',
              '2221'='S128','2222'='S129','2250'='S1M','2271'='S125A')

# Merge quarterly observations into the monthly-aggregated base
suppressWarnings(bbsiraw[usenames=TRUE] <- bbsirawq)

# Enrich dimension labels
for (i in setdiff(names(dimnames(bbsiraw)),'TIME')) {
  dimcodes(bbsiraw)[[i]][,'label:en'] = helpmds('ECB/BSI',dim=i,verbose = FALSE)[dimnames(bbsiraw)[[i]],'label:en']
}
dimcodes(bbsiraw)[['BS_COUNT_SECTOR']]['2270','label:en'] = 'OFIs (sum of S.125, S.126, S.127)'

# Rename dimensions, by name
bbsi=copy(bbsiraw)
dn <- names(dimnames(bbsi))
dn[dn == 'BS_ITEM']         <- 'INSTR'
dn[dn == 'MATURITY_ORIG']   <- 'MATURITY'
dn[dn == 'DATA_TYPE']       <- 'STO'
dn[dn == 'COUNT_AREA']      <- 'COUNTERPART_AREA'
dn[dn == 'BS_COUNT_SECTOR'] <- 'COUNTERPART_SECTOR'
names(dimnames(bbsi)) <- dn
stopifnot(identical(names(dimnames(bbsi)),
                    c('REF_AREA','INSTR','MATURITY','STO','COUNTERPART_AREA','COUNTERPART_SECTOR','TIME')))

# Compute S1 (0000) as sum of MFI (1000) and non-MFI (2000)
# Needed because 0000 has no data for domestic counterpart area (U6)
if (all(c("1000", "2000") %in% dimnames(bbsi)$COUNTERPART_SECTOR)) {
  bbsi[.....0000.,onlyna=TRUE] <- bbsi[.....1000.] + bbsi[.....2000.]
}

# Apply sector dictionary: subset to dictionary sectors and rename codes
bbsi=bbsi[,,,,,names(dictbsisec),]
dimnames(bbsi)$COUNTERPART_SECTOR = dictbsisec[dimnames(bbsi)$COUNTERPART_SECTOR]

# Save full object before STO renaming
saveRDS(bbsi, file.path(data_dir, 'bbsi.rds'))

# Rename STO codes: 1 -> LE (stocks), 4 -> F (flows)
dimnames(bbsi)$STO[dimnames(bbsi)$STO == '1'] <- 'LE'
dimnames(bbsi)$STO[dimnames(bbsi)$STO == '4'] <- 'F'

# Save full object with STO renamed
saveRDS(bbsi, file.path(data_dir, 'bsi_loans_deposits.rds'))

# ==============================================================================
# SPLIT: loans (A20) and deposits (L20) for cross-border filling
# No country-code harmonisation (done in filler_bsi.R)
# The single-code INSTR dimension is dropped by the subsetting.
# ==============================================================================

basbsi=bbsi[.A20.....]
blibsi=bbsi[.L20.....]
names(dimnames(blibsi))[names(dimnames(blibsi)) == 'COUNTERPART_SECTOR'] <- 'REF_SECTOR'

saveRDS(basbsi, file.path(data_dir, 'bsi_loans.rds'))
saveRDS(blibsi, file.path(data_dir, 'bsi_deposits.rds'))

# ==============================================================================
# DOMESTIC SUBSET: bsi_loans_dep for domestic filling (009_BSI_F4_F2M_FILL.R)
# Filtered to U6 (domestic counterpart area)
# With country-code harmonisation and EA backfilling
# ==============================================================================

bsi_loans_dep=copy(bbsi)

# Euro area as reporter (BSI reporter U2), 26 Nov 2026: for an aggregate the residents are the whole euro area, so
# the position towards residents is the BSI counterpart area U2 (= U6 own country + U5 other euro area countries),
# not U6. Until today U6 was kept for every reporter, U2 included: loans of the banks of the area to banks plus
# central bank at 2022q4 were 7,935,787 (U6) instead of 9,994,292 (U2). The U6 slice of the reporter U2 is emptied
# and then takes the U2 values, before the filter to U6 below. The countries are not touched.
bsi_loans_dep['U2....U6..'] <- NA
bsi_loans_dep['U2....U6..'] <- bsi_loans_dep['U2....U2..']

# Filter to domestic counterpart area
bsi_loans_dep=bsi_loans_dep[....U6..]

# Country-code harmonisation
dimnames(bsi_loans_dep)$REF_AREA[dimnames(bsi_loans_dep)$REF_AREA=='GB'] = 'UK'
dimnames(bsi_loans_dep)$REF_AREA[dimnames(bsi_loans_dep)$REF_AREA=='GR'] = 'EL'
dimnames(bsi_loans_dep)$REF_AREA[dimnames(bsi_loans_dep)$REF_AREA=='U2'] = 'EA20'

# EA backfilling
bsi_loans_dep['EA19..... ']<- bsi_loans_dep['EA20..... ']
bsi_loans_dep['EA18..... ']<- bsi_loans_dep['EA20..... ']

# Filter to sectors used by domestic filler
bsi_loans_dep = bsi_loans_dep[....S12K+S121+S125A+S122+S13+S12Q+S11+S1M.]

saveRDS(bsi_loans_dep, file.path(data_dir, 'bsi_loans_dep.rds'))

gc()