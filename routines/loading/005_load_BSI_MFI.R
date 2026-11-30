# ==============================================================================
# 005_load_BSI_MFI.R
# BSI holdings of MFIs (S12T): A41 (F52), A50 (F5), A5A (F51)
#
# 2 Nov 2026: monthly -> quarterly aggregation by data type: stocks (DATA_TYPE 1)
# take the end-of-quarter month, transactions (DATA_TYPE 4) are summed over the
# three months, NA if any month is missing (na.rm = FALSE). Dimension and code
# renames by name. Explicit paths.
#
# Dimension order of the raw monthly download (the saved absi_wRoEAsectors.rds
# printed 2 Nov 2026 carries the same order after renaming; the positional query
# strings below rely on it):
#   REF_AREA | BS_ITEM | DATA_TYPE | COUNT_AREA | BS_COUNT_SECTOR | TIME
# After renaming (absi):
#   REF_AREA | INSTRUMENT | STO | COUNTERPART_AREA | COUNTERPART_SECTOR | TIME
# ==============================================================================

library(MDstats)
library(MD3)

data_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

#### all of this is for sector S12T

# Load quarterly and monthly BSI data (separating Q and M because of widely different elements that are filled)
absirawq=mds('ECB/BSI/Q..N.A.A41+A5A+A50.A.1+4...Z01.E',labels=TRUE, ccode = NULL)
absirawm=mds('ECB/BSI/M..N.A.A41+A5A+A50.A.1+4...Z01.E',labels=FALSE, ccode = NULL)

gc()

# ==============================================================================
# AGGREGATE MONTHLY TO QUARTERLY, BY DATA TYPE
# stocks (1): last month of the quarter
# transactions (4): sum of the three months, NA if any month is missing
# ==============================================================================

absiraw = aggregate(absirawm, 'Q', FUN = end)
absiraw_sum = aggregate(absirawm, 'Q', FUN = sum, na.rm = FALSE)

stopifnot(identical(names(dimnames(absiraw)), names(dimnames(absiraw_sum))))
stopifnot(names(dimnames(absiraw))[3] == 'DATA_TYPE')

absiraw[..4..., usenames = TRUE] <- absiraw_sum[..4...]

rm(absiraw_sum)
gc()

# Dictionary for BSI sectors
dictbsisec= c('2260'='S124','0000'='S1','1000'='S12K','2220'='S12Q','2270'='S12O','2100'='S13','2240'='S11')

# Merge quarterly observations into the monthly-aggregated base
suppressWarnings(absiraw[usenames=TRUE] <- absirawq)
for (i in setdiff(names(dimnames(absiraw)),'TIME')) {
  dimcodes(absiraw)[[i]][,'label:en'] = helpmds('ECB/BSI',dim=i,verbose = FALSE)[dimnames(absiraw)[[i]],'label:en']
}
dimcodes(absiraw)[['BS_COUNT_SECTOR']]['2270','label:en'] = 'OFIs (sum of S.125, S.126, S.127)'

# Rename dimensions, by name
absi=copy(absiraw)
dn <- names(dimnames(absi))
dn[dn == 'BS_ITEM']         <- 'INSTRUMENT'
dn[dn == 'DATA_TYPE']       <- 'STO'
dn[dn == 'COUNT_AREA']      <- 'COUNTERPART_AREA'
dn[dn == 'BS_COUNT_SECTOR'] <- 'COUNTERPART_SECTOR'
names(dimnames(absi)) <- dn
stopifnot(identical(names(dimnames(absi)),
                    c('REF_AREA','INSTRUMENT','STO','COUNTERPART_AREA','COUNTERPART_SECTOR','TIME')))

# Rename codes, by name
dimnames(absi)$INSTRUMENT[dimnames(absi)$INSTRUMENT == 'A41'] <- 'F52'
dimnames(absi)$INSTRUMENT[dimnames(absi)$INSTRUMENT == 'A50'] <- 'F5'
dimnames(absi)$INSTRUMENT[dimnames(absi)$INSTRUMENT == 'A5A'] <- 'F51'
dimnames(absi)$STO[dimnames(absi)$STO == '1'] <- 'LE'
dimnames(absi)$STO[dimnames(absi)$STO == '4'] <- 'F'

absi[,,,,'2100',]=NA
absi[,,,,'2100',] = absi[,,,,'0000',] - absi[,,,,'1000',] - absi[,,,,'2200',]

absi['.F52..U6+U2.2270+2220+2221+2222+2240.',onlyna=TRUE] = 0
absi[.F52..U6+U2..,onlyna=TRUE] = absi[.F5..U6+U2..]-absi[.F51..U6+U2..]
absi[.F51..U6+U2..,onlyna=TRUE] = absi[.F5..U6+U2..]-absi[.F52..U6+U2..]
absi['...U6+U2.2210.',onlyna=TRUE] = absi['...U6+U2.2260.'] + absi['...U6+U2.2270.']
absi['.F51..U6+U2..',onlyna=TRUE] = absi['.F5..U6+U2..'] - absi['.F52..U6+U2..']
absi['...U6+U2.2260.',onlyna=TRUE] = absi['...U6+U2.2210.'] - absi['...U6+U2.2270.']

absi[...U5.., onlyna=TRUE] = absi[...U2..] - absi[...U6..]

###### assumption here already! ############
absi['...U5.2210.'] = absi['...U5.2270.'] = absi['...U5.2200.']
absi['...U5.2220.', onlyna=TRUE] = 0; absi['...U5.2240.', onlyna=TRUE] = 0;

absi[...U6.., onlyna=TRUE] = absi[...U2..] - absi[...U5..]

absi=absi[,,,,names(dictbsisec),]
dimnames(absi)$COUNTERPART_SECTOR = dictbsisec[dimnames(absi)$COUNTERPART_SECTOR]
saveRDS(absi, file=file.path(data_dir, 'absi_wRoEAsectors.rds'))

absi[....S2.]=NA; absi[....S2I.]=NA; absi[....S0.]=NA

asbsi = absi[...U6..]
asbsi[...S2.] = absi[...U4.S1.]+absi[...U2.S1.]
asbsi[...S2I.] = absi[...U5.S1.]
asbsi[...S0.] = asbsi[...S1.] + asbsi[...S2.] 

libsi=absiraw['U5.A50...0000.']
saveRDS(asbsi, file=file.path(data_dir, 'bsi_assets.rds'))
saveRDS(libsi, file=file.path(data_dir, 'bsi_liab.rds'))