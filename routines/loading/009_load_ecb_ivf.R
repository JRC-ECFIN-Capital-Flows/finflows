# ==============================================================================
# 009_load_ecb_ivf.R
# Load ECB Investment Fund Statistics (IVF) into the Finflows pipeline
# Reference sector: S124 (investment funds)
#
# Asset-side items:
#   A20 -> F4  (loans)           | maturity-split: A/F/K -> F4/F4S/F4L (in the filler)
#   A30 -> F3  (debt sec.)       | maturity-split
#   A50 -> F5  (equity + IF sh.) | maturity A only
#   A5A -> F51 (equity)          | maturity A only
#   A51 -> F511(listed shares)   | maturity A only
#   A52 -> F52 (IF shares)       | maturity A only
#   L20 -> F2M (deposits held)   | maturity A only
# Liability-side items:
#   L30 -> F52 (fund shares issued)
# Skipped items: A31 (not populated), A60, AT1, LT1, T00
#
# 3 Nov 2026: monthly -> quarterly aggregation by data type (stocks: last month;
# transactions: sum of the three months, NA if a month is missing). The U2 ->
# fixed-composition split, the Z5/U8 drop and the ccode() harmonisation are
# removed: the loader saves the ECB codes as they are, the area recoding is done
# in 006_filler_ecb_ivf.R with the same rule as 004_filler_bsi.R. Renames by
# name. Explicit paths.
#
# Dimension order of the raw download (the loader only renames, never
# reorders; the saved ivf_assets.rds printed 3 Nov 2026 carries the same order;
# the positional query strings rely on it):
#   REF_AREA | IVF_ITEM | MATURITY_ORIG | DATA_TYPE | COUNT_AREA | BS_COUNT_SECTOR | TIME
# After renaming:
#   REF_AREA | INSTR | MATURITY | STO | COUNTERPART_AREA | COUNTERPART_SECTOR | TIME
# ==============================================================================

library(MDstats)
library(MD3)

data_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

# ==============================================================================
# 1. DOWNLOAD: quarterly and monthly IVF data
#    Filters: T0 (total original maturity bucket), A+F+K (maturities),
#             1+4 (stocks+flows), Z01.E (EUR, standard)
# ==============================================================================

ivfrawq = mds('ECB/IVF/Q..N.T0..A+F+K.1+4...Z01.E', labels = TRUE,  ccode = NULL)
ivfrawm = mds('ECB/IVF/M..N.T0..A+F+K.1+4...Z01.E', labels = FALSE, ccode = NULL)
gc()

# ==============================================================================
# 2. AGGREGATE MONTHLY TO QUARTERLY, BY DATA TYPE
#    stocks (1): last month of the quarter
#    transactions (4): sum of the three months, NA if any month is missing
# ==============================================================================

ivfraw = aggregate(ivfrawm, 'Q', FUN = end)
ivfraw_sum = aggregate(ivfrawm, 'Q', FUN = sum, na.rm = FALSE)

stopifnot(identical(names(dimnames(ivfraw)), names(dimnames(ivfraw_sum))))
stopifnot(names(dimnames(ivfraw))[4] == 'DATA_TYPE')

ivfraw[...4..., usenames = TRUE] <- ivfraw_sum[...4...]

rm(ivfraw_sum)
gc()

# ==============================================================================
# 3. MERGE quarterly observations into the monthly-aggregated base
#    (quarterly has richer breakdowns; monthly extends time coverage)
# ==============================================================================

suppressWarnings(ivfraw[usenames = TRUE] <- ivfrawq)

# Enrich labels from ECB metadata (loop kept: declared exception, 3 Nov 2026).
# A failed helpmds() (ECB 504) does not stop the loader: warning and skip.
for (i in setdiff(names(dimnames(ivfraw)), 'TIME')) {
  lab = try(helpmds('ECB/IVF', dim = i, verbose = FALSE)[dimnames(ivfraw)[[i]], 'label:en'], silent = TRUE)
  if (inherits(lab, 'try-error')) { warning('helpmds failed for dimension ', i, ': labels not set'); next }
  dimcodes(ivfraw)[[i]][, 'label:en'] = lab
}
gc()

saveRDS(ivfraw, file.path(data_dir, 'ivfraw.rds'))
saveRDS(ivfraw, file.path(data_dir, 'vintages/ivfraw_' %&% format(Sys.time(), '%F') %&% '_.rds'))

# ==============================================================================
# 4. RENAME dimensions to Finflows conventions, by name
# ==============================================================================

ivf = copy(ivfraw)
dn <- names(dimnames(ivf))
dn[dn == 'IVF_ITEM']        <- 'INSTR'
dn[dn == 'MATURITY_ORIG']   <- 'MATURITY'
dn[dn == 'DATA_TYPE']       <- 'STO'
dn[dn == 'COUNT_AREA']      <- 'COUNTERPART_AREA'
dn[dn == 'BS_COUNT_SECTOR'] <- 'COUNTERPART_SECTOR'
names(dimnames(ivf)) <- dn
stopifnot(identical(names(dimnames(ivf)),
                    c('REF_AREA', 'INSTR', 'MATURITY', 'STO', 'COUNTERPART_AREA', 'COUNTERPART_SECTOR', 'TIME')))

# ==============================================================================
# 5. SECTOR DICTIONARY (BSI numeric codes -> ESA2010 sector codes)
# ==============================================================================

dictivfsec = c('0000' = 'S1',   '1000' = 'S12K', '2100' = 'S13',
               '2220' = 'S12Q', '2240' = 'S11',  '2250' = 'S1M',
               '2260' = 'S124', '2270' = 'S12O')

available_secs = intersect(names(dictivfsec), dimnames(ivf)$COUNTERPART_SECTOR)
ivf = ivf[, , , , , available_secs, ]
dimnames(ivf)$COUNTERPART_SECTOR = dictivfsec[dimnames(ivf)$COUNTERPART_SECTOR]

# ==============================================================================
# 6. STO RENAME: 1 -> LE (stocks), 4 -> F (flows)
# ==============================================================================

dimnames(ivf)$STO[dimnames(ivf)$STO == '1'] <- 'LE'
dimnames(ivf)$STO[dimnames(ivf)$STO == '4'] <- 'F'

# ==============================================================================
# 7. SPLIT: ASSETS vs LIABILITIES
#    Done before the instrument renaming to avoid the F52 collision
#    (A52 -> F52 on the asset side; L30 -> F52 on the liability side)
# ==============================================================================

asset_items = intersect(c('A20', 'A30', 'A50', 'A5A', 'A51', 'A52', 'L20'), dimnames(ivf)$INSTR)
ivf_a = ivf[, asset_items, , , , , ]

liab_items = intersect(c('L30'), dimnames(ivf)$INSTR)
ivf_l = ivf[, liab_items, , , , , ]

rm(ivf); gc()

# ==============================================================================
# 8. INSTRUMENT RENAME (assets); the single L30 of the liabilities drops its
#    INSTR dimension on subsetting, F52 is set in the filler
# ==============================================================================

dict_instr_a = c('A20' = 'F4',  'A30' = 'F3',   'A50' = 'F5',
                 'A5A' = 'F51', 'A51' = 'F511', 'A52' = 'F52',
                 'L20' = 'F2M')
dimnames(ivf_a)$INSTR = dict_instr_a[dimnames(ivf_a)$INSTR]

# ==============================================================================
# 9. SAVE
# ==============================================================================

saveRDS(ivf_a, file.path(data_dir, 'ivf_assets.rds'))
saveRDS(ivf_l, file.path(data_dir, 'ivf_liab.rds'))

saveRDS(ivf_a, file.path(data_dir, 'vintages/ivf_assets_' %&% format(Sys.time(), '%F') %&% '_.rds'))
saveRDS(ivf_l, file.path(data_dir, 'vintages/ivf_liab_'   %&% format(Sys.time(), '%F') %&% '_.rds'))

rm(ivfrawq, ivfrawm, ivfraw, ivf_a, ivf_l); gc()