######################### ECB QSA: EURO AREA AGGREGATES FOR THE CROSS-BORDER FILLERS #########################
# Rebuilds eaaggregate_ecbqsa.rds (originally made by Erza) from the ECB QSA dataflow:
#   euro area aggregates I7 / I8 / I9 (EA18 / EA19 / EA20, fixed composition), counterpart areas W0 (all), W1 (rest of
#   the world), W2 (domestic), assets and liabilities, stocks and transactions, all sectors on both sides, all
#   maturities, non-consolidated, total breakdown (_T).
# Key (see 001_finflowers_loadQSAfromECB.R):
#   ECB/QSA/FREQ.ADJUSTMENT.REF_AREA.COUNTERPART_AREA.REF_SECTOR.COUNTERPART_SECTOR.CONSOLIDATION.ACCOUNTING_ENTRY.STO.
#           INSTR_ASSET.MATURITY.EXPENDITURE.UNIT_MEASURE.CURRENCY_DENOM.VALUATION.PRICES.TRANSFORMATION.CUST_BREAKDOWN
# One query per instrument (drop = FALSE so that the partial objects merge), then the nine single-code dimensions are
# removed and the dimensions reordered as in the original file:
#   REF_AREA, STO, COUNTERPART_AREA, REF_SECTOR, COUNTERPART_SECTOR, ACCOUNTING_ENTRY, INSTR, MATURITY, TIME
# Output: data_dir/eaaggregate_ecbqsa.rds (read by 002_filler_iip.R, which converts I7/I8/I9 to EA18/EA19/EA20 with ccode).

library(MDstats)
library(MD3)

data_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

`%&%` = function (..., collapse = NULL, recycle0 = FALSE)  .Internal(paste0(list(...), collapse, recycle0))

ea_areas   <- 'I7+I8+I9'
cp_areas   <- 'W0+W1+W2'
instr_list <- c('F','F2','F21','F2M','F3','F4','F5','F51','F511','F512','F519','F51M','F52','F6','F6N','F6O','F7','F81','F89')

# one query per instrument; a failed query is logged as a warning and skipped
load_one <- function(ii) {
  q <- 'ECB/QSA/Q.N.' %&% ea_areas %&% '.' %&% cp_areas %&% '...N.A+L.LE+F.' %&% ii %&% '.._Z.XDC._T.S.V.N._T'
  x <- try(mds(q, drop = FALSE), silent = TRUE)
  if (!is(x, 'md3')) { warning('ECB QSA euro-area aggregates: no data for ' %&% ii %&% ' (' %&% q %&% ')'); return(NULL) }
  x
}
parts <- lapply(instr_list, load_one)
parts <- parts[!sapply(parts, is.null)]
if (length(parts) == 0) stop('ECB QSA euro-area aggregates: nothing loaded')

eaagg <- Reduce(merge, parts)
rm(parts); gc()

# remove the single-code dimensions in one subsetting: for each dimension, its only code if it has one, otherwise open
dn <- dimnames(eaagg)
sel <- sapply(dn, function(v) if (length(v) == 1) v[1] else '')
eaagg <- eaagg[paste(sel, collapse = '.')]

# names and order as in the original file
names(dimnames(eaagg))[names(dimnames(eaagg)) == 'INSTR_ASSET'] <- 'INSTR'
eaagg <- aperm(eaagg, match(c('REF_AREA', 'STO', 'COUNTERPART_AREA', 'REF_SECTOR', 'COUNTERPART_SECTOR',
                              'ACCOUNTING_ENTRY', 'INSTR', 'MATURITY', 'TIME'), names(dimnames(eaagg))))

saveRDS(eaagg, file.path(data_dir, 'eaaggregate_ecbqsa.rds'))