library(MDstats); library(MD3)
`%&%` = function (..., collapse = NULL, recycle0 = FALSE)  .Internal(paste0(list(...), collapse, recycle0))

data_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

##############################################################
## Shared helper: combine a nested list of mds() results   ##
## (same as in 015_load_iip_bop.R)                         ##
##############################################################

combineloadedbits = function(loadedbitslist) {
  flat = unlist(loadedbitslist, recursive = FALSE)
  ok = Filter(function(x) !is(x, 'try-error'), flat)
  n_total  = length(flat)
  n_failed = n_total - length(ok)
  if (n_failed > 0) message('combineloadedbits: ', n_failed, '/', n_total, ' calls failed and were skipped')
  if (length(ok) == 0L) stop('combineloadedbits: all ', n_total, ' mds() calls failed — nothing to combine')
  resmd3 = ok[[1]]
  if (length(ok) > 1L) {
    for (i in seq(2L, length(ok))) {
      message(i, '/', length(ok))
      resmd3 = merge(resmd3, ok[[i]])
    }
  }
  return(resmd3)
}

##############################################################
#### Balance of payments and IIP, all reporters           ####
#### Source: ECB BPS (successor of BP6, which stops at    ####
#### EA19). Quarterly, non adjusted, EUR only: the other  ####
#### units are ratios (% of GDP etc.) and are not used.   ####
#### A query with REF_AREA and everything else open fails ####
#### in MDstats (response too long), so one query per     ####
#### reporter x accounting entry, every other dimension   ####
#### open; stocks, flows and the other entries all come   ####
#### in FLOW_STOCK_ENTRY and are filtered in the filler.  ####
##############################################################

# key: FREQ.ADJUSTMENT.REF_AREA.COUNTERPART_AREA.REF_SECTOR.COUNTERPART_SECTOR.
#      FLOW_STOCK_ENTRY.ACCOUNTING_ENTRY.INT_ACC_ITEM.FUNCTIONAL_CAT.INSTR_ASSET.
#      MATURITY.UNIT_MEASURE.CURRENCY_DENOM.VALUATION.COMP_METHOD.TYPE_ENTITY

# populated reporters (found by trying the whole REF_AREA codelist, Oct 2026):
# EU member states, EIB (4C), ESM (4S), EU aggregates (B5, B6), euro area (I8, I9, I10)
bps_ref = c('4C','4S','B5','B6','I8','I9','I10',
            'AT','BE','BG','CY','CZ','DE','DK','EE','ES','FI','FR','GR','HR','HU',
            'IE','IT','LT','LU','LV','MT','NL','PL','PT','RO','SE','SI','SK')

bpsload = function(ref) {
  ll = sapply(c('A','L'), function(acc)
    'ECB/BPS/' %&% paste(c('Q','N',ref,'','','','',acc,'','','','','EUR','','','','ALL'), collapse='.'))
  message(Sys.time(), ': loading BPS ', ref, '...')
  lapply(as.list(ll), \(x) try(mds(x, drop=FALSE), silent=TRUE))
}

bps_out = lapply(as.list(bps_ref), bpsload)
bpsraw = combineloadedbits(bps_out)

saveRDS(bpsraw, file.path(data_dir, 'bps.rds'))
rm(bps_out); gc()