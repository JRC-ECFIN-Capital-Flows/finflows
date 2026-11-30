#
# Load ECB QSA data for Finflows #
#   - mds(..., drop=FALSE) preserves all 18 SDMX dimensions, many of which are
#     singleton (ADJUSTMENT=N, CONSOLIDATION=N, INSTR_ASSET, MATURITY, ...).
#   - drop=FALSE is REQUIRED during partial loading so merge() can stitch W0+W2
#     and LE+F without the split dimensions collapsing into singletons.
#   - merge() preserves the full 18-dim structure (tested on F2M and F511).
#
# 15 Nov 2026. On 12 Nov 2026 the ECB refused requests in bursts (all 50 downloads
# of F3 W2 failed within six seconds, most of F4, F51 W0, F7 W0 likewise, four
# downloads stopped at 600 seconds) and every failure was dropped in silence,
# because a failed download was treated like a combination that does not exist:
# fflist.rds came out 40 per cent smaller and the domestic chain ran on it.
# Now every download is classified from its error message:
#   ok      an md3 object came back
#   404     the ECB answers 'status: 404', the combination does not exist: no retry
#   failed  anything else: up to three attempts, 60 seconds apart
# What is still failed at the end of the two sections gets a final round with the
# same rule (a burst is over by then). The loader then counts the observations by
# side, instrument and counterpart area and compares them with the fflist.rds
# found in data_dir at launch. If any download is still failed, or any group has
# less than 98 per cent of the observations of the previous file, the result is
# saved as fflist_incomplete.rds, fflist.rds is NOT touched, and the script stops
# with the list. The 98 per cent comes from the run of 12 Nov 2026: a sound reload
# has about 1 per cent more observations than the previous one, the two smallest
# losses of that day (F51M and F6N, W0) stood at 94.9 per cent.
# finflows.log is written in append, one line per attempt: outcome and seconds.
# Paths are hardcoded (the final save used loaded_dir, never defined here).
#

library(MDstats)
library(MD3)
library(data.table)

`%&%` = function (..., collapse = NULL, recycle0 = FALSE)  .Internal(paste0(list(...), collapse, recycle0))

options(timeout = 3600)

data_dir = '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

# the fflist.rds in place at launch: the reference of the final comparison
ref = NULL
if (file.exists(file.path(data_dir, 'fflist.rds'))) ref = readRDS(file.path(data_dir, 'fflist.rds'))

if (!dir.exists('C:/Users/Public/finflowsbuffer')) { 
  dir.create('C:/Users/Public/finflowsbuffer')
}

xss = 'S1+S11+S1M+S13+S12K+S12T+S121+S124+S12O+S12Q'
xii = 'F+F2+F21+F2M+F3+F4+F51+F511+F51M+F52+F6+F6N+F6O+F7+F81+F89'

lll = list(A = list(), L = list())

# downloads still failed after three attempts, and the partial loads of the instruments they belong to
failed = list()
kept = list(A = list(), L = list())

cat('___ ' %&% format(Sys.time(), '%F %H:%M:%S') %&% ' ___ loader started\n', file = file.path(data_dir, 'finflows.log'), append = TRUE)

# Sector split used by both L and A loops
xss1 = 'S1+S11'
xss2 = 'S1M+S13'
xss3 = 'S12K+S12T'
xss4 = 'S121+S124'
xss5 = 'S12O+S12Q'
xss_groups = c(xss1, xss2, xss3, xss4, xss5)

ctp_areas = c('W0', 'W2')
sto_types = c('LE', 'F')

##############################################################################
# Helper: drop singleton dimensions from an md3 object.
# Used ONLY for Liabilities, because downstream selectors on L assume the
# flattened (singletons-removed) shape. Tested to produce the same 5-dim
# shape originally returned by mds(..., drop=TRUE) on the monolithic query.
##############################################################################

drop_md3_singletons = function(x) {
  if (!is(x, 'md3')) return(x)
  
  # Try base drop() first
  r = tryCatch(drop(x), error = function(e) NULL, warning = function(w) NULL)
  if (!is.null(r) && is(r, 'md3')) {
    dn = dimnames(r)
    if (all(sapply(dn, length) > 1)) return(r)
  }
  
  # Try x[drop = TRUE]
  r = tryCatch(x[drop = TRUE], error = function(e) NULL, warning = function(w) NULL)
  if (!is.null(r) && is(r, 'md3')) {
    dn = dimnames(r)
    if (all(sapply(dn, length) > 1)) return(r)
  }
  
  # Iterative fallback: subset one singleton at a time using dot syntax
  repeat {
    dn = dimnames(x)
    sizes = sapply(dn, length)
    sing_idx = which(sizes == 1)
    if (length(sing_idx) == 0) break
    
    i = sing_idx[1]
    ndims = length(dn)
    val = dn[[i]][1]
    parts = rep('', ndims)
    parts[i] = val
    selector = paste0('.', paste(parts, collapse = '.'), '.')
    
    expr = parse(text = 'x[' %&% selector %&% ']')
    r = tryCatch(eval(expr), error = function(e) NULL)
    if (is.null(r) || !is(r, 'md3')) break
    x = r
  }
  
  return(x)
}

##############################################################################
# SECTION 1: Load Liabilities (L)
# Split along:
#   COUNTERPART_AREA (W0 / W2)       : 2
#   REF_SECTOR (5 groups of 2)       : 5
#   STO (LE / F)                     : 2
# Total: 20 partial loads per instrument.
# COUNTERPART_SECTOR is always S1, so no sector x sector split needed.
# After merge(), drop singletons to match downstream L shape expectation.
##############################################################################

for (ii in strsplit(xii, split = '\\+')[[1]]) {
  message('L: Instrument ', ii)
  cat(format(Sys.time(), '%H:%M:%S') %&% ': L ' %&% ii %&% '\n', 
      file = file.path(data_dir, 'finflows.log'), append = TRUE)
  
  partial_loads = list()
  k = 0
  
  for (wa in ctp_areas) {
    for (sg in xss_groups) {
      for (st in sto_types) {
        k = k + 1
        message('  [', k, '/20] ', wa, ' / ref=', sg, ' / ', st)
        what = wa %&% ' / ref=' %&% sg %&% ' / ' %&% st
        
        query = 'ECB/QSA/Q.N..' %&% wa %&% '.' %&% sg %&% '.S1.N.L.' %&% st %&% '.' %&% ii %&% '.._Z.XDC._T.S.V.N.'
        status = 'failed'
        attempt = 0
        while (status == 'failed' && attempt < 3) {
          attempt = attempt + 1
          if (attempt > 1) Sys.sleep(60)
          t0 = Sys.time()
          x = try(mds(query, drop = FALSE), silent = TRUE)
          if (is(x, 'md3')) {
            status = 'ok'
          } else if (grepl('status: 404', paste(as.character(x), collapse = ' '), fixed = TRUE)) {
            status = '404'
          }
          cat('    ' %&% format(t0, '%H:%M:%S') %&% ': ' %&% what %&% ' | ' %&% status %&% ' | attempt ' %&% attempt %&% ' | ' %&%
                round(as.numeric(difftime(Sys.time(), t0, units = 'secs'))) %&% ' s\n',
              file = file.path(data_dir, 'finflows.log'), append = TRUE)
        }
        partial_loads[k] = list(x)
        if (status == 'failed') failed[[length(failed) + 1]] = data.table(side = 'L', instr = ii, k = k, what = what, query = query)
      }
    }
  }
  
  merged = NULL
  for (x in partial_loads) {
    if (is(x, 'md3')) {
      if (is.null(merged)) merged = x else merged = merge(merged, x)
    }
  }
  
  if (!is.null(merged)) {
    # Drop singletons so downstream [.W0...] / [...T..] selectors work
    lll[['L']][[ii]] = drop_md3_singletons(merged)
  } else {
    lll[['L']][[ii]] = partial_loads[[1]]
  }
  
  if (length(failed) > 0 && any(sapply(failed, function(z) z$side == 'L' && z$instr == ii))) kept[['L']][[ii]] = partial_loads
  
  saveRDS(lll, file.path('C:/Users/Public/finflowsbuffer', 'fflist.rds'))
}

gc()

##############################################################################
# SECTION 2: Load Assets (A)
# Split along:
#   COUNTERPART_AREA (W0 / W2)          : 2
#   REF_SECTOR x COUNTERPART_SECTOR     : 25 (5 groups x 5 groups)
#   STO (LE / F)                        : 2
# Total: 100 partial loads per instrument (many return 404 for non-existent
# combinations, which is normal - merge() ignores them).
# After merge(), do NOT drop singletons: downstream uses positional selectors
# like [N..W2...N.A..F511._Z._Z.XDC._T.S.V.N..] that address all 18 dims.
##############################################################################

sector_combinations = list()
for (r in xss_groups) {
  for (c in xss_groups) {
    sector_combinations[[length(sector_combinations) + 1]] = list(ref = r, ctp = c)
  }
}

for (ii in strsplit(xii, split = '\\+')[[1]]) {
  message('A: Instrument ', ii)
  cat(format(Sys.time(), '%H:%M:%S') %&% ': A ' %&% ii %&% '\n', 
      file = file.path(data_dir, 'finflows.log'), append = TRUE)
  
  partial_loads = list()
  k = 0
  
  for (wa in ctp_areas) {
    for (sc in sector_combinations) {
      for (st in sto_types) {
        k = k + 1
        if (k %% 20 == 0) message('  [', k, '/100]')
        what = wa %&% ' / ref=' %&% sc$ref %&% ' ctp=' %&% sc$ctp %&% ' / ' %&% st
        
        query = 'ECB/QSA/Q.N..' %&% wa %&% '.' %&% sc$ref %&% '.' %&% sc$ctp %&% '.N.A.' %&% st %&% '.' %&% ii %&% '.._Z.XDC._T.S.V.N.'
        status = 'failed'
        attempt = 0
        while (status == 'failed' && attempt < 3) {
          attempt = attempt + 1
          if (attempt > 1) Sys.sleep(60)
          t0 = Sys.time()
          x = try(mds(query, drop = FALSE), silent = TRUE)
          if (is(x, 'md3')) {
            status = 'ok'
          } else if (grepl('status: 404', paste(as.character(x), collapse = ' '), fixed = TRUE)) {
            status = '404'
          }
          cat('    ' %&% format(t0, '%H:%M:%S') %&% ': ' %&% what %&% ' | ' %&% status %&% ' | attempt ' %&% attempt %&% ' | ' %&%
                round(as.numeric(difftime(Sys.time(), t0, units = 'secs'))) %&% ' s\n',
              file = file.path(data_dir, 'finflows.log'), append = TRUE)
        }
        partial_loads[k] = list(x)
        if (status == 'failed') failed[[length(failed) + 1]] = data.table(side = 'A', instr = ii, k = k, what = what, query = query)
      }
    }
  }
  
  merged = NULL
  for (x in partial_loads) {
    if (is(x, 'md3')) {
      if (is.null(merged)) merged = x else merged = merge(merged, x)
    }
  }
  
  if (!is.null(merged)) {
    # Preserve full 18-dim structure (do NOT drop singletons)
    lll[['A']][[ii]] = merged
  } else {
    lll[['A']][[ii]] = partial_loads[[1]]
  }
  
  if (length(failed) > 0 && any(sapply(failed, function(z) z$side == 'A' && z$instr == ii))) kept[['A']][[ii]] = partial_loads
  
  saveRDS(lll, file.path('C:/Users/Public/finflowsbuffer', 'fflist.rds'))
}

gc()

##############################################################################
# SECTION 3: Final round on the downloads still failed, then the merge of the
# instruments that recovered something (same merge as above, singletons dropped
# for Liabilities only)
##############################################################################

still_failed = data.table(side = character(0), instr = character(0), k = integer(0), what = character(0), query = character(0))

if (length(failed) > 0) {
  failed_dt = rbindlist(failed)
  failed_dt[, recovered := FALSE]
  cat(format(Sys.time(), '%H:%M:%S') %&% ': FINAL ROUND on ' %&% nrow(failed_dt) %&% ' failed downloads\n',
      file = file.path(data_dir, 'finflows.log'), append = TRUE)
  
  for (fr in seq_len(nrow(failed_dt))) {
    query = failed_dt$query[fr]
    what = failed_dt$side[fr] %&% ' ' %&% failed_dt$instr[fr] %&% ' ' %&% failed_dt$what[fr]
    status = 'failed'
    attempt = 0
    while (status == 'failed' && attempt < 3) {
      attempt = attempt + 1
      if (attempt > 1) Sys.sleep(60)
      t0 = Sys.time()
      x = try(mds(query, drop = FALSE), silent = TRUE)
      if (is(x, 'md3')) {
        status = 'ok'
      } else if (grepl('status: 404', paste(as.character(x), collapse = ' '), fixed = TRUE)) {
        status = '404'
      }
      cat('    ' %&% format(t0, '%H:%M:%S') %&% ': ' %&% what %&% ' | ' %&% status %&% ' | attempt ' %&% attempt %&% ' | ' %&%
            round(as.numeric(difftime(Sys.time(), t0, units = 'secs'))) %&% ' s\n',
          file = file.path(data_dir, 'finflows.log'), append = TRUE)
    }
    if (status != 'failed') {
      kept[[failed_dt$side[fr]]][[failed_dt$instr[fr]]][failed_dt$k[fr]] = list(x)
      failed_dt[fr, recovered := TRUE]
    }
  }
  
  redo = unique(failed_dt[recovered == TRUE, .(side, instr)])
  for (rr in seq_len(nrow(redo))) {
    merged = NULL
    for (x in kept[[redo$side[rr]]][[redo$instr[rr]]]) {
      if (is(x, 'md3')) {
        if (is.null(merged)) merged = x else merged = merge(merged, x)
      }
    }
    if (!is.null(merged)) {
      if (redo$side[rr] == 'L') lll[['L']][[redo$instr[rr]]] = drop_md3_singletons(merged) else lll[['A']][[redo$instr[rr]]] = merged
    }
  }
  
  saveRDS(lll, file.path('C:/Users/Public/finflowsbuffer', 'fflist.rds'))
  still_failed = failed_dt[recovered == FALSE, .(side, instr, k, what, query)]
}

rm(kept)
gc()

##############################################################################
# SECTION 4: Comparison with the previous fflist.rds, then the save.
# Observations by side, instrument and counterpart area, previous file and new.
##############################################################################

rows = list()
for (w in c('previous', 'new')) {
  if (w == 'previous') xx = ref else xx = lll
  if (is.null(xx)) next
  for (sd in names(xx)) {
    for (ii in names(xx[[sd]])) {
      e = xx[[sd]][[ii]]
      if (!is(e, 'md3')) {
        rows[[length(rows) + 1]] = data.table(file = w, side = sd, instr = ii, area = 'not md3', obs = NA_integer_)
      } else {
        dd = as.data.table(e, .simple = TRUE, na.rm = TRUE)
        if ('COUNTERPART_AREA' %in% names(dd)) {
          rows[[length(rows) + 1]] = cbind(data.table(file = w, side = sd, instr = ii), dd[, .(obs = .N), by = .(area = as.character(COUNTERPART_AREA))])
        } else {
          rows[[length(rows) + 1]] = data.table(file = w, side = sd, instr = ii, area = paste(as.character(dimnames(e)$COUNTERPART_AREA), collapse = '+'), obs = nrow(dd))
        }
      }
    }
  }
}
cmp = dcast(rbindlist(rows), side + instr + area ~ file, value.var = 'obs')
if ('previous' %in% names(cmp)) {
  low = cmp[!is.na(previous) & previous > 0 & (is.na(new) | new < 0.98 * previous)]
} else {
  low = cmp[0]
  low[, previous := integer(0)]
}
rm(ref, rows, xx)
gc()

if (nrow(still_failed) > 0 || nrow(low) > 0) {
  saveRDS(lll, file.path(data_dir, 'fflist_incomplete.rds'))
  cat(format(Sys.time(), '%H:%M:%S') %&% ': INCOMPLETE, fflist.rds not touched, result saved as fflist_incomplete.rds\n',
      file = file.path(data_dir, 'finflows.log'), append = TRUE)
  if (nrow(still_failed) > 0) {
    cat('    still failed: ' %&% still_failed$side %&% ' ' %&% still_failed$instr %&% ' ' %&% still_failed$what %&% '\n',
        sep = '', file = file.path(data_dir, 'finflows.log'), append = TRUE)
  }
  if (nrow(low) > 0) {
    cat('    below 98 per cent of the previous file: ' %&% low$side %&% ' ' %&% low$instr %&% ' ' %&% low$area %&%
          ' previous ' %&% low$previous %&% ' new ' %&% low$new %&% '\n',
        sep = '', file = file.path(data_dir, 'finflows.log'), append = TRUE)
  }
  stop('QSA load incomplete: ', nrow(still_failed), ' downloads still failed (',
       paste(head(still_failed$side %&% ' ' %&% still_failed$instr %&% ' ' %&% still_failed$what, 10), collapse = '; '),
       '), ', nrow(low), ' groups below 98 per cent of the previous file (',
       paste(head(low$side %&% ' ' %&% low$instr %&% ' ' %&% low$area %&% ' ' %&% low$previous %&% ' -> ' %&% low$new, 10), collapse = '; '),
       '). fflist.rds not touched, result saved as fflist_incomplete.rds, details in finflows.log')
}

saveRDS(lll, file.path(data_dir, 'fflist.rds'))
cat(format(Sys.time(), '%H:%M:%S') %&% ': COMPLETE, fflist.rds saved\n', file = file.path(data_dir, 'finflows.log'), append = TRUE)

##############################################################################
# SECTION 5: Save code descriptions (after fflist.rds, so that a failure of
# helpmds does not cost the load)
##############################################################################

codedescriptions = list()
codedescriptions$INSTR = helpmds('ECB/QSA', dim = 'INSTR_ASSET', verbose = FALSE)
codedescriptions$REF_SECTOR = helpmds('ECB/QSA', dim = 'REF_SECTOR', verbose = FALSE)
codedescriptions$COUNTERPART_SECTOR = helpmds('ECB/QSA', dim = 'COUNTERPART_SECTOR', verbose = FALSE)
codedescriptions$STO = helpmds('ECB/QSA', dim = 'STO', verbose = FALSE)
codedescriptions$CUST_BREAKDOWN = helpmds('ECB/QSA', dim = 'CUST_BREAKDOWN', verbose = FALSE)

saveRDS(codedescriptions, file.path(data_dir, 'codedescriptions.rds'))

gc()