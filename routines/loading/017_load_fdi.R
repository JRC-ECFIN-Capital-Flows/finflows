# 017_load_fdi.R
# Loads FDI data from OECD (positions and flows, aggr and ctry)
# Finflows 3.0
# -----------------------------------------------------------
# 6 Nov 2026: FREQ left open in the FLOW_AGGR selector (the OECD has no
#   annual series in that dataflow, at least for BEL: FREQ = A returned 404
#   for all 45 reporters on 16-17 Oct 2026 and the cache stayed empty);
#   explicit data_dir; %&% replaced by paste0; header file name corrected.
# 8 Nov 2026: second attempt for the CTRY dataflows when MD3 cannot read the periods
#   ("cannot mix stuff when I need to guess", .char2timoguessfurhter): the OECD returns
#   the counterpart EU27_2020 with an empty period string for some reporters (NLD flow_ctry,
#   EST pos_ctry and flow_ctry on 16-17 Oct and 6 Nov 2026). The retry lists explicitly
#   every counterpart seen so far in this run except EU27_2020 (status R in the log). For
#   those reporters a third query then asks EU27_2020 alone and, when it loads (EST does,
#   NLD does not: empty period), saves it as a separate cache file fdi_<df>_<cc>_eu27.rds,
#   which the final stacking picks up through the file pattern. Reporters whose EU27_2020
#   query fails alone are listed in the log ("EU27_2020 alone: not loaded").
# 12 Nov 2026: cache files now expire after 20 days. A cache file (dataflow x
#   country data or country list) is used only if it is less than 20 days old;
#   otherwise the data are downloaded again and the file overwritten, so a
#   monthly relaunch always refreshes everything. If a refresh download fails,
#   the stale cache file stays in place and the final stacking picks it up. On
#   a successful refresh the _eu27 twin of that cache file, if present, is
#   deleted first (the retry recreates it fresh when still needed), so a stale
#   twin never sits beside fresh data; on a failed refresh the stale pair
#   survives together.
#
# Dimensions (13 excl TIME):
#   REF_AREA . MEASURE . UNIT_MEASURE . MEASURE_PRINCIPLE . ACCOUNTING_ENTRY .
#   TYPE_ENTITY . FDI_COMP . SECTOR . COUNTERPART_AREA . LEVEL_COUNTERPART .
#   ACTIVITY . FREQ . FDI_COLLECTION_ID
#
# Differences across dataflows:
#   MEASURE:           POS = 3 codes (LE_FA_F, LE_FA_F5, LE_FA_FL)
#                      FLOW_AGGR = 4 codes (T_FA_F, T_FA_F5A, T_FA_F5B, T_FA_FL)
#                      FLOW_CTRY = 3 usable codes (T_FA_F, T_FA_F5A, T_FA_FL)
#                        T_FA_F5B causes MD3 time-parsing error
#                        T_FA_F5AM/T_FA_F5AM_C: no data or time-parsing error
#   MEASURE_PRINCIPLE: AGGR = A,DI,DO,_Z; CTRY = DI,DO only (no A!)
#   FDI_COMP:          AGGR = 6 codes; CTRY = D only
#   LEVEL_COUNTERPART: POS_CTRY = IMC+ULT; others = IMC only
#   FREQ:              FLOW_AGGR = Q only (verified on BEL, 6 Nov 2026: A gives 404,
#                        open gives 2013q1 onwards); others = A only
#   ACCOUNTING_ENTRY:  FLOW_CTRY = A,L,DIV,INV,NET; others = A,L,NET
#   UNIT_MEASURE:      varies but USD_EXC present in all
#   TYPE_ENTITY:       ALL,ROU,RSP in all
#   SECTOR:            S1 only in all
#   COUNTERPART_AREA:  469 codes in all
#   REF_AREA:          469 codes in all
#   FDI_COLLECTION_ID: AGGR in AGGR; CTRY_IND in CTRY (one per dataflow)
# -----------------------------------------------------------


library(MDstats); library(MD3)
defaultcountrycode(NULL)

data_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

# --- Setup buffer directory and log ---
if (!dir.exists(file.path(data_dir,"fdibuffer"))) dir.create(file.path(data_dir,"fdibuffer"), recursive = TRUE)
sink(file.path(data_dir,"fdibuffer","fdiloader.log"), append = FALSE)
cat(gc(), '\n')

# --- Dataflow definitions ---
dfprefix <- "OECD/OECD.DAF.INV,DSD_FDI@DF_FDI_"
dataflows <- c(
  pos_aggr  = "POS_AGGR",
  pos_ctry  = "POS_CTRY",
  flow_aggr = "FLOW_AGGR",
  flow_ctry = "FLOW_CTRY"
)

# --- Dimension selectors (all verified) ---
#
# Common selections across all dataflows:
#   UNIT_MEASURE:       USD_EXC
#   ACCOUNTING_ENTRY:   A+L
#   TYPE_ENTITY:        ALL+ROU+RSP
#   FDI_COMP:           D
#   SECTOR:             open (S1 only everywhere)
#   COUNTERPART_AREA:   open (all 469)
#   LEVEL_COUNTERPART:  open (IMC everywhere; IMC+ULT in POS_CTRY)
#   ACTIVITY:           open (_T only in AGGR/CTRY)
#   FREQ:               A (FLOW_AGGR: open, see above)
#   FDI_COLLECTION_ID:  open (one valid code per dataflow)
#
# Dataflow-specific:
#   MEASURE + MEASURE_PRINCIPLE differ — 3 distinct selectors needed.

# POS_AGGR: 3 position measures, asset/liability principle
vdimsel_pos_aggr <- ".LE_FA_F+LE_FA_F5+LE_FA_FL.USD_EXC.A.A+L.ALL+ROU+RSP.D.....A."

# POS_CTRY: 3 position measures, directional principle
vdimsel_pos_ctry <- ".LE_FA_F+LE_FA_F5+LE_FA_FL.USD_EXC.DI+DO.A+L.ALL+ROU+RSP.D.....A."

# FLOW_AGGR: 4 flow measures (incl T_FA_F5B, for Gabor, didnt cause problems with Hungary), asset/liability principle
# FREQ open (field 12): the frequency is read from TIME in the filler (6 Nov 2026)
vdimsel_flow_aggr <- ".T_FA_F+T_FA_F5A+T_FA_F5B+T_FA_FL.USD_EXC.A.A+L.ALL+ROU+RSP.D......"

# FLOW_CTRY: 3 flow measures (T_FA_F5B excluded: MD3 time-parsing error;
#   T_FA_F5AM/T_FA_F5AM_C excluded: no data or time-parsing error), directional principle
vdimsel_flow_ctry <- ".T_FA_F+T_FA_F5A+T_FA_FL.USD_EXC.DI+DO.A+L.ALL+ROU+RSP.D.....A."

# --- Get list of reporting countries ---
wfile <- file.path(data_dir,"fdibuffer","whatctries_fdi.rds")
if (!file.exists(wfile) || difftime(Sys.time(), file.mtime(wfile), units = 'days') >= 20) {
  cat('Querying reporting country list from OECD FDI...\n')
  whatctries <- try(
    mds(paste0(dfprefix, 'POS_AGGR/.LE_FA_F.USD_EXC.A.A.ALL.D.....A.'),
        labels = FALSE),
    silent = TRUE
  )
  if (is(whatctries, 'md3')) {
    saveRDS(whatctries, wfile)
  } else if (file.exists(wfile)) {
    cat('country list refresh failed, falling back to the stale cached list\n')
    whatctries <- readRDS(wfile)
  } else {
    cat('ERROR discovering countries: ', as.character(whatctries), '\n')
    sink()
    stop('Could not discover reporting countries. Check query.')
  }
} else {
  whatctries <- readRDS(wfile)
}
ccc <- dimcodes(whatctries)[[1]]
rm(whatctries); gc(full = TRUE, reset = TRUE)

# --- Status tracking ---
statusmat <- matrix(NA_character_,
                    nrow = NROW(ccc), ncol = length(dataflows),
                    dimnames = list(ccc[, 1], names(dataflows)))

dimlog <- vector('list', NROW(ccc) * length(dataflows))
names(dimlog) <- paste(rep(ccc[, 1], each = length(dataflows)),
                       rep(names(dataflows), NROW(ccc)), sep = '_')

# counterpart codes seen so far in the CTRY dataflows (cache or OECD), for the retry below
cps_seen <- character(0)

# --- Main loading loop ---
cat('\nLoading FDI data for ', NROW(ccc), ' reporting countries x ',
    length(dataflows), ' dataflows\n')

for (cc in ccc[, 1]) {
  
  cat('\n___ ', as.character(Sys.time()), ': country ',
      match(cc, ccc[, 1]), '/', NROW(ccc), ': ', cc, ' ___\n')
  
  for (df in names(dataflows)) {
    cachefile <- file.path(data_dir, "fdibuffer", paste0("fdi_",df,"_" ,cc, ".rds"))
    eu27file  <- file.path(data_dir, "fdibuffer", paste0("fdi_",df,"_" ,cc, "_eu27.rds"))
    logkey    <- paste0(cc, '_', df)
    
    cat('  ', df, ': ')
    
    if (file.exists(cachefile) && difftime(Sys.time(), file.mtime(cachefile), units = 'days') < 20) {
      # --- Cache fresh (less than 20 days old): load dims from cache ---
      cat('cache... ')
      temp <- readRDS(cachefile)
      statusmat[cc, df] <- 'L'
      dimlog[[logkey]]  <- dim(temp)
      if (df %in% c('pos_ctry', 'flow_ctry')) cps_seen <- union(cps_seen, dimnames(temp)$COUNTERPART_AREA)
      cat('OK (', paste(dim(temp), collapse = ' x '), ')\n')
      rm(temp)
      
    } else {
      # --- No cache or cache expired: query OECD ---
      # (on a failed refresh the stale cache file and its _eu27 twin, if
      #  present, stay in place and the final stacking picks them up)
      cat('querying OECD... ')
      gc(full = TRUE, reset = TRUE)
      
      vdimsel <- switch(df,
                        pos_aggr  = vdimsel_pos_aggr,
                        pos_ctry  = vdimsel_pos_ctry,
                        flow_aggr = vdimsel_flow_aggr,
                        flow_ctry = vdimsel_flow_ctry
      )
      
      qry <- paste0(dfprefix, dataflows[df], '/', cc, vdimsel)
      
      temp <- try(
        mds(qry, drop = FALSE, labels = FALSE),
        silent = TRUE
      )
      
      # second attempt when MD3 cannot read the periods of a CTRY query (see header, 8 Nov 2026):
      # same selection, counterparts listed explicitly, EU27_2020 left out
      if (!is(temp, 'md3') && df %in% c('pos_ctry', 'flow_ctry') && length(cps_seen) > 0 &&
          any(grepl('cannot mix stuff|char2timo|Could not identify what a period', as.character(temp)))) {
        cat('MD3 period error, retrying without EU27_2020... ')
        fld <- strsplit(vdimsel, '.', fixed = TRUE)[[1]]
        stopifnot(length(fld) == 12)          # 13 fields, the trailing empty one dropped by strsplit
        fld[9] <- paste(setdiff(cps_seen, 'EU27_2020'), collapse = '+')
        qry2 <- paste0(dfprefix, dataflows[df], '/', cc, paste(fld, collapse = '.'), '.')
        Sys.sleep(5)
        temp <- try(
          mds(qry2, drop = FALSE, labels = FALSE),
          silent = TRUE
        )
        retried <- TRUE
      } else {
        retried <- FALSE
      }
      
      if (is(temp, 'md3')) {
        # fresh data replace the whole cached pair: drop a stale _eu27 twin,
        # the retry below recreates it when still needed
        if (file.exists(eu27file)) file.remove(eu27file)
        statusmat[cc, df] <- if (retried) 'R' else 'I'
        dimlog[[logkey]]  <- dim(temp)
        if (df %in% c('pos_ctry', 'flow_ctry')) cps_seen <- union(cps_seen, dimnames(temp)$COUNTERPART_AREA)
        saveRDS(temp, cachefile)
        cat('OK (', paste(dim(temp), collapse = ' x '), ')\n')
        
        # third query for the retried reporters: EU27_2020 alone, saved as its own cache file
        if (retried) {
          fld[9] <- 'EU27_2020'
          qry3 <- paste0(dfprefix, dataflows[df], '/', cc, paste(fld, collapse = '.'), '.')
          Sys.sleep(5)
          temp3 <- try(
            mds(qry3, drop = FALSE, labels = FALSE),
            silent = TRUE
          )
          if (is(temp3, 'md3')) {
            saveRDS(temp3, eu27file)
            cat('     EU27_2020 alone: OK (', paste(dim(temp3), collapse = ' x '), ')\n')
          } else {
            cat('     EU27_2020 alone: not loaded (', substr(as.character(temp3), 1, 100), ')\n')
          }
          rm(temp3)
        }
        
      } else if (any(grepl('err', class(temp)))) {
        msg <- as.character(temp)
        if (any(grepl('0 time series|No results|404', msg, ignore.case = TRUE))) {
          statusmat[cc, df] <- '0'
          cat('no data\n')
        } else {
          statusmat[cc, df] <- 'X'
          cat('ERROR: ', substr(msg[1], 1, 120), '\n')
          Sys.sleep(3)
        }
      }
      
      rm(temp)
      gc(full = TRUE, reset = TRUE)
    }
  }
}

# --- Reporting ---
cat('\n\n', as.character(Sys.time()), 'FDI loading results\n')
cat('  I = loaded from OECD\n')
cat('  R = loaded from OECD at the second attempt, counterparts listed explicitly without EU27_2020\n')
cat('  L = loaded from local cache (fresh, under 20 days)\n')
cat('  0 = no series available from OECD\n')
cat('  X = server loading error\n\n')

print(statusmat)
saveRDS(statusmat, file.path(data_dir,"fdibuffer","statusmat.rds"))

# --- Summary per dataflow ---
cat('\nSummary per dataflow:\n')
for (df in names(dataflows)) {
  nI <- sum(statusmat[, df] == 'I', na.rm = TRUE)
  nR <- sum(statusmat[, df] == 'R', na.rm = TRUE)
  nL <- sum(statusmat[, df] == 'L', na.rm = TRUE)
  n0 <- sum(statusmat[, df] == '0', na.rm = TRUE)
  nX <- sum(statusmat[, df] == 'X', na.rm = TRUE)
  cat('  ', df, ': loaded ', nI, ' from OECD, ', nR, ' retried without EU27_2020, ', nL, ' from cache, ',
      n0, ' empty, ', nX, ' errors\n')
}

# --- Failed countries ---
nX_total <- sum(statusmat == 'X', na.rm = TRUE)
if (nX_total > 0) {
  cat('\nFailed queries:\n')
  fails <- which(statusmat == 'X', arr.ind = TRUE)
  for (i in seq_len(nrow(fails))) {
    cat('  ', rownames(statusmat)[fails[i, 1]], ' - ',
        colnames(statusmat)[fails[i, 2]], '\n')
  }
  cat('To retry, delete their cache files and re-run this script.\n')
}

sink()

# --- Build combined results per dataflow from cache ---
cat('Building combined results from cache files...\n')
gc(full = TRUE, reset = TRUE)

for (df in names(dataflows)) {
  pattern <- paste0('^fdi_', df, '_.*\\.rds$')
  cachefiles <- dir(file.path(data_dir,"fdibuffer"), pattern = pattern, full.names = TRUE)
  
  if (length(cachefiles) > 0) {
    lfdi <- vector('list', length(cachefiles))
    names(lfdi) <- gsub(paste0('^fdi_', df, '_|\\.rds$'), '', basename(cachefiles))
    for (i in seq_along(cachefiles)) {
      lfdi[[i]] <- readRDS(cachefiles[i])
    }
    saveRDS(lfdi, file.path(data_dir,"fdibuffer",paste0("allfdi_",df,".rds")))
    cat('  ', df, ': ', length(lfdi), ' countries combined\n')
    rm(lfdi); gc(full = TRUE, reset = TRUE)
  } else {
    cat('  ', df, ': no cache files found\n')
  }
}

cat('Done. Combined results saved to ', file.path(data_dir, 'fdibuffer'), '/allfdi_*.rds\n')