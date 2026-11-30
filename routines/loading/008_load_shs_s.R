#############################################
# SHSS/SHS loader & harmonise (ECB datasets)
# -------------------------------------------
# Purpose:
#   - Download ECB Securities Holdings Statistics (SHS) and 
#     Securities Holdings Statistics by Sector (SHSS)
#   - Enforce key accounting identities and naming consistency
#   - Harmonise dimensions, build aggregates, and merge into a single cube
#
# Notes:
#   - Values are in million EUR / market valuation as per SDMX queries
#   - SHSS available from 2021Q1; SHS (EA19 holder) from 2013Q4–2022Q1.
#     Overlap window used to align logic: 2021Q1–2022Q1.
#
# 12 Nov 2026: the single SHSS query (four instruments at once) fails
# persistently with an HTTP/2 stream error from the ECB data API (stream
# closed mid-transfer, four failures over several hours, also in a quiet
# session), while the same query restricted to one instrument succeeds.
# Fix, on the pattern of 022_load_ecbqsa_eaaggregates.R: one SHSS query
# per instrument (F3, F511, F521, F522) with drop = FALSE so the partial
# objects merge (verified 12 Nov 2026 that instruments differ in their
# COUNTERPART_SECTOR and MATURITY code sets, so the merge must union
# codes), then the single-code dimensions are removed in one subsetting
# and the dimensions reordered as in the previous ashssraw.rds:
#   REF_AREA, COUNTERPART_AREA, REF_SECTOR, COUNTERPART_SECTOR, STO,
#   INSTR_ASSET, MATURITY, TIME
# (order read from the October file on 12 Nov 2026, guarded by stopifnot).
# Each download retried up to 3 times with a 60 second pause; the retry
# now keeps the last error message and reports it in the stop. Timeout
# 3600. The data_dir fallback on getwd() stays removed (hardcoded UNC).
#############################################

# Load required packages
library(MDstats)
library(MD3)

options(timeout = 3600)

# Set data directory
data_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

# Faster paste0 via internal (used nowhere below, but kept if needed)
`%&%` = function (..., collapse = NULL, recycle0 = FALSE)  .Internal(paste0(list(...), collapse, recycle0))

##--------------------------------------------------------------------
## Load raw data from ECB 
##--------------------------------------------------------------------

# --- SHSS ---
# In MIO EUR, market valuation.
# Reference area with breakdown of reference sectors vis-à-vis W0/W1/W2 counterpart areas
# and counterpart-sector breakdown; available as of 2021Q1.
# One query per instrument (see header, 12 Nov 2026); drop = FALSE so the
# partial objects merge.

ashss_f3 <- NULL
for (attempt in 1:3) {
  res <- tryCatch(mds('ECB/SHSS/Q.N.....N.A.LE+F.F3.._Z.XDC._T.M.V.N._T', labels = TRUE, ccode = NULL, drop = FALSE),
                  error = function(e) conditionMessage(e))
  if (is(res, 'md3')) { ashss_f3 <- res; break }
  errmsg <- res
  Sys.sleep(60)
}
if (is.null(ashss_f3)) stop('ECB/SHSS F3 download failed after 3 attempts. Last error: ', errmsg)

ashss_f511 <- NULL
for (attempt in 1:3) {
  res <- tryCatch(mds('ECB/SHSS/Q.N.....N.A.LE+F.F511.._Z.XDC._T.M.V.N._T', labels = TRUE, ccode = NULL, drop = FALSE),
                  error = function(e) conditionMessage(e))
  if (is(res, 'md3')) { ashss_f511 <- res; break }
  errmsg <- res
  Sys.sleep(60)
}
if (is.null(ashss_f511)) stop('ECB/SHSS F511 download failed after 3 attempts. Last error: ', errmsg)

ashss_f521 <- NULL
for (attempt in 1:3) {
  res <- tryCatch(mds('ECB/SHSS/Q.N.....N.A.LE+F.F521.._Z.XDC._T.M.V.N._T', labels = TRUE, ccode = NULL, drop = FALSE),
                  error = function(e) conditionMessage(e))
  if (is(res, 'md3')) { ashss_f521 <- res; break }
  errmsg <- res
  Sys.sleep(60)
}
if (is.null(ashss_f521)) stop('ECB/SHSS F521 download failed after 3 attempts. Last error: ', errmsg)

ashss_f522 <- NULL
for (attempt in 1:3) {
  res <- tryCatch(mds('ECB/SHSS/Q.N.....N.A.LE+F.F522.._Z.XDC._T.M.V.N._T', labels = TRUE, ccode = NULL, drop = FALSE),
                  error = function(e) conditionMessage(e))
  if (is(res, 'md3')) { ashss_f522 <- res; break }
  errmsg <- res
  Sys.sleep(60)
}
if (is.null(ashss_f522)) stop('ECB/SHSS F522 download failed after 3 attempts. Last error: ', errmsg)

rm(res); gc()

# merge the four instruments (unions the codes along every dimension)
ashssraw <- merge(ashss_f3, ashss_f511)
ashssraw <- merge(ashssraw, ashss_f521)
ashssraw <- merge(ashssraw, ashss_f522)
rm(ashss_f3, ashss_f511, ashss_f521, ashss_f522); gc()

# remove the single-code dimensions in one subsetting: for each dimension,
# its only code if it has one, otherwise open (as in 022)
dn <- dimnames(ashssraw)
sel <- sapply(dn, function(v) if (length(v) == 1) v[1] else '')
ashssraw <- ashssraw[paste(sel, collapse = '.')]

# order as in the previous ashssraw.rds (read from the October file, 12 Nov 2026)
ashssraw <- aperm(ashssraw, match(c('REF_AREA', 'COUNTERPART_AREA', 'REF_SECTOR', 'COUNTERPART_SECTOR',
                                    'STO', 'INSTR_ASSET', 'MATURITY', 'TIME'), names(dimnames(ashssraw))))
stopifnot(identical(names(dimnames(ashssraw)),
                    c('REF_AREA', 'COUNTERPART_AREA', 'REF_SECTOR', 'COUNTERPART_SECTOR',
                      'STO', 'INSTR_ASSET', 'MATURITY', 'TIME')))

saveRDS(ashssraw, file=file.path(data_dir, 'ashssraw.rds'))

# --- SHS ---
# In MEUR, market valuation. Holder country = EA19 (I8). 2013Q4–2022Q1.
ashsraw <- NULL
for (attempt in 1:3) {
  res <- tryCatch(mds('ECB/SHS/Q.I8...._X.LE...EUR.M.A.A.A._X._X.V._T.ZZZ', labels = TRUE, ccode = NULL),
                  error = function(e) conditionMessage(e)) ##EA holdings
  if (is(res, 'md3')) { ashsraw <- res; break }
  errmsg <- res
  Sys.sleep(60)
}
if (is.null(ashsraw)) stop('ECB/SHS download failed after 3 attempts. Last error: ', errmsg)
rm(res)
saveRDS(ashsraw, file=file.path(data_dir, 'ashsraw.rds'))

gc()

##--------------------------------------------------------------------
## Data preparation
##--------------------------------------------------------------------

## Work copies
ashss=ashssraw
ashs=ashsraw

## --- Enforce accounting identities --- ##

# --- SHSS ---

# total debt securities by maturity
ashss[,,,,,'F3S',,]=NA; ashss[,,,,,'F3L',,]=NA;
ashss[.....F3S._Z.] = ashss[.....F3.S.]; gc()
ashss[.....F3L._Z.] = ashss[.....F3.L.]; gc() 

# total investment fund shares
ashss[.....F52..]=ashss[.....F521..]+ashss[.....F522..]; gc()

# fill missing aggregates from components only if NA
ashss[,,,,,,'_Z',, onlyna=TRUE] = ashss[,,,,,,'T',]; gc()

#adjust iso code
dimnames(ashss)[['REF_AREA']] = ccode(dimnames(ashss)[['REF_AREA']],2,'iso2m'); gc()
dimnames(ashss)[['COUNTERPART_AREA']] = ccode(dimnames(ashss)[['COUNTERPART_AREA']],2,'iso2m',leaveifNA=TRUE); gc()
gc()

# --- SHS ---

# total debt securities by maturity
ashs[,,,'F3S',,]=NA; ashs[,,,'F3L',,]=NA;
ashs[,,,'F3S','_Z',] =  ashs[,,,'F3','S',]; gc()
ashs[,,,'F3L','_Z',] =  ashs[,,,'F3','L',]; gc()

# total investment fund shares are already included as F52

# fill missing aggregates from components only if NA
ashs[...._Z., onlyna=TRUE]=ashs[....L.] + ashs[....S.]

## please describe EU institutions logic behind this step @stefano  
ashs['4Y','S1ZK',,,,]=ashs['4Y','S1N',,,,] ##all EU institutions
ashs['4Y',,'S1ZK',,,]=ashs['4Y',,'S1N',,,] ##all EU institutions
ashs['4Y','S1ZK',,,,,onlyna=TRUE]=0

# Rename dimensions for clarity (matches SHSS naming later on merge)
names(dimnames(ashs))[1] = 'COUNTERPART_AREA'
names(dimnames(ashs))[2] = 'REF_SECTOR'
names(dimnames(ashs))[3] = 'COUNTERPART_SECTOR'
gc()

# Add REF_AREA (EA19) and STO (LE) dims to mirror SHSS structure
ashs=add.dim(ashs,.dimname = 'REF_AREA', .dimcodes = 'I8')
ashs=add.dim(ashs,.dimname = 'STO', .dimcodes = 'LE')
gc()

# Harmonise iso codes
dimnames(ashs)[['REF_AREA']] = ccode(dimnames(ashs)[['REF_AREA']],2,'iso2m'); gc()
dimnames(ashs)[['COUNTERPART_AREA']] = ccode(dimnames(ashs)[['COUNTERPART_AREA']],2,'iso2m',leaveifNA=TRUE); gc()

gc()
# Reorder to
ashs=aperm(ashs,c(2:5,1,6:8))

##--------------------------------------------------------------------
## Merge SHSS & SHS and keep aggregate maturity (_Z)
##--------------------------------------------------------------------
ash = merge(ashss,ashs, along='source', newcodes=c('shss','shs')); gc()
ash=ash['......._Z.']; gc()

##--------------------------------------------------------------------
## Save results
##--------------------------------------------------------------------

saveRDS(ash, file=file.path(data_dir, 'ash_'%&%format(Sys.Date(),("%F"))%&%'.rds'))
saveRDS(ash, file=file.path(data_dir, 'ash.rds'))