################################################################################
# 023_load_fndqsa.R - ECB QSA, direct investment series (FND), assets and
# liabilities towards the world (W0), stocks and flows, national currency (XDC)
#
# Until 23 Nov 2026 this was european/fndloader0.R, sourced by the filler
# european/001_prep_aalldomestic.R at every run. Decided by Stefano on
# 23 Nov 2026: the download is a loader of the loading pipeline (entry
# ecbqsa_fnd in main_loading.R) and the filler only reads the file.
#
# What changed against fndloader0.R, nothing else:
# - output in data/filled like every other loader (it was data/loaded)
# - data_dir hardcoded, the fallback on getwd() is gone
# - timeout 3600 and, on each of the two downloads, three attempts 60 s apart
#   (the retry was in the filler, around the whole script, 10 s apart). If a
#   download still fails the loader stops BEFORE saving: the fndqsa.rds
#   already on disk is left as it is, and 001 stops on a file older than 60 days
#
# The values stay in national currency: the conversion to euro needs
# xrates_final.rds, which the domestic chain produces, so it stays in 001.
################################################################################

library(MDstats)
library(MD3)

options(timeout = 3600)

data_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

#fnda1=mds('ECB/QSA/Q.N..W1..S1.N.A.F+LE.._Z+T._Z.XDC._T.S.V.N.FND')
fnda0 <- NULL
for (attempt in 1:3) {
  fnda0 <- tryCatch(mds('ECB/QSA/Q.N..W0..S1.N.A.F+LE.._Z+T._Z.XDC._T.S.V.N.FND'), error = function(e) e)
  if (!inherits(fnda0, 'error')) break
  Sys.sleep(60)
}
if (inherits(fnda0, 'error')) stop('ECB QSA FND, assets: download failed three times, fndqsa.rds not rewritten. Last error: ', conditionMessage(fnda0))
#fndl1=mds('ECB/QSA/Q.N..W1..S1.N.L.F+LE.._Z+T._Z.XDC._T.S.V.N.FND')
fndl0 <- NULL
for (attempt in 1:3) {
  fndl0 <- tryCatch(mds('ECB/QSA/Q.N..W0..S1.N.L.F+LE.._Z+T._Z.XDC._T.S.V.N.FND'), error = function(e) e)
  if (!inherits(fndl0, 'error')) break
  Sys.sleep(60)
}
if (inherits(fndl0, 'error')) stop('ECB QSA FND, liabilities: download failed three times, fndqsa.rds not rewritten. Last error: ', conditionMessage(fndl0))

fndl0[....T. ,onlyna=TRUE] =fndl0[...._Z.]
fnda0[....T. ,onlyna=TRUE] =fnda0[...._Z.]


names(dimnames(fndl0)) =gsub('REF_SECTOR','COUNTERPART_SECTOR',names(dimnames(fndl0)))
mysl=add.dim(fndl0[....T.],'REF_SECTOR',.dimcodes = 'S0')


mysa=add.dim(fnda0[....T.],'COUNTERPART_SECTOR',.dimcodes = 'S0')
mys=merge(mysa,mysl)
saveRDS(mys, file.path(data_dir, 'fndqsa.rds'))