# ==============================================================================
# 013_loading_F81_F89_F6.R
# Consolidated loading of F81 (trade credits), F89 (other accounts), 
# and F6 (insurance & pensions) data from ECB/QSA and Eurostat BoP
#
# 12 Nov 2026: the first Eurostat query died with a parsing error inside
# MDstats ("Error in response[[1]] : subscript out of bounds"): Eurostat,
# under the load of the parallel relaunch, returned an anomalous response.
# A manual retest of the same query minutes later succeeded, so the error
# was transient. Fix: timeout raised to 3600 and each of the nine network
# downloads (three ECB/QSA, six Eurostat) retried up to 3 times with a 60
# second pause. The dangling "+" at the end of the F81 selections is
# removed: verified on 12 Nov 2026 that the query returns the same two
# bop_item codes (FA__D__F81, FA__O__F81) with and without it. The data_dir
# fallback on getwd() is removed: hardcoded UNC path as everywhere else.
# ==============================================================================

# Load required packages
library(MDstats)
library(MD3)

options(timeout = 3600)

# Set data directory
data_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

# ==============================================================================
# F81 - TRADE CREDITS
# ==============================================================================

# --- ECB QSA ---
tradecredits_al <- NULL
for (attempt in 1:3) {
  tradecredits_al <- tryCatch(mds('ECB/QSA/Q.N..W0+W1...N.A+L.LE.F81.T._Z.XDC._T.S.V.N._T'), error = function(e) NULL)
  if (!is.null(tradecredits_al)) break
  Sys.sleep(60)
}
if (is.null(tradecredits_al)) stop('ECB/QSA F81 download failed after 3 attempts')
saveRDS(tradecredits_al, file.path(data_dir, 'tradecredits_al.rds'))

# --- Eurostat BoP ---
bopf81q <- NULL
for (attempt in 1:3) {
  bopf81q <- tryCatch(mds('Estat/bop_iip6_q/Q.MIO_EUR.FA__D__F81+FA__O__F81..S1.A_LE+L_LE.WRL_REST.'), error = function(e) NULL)
  if (!is.null(bopf81q)) break
  Sys.sleep(60)
}
if (is.null(bopf81q)) stop('Estat bop_iip6_q F81 quarterly download failed after 3 attempts')

bopf81_a <- NULL
for (attempt in 1:3) {
  bopf81_a <- tryCatch(mds('Estat/bop_iip6_q/A.MIO_EUR.FA__D__F81+FA__O__F81..S1.A_LE+L_LE.WRL_REST.'), error = function(e) NULL)
  if (!is.null(bopf81_a)) break
  Sys.sleep(60)
}
if (is.null(bopf81_a)) stop('Estat bop_iip6_q F81 annual download failed after 3 attempts')
saveRDS(bopf81q, file.path(data_dir, 'bopf81q.rds'))

bopf81a=copy(bopf81_a); frequency(bopf81a)='Q'
saveRDS(bopf81a, file.path(data_dir, 'bopf81a.rds'))

# --- Counterpart sector processing ---
names(dimnames(tradecredits_al)) =gsub("^COUNTER.*$","COUNTERPART_SECTOR",names(dimnames(tradecredits_al)))
tradecredits_al=aperm(tradecredits_al,c("REF_AREA","REF_SECTOR","COUNTERPART_SECTOR","ACCOUNTING_ENTRY","TIME"))

tradecredits=tradecredits_al[...A.]

dimnames(tradecredits)$COUNTERPART_SECTOR = c(W0='S0' , W1='S2')[dimnames(tradecredits)$COUNTERPART_SECTOR]
tradecredits[.S2.S0.] =tradecredits_al[.S1.W1.L.]
tradecredits[.S2.S1.] =tradecredits_al[.S1.W1.L.]
tradecredits[.S1.S1.] = tradecredits[.S1.S0.] -tradecredits[.S1.S2.] 
tradecredits[.S0.S1.] = tradecredits[.S1.S1.] +tradecredits[.S2.S1.] 
saveRDS(tradecredits, file.path(data_dir, 'tradecredits.rds'))
gc()

# ==============================================================================
# F89 - OTHER ACCOUNTS
# ==============================================================================

# --- ECB QSA ---
otheraccounts_al <- NULL
for (attempt in 1:3) {
  otheraccounts_al <- tryCatch(mds('ECB/QSA/Q.N..W0+W1...N.A+L.LE.F89.T._Z.XDC._T.S.V.N._T'), error = function(e) NULL)
  if (!is.null(otheraccounts_al)) break
  Sys.sleep(60)
}
if (is.null(otheraccounts_al)) stop('ECB/QSA F89 download failed after 3 attempts')
saveRDS(otheraccounts_al, file.path(data_dir, 'otheraccounts_al.rds'))

# --- Eurostat BoP ---
bopf89q <- NULL
for (attempt in 1:3) {
  bopf89q <- tryCatch(mds('Estat/bop_iip6_q/Q.MIO_EUR.FA__O__F89..S1.A_LE+L_LE.WRL_REST.'), error = function(e) NULL)
  if (!is.null(bopf89q)) break
  Sys.sleep(60)
}
if (is.null(bopf89q)) stop('Estat bop_iip6_q F89 quarterly download failed after 3 attempts')

bopf89_a <- NULL
for (attempt in 1:3) {
  bopf89_a <- tryCatch(mds('Estat/bop_iip6_q/A.MIO_EUR.FA__O__F89..S1.A_LE+L_LE.WRL_REST.'), error = function(e) NULL)
  if (!is.null(bopf89_a)) break
  Sys.sleep(60)
}
if (is.null(bopf89_a)) stop('Estat bop_iip6_q F89 annual download failed after 3 attempts')
saveRDS(bopf89q, file.path(data_dir, 'bopf89q.rds'))

bopf89a=copy(bopf89_a); frequency(bopf89a)='Q'
saveRDS(bopf89a, file.path(data_dir, 'bopf89a.rds'))

# --- Counterpart sector processing ---
names(dimnames(otheraccounts_al)) =gsub("^COUNTER.*$","COUNTERPART_SECTOR",names(dimnames(otheraccounts_al)))
otheraccounts_al=aperm(otheraccounts_al,c("REF_AREA","REF_SECTOR","COUNTERPART_SECTOR","ACCOUNTING_ENTRY","TIME"))

otheraccounts=otheraccounts_al[...A.]

dimnames(otheraccounts)$COUNTERPART_SECTOR = c(W0='S0' , W1='S2')[dimnames(otheraccounts)$COUNTERPART_SECTOR]
otheraccounts[.S2.S0.] =otheraccounts_al[.S1.W1.L.]
otheraccounts[.S2.S1.] =otheraccounts_al[.S1.W1.L.]
otheraccounts[.S1.S1.] = otheraccounts[.S1.S0.] -otheraccounts[.S1.S2.] 
otheraccounts[.S0.S1.] = otheraccounts[.S1.S1.] +otheraccounts[.S2.S1.] 
saveRDS(otheraccounts, file.path(data_dir, 'otheraccounts.rds'))
gc()

# ==============================================================================
# F6 - INSURANCE AND PENSIONS
# ==============================================================================

# --- ECB QSA ---
insurancepensions_al <- NULL
for (attempt in 1:3) {
  insurancepensions_al <- tryCatch(mds('ECB/QSA/Q.N..W0+W1...N.A+L.LE.F6._Z._Z.XDC._T.S.V.N._T'), error = function(e) NULL)
  if (!is.null(insurancepensions_al)) break
  Sys.sleep(60)
}
if (is.null(insurancepensions_al)) stop('ECB/QSA F6 download failed after 3 attempts')
saveRDS(insurancepensions_al, file.path(data_dir, 'insurancepensions_al.rds'))

# --- Eurostat BoP ---
bopf6q <- NULL
for (attempt in 1:3) {
  bopf6q <- tryCatch(mds('Estat/bop_iip6_q/Q.MIO_EUR.FA__O__F6..S1.A_LE+L_LE.WRL_REST.'), error = function(e) NULL)
  if (!is.null(bopf6q)) break
  Sys.sleep(60)
}
if (is.null(bopf6q)) stop('Estat bop_iip6_q F6 quarterly download failed after 3 attempts')

bopf6_a <- NULL
for (attempt in 1:3) {
  bopf6_a <- tryCatch(mds('Estat/bop_iip6_q/A.MIO_EUR.FA__O__F6..S1.A_LE+L_LE.WRL_REST.'), error = function(e) NULL)
  if (!is.null(bopf6_a)) break
  Sys.sleep(60)
}
if (is.null(bopf6_a)) stop('Estat bop_iip6_q F6 annual download failed after 3 attempts')
saveRDS(bopf6q, file.path(data_dir, 'bopf6q.rds'))

bopf6a=copy(bopf6_a); frequency(bopf6a)='Q'
saveRDS(bopf6a, file.path(data_dir, 'bopf6a.rds'))

# --- Counterpart sector processing ---
names(dimnames(insurancepensions_al)) =gsub("^COUNTER.*$","COUNTERPART_SECTOR",names(dimnames(insurancepensions_al)))
insurancepensions_al=aperm(insurancepensions_al,c("REF_AREA","REF_SECTOR","COUNTERPART_SECTOR","ACCOUNTING_ENTRY","TIME"))

insurancepensions=insurancepensions_al[...A.]

dimnames(insurancepensions)$COUNTERPART_SECTOR = c(W0='S0' , W1='S2')[dimnames(insurancepensions)$COUNTERPART_SECTOR]
insurancepensions[.S2.S0.] =insurancepensions_al[.S1.W1.L.]
insurancepensions[.S2.S1.] =insurancepensions_al[.S1.W1.L.]
insurancepensions[.S1.S1.] = insurancepensions[.S1.S0.] -insurancepensions[.S1.S2.] 
insurancepensions[.S0.S1.] = insurancepensions[.S1.S1.] +insurancepensions[.S2.S1.] 
saveRDS(insurancepensions, file.path(data_dir, 'insurancepensions.rds'))
gc()