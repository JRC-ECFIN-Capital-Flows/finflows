
##  1. ECB ILM (Internal Liquidity Management, monthly, counterpart U2):
##     A090000 net intra-Eurosystem claims       -> F2  assets      S121 vs euro area
##     L100000 intra-Eurosystem liabilities      -> F2  liabilities S121 vs euro area
##     A090500 net claims on banknote allocation -> F21 assets      S121 vs euro area
##     L100400 net liab  on banknote allocation  -> F21 liabilities S121 vs euro area
##     Stocks = last month of the quarter (FUN = end). EUR filled from Z01, then Z06.
##    
##  2. F21 vs EA20 = 0 for non-euro-area EU central banks (Erza's list), from 1998q4 to the quarter before EA21 starts.
##  3. F2M vs euro area as residual = F2 - F21; where F2 <= 0, F21 and F2M = F2.
##  4. F21 vs WRL_REST = F21 vs euro area; F2M vs WRL_REST = F2 - F21 (assets and liabilities).
##  5. _T/_O residuals vs WRL_REST with zerofiller, only inside a reported IIP (no zeros where nothing is reported).
##  6. S12Q F2/F21/F2M liabilities vs WRL_REST = 0 (onlyna).

##
## Euro area composition dates 
##  EA11 1999q1, EA12 2001q1, EA13 2007q1, EA15 2008q1, EA16 2009q1, EA17 2011q1,
##  EA18 2014q1, EA19 2015q1, EA20 2023q1, EA21 2026q1

library(MD3)
library(MDstats)
library(data.table)

data_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

aa <- readRDS(file.path(data_dir, 'aa_iip_ivf.rds')); gc()
ll <- readRDS(file.path(data_dir, 'll_iip_ivf.rds')); gc()

stopifnot(identical(names(dimnames(aa)),
                    c('INSTR', 'REF_AREA', 'REF_SECTOR', 'COUNTERPART_SECTOR', 'STO', 'FUNCTIONAL_CAT', 'TIME', 'COUNTERPART_AREA')))
stopifnot(identical(names(dimnames(ll)),
                    c('INSTR', 'COUNTERPART_AREA', 'COUNTERPART_SECTOR', 'REF_SECTOR', 'STO', 'FUNCTIONAL_CAT', 'TIME', 'REF_AREA')))

## euro area compositions
ea_start <- data.table(code  = c('EA11', 'EA12', 'EA13', 'EA15', 'EA16', 'EA17', 'EA18', 'EA19', 'EA20', 'EA21'),
                       start = c('1999q1', '2001q1', '2007q1', '2008q1', '2009q1', '2011q1', '2014q1', '2015q1', '2023q1', '2026q1'))

## helpers: integer index of a 'YYYYqN' quarter, and quarter as character
qidx <- function(x) as.integer(substr(x, 1, 4)) * 4L + as.integer(substr(x, 6, 6))
qchr <- function(x) sprintf('%sq%s', substr(x, 1, 4), substr(x, 6, 6))

## helper: NA -> 0 (for the residuals)
zerofiller <- function(x, fillscalar = 0) {
  temp <- copy(x)
  temp[onlyna = TRUE] <- fillscalar
  temp
}

aa_time <- qchr(dimnames(aa)$TIME)

#####################################################################################################
########### 1. ILM: F2 and F21 of S121 vs euro area
#####################################################################################################

## F2 liabilities vs euro area: _T = _O (IIP) where _T is missing, before writing the ILM
ea_cpt_ll0 <- paste(intersect(c(ea_start$code, 'U2'), dimnames(ll)$COUNTERPART_AREA), collapse = '+')
ll[paste0('F2.', ea_cpt_ll0, '.S1.S121.LE._T..'), onlyna = TRUE] <- ll[paste0('F2.', ea_cpt_ll0, '.S1.S121.LE._O..')]

## reporter-quarters with a reported IIP: F2 _O vs WRL_REST observed (used by the ILM fill and by the residuals)
iip_ok <- as.data.table(aa['F2..S121.S1.LE._O..WRL_REST'], .simple = TRUE)
iip_ok <- unique(iip_ok[, .(REF_AREA, TIME = qchr(TIME))])

## ILM download (data from 2016m06)
ncbcash <- try(mds('ECB/ILM/M..N.A090500+A090400+A090000+L100000+L100300+L100400.U2.EUR+Z01+Z06'))
if (inherits(ncbcash, 'try-error')) warning('ECB/ILM not downloaded: F2/F21 of S121 vs euro area not filled')

if (!inherits(ncbcash, 'try-error')) {
  
  stopifnot(identical(names(dimnames(ncbcash)), c('REF_AREA', 'BS_ITEM', 'CURRENCY_TRANS', 'TIME')))
  
  ncbcash[..EUR., onlyna = TRUE] <- ncbcash[..Z01.]
  ncbcash[..EUR., onlyna = TRUE] <- ncbcash[..Z06.]
  ncbq <- aggregate(ncbcash[..EUR.], 'Q', FUN = end)
  
  ## reporter x item x quarter table, quarter as character, cut to aa's TIME
  ilm <- as.data.table(ncbq, .simple = TRUE)
  ilm <- ilm[, .(REF_AREA, BS_ITEM, TIME = qchr(TIME), obs_value)]
  ilm <- ilm[TIME %in% aa_time]
  
  ## counterpart: EAxx of the period and, in addition, U2 with its original name
  ilm[, EAXX := ea_start$code[findInterval(qidx(TIME), qidx(ea_start$start))]]
  ilm <- rbindlist(list(copy(ilm)[, COUNTERPART_AREA := EAXX],
                        copy(ilm)[, COUNTERPART_AREA := 'U2']))
  ilm[, EAXX := NULL]
  
  f2a  <- ilm[BS_ITEM == 'A090000'][iip_ok, on = .(REF_AREA, TIME), nomatch = NULL]
  f2l  <- ilm[BS_ITEM == 'L100000'][iip_ok, on = .(REF_AREA, TIME), nomatch = NULL]
  f21a <- ilm[BS_ITEM == 'A090500']
  f21l <- ilm[BS_ITEM == 'L100400']
  
  f2a  <- as.md3(f2a[,  .(REF_AREA, TIME, COUNTERPART_AREA, obs_value)])
  f2l  <- as.md3(f2l[,  .(REF_AREA, TIME, COUNTERPART_AREA, obs_value)])
  f21a <- as.md3(f21a[, .(REF_AREA, TIME, COUNTERPART_AREA, obs_value)])
  f21l <- as.md3(f21l[, .(REF_AREA, TIME, COUNTERPART_AREA, obs_value)])
  
  ## F2: only where missing; one write into _O and _T, as in the original script
  aa['F2..S121.S1.LE._O+_T..', usenames = TRUE, onlyna = TRUE] <- f2a
  ll['F2..S1.S121.LE._O+_T..', usenames = TRUE, onlyna = TRUE] <- f2l
  
  ## F21 (banknotes): overwrites, as in the original script
  aa['F21..S121.S1.LE._O+_T..', usenames = TRUE] <- f21a
  ll['F21..S1.S121.LE._O+_T..', usenames = TRUE] <- f21l
  
  rm(ncbcash, ncbq, ilm, f2a, f2l, f21a, f21l)
}

#####################################################################################################
########### 2. non-euro-area EU central banks: F21 vs euro area = 0
#####################################################################################################
## Erza's list, from 1998q4 (Stefano, 4 Nov 2026) to the quarter before EA21 starts (BG joins the euro area in 2026q1)
pre_ea21 <- paste0('1998q4:', tail(aa_time[qidx(aa_time) < qidx(ea_start[code == 'EA21', start])], 1))
aa[paste0('F21.BG+CZ+DK+HU+PL+RO+SE.S121.S1.LE._O.', pre_ea21, '.EA20'), onlyna = TRUE] <- 0
ll[paste0('F21.EA20.S1.S121.LE._O.', pre_ea21, '.BG+CZ+DK+HU+PL+RO+SE'), onlyna = TRUE] <- 0

#####################################################################################################
########### 3. F2M vs euro area as residual
#####################################################################################################
ea_cpt_aa <- paste(intersect(c(ea_start$code, 'U2'), dimnames(aa)$COUNTERPART_AREA), collapse = '+')
ea_cpt_ll <- paste(intersect(c(ea_start$code, 'U2'), dimnames(ll)$COUNTERPART_AREA), collapse = '+')

## assets: where F2 <= 0 (not NA), F21 and F2M = F2
temp <- aa[paste0('F2..S121.S1.LE._O+_T..', ea_cpt_aa), as = 'arr']
temp[temp > 0] <- NA
aa[paste0('F2M..S121.S1.LE._O+_T..', ea_cpt_aa), onlyna = TRUE] <-
  aa[paste0('F21..S121.S1.LE._O+_T..', ea_cpt_aa), onlyna = TRUE] <- temp
rm(temp)
aa[paste0('F2M..S121.S1.LE._O+_T..', ea_cpt_aa), onlyna = TRUE] <-
  aa[paste0('F2..S121.S1.LE._O+_T..', ea_cpt_aa)] - aa[paste0('F21..S121.S1.LE._O+_T..', ea_cpt_aa)]

## liabilities
temp <- ll[paste0('F2.', ea_cpt_ll, '.S1.S121.LE._O+_T..'), as = 'arr']
temp[temp > 0] <- NA
ll[paste0('F2M.', ea_cpt_ll, '.S1.S121.LE._O+_T..'), onlyna = TRUE] <-
  ll[paste0('F21.', ea_cpt_ll, '.S1.S121.LE._O+_T..'), onlyna = TRUE] <- temp
rm(temp)
ll[paste0('F2M.', ea_cpt_ll, '.S1.S121.LE._O+_T..'), onlyna = TRUE] <-
  ll[paste0('F2.', ea_cpt_ll, '.S1.S121.LE._O+_T..')] - ll[paste0('F21.', ea_cpt_ll, '.S1.S121.LE._O+_T..')]

ll[paste0('F21.', ea_cpt_ll, '.S1.S121.LE._T..'), onlyna = TRUE] <- ll[paste0('F21.', ea_cpt_ll, '.S1.S121.LE._O..')]
ll[paste0('F2M.', ea_cpt_ll, '.S1.S121.LE._T..'), onlyna = TRUE] <- ll[paste0('F2M.', ea_cpt_ll, '.S1.S121.LE._O..')]

#####################################################################################################
########### 4. central banks' banknotes vs WRL_REST = vs euro area
#####################################################################################################
## U2 (changing composition) covers every period; EA20 carries the zeros of block 2
aa[F21..S121.S1.LE._O..WRL_REST, onlyna = TRUE] <- aa[F21..S121.S1.LE._O..U2]
aa[F21..S121.S1.LE._O..WRL_REST, onlyna = TRUE] <- aa[F21..S121.S1.LE._O..EA20]
aa[F2M..S121.S1.LE._O..WRL_REST, onlyna = TRUE] <- aa[F2..S121.S1.LE._O..WRL_REST] - aa[F21..S121.S1.LE._O..WRL_REST]
## liabilities, same rule (Stefano, 4 Nov 2026)
ll[F21.WRL_REST.S1.S121.LE._O.., onlyna = TRUE] <- ll[F21.U2.S1.S121.LE._O..]
ll[F21.WRL_REST.S1.S121.LE._O.., onlyna = TRUE] <- ll[F21.EA20.S1.S121.LE._O..]
ll[F2M.WRL_REST.S1.S121.LE._O.., onlyna = TRUE] <- ll[F2.WRL_REST.S1.S121.LE._O..] - ll[F21.WRL_REST.S1.S121.LE._O..]

#####################################################################################################
########### 5. residuals vs WRL_REST
#####################################################################################################
## zeros only inside a reported IIP (Stefano, 4 Nov 2026): assets, _R = 0 where _O exists
aa[F2..S121.S1.LE._T..WRL_REST, onlyna = TRUE] <- aa[F2..S121.S1.LE._O..WRL_REST] + zerofiller(aa[F2..S121.S1.LE._R..WRL_REST])
## liabilities, _O = _T (0 where _T is missing), cut to the reporter-quarters with a reported IIP
res_f2 <- as.data.table(zerofiller(ll[F2.WRL_REST.S1.S121.LE._T..]), .simple = TRUE)
res_f2 <- res_f2[, .(REF_AREA, TIME = qchr(TIME), obs_value)][iip_ok, on = .(REF_AREA, TIME), nomatch = NULL]
ll['F2.WRL_REST.S1.S121.LE._O..', usenames = TRUE, onlyna = TRUE] <- as.md3(res_f2)
res_f2m <- as.data.table(zerofiller(ll[F2M.WRL_REST.S1.S121.LE._T..]), .simple = TRUE)
res_f2m <- res_f2m[, .(REF_AREA, TIME = qchr(TIME), obs_value)][iip_ok, on = .(REF_AREA, TIME), nomatch = NULL]
ll['F2M.WRL_REST.S1.S121.LE._O..', usenames = TRUE, onlyna = TRUE] <- as.md3(res_f2m)
rm(res_f2, res_f2m)

aa[paste0('F2..S121.S1.LE._T..',  ea_cpt_aa), onlyna = TRUE] <- aa[paste0('F2..S121.S1.LE._O..',  ea_cpt_aa)]
aa[paste0('F21..S121.S1.LE._T..', ea_cpt_aa), onlyna = TRUE] <- aa[paste0('F21..S121.S1.LE._O..', ea_cpt_aa)]
aa[paste0('F2M..S121.S1.LE._T..', ea_cpt_aa), onlyna = TRUE] <- aa[paste0('F2M..S121.S1.LE._O..', ea_cpt_aa)]

aa['F2..S121.S1.LE._T..WRL_REST',  onlyna = TRUE] <- aa['F2..S121.S1.LE._O..WRL_REST']
aa['F21..S121.S1.LE._T..WRL_REST', onlyna = TRUE] <- aa['F21..S121.S1.LE._O..WRL_REST']
aa['F2M..S121.S1.LE._T..WRL_REST', onlyna = TRUE] <- aa['F2M..S121.S1.LE._O..WRL_REST']

#####################################################################################################
########### 6. S12Q F2/F21/F2M liabilities vs WRL_REST = 0
#####################################################################################################
ll[F2.WRL_REST.S1.S12Q.LE._O.., onlyna = TRUE]  <- 0
ll[F2.WRL_REST.S1.S12Q.LE._T.., onlyna = TRUE]  <- 0
ll[F21.WRL_REST.S1.S12Q.LE._O.., onlyna = TRUE] <- 0
ll[F21.WRL_REST.S1.S12Q.LE._T.., onlyna = TRUE] <- 0
ll[F2M.WRL_REST.S1.S12Q.LE._O.., onlyna = TRUE] <- 0
ll[F2M.WRL_REST.S1.S12Q.LE._T.., onlyna = TRUE] <- 0



#####################################################################################################
########### TO DO 
#####################################################################################################
## fill all F2M vs EA for S11, S1M, S13 (objective 1 for the other sectors)
# aa["F2.AT:GR.S11.S1.LE._O.2024q4.EA20"]
# aa["F2M.AT:GR.S11.S1.LE._O.2024q4.EA20"]
# ll[F2M.AT:GR.S11.S12T.LE._O.2024q4.EA20]
# aa["F2M.AT:GR.S1M.S1.LE._O.2024q4.EA20"]
# ll[F2M.AT:GR.S1M.S12T.LE._O.2022q4.EA20]
# aa["F2M.AT:GR.S13.S1.LE._O.2024q4.EA20"]
# ll[F2M.AT:GR.S13.S12T.LE._O.2022q4.EA20]
## check counterpart statistics - already adjusted for the wrong allocation of assets/liab vis-a-vis S2
## see 007_load_counterpart_info; asset holdings F21 of the domestic economy vis-a-vis RoW
# a1=readRDS(file.path(data_dir, "cpa_new.rds")); gc()
# a1[STK.S2..F21.ASS..2024]
# a1[STK.S2..F21.LIAB..2024]
# a2 <- a1["......1999:"]
## basic assumption for liabilities in F2 F21 F2M: S12Q+S12O+S11+S1M = 0 (only S12Q implemented, block 6)
## Interpolate
## objective 2: fill all F3 vs EA for all S121
# aa["F3.AT:GR.S121.S1.LE._P.2024Q4.EA20+WRL_REST"]
# aa["F3.AT:GR.S121.S1.LE._T.2024Q4.W2"]
## liabilities - to discuss: set on 0, if _T is 0 for WRL_REST
# ll["F3.EA20.S1.S121.LE._T+_P.2024Q4.BE+DE+EE+IE+GR+ES+FR+HR+IT+CY+LV+LT+LU+MT+NL+AT+PT+SI+SK+FI"]
# ll["F3.WRL_REST.S1.S121.LE._T+_P.2024Q4.BE+DE+EE+IE+GR+ES+FR+HR+IT+CY+LV+LT+LU+MT+NL+AT+PT+SI+SK+FI"]
## new FINST vis-a-vis EA for intra-Eurosystem claims and TARGET2 (never created)
# ncbf2[intraclaims..A_LE.] = ncbq[.A090000.]
# ncbf2[intraclaims..L_LE.] = ncbq[.L100000.]
# ncbf2[T2..A_LE.] = ncbq[.A090400.]
# ncbf2[T2..L_LE.] = ncbq[.L100300.]

#####################################################################################################
########### save
#####################################################################################################
saveRDS(aa, file.path(data_dir, 'aa_iip_ilm.rds'))
saveRDS(ll, file.path(data_dir, 'll_iip_ilm.rds'))
saveRDS(aa, file.path(data_dir, 'vintages', paste0('aa_iip_ilm_', format(Sys.time(), '%F'), '_.rds')))
saveRDS(ll, file.path(data_dir, 'vintages', paste0('ll_iip_ilm_', format(Sys.time(), '%F'), '_.rds')))