######################### F51M TREATMENT  #########################
# Fills F51M (unlisted shares and other equity) in the aall matrix using IIP data and
# economic assumptions. Runs after 013_fill_international_equity_positions.R.
# Sources: domestic/F51M_IT.R, domestic/interpolate_f51m.R, domestic/F51M_balancing.R.
# Residual identities are written on _T and _S only; _D, _P, _O come from sources only.
# The intra-sector diagonal exists on Q4 only (NASA, annual): no quarterly interpolation of the diagonal,
# and the LP balancing runs on the Q4 periods only.
# Closure rules of the domestic who-to-whom matrix, before the LP:
#   S12O row  : S12O.S11 from S12.S11 where observed, otherwise the S11 column residual; S12O.S12T is the S12O row residual
#   S12T column: S1M.S12T (cooperative banks' capital held by households) is the column residual
#   S12Q row  : S12Q.S12O is the row residual
#   zeros (as hypotheses, onlyna): S121.S12T, S12Q.S12T, S13.S12T, S124.S12T, S13.S12Q, S124.S12O, S124.S12Q
# The component sums F51 = F511 + F51M and F5 = F51 + F52 are repeated at the end of the script (17 Nov 2026):
# the first pass (COMPONENT SUMS) runs before the F51M counterparts are filled, so it left F51 and F5 without
# counterpart sectors wherever F51M is written below. Both pieces must be there, existing cells are not touched.
# TO DO: cells with one piece only are left empty and are to be assessed case by case. Empty cells at the end of
#   this script, stocks, _T (aall_f51m of 16 Nov 2026): F51 119,747 with both pieces, 367,824 with F511 only,
#   397,764 with F51M only; F5 134,778 with both pieces, 4,824 with F51 and no F52 (on _D 2,718 and 32,975).
#   The rule for F5 depends on the one chosen for F51.

library(MDstats)
library(MD3)
library(data.table)

data_dir   <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'
script_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/finflows/routines'
static_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/static'

zerofiller=function(x, fillscalar=0){
  temp=copy(x)
  temp[onlyna=TRUE]=fillscalar
  temp
}

### LOAD
aall=readRDS(file.path(data_dir, 'intermediate_domestic_data_files/aall_equity_bilateral_imf_gov.rds'))
aall["F51M+F512+F519....LE.."][which(aall["F51M+F512+F519....LE.."]<0)] <- 0
aall["F51M+F512+F519....LE.."][which(aall["F51M+F512+F519....LE.."]==Inf)] <- NA
gc()

aall[F5....LE._D.,onlyna=TRUE]=aall[F51....LE._D.]+zerofiller(aall[F52....LE._D.])
aall[F5+F51+F51M+F511+F512+F519..S1.S2.LE._D.,onlyna=TRUE]<-aall[F5+F51+F51M+F511+F512+F519..S1.S0.LE._D.]

### STRAIGHTFORWARD FILLINGS
aall["F512..S2.S2.._T."]=0
aall["F512..S0.S2.._T."]<-aall["F512..S1.S2.._T."]

aall["F519..S2.S2.._T."]=0
aall["F519..S0.S2.._T."]<-aall["F519..S1.S2.._T."]

aall["F51M..S2.S2.._D."]=0
aall["F51M..S2.S0.._D."]<-aall["F51M..S2.S1.._D."]
aall["F51M..S0.S2.._D."]<-aall["F51M..S1.S2.._D."]

### CENTRAL BANK HOLDINGS OF ECB CAPITAL (source https://www.ecb.europa.eu/ecb/orga/capital/html/index.en.html )
# only the periods already in aall: the ECB capital series runs to the end of its source sheet, and an MD3
# assignment would otherwise create the missing periods in aall
ecb_capital_md3=readRDS(file.path(data_dir, 'ecb_capital_md3.rds'))
# country codes to the codes of aall (23 Nov 2026, decided by Stefano): the object carries UK, aall has GB
dimnames(ecb_capital_md3)$REF_AREA = ccode(dimnames(ecb_capital_md3)$REF_AREA, 2, 'iso2m', leaveifNA=TRUE)
ecb_time = dimnames(ecb_capital_md3)$TIME
ecb_time = sprintf("%sq%s", substr(ecb_time, 1, 4), substr(ecb_time, 6, 6))
aall_time = dimnames(aall)$TIME
aall_time = sprintf("%sq%s", substr(aall_time, 1, 4), substr(aall_time, 6, 6))
ecb_capital_md3 = ecb_capital_md3[paste0(".", paste(intersect(ecb_time, aall_time), collapse = "+"))]
aall[F519..S121.S2.LE._O.,onlyna=TRUE]<-ecb_capital_md3
rm(ecb_time, aall_time)
gc()

### PARTIAL SUMS _S: _T when available, otherwise sum of _D, _P, _O (NA if all three are NA)
aall=unflag(aall)
aall_S=as.data.table(aall,.simple=TRUE)
gc()
aallcast=dcast(aall_S, ... ~ FUNCTIONAL_CAT, id.vars=1:8, value.var = 'obs_value')
gc()

components <- aallcast[, c('_D','_P','_O')]
all_na <- rowSums(is.na(components)) == ncol(components)
sum_components <- rowSums(components, na.rm=TRUE)
sum_components[all_na] <- NA_real_

aallcast[['_S']] <- ifelse(
  !is.na(aallcast[['_T']]),
  aallcast[['_T']],
  sum_components
)
gc()

aallcast2=copy(aallcast[,intersect(c(colnames(aall_S),'_S'),colnames(aallcast)),with=FALSE])
colnames(aallcast2)[NCOL(aallcast2)]='obs_value'
aallcast2[,FUNCTIONAL_CAT:='_S']
aall_S=rbind(aall_S,aallcast2,fill=TRUE)
gc()
aall=as.md3(aall_S)
rm(aall_S, aallcast, aallcast2, components, all_na, sum_components)
gc()

# direct investment is cross-border by definition: zero on _D for the domestic total (S1 vs S1).
# Written AFTER the _S block (moved 14 Nov 2026): before it, this zero became _S wherever _T was missing,
# and 017 (_T <- _S, onlyna) turned it into a zero on _T for every reporter, instrument and period without
# a source _T (check_domestic_s1s1_zeros.R: EA18, EA19, EA20, IT, the U codes). Now a missing _T stays NA.
aall["..S1.S1.._D."]<-0

### COMPONENT SUMS
aall[F51M....LE..,onlyna=TRUE]=aall[F512....LE..]+aall[F519....LE..]
aall[F51....LE..,onlyna=TRUE]=aall[F511....LE..]+aall[F51M....LE..]

### ASSETS VIS-A-VIS THE REST OF THE WORLD (counterpart S2): IIP EUROSTAT IS THE PRIMARY SOURCE
# QSA writes zeros where the position is not available; the whole S2 counterpart column is wiped of its zeros
# and refilled from IIP (A_LE) in cascade: country quarterly, country annual, EA quarterly, EA annual.

# Country-level IIP (quarterly and annual), prepared in 012_row_equity_processing.R
bopf51ma = readRDS(file.path(data_dir, 'bopf51ma.rds'))
bopf51mq = readRDS(file.path(data_dir, 'bopf51mq.rds'))
names(dimnames(bopf51ma))[1] = names(dimnames(bopf51mq))[1] = 'REF_AREA'
names(dimnames(bopf51mq))[2] = 'REF_SECTOR'
names(dimnames(bopf51ma))[2] = 'REF_SECTOR'
# Eurostat country codes to the codes of aall (23 Nov 2026, decided by Stefano): EL to GR and UK to GB, so that Greece
# and the United Kingdom are one reporter each in aall (until today the IIP entered under EL and UK, while the LP
# below balances GR). A code ccode does not know keeps its name (leaveifNA)
dimnames(bopf51ma)$REF_AREA = ccode(dimnames(bopf51ma)$REF_AREA, 2, 'iso2m', leaveifNA=TRUE)
dimnames(bopf51mq)$REF_AREA = ccode(dimnames(bopf51mq)$REF_AREA, 2, 'iso2m', leaveifNA=TRUE)

# Euro area aggregates IIP (bop_eu6_q, loaded in 010_load_international_equity_positions.R)
# geo = EAxx, partner = EXT_EAxx, sector10 open, ASS, NSA, F51M direct + F519 other (F512 portfolio not in this dataset)
bop_iip_eu = readRDS(file.path(data_dir, 'bop_iip_eu.rds'))
ea_time = dimnames(bop_iip_eu)$TIME
ea_time_q = paste(ea_time[grepl("q", ea_time)], collapse = "+")
ea_time_y = paste(ea_time[!grepl("q", ea_time)], collapse = "+")
euroaggregates_q = bop_iip_eu[paste0("EA19+EA20+EA21.EXT_EA19+EXT_EA20+EXT_EA21.S1..ASS.NSA.FA__D__F51M+FA__O__F519.", ea_time_q)]
euroaggregates_y = bop_iip_eu[paste0("EA19+EA20+EA21.EXT_EA19+EXT_EA20+EXT_EA21.S1..ASS.NSA.FA__D__F51M+FA__O__F519.", ea_time_y)]
frequency(euroaggregates_y) = 'Q'

# Keep only the diagonal pairs (EA19+EXT_EA19, ...), rename geo->REF_AREA and sector10->REF_SECTOR, drop partner
to_aall_dims = function(x){
  dt = as.data.table(x, .simple=TRUE)
  dt = dt[(geo == "EA19" & partner == "EXT_EA19") |
            (geo == "EA20" & partner == "EXT_EA20") |
            (geo == "EA21" & partner == "EXT_EA21")]
  dt[, partner := NULL]
  setnames(dt, c("geo", "sector10"), c("REF_AREA", "REF_SECTOR"))
  as.md3(dt)
}
ea_q = to_aall_dims(euroaggregates_q)
ea_y = to_aall_dims(euroaggregates_y)
rm(bop_iip_eu, ea_time, ea_time_q, ea_time_y, euroaggregates_q, euroaggregates_y)
gc()

# Zeros in the S2 counterpart column become NA
s2row = aall["F51M...S2.LE._T+_S."]
s2row[which(s2row == 0)] <- NA
aall["F51M...S2.LE._T+_S."] = s2row
rm(s2row)

# (a) country quarterly
aall["F51M...S2.LE._T.", onlyna=TRUE] = bopf51mq["..A_LE.FA__D__F51M.1998q4:"] + zerofiller(bopf51mq["..A_LE.FA__O__F519.1998q4:"]) + zerofiller(bopf51mq["..A_LE.FA__P__F512.1998q4:"])
aall["F51M...S2.LE._S.", onlyna=TRUE] = bopf51mq["..A_LE.FA__D__F51M.1998q4:"] + zerofiller(bopf51mq["..A_LE.FA__O__F519.1998q4:"]) + zerofiller(bopf51mq["..A_LE.FA__P__F512.1998q4:"])
# (b) country annual
aall["F51M...S2.LE._T.", onlyna=TRUE] = bopf51ma["..A_LE.FA__D__F51M.1998q4:"] + zerofiller(bopf51ma["..A_LE.FA__O__F519.1998q4:"]) + zerofiller(bopf51ma["..A_LE.FA__P__F512.1998q4:"])
aall["F51M...S2.LE._S.", onlyna=TRUE] = bopf51ma["..A_LE.FA__D__F51M.1998q4:"] + zerofiller(bopf51ma["..A_LE.FA__O__F519.1998q4:"]) + zerofiller(bopf51ma["..A_LE.FA__P__F512.1998q4:"])
# (c) EA quarterly
aall["F51M...S2.LE._T.", onlyna=TRUE] = ea_q["..FA__D__F51M."] + zerofiller(ea_q["..FA__O__F519."])
aall["F51M...S2.LE._S.", onlyna=TRUE] = ea_q["..FA__D__F51M."] + zerofiller(ea_q["..FA__O__F519."])
# (d) EA annual
aall["F51M...S2.LE._T.", onlyna=TRUE] = ea_y["..FA__D__F51M."] + zerofiller(ea_y["..FA__O__F519."])
aall["F51M...S2.LE._S.", onlyna=TRUE] = ea_y["..FA__D__F51M."] + zerofiller(ea_y["..FA__O__F519."])

### LIABILITIES VIS-A-VIS THE REST OF THE WORLD (holder S2): QSA where available, IIP (L_LE) fills the gaps
# country quarterly, then country annual, all sectors
bopf51mq_liab = copy(bopf51mq)
bopf51ma_liab = copy(bopf51ma)
names(dimnames(bopf51mq_liab))[2] = 'COUNTERPART_SECTOR'
names(dimnames(bopf51ma_liab))[2] = 'COUNTERPART_SECTOR'
aall["F51M..S2..LE._T.", onlyna=TRUE] = bopf51mq_liab["..L_LE.FA__D__F51M.1998q4:"] + zerofiller(bopf51mq_liab["..L_LE.FA__O__F519.1998q4:"]) + zerofiller(bopf51mq_liab["..L_LE.FA__P__F512.1998q4:"])
aall["F51M..S2..LE._T.", onlyna=TRUE] = bopf51ma_liab["..L_LE.FA__D__F51M.1998q4:"] + zerofiller(bopf51ma_liab["..L_LE.FA__O__F519.1998q4:"]) + zerofiller(bopf51ma_liab["..L_LE.FA__P__F512.1998q4:"])
rm(bopf51mq_liab, bopf51ma_liab)

### S12Q LIABILITIES VIS-A-VIS THE REST OF THE WORLD (dedicated IIP query, loaded in 010)
# F51M = direct F51M + other F519 + portfolio F512
s12q_foreign_liab = readRDS(file.path(data_dir, 's12q_foreign_liab.rds'))
s12q_foreign_liab[..F51M.] <- s12q_foreign_liab[..FA__D__F51M.] + zerofiller(s12q_foreign_liab[..FA__O__F519.]) + zerofiller(s12q_foreign_liab[..FA__P__F512.])
names(dimnames(s12q_foreign_liab))[names(dimnames(s12q_foreign_liab)) == 'geo'] = 'REF_AREA'
# EL to GR, as for the IIP objects above (23 Nov 2026)
dimnames(s12q_foreign_liab)$REF_AREA = ccode(dimnames(s12q_foreign_liab)$REF_AREA, 2, 'iso2m', leaveifNA=TRUE)
names(dimnames(s12q_foreign_liab))[names(dimnames(s12q_foreign_liab)) == 'partner'] = 'COUNTERPART_AREA'
names(dimnames(s12q_foreign_liab))[names(dimnames(s12q_foreign_liab)) == 'bop_item'] = 'INSTR'

aall[F51M.EA20.S2.S12Q.LE._T., onlyna=TRUE]<-s12q_foreign_liab[EA20.EXT_EA20.F51M.]
aall[F51M..S2.S12Q.LE._T., onlyna=TRUE]<-s12q_foreign_liab[.WRL_REST.F51M.]
rm(s12q_foreign_liab)

# _S of the S2 holder row realigned to _T where _T is now available
s2_S = aall["F51M..S2..LE._S."]
s2_T = aall["F51M..S2..LE._T."]
ix = which(!is.na(s2_T))
s2_S[ix] = s2_T[ix]
aall["F51M..S2..LE._S."] = s2_S
rm(s2_S, s2_T, ix)

# S12K liabilities held abroad as the sum of its components
aall["F51M..S2.S12K.LE._T+_S.", onlyna=TRUE]<-aall["F51M..S2.S12T.LE._T+_S."]+aall["F51M..S2.S121.LE._T+_S."]

### INTERPOLATION OF ANNUAL S1 / S2 SPLITS (after the IIP fills, so annual values are in aall)
interpol_assets <- aall["F51M..S121+S12Q+S124.S1+S2+S0.LE._T."]
interpol_liab <- aall["F51M..S1+S2+S0.S121+S12Q+S124+S1M.LE._T."]

source(file.path(script_dir, "domestic/interpolate_f51m.R"))

aall["F51M..S121+S12Q+S124.S1+S2+S0.LE._T.", onlyna=TRUE]<-result$assets
aall["F51M..S1+S2+S0.S121+S12Q+S124+S1M.LE._T.", onlyna=TRUE]<-result$liabilities
rm(interpol_assets, interpol_liab, result)

### INTRA-SECTOR POSITIONS (DIAGONAL): IMPUTATION WHERE NOT COMPILED, Q4 ONLY
# The diagonal Sx.Sx comes from NASA (annual, on Q4 only) via 007, which leaves it NA where the sub-sector
# consolidation is not compiled. Here, as an explicit starting value for the LP, on the Q4 periods:
#  (A) a country with compiled years for a cell: the share Sx.Sx / S0.Sx (intra-sector holdings over the equity
#      issued by the sector) of its first three compiled Q4s is back-cast to the earlier Q4s
#  (B) a country that never compiled a cell: the median share of the EU countries with an observed diagonal in
#      the same year (at least 10 of them) is applied to its S0.Sx
# No quarterly interpolation: the diagonal stays on Q4, like its source. _S is realigned to _T on the diagonal.
sub_sectors = c("S1M", "S11", "S13", "S121", "S12T", "S124", "S12Q", "S12O")
subs = paste(sub_sectors, collapse = "+")
eu_peers = c("BE","BG","CZ","DK","DE","EE","IE","GR","EL","ES","FR","HR","IT","CY","LV","LT","LU","HU","MT","NL","AT","PL","PT","RO","SI","SK","FI","SE")

# as.data.table returns observed cells only: the full country x sector x Q4 grid is built explicitly
qt = dimnames(aall)$TIME
qt = qt[grepl("q", qt)]
qlab = sprintf("%sq%s", substr(qt, 1, 4), substr(qt, 6, 6))
q4lab = qlab[grepl("q4", qlab)]
grid = CJ(REF_AREA = dimnames(aall)$REF_AREA, SEC = sub_sectors, TIME = q4lab)
grid[, yr := as.integer(substr(TIME, 1, 4))]

obs = as.data.table(aall[paste0("F51M..", subs, ".", subs, ".LE._T.")], .simple = TRUE)
obs = obs[REF_SECTOR == COUNTERPART_SECTOR, .(REF_AREA, SEC = REF_SECTOR, TIME = as.character(TIME), diag = obs_value)]
tot = as.data.table(aall[paste0("F51M..S0.", subs, ".LE._T.")], .simple = TRUE)
tot = tot[, .(REF_AREA, SEC = COUNTERPART_SECTOR, TIME = as.character(TIME), tot = obs_value)]
ann = merge(grid, obs, by = c("REF_AREA", "SEC", "TIME"), all.x = TRUE)
ann = merge(ann, tot, by = c("REF_AREA", "SEC", "TIME"), all.x = TRUE)

# shares where the diagonal is observed
ann[, share := fifelse(!is.na(diag) & !is.na(tot) & tot > 0, diag / tot, NA_real_)]

# (A) own share from the first three compiled Q4s, back-cast to the earlier Q4s
own = ann[!is.na(share)][order(REF_AREA, SEC, yr)][, .(first_yr = min(yr), own_share = mean(head(share, 3))), by = .(REF_AREA, SEC)]
ann = merge(ann, own, by = c("REF_AREA", "SEC"), all.x = TRUE)
ann[is.na(diag) & !is.na(own_share) & yr < first_yr & !is.na(tot), diag_imp := own_share * tot]

# (B) peer median share by sector and year (EU countries with an observed diagonal, at least 10), for series never compiled
peer = ann[REF_AREA %in% eu_peers & !is.na(share), .(peer_share = median(share), n_peer = .N), by = .(SEC, yr)]
ann = merge(ann, peer, by = c("SEC", "yr"), all.x = TRUE)
ann[is.na(diag) & is.na(own_share) & n_peer >= 10 & !is.na(tot), diag_imp := peer_share * tot]

imp = ann[!is.na(diag_imp), .(REF_AREA, REF_SECTOR = SEC, COUNTERPART_SECTOR = SEC, TIME, obs_value = diag_imp)]
aall[paste0("F51M..", subs, ".", subs, ".LE._T."), usenames = TRUE, onlyna = TRUE] <- as.md3(imp)

# _S realigned to _T on the diagonal
diag_T = as.data.table(aall[paste0("F51M..", subs, ".", subs, ".LE._T.")], .simple = TRUE)
diag_T = diag_T[REF_SECTOR == COUNTERPART_SECTOR, .(REF_AREA, REF_SECTOR, COUNTERPART_SECTOR, TIME = as.character(TIME), obs_value)]
aall[paste0("F51M..", subs, ".", subs, ".LE._S."), usenames = TRUE] <- as.md3(diag_T)

rm(subs, eu_peers, qt, qlab, q4lab, grid, obs, tot, ann, own, peer, imp, diag_T)

### DOMESTIC COUNTERPART (S1) AS RESIDUAL: S1 = S0 - S2, both sides
# 26 Nov 2026 (decided by Stefano): for the COUNTRIES the cell "whole economy towards whole economy" (S1 towards S1) is
# no longer written by this residual, on any quarter. 007_NASA_fill_intrasector.R writes it at year-end from the
# Eurostat annual accounts (unconsolidated minus consolidated), and that figure is the valid one: on the instruments
# where the matrix already holds the cell from an earlier source (F2M, F3, F4, F511, F52) the same formula gives the
# value of that source at every year-end in almost every country (check_domestic_007_009_origin.R, 26 Nov 2026: FR
# 28 year-ends of 28, SE 28 of 28, DE 27 of 27; not IE, in part SK and CZ). The residual written here on the other
# quarters used a rest of the world from another source and made a jump at every year-end in several countries
# (FR, F5, 2024q3 to 2025q1: 13,040,867, 11,527,533, 12,962,618; SE, rest of the world 837,142 against 1,271,845
# in the annual accounts). So the cell stays at year-end only, as 007 gives it, also on the year-ends where 007 has
# no value (decided by Stefano: no different filling). F51 and F5 of the same cell follow, since their sums at the
# end of this script need F51M. A country is a two-letter code other than EA. Every other reporter (EA18, EA19, EA20,
# EA21, EU27, the ECB area codes) is written as before: for EA20 and EA21 this residual is the rule on every
# quarter (decision of 25 Nov 2026, see 007). Every other cell of the two lines is written as before.
res_cp = as.data.table(aall["F51M...S0.LE._T+_S."]-aall["F51M...S2.LE._T+_S."], .simple = TRUE)
stopifnot(all(c('REF_AREA', 'REF_SECTOR', 'FUNCTIONAL_CAT', 'TIME', 'obs_value') %in% names(res_cp)))
res_cp = res_cp[!is.na(obs_value) & !(REF_SECTOR == 'S1' & grepl('^[A-Z]{2}$', REF_AREA) & REF_AREA != 'EA'),
                .(REF_AREA, REF_SECTOR, FUNCTIONAL_CAT, TIME = as.character(TIME), obs_value)]
aall["F51M...S1.LE._T+_S.", usenames = TRUE, onlyna = TRUE] <- as.md3(res_cp)
res_ref = as.data.table(aall["F51M..S0..LE._T+_S."]-aall["F51M..S2..LE._T+_S."], .simple = TRUE)
stopifnot(all(c('REF_AREA', 'COUNTERPART_SECTOR', 'FUNCTIONAL_CAT', 'TIME', 'obs_value') %in% names(res_ref)))
res_ref = res_ref[!is.na(obs_value) & !(COUNTERPART_SECTOR == 'S1' & grepl('^[A-Z]{2}$', REF_AREA) & REF_AREA != 'EA'),
                  .(REF_AREA, COUNTERPART_SECTOR, FUNCTIONAL_CAT, TIME = as.character(TIME), obs_value)]
aall["F51M..S1..LE._T+_S.", usenames = TRUE, onlyna = TRUE] <- as.md3(res_ref)
rm(res_cp, res_ref)

# where S2 exceeds S0 the domestic residual is set to zero (S2 is left as is)
aall["F51M...S1.LE._T+_S."][which(aall["F51M...S1.LE._T+_S."]<0)] <- 0
aall["F51M..S1..LE._T+_S."][which(aall["F51M..S1..LE._T+_S."]<0)] <- 0

aall["F51M..S12K.S1.LE._T+_S.", onlyna=TRUE]<-aall["F51M..S12T.S1.LE._T+_S."]+aall["F51M..S121.S1.LE._T+_S."]
aall["F51M..S12K.S2.LE._T+_S.", onlyna=TRUE]<-aall["F51M..S12K.S0.LE._T+_S."]-aall["F51M..S12K.S1.LE._T+_S."]

### HOUSEHOLD (S1M) LIABILITIES: households do not issue unlisted shares or other equity
aall["F51M...S1M.LE._T+_S.", onlyna=TRUE] <- 0

### MFI (S12T) HOLDINGS OF OFI (S12O) EQUITY
# listed shares of OFIs held by MFIs are held by banks only, not by the central bank
aall["F511..S12T.S12O.LE._T+_S.", onlyna=TRUE] <- aall["F511..S12K.S12O.LE._T+_S."]
# F51M as residual: F51 (total equity) - F511 (listed shares)
aall["F51M..S12T.S12O.LE._T+_S.", onlyna=TRUE] <- aall["F51..S12T.S12O.LE._T+_S."] - zerofiller(aall["F511..S12T.S12O.LE._T+_S."])
# MT has negative F51 so negative F51M as well
aall["F51M..S12T.S12O.LE._T+_S."][which(aall["F51M..S12T.S12O.LE._T+_S."]<0)] <- 0
# banks' holdings of insurers' equity (bancassurance): F51 is known, listed F511 is not yet sourced, F51M as residual
aall["F51M..S12T.S12Q.LE._T+_S.", onlyna=TRUE] <- aall["F51..S12T.S12Q.LE._T+_S."] - zerofiller(aall["F511..S12T.S12Q.LE._T+_S."])
aall["F51M..S12T.S12Q.LE._T+_S."][which(aall["F51M..S12T.S12Q.LE._T+_S."] < 0)] <- 0
# banks' holdings of government-issued equity: same rule
aall["F51M..S12T.S13.LE._T+_S.", onlyna=TRUE] <- aall["F51..S12T.S13.LE._T+_S."] - zerofiller(aall["F511..S12T.S13.LE._T+_S."])
aall["F51M..S12T.S13.LE._T+_S."][which(aall["F51M..S12T.S13.LE._T+_S."] < 0)] <- 0
# banks' holdings of NFC equity: same rule (listed part F511 from SHSS by sector, where available)
aall["F51M..S12T.S11.LE._T+_S.", onlyna=TRUE] <- aall["F51..S12T.S11.LE._T+_S."] - zerofiller(aall["F511..S12T.S11.LE._T+_S."])
aall["F51M..S12T.S11.LE._T+_S."][which(aall["F51M..S12T.S11.LE._T+_S."] < 0)] <- 0

### S12Q LIABILITIES: not held by S11, S124, S1M; S12O is the residual
aall["F51M..S11+S124+S1M.S12Q.LE._T+_S.", onlyna=TRUE] <- 0
# lower bound of S1.S12Q: the sum of the sectoral holdings already known
s1_s12q = aall["F51M..S1.S12Q.LE._T+_S."]
lb_s12q = aall["F51M..S12Q.S12Q.LE._T+_S."] + zerofiller(aall["F51M..S121.S12Q.LE._T+_S."]) +
  zerofiller(aall["F51M..S11.S12Q.LE._T+_S."]) + zerofiller(aall["F51M..S13.S12Q.LE._T+_S."]) + zerofiller(aall["F51M..S12T.S12Q.LE._T+_S."]) +
  zerofiller(aall["F51M..S124.S12Q.LE._T+_S."]) + zerofiller(aall["F51M..S1M.S12Q.LE._T+_S."]) + zerofiller(aall["F51M..S12O.S12Q.LE._T+_S."])
ix = which(s1_s12q < lb_s12q)
s1_s12q[ix] = lb_s12q[ix]
aall["F51M..S1.S12Q.LE._T+_S."] = s1_s12q
rm(s1_s12q, lb_s12q, ix)

aall["F51M..S12O.S12Q.LE._T+_S.", onlyna=TRUE] <- aall["F51M..S1.S12Q.LE._T+_S."] - aall["F51M..S12Q.S12Q.LE._T+_S."] - zerofiller(aall["F51M..S13.S12Q.LE._T+_S."]) -
  zerofiller(aall["F51M..S1M.S12Q.LE._T+_S."]) - zerofiller(aall["F51M..S11.S12Q.LE._T+_S."]) - zerofiller(aall["F51M..S121.S12Q.LE._T+_S."]) -
  zerofiller(aall["F51M..S12T.S12Q.LE._T+_S."]) - zerofiller(aall["F51M..S124.S12Q.LE._T+_S."])

### COUNTRY-SPECIFIC TREATMENTS, BEFORE THE RESIDUALS THAT WOULD OTHERWISE FILL THESE CELLS
# Italy: F51M of S12O vis-a-vis S12T from the Bank of Italy series on S12V
source(file.path(script_dir, "domestic/F51M_IT.R"))
# Germany: S12O does not hold F51M issued by S12T
aall["F51M.DE.S12O.S12T.LE._T+_S."] <- 0

### S12T ASSETS: only F51M issued by S12O, S11, S12T (S13 for some bad banks); S12O is the residual
aall["F51M..S12T.S12O.LE._T+_S.", onlyna=TRUE] = aall["F51M..S12T.S1.LE._T+_S."]  - aall["F51M..S12T.S12T.LE._T+_S."] - zerofiller(aall["F51M..S12T.S11.LE._T+_S."]) -
  zerofiller(aall["F51M..S12T.S13.LE._T+_S."]) - zerofiller(aall["F51M..S12T.S1M.LE._T+_S."]) - zerofiller(aall["F51M..S12T.S121.LE._T+_S."]) -
  zerofiller(aall["F51M..S12T.S124.LE._T+_S."]) - zerofiller(aall["F51M..S12T.S12Q.LE._T+_S."])

### S124 ASSETS: no bank, OFI or insurer equity (hypotheses); mainly S11, which is the residual
aall["F51M..S124.S12T+S12O+S12Q.LE._T+_S.", onlyna=TRUE] <- 0
aall["F51M..S124.S11.LE._T+_S.", onlyna=TRUE] = aall["F51M..S124.S1.LE._T+_S."]  - aall["F51M..S124.S124.LE._T+_S."] - zerofiller(aall["F51M..S124.S12T.LE._T+_S."]) -
  zerofiller(aall["F51M..S124.S13.LE._T+_S."]) - zerofiller(aall["F51M..S124.S1M.LE._T+_S."]) - zerofiller(aall["F51M..S124.S121.LE._T+_S."]) -
  zerofiller(aall["F51M..S124.S12O.LE._T+_S."]) - zerofiller(aall["F51M..S124.S12Q.LE._T+_S."])

### S124 LIABILITIES: F51M fund units are held by funds themselves and by other financial intermediaries (S12O, residual);
### banks, NFCs, households, insurers and government hold none
aall["F51M..S12T+S11+S1M+S12Q+S13.S124.LE._T+_S.", onlyna=TRUE] <- 0
aall["F51M..S12O.S124.LE._T+_S.", onlyna=TRUE] <- aall["F51M..S1.S124.LE._T+_S."] - aall["F51M..S124.S124.LE._T+_S."] -
  zerofiller(aall["F51M..S11.S124.LE._T+_S."]) - zerofiller(aall["F51M..S1M.S124.LE._T+_S."]) - zerofiller(aall["F51M..S13.S124.LE._T+_S."]) -
  zerofiller(aall["F51M..S12Q.S124.LE._T+_S."]) - zerofiller(aall["F51M..S12T.S124.LE._T+_S."]) - zerofiller(aall["F51M..S121.S124.LE._T+_S."])
aall["F51M..S12O.S124.LE._T+_S."][which(aall["F51M..S12O.S124.LE._T+_S."] < 0)] <- 0

### S13 LIABILITIES: government-issued equity is held by the government itself and by banks; insurers, funds and households hold none;
### S12O is the residual
aall["F51M..S12Q+S124+S1M.S13.LE._T+_S.", onlyna=TRUE] <- 0
aall["F51M..S12O.S13.LE._T+_S.", onlyna=TRUE] <- aall["F51M..S1.S13.LE._T+_S."] - aall["F51M..S13.S13.LE._T+_S."] -
  zerofiller(aall["F51M..S11.S13.LE._T+_S."]) - zerofiller(aall["F51M..S121.S13.LE._T+_S."]) - zerofiller(aall["F51M..S12T.S13.LE._T+_S."]) -
  zerofiller(aall["F51M..S12Q.S13.LE._T+_S."]) - zerofiller(aall["F51M..S124.S13.LE._T+_S."]) - zerofiller(aall["F51M..S1M.S13.LE._T+_S."])
aall["F51M..S12O.S13.LE._T+_S."][which(aall["F51M..S12O.S13.LE._T+_S."] < 0)] <- 0

### HOUSEHOLD (S1M) ASSETS: no central bank capital (cooperative banks' capital held by households, S1M.S12T, is the S12T column residual below)
aall["F51M..S1M.S121.LE._T+_S.", onlyna=TRUE] <- 0

### HOUSEHOLD (S1M) ASSETS SPLIT BETWEEN S11 AND S12O (maximum entropy: issuer structure of the whole economy)
# F519
aall["F519..S1M.S11.LE._T+_S."] = aall["F519..S1M.S0.LE._T+_S."] * (aall["F519..S0.S11.LE._T+_S."] / (aall["F519..S0.S11.LE._T+_S."] + aall["F519..S0.S12O.LE._T+_S."]))
aall["F519..S1M.S12O.LE._T+_S."] = aall["F519..S1M.S0.LE._T+_S."] * (aall["F519..S0.S12O.LE._T+_S."] / (aall["F519..S0.S11.LE._T+_S."] + aall["F519..S0.S12O.LE._T+_S."]))

# F512: foreign holders of S11 and S12O listed-portfolio unlisted shares from IIP (no F512 portfolio for the euro area)
aall[F512..S2.S11.LE._T., onlyna=TRUE]<-bopf51mq[.S11.L_LE.FA__P__F512.]
aall[F512..S2.S12O.LE._T., onlyna=TRUE]<-bopf51mq[.S12O.L_LE.FA__P__F512.]
aall[F512..S2.S11+S12O.LE._P., onlyna=TRUE]<-aall[F512..S2.S11+S12O.LE._T.]
aall[F512..S2.S11+S12O.LE._S., onlyna=TRUE]<-aall[F512..S2.S11+S12O.LE._T.]

aall[F512..S1M.S2.LE._T., onlyna=TRUE]<-bopf51mq[.S1M.A_LE.FA__P__F512.]
aall[F512..S1M.S2.LE._P., onlyna=TRUE]<-aall[F512..S1M.S2.LE._T.]
aall[F512..S1M.S2.LE._S., onlyna=TRUE]<-aall[F512..S1M.S2.LE._T.]

aall["F512..S1.S11+S12O.LE._T+_S.", onlyna=TRUE]<-aall["F512..S0.S11+S12O.LE._T+_S."]-aall["F512..S2.S11+S12O.LE._T+_S."]
aall["F512..S1M.S1.LE._T+_S.", onlyna=TRUE]<-aall["F512..S1M.S0.LE._T+_S."]-aall["F512..S1M.S2.LE._T+_S."]

# shares computed on S0 (S2 is missing for many countries)
aall["F512..S1M.S11.LE._T+_S."] <- aall["F512..S1M.S0.LE._T+_S."] * (aall["F512..S0.S11.LE._T+_S."] / (aall["F512..S0.S11.LE._T+_S."]  + aall["F512..S0.S12O.LE._T+_S."]))
aall["F512..S1M.S12O.LE._T+_S."] <- aall["F512..S1M.S0.LE._T+_S."] * (aall["F512..S0.S12O.LE._T+_S."] / (aall["F512..S0.S11.LE._T+_S."]  + aall["F512..S0.S12O.LE._T+_S."]))

# F51M: the implied share applied to the domestic total, so that S11 + S12O <= S1
aall["F51M..S1M.S11.LE._T+_S."]<- ((aall["F512..S1M.S11.LE._T+_S."] + aall["F519..S1M.S11.LE._T+_S."])/(aall["F512..S1M.S0.LE._T+_S."]+aall["F519..S1M.S0.LE._T+_S."]))*aall["F51M..S1M.S1.LE._T+_S."]
aall["F51M..S1M.S12O.LE._T+_S."]<- ((aall["F512..S1M.S12O.LE._T+_S."] + aall["F519..S1M.S12O.LE._T+_S."])/(aall["F512..S1M.S0.LE._T+_S."]+aall["F519..S1M.S0.LE._T+_S."]))*aall["F51M..S1M.S1.LE._T+_S."]

### CENTRAL BANK (S121) ASSETS: no government equity, no bank equity; S11 is the residual
aall["F51M..S121.S13+S12T.LE._T+_S.", onlyna=TRUE] <- 0
aall["F51M..S121.S11.LE._T+_S.", onlyna=TRUE] = aall["F51M..S121.S1.LE._T+_S."] - aall["F51M..S121.S121.LE._T+_S."] -
  zerofiller(aall["F51M..S121.S1M.LE._T+_S."]) - zerofiller(aall["F51M..S121.S13.LE._T+_S."]) - zerofiller(aall["F51M..S121.S12T.LE._T+_S."]) -
  zerofiller(aall["F51M..S121.S124.LE._T+_S."]) - zerofiller(aall["F51M..S121.S12Q.LE._T+_S."]) - zerofiller(aall["F51M..S121.S12O.LE._T+_S."])

### S121 LIABILITIES
# Any F51 equity of the central bank is F51M (unlisted), not F511: central banks do not issue listed shares
aall["F51..S0.S121.LE._T+_S."][which(aall["F51..S0.S121.LE._T+_S."] < 0)] <- 0
aall["F51M..S0.S121.LE._T+_S.", onlyna=TRUE] <- aall["F51..S0.S121.LE._T+_S."]
aall["F51M..S0.S121.LE._T+_S."][which(aall["F51M..S0.S121.LE._T+_S."] < 0)] <- 0
# S12K (all MFIs) = S12T (banks) + S121 (central bank), therefore S12T = S12K - S121
aall["F51M..S0.S12T.LE._T+_S.", onlyna=TRUE] <- aall["F51M..S0.S12K.LE._T+_S."] - aall["F51M..S0.S121.LE._T+_S."]
aall["F51M..S0.S12T.LE._T+_S."][which(aall["F51M..S0.S12T.LE._T+_S."] < 0)] <- 0
aall["F51M..S1.S12T.LE._T+_S.", onlyna=TRUE] <- aall["F51M..S0.S12T.LE._T+_S."] - aall["F51M..S2.S12T.LE._T+_S."]
aall["F51M..S1.S12T.LE._T+_S."][which(aall["F51M..S1.S12T.LE._T+_S."] < 0)] <- 0
# no foreign holders of central bank capital: S2.S12K = S2.S12T
aall["F51M..S2.S12K.LE._T+_S.", onlyna=TRUE] <- aall["F51M..S2.S12T.LE._T+_S."]
aall["F51M..S1.S12K.LE._T+_S.", onlyna=TRUE] <- aall["F51M..S0.S12K.LE._T+_S."] - aall["F51M..S2.S12K.LE._T+_S."]
aall["F51M..S2.S121.LE._T+_S.", onlyna=TRUE] <- aall["F51M..S2.S12K.LE._T+_S."] - aall["F51M..S2.S12T.LE._T+_S."]
# domestic holders of central bank capital, bound to the total: S1 = S0 - S2
aall["F51M..S1.S121.LE._T+_S.", onlyna=TRUE] <- aall["F51M..S0.S121.LE._T+_S."] - aall["F51M..S2.S121.LE._T+_S."]
# central bank equity is held by the government (banks and insurers only where the statute says so: Italy, filled from the participants list)
aall["F51M..S11+S1M+S124+S12O+S12T+S12Q.S121.LE._T+_S.", onlyna=TRUE] <- 0
aall["F51M..S13.S121.LE._T+_S.", onlyna=TRUE] <- aall["F51M..S1.S121.LE._T+_S."] -
  zerofiller(aall["F51M..S121.S121.LE._T+_S."]) - zerofiller(aall["F51M..S11.S121.LE._T+_S."]) -
  zerofiller(aall["F51M..S1M.S121.LE._T+_S."]) - zerofiller(aall["F51M..S124.S121.LE._T+_S."]) -
  zerofiller(aall["F51M..S12O.S121.LE._T+_S."]) - zerofiller(aall["F51M..S12T.S121.LE._T+_S."]) -
  zerofiller(aall["F51M..S12Q.S121.LE._T+_S."])

### S11 LIABILITIES: not held by S12Q (S12T from F51 above); S12O from the financial-sector total where observed, otherwise the residual
aall["F51M..S12Q.S11.LE._T+_S.", onlyna=TRUE]<-0

# upper bound of S13.S11: government assets vis-a-vis residents minus its other holdings
s13_s11 = aall["F51M..S13.S11.LE._T+_S."]
ub_s11 = aall["F51M..S13.S1.LE._T+_S."] - aall["F51M..S13.S13.LE._T+_S."] - zerofiller(aall["F51M..S13.S121.LE._T+_S."]) -
  zerofiller(aall["F51M..S13.S12T.LE._T+_S."]) - zerofiller(aall["F51M..S13.S124.LE._T+_S."]) - zerofiller(aall["F51M..S13.S12Q.LE._T+_S."]) -
  zerofiller(aall["F51M..S13.S1M.LE._T+_S."]) - zerofiller(aall["F51M..S13.S12O.LE._T+_S."])
ix = which(s13_s11 > ub_s11)
s13_s11[ix] = ub_s11[ix]
aall["F51M..S13.S11.LE._T+_S."] = s13_s11
rm(s13_s11, ub_s11, ix)

# S12O.S11 from the financial-sector holdings of NFC equity (S12 = S121 + S12T + S124 + S12Q + S12O), where S12.S11 is observed
aall["F51M..S12O.S11.LE._T+_S.", onlyna=TRUE] <- aall["F51M..S12.S11.LE._T+_S."] - zerofiller(aall["F51M..S12T.S11.LE._T+_S."]) -
  zerofiller(aall["F51M..S121.S11.LE._T+_S."]) - zerofiller(aall["F51M..S12Q.S11.LE._T+_S."]) - zerofiller(aall["F51M..S124.S11.LE._T+_S."])
aall["F51M..S12O.S11.LE._T+_S."][which(aall["F51M..S12O.S11.LE._T+_S."] < 0)] <- 0
# otherwise S12O.S11 is the S11 column residual
aall["F51M..S12O.S11.LE._T+_S.", onlyna=TRUE] <- aall["F51M..S1.S11.LE._T+_S."] - aall["F51M..S11.S11.LE._T+_S."] - aall["F51M..S1M.S11.LE._T+_S."] - aall["F51M..S121.S11.LE._T+_S."] -
  aall["F51M..S124.S11.LE._T+_S."] - aall["F51M..S13.S11.LE._T+_S."] - zerofiller(aall["F51M..S12T.S11.LE._T+_S."]) - zerofiller(aall["F51M..S12Q.S11.LE._T+_S."])

### S11 ASSETS: S12O is the residual
aall["F51M..S11.S1M+S13+S12T+S124+S12Q+S121.LE._T+_S.", onlyna=TRUE]<-0
aall["F51M..S11.S12O.LE._T+_S.", onlyna=TRUE]<- aall["F51M..S11.S1.LE._T+_S."] - aall["F51M..S11.S11.LE._T+_S."] - zerofiller(aall["F51M..S11.S1M.LE._T+_S."]) -
  zerofiller(aall["F51M..S11.S13.LE._T+_S."]) - zerofiller(aall["F51M..S11.S12T.LE._T+_S."]) - zerofiller(aall["F51M..S11.S124.LE._T+_S."]) -
  zerofiller(aall["F51M..S11.S12Q.LE._T+_S."]) - zerofiller(aall["F51M..S11.S121.LE._T+_S."])

### S12O ASSETS: S12O.S12T is the S12O row residual (S12O.S1 = S0 - S2 from the sources), negatives to zero
# Bank of Italy (S12V) and Germany are fixed above and not overwritten
aall["F51M..S12O.S12T.LE._T+_S.", onlyna=TRUE] <- aall["F51M..S12O.S1.LE._T+_S."] - aall["F51M..S12O.S12O.LE._T+_S."] - zerofiller(aall["F51M..S12O.S11.LE._T+_S."]) -
  zerofiller(aall["F51M..S12O.S12Q.LE._T+_S."]) - zerofiller(aall["F51M..S12O.S124.LE._T+_S."]) - zerofiller(aall["F51M..S12O.S13.LE._T+_S."]) -
  zerofiller(aall["F51M..S12O.S121.LE._T+_S."])
aall["F51M..S12O.S12T.LE._T+_S."][which(aall["F51M..S12O.S12T.LE._T+_S."] < 0)] <- 0

### S12T LIABILITIES: central bank, insurers, government and funds hold no bank equity (hypotheses);
### S1M.S12T (cooperative banks' capital held by households) is the column residual
aall["F51M..S121+S12Q+S13+S124.S12T.LE._T+_S.", onlyna=TRUE] <- 0
# lower bound of S1.S12T: the sum of the sectoral holdings already known
s1_s12t = aall["F51M..S1.S12T.LE._T+_S."]
lb_s12t = aall["F51M..S12T.S12T.LE._T+_S."] + zerofiller(aall["F51M..S121.S12T.LE._T+_S."]) +
  zerofiller(aall["F51M..S11.S12T.LE._T+_S."]) + zerofiller(aall["F51M..S13.S12T.LE._T+_S."]) + zerofiller(aall["F51M..S12Q.S12T.LE._T+_S."]) +
  zerofiller(aall["F51M..S124.S12T.LE._T+_S."]) + zerofiller(aall["F51M..S12O.S12T.LE._T+_S."]) + zerofiller(aall["F51M..S1M.S12T.LE._T+_S."])
ix = which(s1_s12t < lb_s12t)
s1_s12t[ix] = lb_s12t[ix]
aall["F51M..S1.S12T.LE._T+_S."] = s1_s12t
rm(s1_s12t, lb_s12t, ix)

aall["F51M..S1M.S12T.LE._T+_S.", onlyna=TRUE] <- aall["F51M..S1.S12T.LE._T+_S."] - aall["F51M..S12T.S12T.LE._T+_S."] - zerofiller(aall["F51M..S11.S12T.LE._T+_S."]) -
  zerofiller(aall["F51M..S12O.S12T.LE._T+_S."]) - zerofiller(aall["F51M..S13.S12T.LE._T+_S."]) - zerofiller(aall["F51M..S12Q.S12T.LE._T+_S."]) -
  zerofiller(aall["F51M..S124.S12T.LE._T+_S."]) - zerofiller(aall["F51M..S121.S12T.LE._T+_S."])
aall["F51M..S1M.S12T.LE._T+_S."][which(aall["F51M..S1M.S12T.LE._T+_S."] < 0)] <- 0

### S13 ASSETS: no insurer equity (hypothesis); S12O is the residual
aall["F51M..S13.S12Q.LE._T+_S.", onlyna=TRUE] <- 0
aall["F51M..S13.S12O.LE._T+_S.", onlyna=TRUE] <- aall["F51M..S13.S1.LE._T+_S."] - aall["F51M..S13.S13.LE._T+_S."] - zerofiller(aall["F51M..S13.S11.LE._T+_S."]) -
  zerofiller(aall["F51M..S13.S121.LE._T+_S."]) - zerofiller(aall["F51M..S13.S12Q.LE._T+_S."]) - zerofiller(aall["F51M..S13.S124.LE._T+_S."]) -
  zerofiller(aall["F51M..S13.S12T.LE._T+_S."]) - zerofiller(aall["F51M..S13.S1M.LE._T+_S."])

### S12Q ASSETS: S12Q.S12O is the row residual (the other S12Q holdings are zero or from the sources), negatives to zero
aall["F51M..S12Q.S12O.LE._T+_S.", onlyna=TRUE] <- aall["F51M..S12Q.S1.LE._T+_S."] - aall["F51M..S12Q.S12Q.LE._T+_S."] - zerofiller(aall["F51M..S12Q.S11.LE._T+_S."]) -
  zerofiller(aall["F51M..S12Q.S12T.LE._T+_S."]) - zerofiller(aall["F51M..S12Q.S124.LE._T+_S."]) - zerofiller(aall["F51M..S12Q.S13.LE._T+_S."]) -
  zerofiller(aall["F51M..S12Q.S121.LE._T+_S."]) - zerofiller(aall["F51M..S12Q.S1M.LE._T+_S."])
aall["F51M..S12Q.S12O.LE._T+_S."][which(aall["F51M..S12Q.S12O.LE._T+_S."] < 0)] <- 0

### LP BALANCING OF THE DOMESTIC MATRIX (country-specific values above enter as starting values)
source(file.path(script_dir, "domestic/F51M_balancing.R"))

# the 27 member states; the EA/EU aggregates are not balanced here (their sector-level sources are incomplete):
# the complete EA domestic matrix comes from aggregating the balanced countries later in the pipeline
eu_countries <- c(
  "BE","BG","CZ","DK","DE","EE","IE","GR","ES","FR","HR",
  "IT","CY","LV","LT","LU","HU","MT","NL","AT","PL","PT",
  "RO","SI","SK","FI","SE"
)

# Q4 periods from 1999q4 to the latest available in aall, as plain character strings
# (dimnames elements carry the timo class, which a for loop strips: rebuild them with sprintf);
# Q4 only, because the intra-sector diagonal exists on Q4 only
qt <- dimnames(aall)$TIME
qt <- qt[grepl("q", qt)]
all_periods <- sprintf("%sq%s", substr(qt, 1, 4), substr(qt, 6, 6))
all_periods <- all_periods[grepl("q4", all_periods) & all_periods >= "1999q4"]
rm(qt)

aall <- balance_f51m(
  aall       = aall,
  countries  = eu_countries,
  periods    = all_periods,
  w_disc     = 100,
  w_pen      = 1,
  verbose    = FALSE
)

# residual negatives in the balancing cells (country-periods where the LP did not run)
aall["F51M..S1M.S11+S12O+S12T.LE._T+_S."][which(aall["F51M..S1M.S11+S12O+S12T.LE._T+_S."] < 0)] <- 0
aall["F51M..S11.S12T+S12O.LE._T+_S."][which(aall["F51M..S11.S12T+S12O.LE._T+_S."] < 0)] <- 0
aall["F51M..S124.S11+S12T+S12O+S12Q.LE._T+_S."][which(aall["F51M..S124.S11+S12T+S12O+S12Q.LE._T+_S."] < 0)] <- 0
aall["F51M..S121.S11.LE._T+_S."][which(aall["F51M..S121.S11.LE._T+_S."] < 0)] <- 0
aall["F51M..S12T.S12O.LE._T+_S."][which(aall["F51M..S12T.S12O.LE._T+_S."] < 0)] <- 0
aall["F51M..S12O.S11+S12T+S12Q.LE._T+_S."][which(aall["F51M..S12O.S11+S12T+S12Q.LE._T+_S."] < 0)] <- 0
aall["F51M..S12Q.S12O+S12T.LE._T+_S."][which(aall["F51M..S12Q.S12O+S12T.LE._T+_S."] < 0)] <- 0
aall["F51M..S13.S12O+S12T+S12Q.LE._T+_S."][which(aall["F51M..S13.S12O+S12T+S12Q.LE._T+_S."] < 0)] <- 0

### COMPONENT SUMS REPEATED AT THE END: the F51M counterparts are filled above, after the first pass
# both pieces must be there (no zero for a missing piece, see the TO DO in the header)
aall[F51....LE..,onlyna=TRUE]=aall[F511....LE..]+aall[F51M....LE..]
aall[F5....LE..,onlyna=TRUE]=aall[F51....LE..]+aall[F52....LE..]

### SAVE
saveRDS(aall, file.path(data_dir, 'intermediate_domestic_data_files/aall_f51m.rds'))

## TO DO (26 Nov 2026)
## - Countries, S1 towards S1, F51M, F51, F5: the cell is at year-end only (007). The quarters between two year-ends
##   come back in the final dataset through the interpolation of the cross-border chain (019); the quarters after
##   the last year-end stay empty. On the year-ends where 007 has no value the cell is empty (decided by Stefano).
## - IE, and in part SK and CZ: the Eurostat formula of 007 does not reproduce the earlier source on the other
##   instruments (check_domestic_007_009_origin.R, table B1): the year-end value of these countries is to be looked at.
## - F51M_balancing.R read on 26 Nov 2026: the LP uses the row totals (sector towards S1) and the column totals (S1
##   towards sector), which are written as before; it never reads the cell S1 towards S1, so it is not affected.