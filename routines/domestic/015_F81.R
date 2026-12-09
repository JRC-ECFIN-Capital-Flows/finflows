# ==============================================================================
# 014_F81.R
# Filling of F81 (trade credits) into aall
# Requires: 012_loading_F81_F89_F6.R to have been run first
# ==============================================================================

# Load required packages
library(MDstats)
library(MD3)
library(data.table)

# Define zerofiller function
zerofiller=function(x, fillscalar=0){
  temp=copy(x)
  temp[onlyna=TRUE]=fillscalar
  temp
}

# Set data directory
data_dir   <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

# --- Load previously saved data ---
aall <- readRDS(file.path(data_dir, "intermediate_domestic_data_files/aall_f51m.rds"))

tradecredits <- readRDS(file.path(data_dir, "tradecredits.rds"))

# --- National currency to euro (13 Nov 2026) ---
# The ECB QSA extract above is downloaded with UNIT_MEASURE XDC (national currency) and enters here
# after 003_exchange_rates_rounding has converted the main QSA object: it is converted with the same
# rates (xrates_final.rds, euro per unit of national currency, end-of-period rates on LE, 1 for the
# euro area reporters). Found on 13 Nov 2026: F81, F89 and F6 of CZ, DK, HU, PL, RO, SE entered in
# their own currency (CZ trade credits towards the rest of the world six times the W0 total). The
# euro area aggregates come as I7, I8, I9, I10 in this extract and as EA18 to EA21 in xrates: rate 1.
# Any other reporter or quarter without a rate stops the script (check_xdc_conversion.R shows them).
xrates <- readRDS(file.path(data_dir, 'xrates_final.rds'))
stopifnot(identical(names(dimnames(xrates)), c('STO', 'REF_AREA', 'TIME')))   # as built by 003_exchange_rates_rounding
xr_dt <- as.data.table(xrates['LE..'], .simple = TRUE, na.rm = TRUE)
xr_dt <- xr_dt[is.finite(obs_value), .(REF_AREA, TIME = as.character(TIME), rate = obs_value)]
rm(xrates)
tradecredits_dims <- names(dimnames(tradecredits))
tradecredits_dt <- as.data.table(tradecredits, .simple = TRUE, na.rm = TRUE)
tradecredits_dt <- tradecredits_dt[!is.na(obs_value)]
tradecredits_dt[, TIME := as.character(TIME)]
tradecredits_dt <- merge(tradecredits_dt, xr_dt, by = c('REF_AREA', 'TIME'), all.x = TRUE)
tradecredits_dt[REF_AREA %in% c('I7', 'I8', 'I9', 'I10'), rate := 1]
stopifnot(tradecredits_dt[is.na(rate), .N] == 0)
tradecredits_dt[, obs_value := obs_value * rate]
tradecredits_dt[, rate := NULL]
tradecredits <- as.md3(tradecredits_dt[, c(tradecredits_dims, 'obs_value'), with = FALSE])
tradecredits <- aperm(tradecredits, match(tradecredits_dims, names(dimnames(tradecredits))))
stopifnot(identical(names(dimnames(tradecredits)), tradecredits_dims))
rm(xr_dt, tradecredits_dt, tradecredits_dims); gc()
bopf81q <- readRDS(file.path(data_dir, "bopf81q.rds"))
bopf81a <- readRDS(file.path(data_dir, "bopf81a.rds"))

# --- Prepare working object ---
tradecredits=add.dim(tradecredits,.dimname = 'FUNCTIONAL_CAT',.dimcodes = '_T')
dimnames(tradecredits)[[1]]='_T'

af81_=aall['F81....LE._T+_S+_D+_O.1999q1:']
af81=merge(tradecredits, af81_,along = 'FUNCTIONAL_CAT')

##check the following
af81['_D...S2.']<-af81['_D...S0.']

names(dimnames(bopf81a))[1]=names(dimnames(bopf81q))[1]='REF_AREA'  
names(dimnames(bopf81q))[2]=names(dimnames(bopf81a))[2]='REF_SECTOR'
# Eurostat country codes to the codes of aall (23 Nov 2026, decided by Stefano): EL to GR and UK to GB, so that Greece
# and the United Kingdom are one reporter each in aall (until today the balance of payments series entered under EL
# and UK, next to the ECB QSA extract under GR and GB). A code ccode does not know keeps its name (leaveifNA)
dimnames(bopf81a)$REF_AREA = ccode(dimnames(bopf81a)$REF_AREA, 2, 'iso2m', leaveifNA=TRUE)
dimnames(bopf81q)$REF_AREA = ccode(dimnames(bopf81q)$REF_AREA, 2, 'iso2m', leaveifNA=TRUE)

af81['_F+_O+_P+_R....'] <- NA

################ASSETS
af81['_D...S2.',onlyna=TRUE]<-bopf81q["..A_LE.FA__D__F81.1998q4:"]
af81['_O...S2.',onlyna=TRUE]<-bopf81q["..A_LE.FA__O__F81.1998q4:"]

af81['_D...S2.',onlyna=TRUE]<-bopf81a["..A_LE.FA__D__F81.1998q4:"]
af81['_O...S2.',onlyna=TRUE]<-bopf81a["..A_LE.FA__O__F81.1998q4:"]

af81['_T...S2.',onlyna=TRUE]<-af81['_D...S2.']+af81['_O...S2.']
af81['_S...S2.',onlyna=TRUE]<-af81['_D...S2.']+af81['_O...S2.']

############LIABILITIES
bopf81q_liab=copy(bopf81q)
names(dimnames(bopf81q_liab))[2]='COUNTERPART_SECTOR'

bopf81a_liab=copy(bopf81a)
names(dimnames(bopf81a_liab))[2]='COUNTERPART_SECTOR'

af81['_D..S2..',onlyna=TRUE]<-bopf81q_liab["..L_LE.FA__D__F81.1998q4:"]
af81['_O..S2..',onlyna=TRUE]<-bopf81q_liab["..L_LE.FA__O__F81.1998q4:"]

af81['_D..S2..',onlyna=TRUE]<-bopf81a_liab["..L_LE.FA__D__F81.1998q4:"]
af81['_O..S2..',onlyna=TRUE]<-bopf81a_liab["..L_LE.FA__O__F81.1998q4:"]
dimnames(af81)
af81['_S..S2..',onlyna=TRUE]<-af81['_D..S2..']+af81['_O..S2..']

# Fill aall with af81 
aall[F81....LE.., onlyna=TRUE] <- af81[....]

# Stocks first (24 Nov 2026, decided by Stefano): where the piece towards the rest of the world (balance of
# payments) exceeds the total (financial accounts), the residual towards residents would be negative: it is set to
# zero and the piece towards the rest of the world is left as it is, as in 014_fill_unlisted_equity_domestic.R
# for F51M (IE 2024q2, held by S13: total 37, rest of the world 13,380, residents were -13,343). Only the cells
# computed here: a cell from the source is never touched (onlyna). The lines below then fill what is left.
temp <- aall['F81..S0..LE..'] - aall['F81..S2..LE..']
temp[which(temp < 0)] <- 0
aall['F81..S1..LE..', onlyna=TRUE] <- temp
temp1 <- aall['F81...S0.LE..'] - aall['F81...S2.LE..']
temp1[which(temp1 < 0)] <- 0
aall['F81...S1.LE..', onlyna=TRUE] <- temp1

# Compute S1 residuals 
# Assets 
temp<- aall['F81..S0....'] - aall['F81..S2....']
aall['F81..S1....', onlyna=TRUE] <- temp

# Liabilities 
temp1 <- aall['F81...S0...'] - aall['F81...S2...']
aall['F81...S1...', onlyna=TRUE] <-temp1
aall[....._S.,onlyna=TRUE]<-aall[....._T.]

# Set all F81 sectors to 0 where S0 counterpart is 0
temp=aall["F81....LE.."]
temp[temp[,"S0",,,]==0]=0
temp[temp[,,"S0",,]==0]=0

aall["F81....LE..", onlyna=TRUE]<-temp
dimnames(aall)
# --- The sector of the rule, where it has a total from the source (24 Nov 2026, decided by Stefano) ---
# Found on 24 Nov 2026 (check_domestic_parts_vs_totals.R, check_domestic_rules_on_data.R): the line below gives S11
# the figure of the whole economy cell by cell, also where the source already gives the total of S11, so the pieces
# exceed the total (IT 2025q4: total 663,718, towards residents 745,931 plus rest of the world 116,834).
# The same cells were in the copy of 13 May 2026. The rule was meant for the countries with no sector detail.
# Decided: where S11 has a total from the source (held by S0), the cells the line below would fill get the cell of
# the whole economy brought to that total:
#     cell[holder, S11] = cell[holder, S1] * total[S11] / total[S1]
# total[S1] is the debt of the whole economy towards resident holders plus towards the rest of the world (S1 + S2)
# where both are there, so that the two pieces add up to the total of S11; the total held by S0 otherwise.
# Written only where the cell is empty, before the line below: a cell from the source and the zeros written above
# are never touched. Where S11 has no total, or the divisor is missing or zero, nothing is written here and the
# line below applies as before. No other sector is touched: a sector that has a total and empty pieces keeps them.
f81_cols <- c('REF_AREA', 'REF_SECTOR', 'COUNTERPART_SECTOR', 'FUNCTIONAL_CAT', 'TIME', 'obs_value')
f81_key  <- c('REF_AREA', 'FUNCTIONAL_CAT', 'TIME')
f81_dt <- as.data.table(aall["F81....LE.."], .simple = TRUE, na.rm = TRUE)
stopifnot(all(f81_cols %in% names(f81_dt)))
f81_dt <- f81_dt[is.finite(obs_value), f81_cols, with = FALSE]
f81_dt[, TIME := as.character(TIME)]
# the whole economy as debtor, one row per holder
f81_eco <- f81_dt[COUNTERPART_SECTOR == 'S1', .(REF_AREA, REF_SECTOR, FUNCTIONAL_CAT, TIME, obs_value)]
# what the total of S11 is divided by
f81_den <- dcast(f81_eco[REF_SECTOR %in% c('S0', 'S1', 'S2')], REF_AREA + FUNCTIONAL_CAT + TIME ~ REF_SECTOR, value.var = 'obs_value')
f81_miss <- setdiff(c('S0', 'S1', 'S2'), names(f81_den))
if (length(f81_miss)) f81_den[, (f81_miss) := NA_real_]
f81_den[, eco_total := fifelse(!is.na(S1) & !is.na(S2), S1 + S2, S0)]
f81_den <- f81_den[!is.na(eco_total) & eco_total != 0, c(f81_key, 'eco_total'), with = FALSE]
# the total of S11
f81_tot <- f81_dt[COUNTERPART_SECTOR == 'S11' & REF_SECTOR == 'S0', .(REF_AREA, FUNCTIONAL_CAT, TIME, sector_total = obs_value)]
f81_new <- merge(f81_eco[REF_SECTOR != 'S0'], f81_tot, by = f81_key)
f81_new <- merge(f81_new, f81_den, by = f81_key)
f81_new[, obs_value := obs_value * sector_total / eco_total]
f81_new <- f81_new[is.finite(obs_value)]
aall['F81...S11.LE..', usenames = TRUE, onlyna = TRUE] <- as.md3(f81_new[, .(REF_AREA, REF_SECTOR, FUNCTIONAL_CAT, TIME, obs_value)])
rm(f81_dt, f81_eco, f81_den, f81_miss, f81_tot, f81_new, f81_cols); gc()

#### countries with nothing filled, everything goes to S11
aall["F81...S11.LE..", onlyna=TRUE]<-aall["F81...S1.LE.."]
dimnames(aall)
#### all residual goes to S12O
# 24 Nov 2026 (decided by Stefano): the residual is computed as before (the expression below is unchanged), but
# where S12O has a total from the source (held by S0) it is brought to that total before it is written:
#     cell[holder, S12O] = residual[holder] * total[S12O] / (residual[S1] + residual[S2])
# The residual decides how the total is split, the source decides how much.
# Before this change: DE 2025q4, total 6,758, pieces 0 and 0; FR 2025q4, total 29,020, pieces 43,726 and 360.
# Where one of the two pieces of the residual is missing the divisor is the residual held by S0.
# Where S12O has no total, or the divisor is missing, zero or negative, the residual is written as before.
f81_res <- aall["F81...S1.LE.."]-aall["F81...S11.LE.."]-zerofiller(aall["F81...S13.LE.."])-zerofiller(aall["F81...S1M.LE.."])
f81_res_dt <- as.data.table(f81_res, .simple = TRUE, na.rm = TRUE)
stopifnot(all(c('REF_AREA', 'REF_SECTOR', 'FUNCTIONAL_CAT', 'TIME', 'obs_value') %in% names(f81_res_dt)))
f81_res_dt <- f81_res_dt[is.finite(obs_value), .(REF_AREA, REF_SECTOR, FUNCTIONAL_CAT, TIME = as.character(TIME), obs_value)]
f81_s12o <- as.data.table(aall["F81..S0.S12O.LE.."], .simple = TRUE, na.rm = TRUE)
stopifnot(all(c('REF_AREA', 'FUNCTIONAL_CAT', 'TIME', 'obs_value') %in% names(f81_s12o)))
f81_s12o <- f81_s12o[is.finite(obs_value), .(REF_AREA, FUNCTIONAL_CAT, TIME = as.character(TIME), sector_total = obs_value)]
f81_res_w <- dcast(f81_res_dt[REF_SECTOR %in% c('S0', 'S1', 'S2')], REF_AREA + FUNCTIONAL_CAT + TIME ~ REF_SECTOR, value.var = 'obs_value')
f81_miss <- setdiff(c('S0', 'S1', 'S2'), names(f81_res_w))
if (length(f81_miss)) f81_res_w[, (f81_miss) := NA_real_]
f81_res_w <- merge(f81_res_w, f81_s12o, by = f81_key)
f81_res_w[, res_total := fifelse(!is.na(S1) & !is.na(S2), S1 + S2, S0)]
f81_res_dt <- merge(f81_res_dt, f81_res_w[!is.na(res_total) & res_total > 0, c(f81_key, 'sector_total', 'res_total'), with = FALSE], by = f81_key, all.x = TRUE)
f81_res_dt[!is.na(res_total), obs_value := obs_value * sector_total / res_total]
# a negative residual is set to zero before it is written (24 Nov 2026, decided by Stefano, as in 014 for F51M)
f81_res_dt[obs_value < 0, obs_value := 0]
aall['F81...S12O.LE..', usenames = TRUE, onlyna = TRUE] <- as.md3(f81_res_dt[, .(REF_AREA, REF_SECTOR, FUNCTIONAL_CAT, TIME, obs_value)])
rm(f81_res, f81_res_dt, f81_s12o, f81_res_w, f81_miss, f81_key); gc()

saveRDS(aall, file.path(data_dir, 'intermediate_domestic_data_files/aall_f81.rds'))

## TO DO (24 Nov 2026, next round)
## - where S11 has a total but the divisor is missing or zero the old rule still writes the figure of the whole
##   economy: check_domestic_split_after.R counts what is left above the total
## - the pieces of the whole economy (towards residents as total minus rest of the world, the zeros) are in part
##   written by this script: the cells brought to the total of S11 inherit them
## - the other sectors that have a total from the source keep empty pieces (decided 24 Nov 2026: nothing that is
##   empty today is filled); to take up again with the proportional split discussed that day
## - negative stocks: the residual towards residents and the residual to S12O are set to zero where negative (24 Nov
##   2026). Left as they are: the negative cells of the source, and the cells of S11 that take a share of a negative
##   cell of the source. The cause is upstream: the piece towards the rest of the world comes from the balance of
##   payments and the total from the financial accounts, and the two do not fit (IE, held by S13 and S12Q)
## - paragraph for the documentation (JRC148482, Table 19 and the tables it contradicts, 6, 29, 30)