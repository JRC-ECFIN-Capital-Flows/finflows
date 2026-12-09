# ==============================================================================
# 015_F89.R
# Filling of F89 (other accounts) into aall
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
aall <- readRDS(file.path(data_dir, "intermediate_domestic_data_files/aall_f81.rds"))

otheraccounts <- readRDS(file.path(data_dir, "otheraccounts.rds"))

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
otheraccounts_dims <- names(dimnames(otheraccounts))
otheraccounts_dt <- as.data.table(otheraccounts, .simple = TRUE, na.rm = TRUE)
otheraccounts_dt <- otheraccounts_dt[!is.na(obs_value)]
otheraccounts_dt[, TIME := as.character(TIME)]
otheraccounts_dt <- merge(otheraccounts_dt, xr_dt, by = c('REF_AREA', 'TIME'), all.x = TRUE)
otheraccounts_dt[REF_AREA %in% c('I7', 'I8', 'I9', 'I10'), rate := 1]
stopifnot(otheraccounts_dt[is.na(rate), .N] == 0)
otheraccounts_dt[, obs_value := obs_value * rate]
otheraccounts_dt[, rate := NULL]
otheraccounts <- as.md3(otheraccounts_dt[, c(otheraccounts_dims, 'obs_value'), with = FALSE])
otheraccounts <- aperm(otheraccounts, match(otheraccounts_dims, names(dimnames(otheraccounts))))
stopifnot(identical(names(dimnames(otheraccounts)), otheraccounts_dims))
rm(xr_dt, otheraccounts_dt, otheraccounts_dims); gc()
bopf89q <- readRDS(file.path(data_dir, "bopf89q.rds"))
bopf89a <- readRDS(file.path(data_dir, "bopf89a.rds"))

# --- Prepare working object ---
af89_=aall['F89....LE._T+_S+_O.1999q1:']
otheraccounts=add.dim(otheraccounts,.dimname = 'FUNCTIONAL_CAT',.dimcodes = '_T')
dimnames(otheraccounts)[[1]]='_T'
af89=merge(otheraccounts, af89_,along = 'FUNCTIONAL_CAT')

names(dimnames(bopf89a))[1]=names(dimnames(bopf89q))[1]='REF_AREA'  
names(dimnames(bopf89q))[2]=names(dimnames(bopf89a))[2]='REF_SECTOR'
# Eurostat country codes to the codes of aall (23 Nov 2026, decided by Stefano): EL to GR and UK to GB, so that Greece
# and the United Kingdom are one reporter each in aall (until today the balance of payments series entered under EL
# and UK, next to the ECB QSA extract under GR and GB). A code ccode does not know keeps its name (leaveifNA)
dimnames(bopf89a)$REF_AREA = ccode(dimnames(bopf89a)$REF_AREA, 2, 'iso2m', leaveifNA=TRUE)
dimnames(bopf89q)$REF_AREA = ccode(dimnames(bopf89q)$REF_AREA, 2, 'iso2m', leaveifNA=TRUE)

af89['_O....'] <- NA

################ASSETS
af89['_O...S2.',onlyna=TRUE]<-bopf89q["..A_LE.1998q4:"]
af89['_O...S2.',onlyna=TRUE]<-bopf89a["..A_LE.1998q4:"]
temp<-af89['_O...S2.']

af89['_S...S2.',onlyna=TRUE]<-temp

############LIABILITIES
bopf89q_liab=copy(bopf89q)
names(dimnames(bopf89q_liab))[2]='COUNTERPART_SECTOR'

bopf89a_liab=copy(bopf89a)
names(dimnames(bopf89a_liab))[2]='COUNTERPART_SECTOR'

af89['_O..S2..',onlyna=TRUE]<-bopf89q_liab["..L_LE.1998q4:"]

af89['_O..S2..',onlyna=TRUE]<-bopf89a_liab["..L_LE.1998q4:"]

af89['_S..S2..',onlyna=TRUE]<-af89['_O..S2..']

######FILLING
aall[F89....LE..,onlyna=TRUE]<-af89[....]

# Stocks first (24 Nov 2026, decided by Stefano): where the piece towards the rest of the world (balance of
# payments) exceeds the total (financial accounts), the residual towards residents would be negative: it is set to
# zero and the piece towards the rest of the world is left as it is, as in 014_fill_unlisted_equity_domestic.R
# for F51M (seen on the trade credits of IE on 24 Nov 2026, see 015_F81.R). Only the cells computed here: a cell
# from the source is never touched (onlyna). The lines below then fill what is left.
temp <- aall['F89..S0..LE..'] - aall['F89..S2..LE..']
temp[which(temp < 0)] <- 0
aall['F89..S1..LE..', onlyna=TRUE] <- temp
temp1 <- aall['F89...S0.LE..'] - aall['F89...S2.LE..']
temp1[which(temp1 < 0)] <- 0
aall['F89...S1.LE..', onlyna=TRUE] <- temp1

# Compute S1 residuals directly on aall (7 dimensions)
# Assets (REF_SECTOR position 3)
temp<-aall['F89..S0....'] - aall['F89..S2....']
aall['F89..S1....', onlyna=TRUE] <- temp
dimnames(aall)
# Liabilities (COUNTERPART_SECTOR position 4)
temp1 <- aall['F89...S0...'] - aall['F89...S2...']
aall['F89...S1...', onlyna=TRUE] <-temp1
aall[....._S.,onlyna=TRUE]<-aall[....._T.]

# Set all F89 sectors to 0 where S0 counterpart is 0
temp=aall["F89....LE.."]
temp[temp[,"S0",,,]==0]=0
temp[temp[,,"S0",,]==0]=0

aall["F89....LE..", onlyna=TRUE]<-temp

# --- The sector of the rule, where it has a total from the source (24 Nov 2026, decided by Stefano) ---
# Found on 24 Nov 2026 (check_domestic_parts_vs_totals.R, check_domestic_rules_on_data.R): the line below gives S13
# the figure of the whole economy cell by cell, also where the source already gives the total of S13, so the pieces
# exceed the total (DE 2025q4: total 88,823, towards residents 989,479).
# The same cells were in the copy of 13 May 2026. The rule was meant for the countries with no sector detail.
# Decided: where S13 has a total from the source (held by S0), the cells the line below would fill get the cell of
# the whole economy brought to that total:
#     cell[holder, S13] = cell[holder, S1] * total[S13] / total[S1]
# total[S1] is the debt of the whole economy towards resident holders plus towards the rest of the world (S1 + S2)
# where both are there, so that the two pieces add up to the total of S13; the total held by S0 otherwise.
# Written only where the cell is empty, before the line below: a cell from the source and the zeros written above
# are never touched. Where S13 has no total, or the divisor is missing or zero, nothing is written here and the
# line below applies as before. No other sector is touched: a sector that has a total and empty pieces keeps them.
f89_cols <- c('REF_AREA', 'REF_SECTOR', 'COUNTERPART_SECTOR', 'FUNCTIONAL_CAT', 'TIME', 'obs_value')
f89_key  <- c('REF_AREA', 'FUNCTIONAL_CAT', 'TIME')
f89_dt <- as.data.table(aall["F89....LE.."], .simple = TRUE, na.rm = TRUE)
stopifnot(all(f89_cols %in% names(f89_dt)))
f89_dt <- f89_dt[is.finite(obs_value), f89_cols, with = FALSE]
f89_dt[, TIME := as.character(TIME)]
# the whole economy as debtor, one row per holder
f89_eco <- f89_dt[COUNTERPART_SECTOR == 'S1', .(REF_AREA, REF_SECTOR, FUNCTIONAL_CAT, TIME, obs_value)]
# what the total of S13 is divided by
f89_den <- dcast(f89_eco[REF_SECTOR %in% c('S0', 'S1', 'S2')], REF_AREA + FUNCTIONAL_CAT + TIME ~ REF_SECTOR, value.var = 'obs_value')
f89_miss <- setdiff(c('S0', 'S1', 'S2'), names(f89_den))
if (length(f89_miss)) f89_den[, (f89_miss) := NA_real_]
f89_den[, eco_total := fifelse(!is.na(S1) & !is.na(S2), S1 + S2, S0)]
f89_den <- f89_den[!is.na(eco_total) & eco_total != 0, c(f89_key, 'eco_total'), with = FALSE]
# the total of S13
f89_tot <- f89_dt[COUNTERPART_SECTOR == 'S13' & REF_SECTOR == 'S0', .(REF_AREA, FUNCTIONAL_CAT, TIME, sector_total = obs_value)]
f89_new <- merge(f89_eco[REF_SECTOR != 'S0'], f89_tot, by = f89_key)
f89_new <- merge(f89_new, f89_den, by = f89_key)
f89_new[, obs_value := obs_value * sector_total / eco_total]
f89_new <- f89_new[is.finite(obs_value)]
aall['F89...S13.LE..', usenames = TRUE, onlyna = TRUE] <- as.md3(f89_new[, .(REF_AREA, REF_SECTOR, FUNCTIONAL_CAT, TIME, obs_value)])
rm(f89_dt, f89_eco, f89_den, f89_miss, f89_tot, f89_new, f89_cols); gc()

#### countries with nothing filled, everything goes to S13
aall["F89...S13.LE..", onlyna=TRUE]<-aall["F89...S1.LE.."]

#### all residual goes to S12O
# 24 Nov 2026 (decided by Stefano): the residual is computed as before (the expression below is unchanged), but
# where S12O has a total from the source (held by S0) it is brought to that total before it is written:
#     cell[holder, S12O] = residual[holder] * total[S12O] / (residual[S1] + residual[S2])
# The residual decides how the total is split, the source decides how much.
# Before this change: FR 2025q4, total 36,823, pieces 968,054 and 188,510.
# Where one of the two pieces of the residual is missing the divisor is the residual held by S0 plus the total of
# S12O (the expression below subtracts S12O itself).
# Where S12O has no total, or the divisor is missing, zero or negative, the residual is written as before.
f89_res <- aall["F89...S1.LE.."]-aall["F89...S11.LE.."]-zerofiller(aall["F89...S13.LE.."])-zerofiller(aall["F89...S1M.LE.."])-zerofiller(aall["F89...S12O.LE.."])-zerofiller(aall["F89...S12Q.LE.."])
f89_res_dt <- as.data.table(f89_res, .simple = TRUE, na.rm = TRUE)
stopifnot(all(c('REF_AREA', 'REF_SECTOR', 'FUNCTIONAL_CAT', 'TIME', 'obs_value') %in% names(f89_res_dt)))
f89_res_dt <- f89_res_dt[is.finite(obs_value), .(REF_AREA, REF_SECTOR, FUNCTIONAL_CAT, TIME = as.character(TIME), obs_value)]
f89_s12o <- as.data.table(aall["F89..S0.S12O.LE.."], .simple = TRUE, na.rm = TRUE)
stopifnot(all(c('REF_AREA', 'FUNCTIONAL_CAT', 'TIME', 'obs_value') %in% names(f89_s12o)))
f89_s12o <- f89_s12o[is.finite(obs_value), .(REF_AREA, FUNCTIONAL_CAT, TIME = as.character(TIME), sector_total = obs_value)]
f89_res_w <- dcast(f89_res_dt[REF_SECTOR %in% c('S0', 'S1', 'S2')], REF_AREA + FUNCTIONAL_CAT + TIME ~ REF_SECTOR, value.var = 'obs_value')
f89_miss <- setdiff(c('S0', 'S1', 'S2'), names(f89_res_w))
if (length(f89_miss)) f89_res_w[, (f89_miss) := NA_real_]
f89_res_w <- merge(f89_res_w, f89_s12o, by = f89_key)
f89_res_w[, res_total := fifelse(!is.na(S1) & !is.na(S2), S1 + S2, S0 + sector_total)]
f89_res_dt <- merge(f89_res_dt, f89_res_w[!is.na(res_total) & res_total > 0, c(f89_key, 'sector_total', 'res_total'), with = FALSE], by = f89_key, all.x = TRUE)
f89_res_dt[!is.na(res_total), obs_value := obs_value * sector_total / res_total]
# a negative residual is set to zero before it is written (24 Nov 2026, decided by Stefano, as in 014 for F51M)
f89_res_dt[obs_value < 0, obs_value := 0]
aall['F89...S12O.LE..', usenames = TRUE, onlyna = TRUE] <- as.md3(f89_res_dt[, .(REF_AREA, REF_SECTOR, FUNCTIONAL_CAT, TIME, obs_value)])
rm(f89_res, f89_res_dt, f89_s12o, f89_res_w, f89_miss, f89_key); gc()
dimnames(aall)
saveRDS(aall, file.path(data_dir, 'intermediate_domestic_data_files/aall_f89.rds'))

## TO DO (24 Nov 2026, next round)
## - where S13 has a total but the divisor is missing or zero the old rule still writes the figure of the whole
##   economy: check_domestic_split_after.R counts what is left above the total
## - the pieces of the whole economy (towards residents as total minus rest of the world, the zeros) are in part
##   written by this script: the cells brought to the total of S13 inherit them
## - the other sectors that have a total from the source keep empty pieces (decided 24 Nov 2026: nothing that is
##   empty today is filled); to take up again with the proportional split discussed that day
## - negative stocks: the residual towards residents and the residual to S12O are set to zero where negative (24 Nov
##   2026). Left as they are: the negative cells of the source, and the cells of S13 that take a share of a negative
##   cell of the source. The cause is upstream: the piece towards the rest of the world comes from the balance of
##   payments and the total from the financial accounts, and the two do not fit
## - paragraph for the documentation (JRC148482, Table 19 and the tables it contradicts, 6, 29, 30)