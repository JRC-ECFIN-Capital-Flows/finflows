# ==============================================================================
# 017_F6.R
# Filling of F6 (insurance & pensions) into aall. Saves aall_F6.rds.
# Requires: 012_loading_F81_F89_F6.R to have been run first.
# 19 Nov 2026: the sector identities that closed this script (S12K = S121 + S12T, S12 = S12K + S124 + S12Q + S12O,
# the S12.S12 block) and the save of aall_domestic.rds moved to the next step, 018_sector_aggregates.R. Nothing
# else changed here.
# ==============================================================================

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

# --- Load previously saved data ---
aall <- readRDS(file.path(data_dir, "intermediate_domestic_data_files/aall_f89.rds"));gc()

# Inf (from divisions upstream) becomes NA, all instruments
aall["....LE.."][which(aall["....LE.."] == Inf)] <- NA
aall["....LE.."][which(aall["....LE.."] == -Inf)] <- NA
gc()

insurancepensions <- readRDS(file.path(data_dir, "insurancepensions.rds"))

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
insurancepensions_dims <- names(dimnames(insurancepensions))
insurancepensions_dt <- as.data.table(insurancepensions, .simple = TRUE, na.rm = TRUE)
insurancepensions_dt <- insurancepensions_dt[!is.na(obs_value)]
insurancepensions_dt[, TIME := as.character(TIME)]
insurancepensions_dt <- merge(insurancepensions_dt, xr_dt, by = c('REF_AREA', 'TIME'), all.x = TRUE)
insurancepensions_dt[REF_AREA %in% c('I7', 'I8', 'I9', 'I10'), rate := 1]
stopifnot(insurancepensions_dt[is.na(rate), .N] == 0)
insurancepensions_dt[, obs_value := obs_value * rate]
insurancepensions_dt[, rate := NULL]
insurancepensions <- as.md3(insurancepensions_dt[, c(insurancepensions_dims, 'obs_value'), with = FALSE])
insurancepensions <- aperm(insurancepensions, match(insurancepensions_dims, names(dimnames(insurancepensions))))
stopifnot(identical(names(dimnames(insurancepensions)), insurancepensions_dims))
rm(xr_dt, insurancepensions_dt, insurancepensions_dims); gc()
bopf6a <- readRDS(file.path(data_dir, "bopf6a.rds"))
bopf6q <- readRDS(file.path(data_dir, "bopf6q.rds"))

# --- Prepare working object ---
af6_=aall['F6....LE._T+_S+_O.1999q1:']
insurancepensions=add.dim(insurancepensions,.dimname = 'FUNCTIONAL_CAT',.dimcodes = '_T')
dimnames(insurancepensions)[[1]]='_T'
af6=merge(insurancepensions, af6_,along = 'FUNCTIONAL_CAT')

names(dimnames(bopf6a))[1]=names(dimnames(bopf6q))[1]='REF_AREA'  
names(dimnames(bopf6q))[2]=names(dimnames(bopf6a))[2]='REF_SECTOR'
# Eurostat country codes to the codes of aall (23 Nov 2026, decided by Stefano): EL to GR and UK to GB, so that Greece
# and the United Kingdom are one reporter each in aall (until today the balance of payments series entered under EL
# and UK, next to the ECB QSA extract under GR and GB). A code ccode does not know keeps its name (leaveifNA)
dimnames(bopf6a)$REF_AREA = ccode(dimnames(bopf6a)$REF_AREA, 2, 'iso2m', leaveifNA=TRUE)
dimnames(bopf6q)$REF_AREA = ccode(dimnames(bopf6q)$REF_AREA, 2, 'iso2m', leaveifNA=TRUE)

af6['_O....'] <- NA

################ASSETS
af6['_O...S2.',onlyna=TRUE]<-bopf6q["..A_LE.1998q4:"]
af6['_O...S2.',onlyna=TRUE]<-bopf6a["..A_LE.1998q4:"]

af6['_S...S2.',onlyna=TRUE]<-af6['_O...S2.']

############LIABILITIES
bopf6q_liab=copy(bopf6q)
names(dimnames(bopf6q_liab))[2]='COUNTERPART_SECTOR'

bopf6a_liab=copy(bopf6a)
names(dimnames(bopf6a_liab))[2]='COUNTERPART_SECTOR'

af6['_O..S2..',onlyna=TRUE]<-bopf6q_liab["..L_LE.1998q4:"]
af6['_O..S2..',onlyna=TRUE]<-bopf6a_liab["..L_LE.1998q4:"]

af6['_S..S2..',onlyna=TRUE]<-af6['_O..S2..']

######FILLING
aall[F6....LE..,onlyna=TRUE]<-af6[....]
# Stocks first (24 Nov 2026, decided by Stefano): where the piece towards the rest of the world (balance of
# payments) exceeds the total (financial accounts), the residual towards residents would be negative: it is set to
# zero and the piece towards the rest of the world is left as it is, as in 014_fill_unlisted_equity_domestic.R
# for F51M. Only the cells computed here: a cell from the source is never touched (onlyna). The lines below then
# fill what is left.
temp <- aall['F6..S0..LE..'] - aall['F6..S2..LE..']
temp[which(temp < 0)] <- 0
aall['F6..S1..LE..', onlyna=TRUE] <- temp
temp1 <- aall['F6...S0.LE..'] - aall['F6...S2.LE..']
temp1[which(temp1 < 0)] <- 0
aall['F6...S1.LE..', onlyna=TRUE] <- temp1

# Compute S1 residuals directly on aall (7 dimensions)
# Assets (REF_SECTOR position 3)
temp<- aall['F6..S0....'] - aall['F6..S2....']
aall['F6..S1....', onlyna=TRUE] <-temp
# Liabilities (COUNTERPART_SECTOR position 4)
temp1 <- aall['F6...S0...'] - aall['F6...S2...']
aall['F6...S1...', onlyna=TRUE]<-temp1
# Set all F6 sectors to 0 where S0 counterpart is 0
temp=aall["F6....LE.."]
temp[temp[,"S0",,,]==0]=0
temp[temp[,,"S0",,]==0]=0
aall["F6....LE..", onlyna=TRUE]<-temp
rm(temp, temp1)
#### create object where we store ref sector S0 or S1
F6_total<-aall[F6..S0..LE..]
F6_total["...",onlyna=TRUE]<-aall[F6..S1..LE..]

# --- Households, where they have a total from the source (24 Nov 2026, decided by Stefano) ---
# Found on 24 Nov 2026 (check_domestic_parts_vs_totals.R, check_domestic_rules_on_data.R): the rule below gives S1M
# what all holders hold (F6_total) cell by cell, also where the source already gives the total of S1M, so the pieces
# exceed the total (DE 2025q4: total 2,617,357, towards residents 2,863,514 plus rest of the world 61,582).
# The same rule was in the copy of 13 May 2026. Same decision as in 015_F81.R and 016_F89.R, on the holder side:
# where S1M has a total from the source (towards S0), the cells the rule below would fill get the cell of F6_total
# brought to that total:
#     cell[S1M, counterpart] = F6_total[counterpart] * total[S1M] / (F6_total[S1] + F6_total[S2])
# The reference is F6_total itself, what all holders hold (holder S0, and the resident holders S1 where S0 is
# missing), for every counterpart: residents, rest of the world and every single sector, S12Q included. Decided on
# the first run of 24 Nov 2026: with the resident holders as the reference only the cells towards residents and the
# rest of the world were corrected, because the resident holders have no cell by single sector, and the sectors
# kept adding up to the old figure (DE 2025q4: S11 358,403 plus S12 2,505,111 = 2,863,514).
# Where F6_total towards the rest of the world is missing, the divisor is F6_total towards residents alone: the
# households then have their whole total towards residents and the cell towards the rest of the world stays empty
# as before (decided 24 Nov 2026 on EA19 2022q4: total 8,122,196, F6_total towards residents 9,120,175 and nothing
# towards the rest of the world; dividing by the total of the resident holders, 8,743,605, left 8,472,003, above
# the total). With this divisor a piece can never exceed the total. Where F6_total towards residents is missing
# nothing is written here.
# Written only where the cell is empty, before the rule below: a cell from the source and the zeros written above
# are never touched. Where S1M has no total, or the divisor is missing or zero, nothing is written here and the
# rule below applies as before. No other holder sector is touched.
# S12Q: the three lines of the rule below (value put aside, rule, value put back) rely on a plain MD3 assignment
# writing NA over a value. On the first run of 24 Nov 2026 it did not (DE 2025q4, S1M towards S12Q 2,378,517, the
# figure of F6_total, against a residual of 2,074,166). With S12Q in the block above the result no longer depends
# on it: the value put aside and put back is the one written here.
f6_cols <- c('REF_AREA', 'REF_SECTOR', 'COUNTERPART_SECTOR', 'FUNCTIONAL_CAT', 'TIME', 'obs_value')
f6_key  <- c('REF_AREA', 'FUNCTIONAL_CAT', 'TIME')
f6_dt <- as.data.table(aall["F6....LE.."], .simple = TRUE, na.rm = TRUE)
stopifnot(all(f6_cols %in% names(f6_dt)))
f6_dt <- f6_dt[is.finite(obs_value), f6_cols, with = FALSE]
f6_dt[, TIME := as.character(TIME)]
# F6_total as a table: holder S0, and holder S1 where S0 is missing, one row per counterpart
f6_ref <- dcast(f6_dt[REF_SECTOR %in% c('S0', 'S1')], REF_AREA + COUNTERPART_SECTOR + FUNCTIONAL_CAT + TIME ~ REF_SECTOR, value.var = 'obs_value')
f6_miss <- setdiff(c('S0', 'S1'), names(f6_ref))
if (length(f6_miss)) f6_ref[, (f6_miss) := NA_real_]
f6_ref[, ref_value := fifelse(!is.na(S0), S0, S1)]
f6_ref <- f6_ref[!is.na(ref_value), .(REF_AREA, COUNTERPART_SECTOR, FUNCTIONAL_CAT, TIME, ref_value)]
# what the total of the households is divided by
f6_den <- dcast(f6_ref[COUNTERPART_SECTOR %in% c('S1', 'S2')], REF_AREA + FUNCTIONAL_CAT + TIME ~ COUNTERPART_SECTOR, value.var = 'ref_value')
f6_miss <- setdiff(c('S1', 'S2'), names(f6_den))
if (length(f6_miss)) f6_den[, (f6_miss) := NA_real_]
f6_den[, ref_total := fifelse(!is.na(S2), S1 + S2, S1)]
f6_den <- f6_den[!is.na(ref_total) & ref_total != 0, c(f6_key, 'ref_total'), with = FALSE]
# the total of the households
f6_tot <- f6_dt[REF_SECTOR == 'S1M' & COUNTERPART_SECTOR == 'S0', .(REF_AREA, FUNCTIONAL_CAT, TIME, sector_total = obs_value)]
f6_new <- merge(f6_ref[COUNTERPART_SECTOR != 'S0'], f6_tot, by = f6_key)
f6_new <- merge(f6_new, f6_den, by = f6_key)
f6_new[, obs_value := ref_value * sector_total / ref_total]
f6_new <- f6_new[is.finite(obs_value)]
aall['F6..S1M..LE..', usenames = TRUE, onlyna = TRUE] <- as.md3(f6_new[, .(REF_AREA, COUNTERPART_SECTOR, FUNCTIONAL_CAT, TIME, obs_value)])
rm(f6_dt, f6_ref, f6_den, f6_miss, f6_tot, f6_new, f6_cols, f6_key); gc()

#now we want to attribute to ref sector S1M the value of S0 or S1 for all CP sectors except S12Q 
#so we take the S1M.S12Q value
F6_S1M_S12Q<-aall[F6..S1M.S12Q.LE..]
aall[F6..S1M..LE..,onlyna=TRUE]<-F6_total
aall[F6..S1M.S12Q.LE..]<-F6_S1M_S12Q
# a negative residual is set to zero before it is written (24 Nov 2026, decided by Stefano, as in 014 for F51M);
# the expression of the residual is unchanged
f6_res<-aall[F6..S1M.S1.LE..]-zerofiller(aall[F6..S1M.S121.LE..])-zerofiller(aall[F6..S1M.S12T.LE..])-zerofiller(aall[F6..S1M.S124.LE..])-zerofiller(aall[F6..S1M.S12O.LE..])-zerofiller(aall[F6..S1M.S12Q.LE..])-zerofiller(aall[F6..S1M.S13.LE..])-zerofiller(aall[F6..S1M.S11.LE..])-zerofiller(aall[F6..S1M.S1M.LE..])
f6_res[which(f6_res < 0)] <- 0
aall[F6..S1M.S12Q.LE..,onlyna=TRUE]<-f6_res
rm(F6_total, F6_S1M_S12Q, f6_res, af6, af6_, insurancepensions, bopf6a, bopf6q, bopf6a_liab, bopf6q_liab)

saveRDS(aall, file.path(data_dir, 'intermediate_domestic_data_files/aall_F6.rds'))

## TO DO (24 Nov 2026, next round)
## - where S1M has a total but F6_total towards residents is missing or zero, the old rule still writes what all
##   holders hold: check_domestic_split_after.R counts what is left above the total
## - EA18, EA19 and three quarters of EA20: F6_total has nothing towards the rest of the world, so the households
##   have their whole total towards residents (163 cells on the first run of 24 Nov 2026): to review with the source
## - the plain assignment of the rule (aall[F6..S1M.S12Q.LE..]<-F6_S1M_S12Q) does not write NA over a value (seen on
##   24 Nov 2026): where S1M has no total, S1M towards S12Q holds F6_total and the residual of the last line is not
##   written. To decide whether that is what is wanted
## - the other holder sectors that have a total from the source keep empty pieces (decided 24 Nov 2026)
## - negative stocks: the residual towards residents and the residual to S12Q are set to zero where negative (24 Nov
##   2026). Left as they are: the negative cells of the source and the cells of S1M that take a share of one. The
##   cause is upstream: rest of the world from the balance of payments, total from the financial accounts
## - paragraph for the documentation (JRC148482, Table 19)