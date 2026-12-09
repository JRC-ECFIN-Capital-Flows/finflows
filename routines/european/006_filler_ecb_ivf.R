

library(MDstats); library(MD3); library(data.table)

data_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

ea_start <- c(EA11 = '1999q1', EA12 = '2001q1', EA13 = '2007q1', EA15 = '2008q1', EA16 = '2009q1',
              EA17 = '2011q1', EA18 = '2014q1', EA19 = '2015q1', EA20 = '2023q1', EA21 = '2026q1')

qnum <- function(q) as.integer(substr(q, 1, 4)) * 4L + as.integer(substr(q, 6, 6))

# ==============================================================================
# 1. LOAD pipeline state and IVF data
# ==============================================================================

aa = readRDS(file.path(data_dir, 'aa_iip_shss.rds')); gc()
ll = readRDS(file.path(data_dir, 'll_iip_shss.rds')); gc()

aa_time <- sprintf('%sq%s', substr(as.character(dimnames(aa)$TIME), 1, 4), substr(as.character(dimnames(aa)$TIME), 6, 6))
ll_time <- sprintf('%sq%s', substr(as.character(dimnames(ll)$TIME), 1, 4), substr(as.character(dimnames(ll)$TIME), 6, 6))

# ==============================================================================
# 2. ASSET SIDE: recode areas on a data.table, then write per instrument
# ==============================================================================

ivf_assets = readRDS(file.path(data_dir, 'ivf_assets.rds')); gc()

iv = as.data.table(ivf_assets, .simple = TRUE)
iv = iv[!is.na(obs_value), .(REF_AREA, INSTR, MATURITY, STO, COUNTERPART_AREA, COUNTERPART_SECTOR, TIME = as.character(TIME), obs_value)]
rm(ivf_assets); gc()

iv = iv[TIME >= '1999q1' & TIME %in% aa_time]

iv[, EA := names(ea_start)[findInterval(qnum(TIME), qnum(ea_start))]]

u5_rep = unique(iv[COUNTERPART_AREA == 'U5' & REF_AREA != 'U2', REF_AREA])

iv[, COUNTERPART_AREA := fcase(
  REF_AREA != 'U2' & COUNTERPART_AREA == 'U6', 'W2',
  REF_AREA == 'U2' & COUNTERPART_AREA == 'U2', 'W2',
  COUNTERPART_AREA == 'U4', paste0('EXT_', EA),
  default = COUNTERPART_AREA)]

iv_ea = iv[REF_AREA != 'U2' & ((COUNTERPART_AREA == 'U5' & REF_AREA %in% u5_rep) |
                                 (COUNTERPART_AREA == 'U2' & !(REF_AREA %in% u5_rep)))]
iv_ea[, COUNTERPART_AREA := EA]
iv = rbind(iv, iv_ea); rm(iv_ea)

iv[REF_AREA == 'U2', REF_AREA := EA]
iv[, EA := NULL]

stopifnot(!anyDuplicated(iv, by = c('REF_AREA', 'INSTR', 'MATURITY', 'STO', 'COUNTERPART_AREA', 'COUNTERPART_SECTOR', 'TIME')))

# --- Loans (F4): maturity-split ---
aa[F4..S124..._T..,  usenames = TRUE, onlyna = TRUE] = as.md3(iv[INSTR == 'F4' & MATURITY == 'A', .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR, TIME, obs_value)])
aa[F4S..S124..._T.., usenames = TRUE, onlyna = TRUE] = as.md3(iv[INSTR == 'F4' & MATURITY == 'F', .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR, TIME, obs_value)])
aa[F4L..S124..._T.., usenames = TRUE, onlyna = TRUE] = as.md3(iv[INSTR == 'F4' & MATURITY == 'K', .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR, TIME, obs_value)])

# --- Debt securities (F3): maturity-split ---
aa[F3..S124..._T..,  usenames = TRUE, onlyna = TRUE] = as.md3(iv[INSTR == 'F3' & MATURITY == 'A', .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR, TIME, obs_value)])
aa[F3S..S124..._T.., usenames = TRUE, onlyna = TRUE] = as.md3(iv[INSTR == 'F3' & MATURITY == 'F', .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR, TIME, obs_value)])
aa[F3L..S124..._T.., usenames = TRUE, onlyna = TRUE] = as.md3(iv[INSTR == 'F3' & MATURITY == 'K', .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR, TIME, obs_value)])

# --- Equity and IF shares, deposits: maturity A only ---
aa[F5..S124..._T..,   usenames = TRUE, onlyna = TRUE] = as.md3(iv[INSTR == 'F5'   & MATURITY == 'A', .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR, TIME, obs_value)])
aa[F51..S124..._T..,  usenames = TRUE, onlyna = TRUE] = as.md3(iv[INSTR == 'F51'  & MATURITY == 'A', .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR, TIME, obs_value)])
aa[F511..S124..._T.., usenames = TRUE, onlyna = TRUE] = as.md3(iv[INSTR == 'F511' & MATURITY == 'A', .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR, TIME, obs_value)])
aa[F52..S124..._T..,  usenames = TRUE, onlyna = TRUE] = as.md3(iv[INSTR == 'F52'  & MATURITY == 'A', .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR, TIME, obs_value)])
aa[F2M..S124..._T.., usenames = TRUE, onlyna = TRUE] = as.md3(iv[INSTR == 'F2M'  & MATURITY == 'A', .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR, TIME, obs_value)])

rm(iv); gc()

# --- Derive F52 = F5 - F51 where direct F52 is still missing ---
aa[F52..S124..._T.., onlyna = TRUE] = aa[F5..S124..._T..] - aa[F51..S124..._T..]

# --- Derive F51M = F51 - F511 (unlisted shares) where F51M is missing ---
aa[F51M..S124..._T.., onlyna = TRUE] = aa[F51..S124..._T..] - aa[F511..S124..._T..]

gc()

# ==============================================================================
# 3. LIABILITY SIDE: L30 -> F52 (fund shares issued by S124), holder area and
#    sector are the counterparts; maturity A (total). Same area rule.
# ==============================================================================

ivf_liab = readRDS(file.path(data_dir, 'ivf_liab.rds')); gc()

il = as.data.table(ivf_liab, .simple = TRUE)
il = il[!is.na(obs_value) & MATURITY == 'A', .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR, TIME = as.character(TIME), obs_value)]
rm(ivf_liab); gc()

il = il[TIME >= '1999q1' & TIME %in% ll_time]

il[, EA := names(ea_start)[findInterval(qnum(TIME), qnum(ea_start))]]

u5_rep = unique(il[COUNTERPART_AREA == 'U5' & REF_AREA != 'U2', REF_AREA])

il[, COUNTERPART_AREA := fcase(
  REF_AREA != 'U2' & COUNTERPART_AREA == 'U6', 'W2',
  REF_AREA == 'U2' & COUNTERPART_AREA == 'U2', 'W2',
  COUNTERPART_AREA == 'U4', paste0('EXT_', EA),
  default = COUNTERPART_AREA)]

il_ea = il[REF_AREA != 'U2' & ((COUNTERPART_AREA == 'U5' & REF_AREA %in% u5_rep) |
                                 (COUNTERPART_AREA == 'U2' & !(REF_AREA %in% u5_rep)))]
il_ea[, COUNTERPART_AREA := EA]
il = rbind(il, il_ea); rm(il_ea)

il[REF_AREA == 'U2', REF_AREA := EA]
il[, EA := NULL]

stopifnot(!anyDuplicated(il, by = c('REF_AREA', 'STO', 'COUNTERPART_AREA', 'COUNTERPART_SECTOR', 'TIME')))

ll[F52...S124.._T.., usenames = TRUE, onlyna = TRUE] = as.md3(il)

rm(il); gc()

# ==============================================================================
# 4. SAVE
# ==============================================================================

saveRDS(aa, file.path(data_dir, 'aa_iip_ivf.rds'))
saveRDS(ll, file.path(data_dir, 'll_iip_ivf.rds'))

saveRDS(aa, file.path(data_dir, 'vintages/aa_iip_ivf_' %&% format(Sys.time(), '%F') %&% '_.rds'))
saveRDS(ll, file.path(data_dir, 'vintages/ll_iip_ivf_' %&% format(Sys.time(), '%F') %&% '_.rds'))