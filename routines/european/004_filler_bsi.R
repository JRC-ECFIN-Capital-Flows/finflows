

library(MDstats); library(MD3); library(data.table)

data_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

# fixed compositions: first quarter of each (euro area: enlargements; EU: EU15,
# +10 in 2004q2, +BG RO in 2007q1 (EU27_2007), +HR in 2013q3 (EU28), -GB in 2020q1 (EU27))
ea_start <- c(EA11 = '1999q1', EA12 = '2001q1', EA13 = '2007q1', EA15 = '2008q1', EA16 = '2009q1',
              EA17 = '2011q1', EA18 = '2014q1', EA19 = '2015q1', EA20 = '2023q1', EA21 = '2026q1')
eu_start <- c(EU15 = '1999q1', EU25 = '2004q2', EU27_2007 = '2007q1', EU28 = '2013q3', EU27 = '2020q1')

qnum <- function(q) as.integer(substr(q, 1, 4)) * 4L + as.integer(substr(q, 6, 6))

## load filled iip bop
aa=readRDS(file.path(data_dir,'aa_bps.rds')); gc()   # 9 Nov 2026: input is 003's output (was aa_iip_cps, 002's output: 003 was skipped)
ll=readRDS(file.path(data_dir,'ll_bps.rds')); gc()

aa_time <- sprintf('%sq%s', substr(as.character(dimnames(aa)$TIME), 1, 4), substr(as.character(dimnames(aa)$TIME), 6, 6))
ll_time <- sprintf('%sq%s', substr(as.character(dimnames(ll)$TIME), 1, 4), substr(as.character(dimnames(ll)$TIME), 6, 6))

# ==============================================================================
# LOANS: the MFI is the creditor, so REF_AREA and REF_SECTOR = S12T are the aa
# convention already. Maturity A = total, F = up to 1 year, K = over 1 year.
# ==============================================================================

loans_bsi = readRDS(file.path(data_dir, 'bsi_loans.rds')); gc()

lo = as.data.table(loans_bsi, .simple = TRUE)
lo = lo[!is.na(obs_value), .(REF_AREA, MATURITY, STO, COUNTERPART_AREA, COUNTERPART_SECTOR, TIME = as.character(TIME), obs_value)]
rm(loans_bsi); gc()

lo = lo[REF_AREA != 'U5' & TIME >= '1999q1' & TIME %in% aa_time]

lo[, EA := names(ea_start)[findInterval(qnum(TIME), qnum(ea_start))]]
lo[, EU := names(eu_start)[findInterval(qnum(TIME), qnum(eu_start))]]

# reporters for which the ECB reports U5 (euro area excluding the reporter)
u5_rep = unique(lo[COUNTERPART_AREA == 'U5' & REF_AREA != 'U2', REF_AREA])

# exact equivalents: renamed
lo[, COUNTERPART_AREA := fcase(
  REF_AREA != 'U2' & COUNTERPART_AREA == 'U6', 'W2',
  REF_AREA == 'U2' & COUNTERPART_AREA == 'U2', 'W2',
  COUNTERPART_AREA == 'U4', paste0('EXT_', EA),
  COUNTERPART_AREA == 'U9', paste0('EXT_', EU),
  default = COUNTERPART_AREA)]

# fixed-composition euro area of the period: derived copy, originals kept
lo_ea = lo[REF_AREA != 'U2' & ((COUNTERPART_AREA == 'U5' & REF_AREA %in% u5_rep) |
                                 (COUNTERPART_AREA == 'U2' & !(REF_AREA %in% u5_rep)))]
lo_ea[, COUNTERPART_AREA := EA]
lo = rbind(lo, lo_ea); rm(lo_ea)

# aggregate reporter: fixed composition of the period
lo[REF_AREA == 'U2', REF_AREA := EA]
lo[, c('EA', 'EU') := NULL]

stopifnot(!anyDuplicated(lo, by = c('REF_AREA', 'MATURITY', 'STO', 'COUNTERPART_AREA', 'COUNTERPART_SECTOR', 'TIME')))

# loans to banks and to the central bank are deposits (26 Nov 2026, see the header)
bank_cp = c('S121', 'S122', 'S12K')
stopifnot(all(c('S1', 'S12K') %in% unique(lo$COUNTERPART_SECTOR)))

# the bank part of the total: loans (maturity A) towards banks plus central bank
lo_bank = lo[MATURITY == 'A' & COUNTERPART_SECTOR == 'S12K', .(REF_AREA, STO, COUNTERPART_AREA, TIME, bank = obs_value)]

# total loans towards the whole economy net of the bank part; where the bank part is missing the total is not written
lo_s1 = merge(lo[MATURITY == 'A' & COUNTERPART_SECTOR == 'S1', .(REF_AREA, STO, COUNTERPART_AREA, TIME, obs_value)], lo_bank,
              by = c('REF_AREA', 'STO', 'COUNTERPART_AREA', 'TIME'))
lo_s1 = lo_s1[, .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR = 'S1', TIME, obs_value = obs_value - bank)]

# loans: every sector but the banks and the central bank, and the net total
lo_loans = rbind(lo[MATURITY == 'A' & !(COUNTERPART_SECTOR %in% c(bank_cp, 'S1')),
                    .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR = as.character(COUNTERPART_SECTOR), TIME, obs_value)],
                 lo_s1)

# deposits held by banks: the BSI loans towards S121, S122, S12K, and the bank part towards the whole economy
lo_dep = rbind(lo[MATURITY == 'A' & COUNTERPART_SECTOR %in% bank_cp,
                  .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR = as.character(COUNTERPART_SECTOR), TIME, obs_value)],
               lo_bank[, .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR = 'S1', TIME, obs_value = bank)])

stopifnot(!anyDuplicated(lo_loans, by = c('REF_AREA', 'STO', 'COUNTERPART_AREA', 'COUNTERPART_SECTOR', 'TIME')),
          !anyDuplicated(lo_dep, by = c('REF_AREA', 'STO', 'COUNTERPART_AREA', 'COUNTERPART_SECTOR', 'TIME')))

lo_A = as.md3(lo_loans)
lo_D = as.md3(lo_dep)
lo_F = as.md3(lo[MATURITY == 'F' & !(COUNTERPART_SECTOR %in% bank_cp), .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR, TIME, obs_value)])
lo_K = as.md3(lo[MATURITY == 'K' & !(COUNTERPART_SECTOR %in% bank_cp), .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR, TIME, obs_value)])
rm(lo, lo_bank, lo_s1, lo_loans, lo_dep); gc()

aa[F4..S12T..._T.., usenames=TRUE, onlyna=TRUE] = lo_A
aa[F4..S12T..._O.., usenames=TRUE, onlyna=TRUE] = lo_A
aa[F4S..S12T..._T.., usenames=TRUE, onlyna=TRUE] = lo_F
aa[F4S..S12T..._O.., usenames=TRUE, onlyna=TRUE] = lo_F
aa[F4L..S12T..._T.., usenames=TRUE, onlyna=TRUE] = lo_K
aa[F4L..S12T..._O.., usenames=TRUE, onlyna=TRUE] = lo_K
# deposits held by banks with banks and central bank (the BSI "loans" towards S121, S122, S12K) and their total
# towards the whole economy, on the total and on other investment, only on empty cells
aa[F2M..S12T..._T.., usenames=TRUE, onlyna=TRUE] = lo_D
aa[F2M..S12T..._O.., usenames=TRUE, onlyna=TRUE] = lo_D
rm(lo_A, lo_F, lo_K, lo_D); gc()

# ==============================================================================
# DEPOSITS: the MFI is the debtor (ll, REF_SECTOR = S12T). 006 names the
# depositor sector REF_SECTOR; in ll the depositor is the creditor, so it
# becomes COUNTERPART_SECTOR. Maturity A (total) only. Same area rule.
# ==============================================================================

deposits_bsi = readRDS(file.path(data_dir, 'bsi_deposits.rds')); gc()

de = as.data.table(deposits_bsi, .simple = TRUE)
de = de[!is.na(obs_value) & MATURITY == 'A', .(REF_AREA, STO, COUNTERPART_AREA, COUNTERPART_SECTOR = REF_SECTOR, TIME = as.character(TIME), obs_value)]
rm(deposits_bsi); gc()

de = de[REF_AREA != 'U5' & TIME >= '1999q1' & TIME %in% ll_time]

de[, EA := names(ea_start)[findInterval(qnum(TIME), qnum(ea_start))]]
de[, EU := names(eu_start)[findInterval(qnum(TIME), qnum(eu_start))]]

u5_rep = unique(de[COUNTERPART_AREA == 'U5' & REF_AREA != 'U2', REF_AREA])

de[, COUNTERPART_AREA := fcase(
  REF_AREA != 'U2' & COUNTERPART_AREA == 'U6', 'W2',
  REF_AREA == 'U2' & COUNTERPART_AREA == 'U2', 'W2',
  COUNTERPART_AREA == 'U4', paste0('EXT_', EA),
  COUNTERPART_AREA == 'U9', paste0('EXT_', EU),
  default = COUNTERPART_AREA)]

de_ea = de[REF_AREA != 'U2' & ((COUNTERPART_AREA == 'U5' & REF_AREA %in% u5_rep) |
                                 (COUNTERPART_AREA == 'U2' & !(REF_AREA %in% u5_rep)))]
de_ea[, COUNTERPART_AREA := EA]
de = rbind(de, de_ea); rm(de_ea)

de[REF_AREA == 'U2', REF_AREA := EA]
de[, c('EA', 'EU') := NULL]

stopifnot(!anyDuplicated(de, by = c('REF_AREA', 'STO', 'COUNTERPART_AREA', 'COUNTERPART_SECTOR', 'TIME')))

de_A = as.md3(de)
rm(de); gc()

ll[F2M...S12T.._T.., usenames=TRUE, onlyna=TRUE] = de_A
ll[F2M...S12T.._O.., usenames=TRUE, onlyna=TRUE] = de_A
rm(de_A); gc()

# ==============================================================================
# SAVE
# ==============================================================================

saveRDS(aa,file.path(data_dir,'aa_iip_bsi.rds'))
saveRDS(ll,file.path(data_dir,'ll_iip_bsi.rds'))

saveRDS(aa,file.path(data_dir,paste0('vintages/aa_iip_bsi_', format(Sys.time(),'%F'), '_.rds')))
saveRDS(ll,file.path(data_dir,paste0('vintages/ll_iip_bsi_', format(Sys.time(),'%F'), '_.rds')))

