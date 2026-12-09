# ==============================================================================
# 018_sector_aggregates.R
# Last step of the domestic chain (split from 017_F6.R on 19 Nov 2026). Reads aall_F6.rds, builds the two sector
# aggregates of the financial sector where the sources do not give them, and saves aall_domestic.rds:
#   S12K = S121 + S12T                      (central bank + banks)
#   S12  = S12K + S124 + S12Q + S12O        (the whole financial sector)
# on both sides (holder: REF_SECTOR; issuer: COUNTERPART_SECTOR), every instrument, STO and functional category.
# The fill is onlyna: an aggregate that comes from a source is never touched.
#
# PRINCIPLE (Stefano, 16 to 19 Nov 2026): precision before coverage. Until 18 Nov the aggregates were the sum of the
# components that happened to be there. Now an aggregate is written only when the components that matter are there;
# otherwise it stays NA, and whoever uses the data fills the NA with assumptions of their own.
#
# RULE FOR S12K
#   S121 and S12T both there      S12K = S121 + S12T
#   S121 missing, S12T there      S12K = S12T where the central bank counts as zero; NA where the central bank matters
#   S121 there, S12T missing      NA, except monetary gold and SDRs (F1, both sides) and currency issued (F21):
#                                 S12K = S121
#   Where the central bank matters (table ESS below):
#     counterpart a resident sector, list decided on 17 Nov 2026
#       as holder   F2M vs S12T, S13;  F3 and F3L vs S13, S12T, S11, S12Q, S12O;  F3S vs S13, S11, S12O;
#                   F51M, F51 and F5 vs S11;  F81 vs S11;  F89 vs S13
#       as issuer   F2M vs S13, S12O;  F3S vs S13, S12T;  F4 vs S12T;  F51M vs S13;  F6 vs S1M
#     counterpart the rest of the world (S2, S21, S2I), decided on 19 Nov 2026 on economic grounds, with the weight of
#     the central bank against the banks towards S2 as a control (check_domestic_018_cb_equity_abroad.R)
#       as holder   debt securities (F3, F3L, F3S: 29 per cent pooled, above 90 outside the euro area) and equity and
#                   fund shares (F5, F51, F511, F512, F519, F51M, F52: negligible in the large countries, a third and
#                   more in the small ones; F519 is the share in the capital of the ECB)
#       as issuer   nothing: towards the rest of the world the central bank counts as zero on every instrument
#     instrument hierarchy: where the central bank matters for an instrument it matters for every broader instrument
#     that contains it, same side and counterpart (table PAR)
#     counterpart an aggregate: S1 when it matters towards at least one resident sector; S0 when it matters towards at
#     least one counterpart; S12K and S12 when it matters towards at least one of the sectors they contain
#   Everywhere else the central bank counts as zero when missing. Decided as zero on 17 Nov 2026 in particular:
#   deposits of S11 and S1M at the central bank, reserves (deposits issued by S121 and held by S12T), loans of the
#   central bank to banks (F4, F4L and F4S held by S121 vs S12T).
#
# RULE FOR S12
#   S12K not written while S121 or S12T is there       NA (no S12 over an empty S12K, no exception)
#   no essential component missing                     S12 = sum of the components, the missing ones as zero
#   one essential component missing                    written if the result is not zero, NA if it is zero
#   two or more essential components missing           NA
#   A component is essential unless it counts as zero when missing:
#     its weight in the complete sums is below 2 per cent (stocks, code _T, per side and instrument, computed here at
#     every run on the cells where the four components are all there);
#     decisions of 16 Nov 2026, issuer side: F4S, S12K counts as zero; F4 and F4L, S12K essential; F6 and its
#     sub-items, only S12Q essential.
#
# NOT BUILT HERE
#   F2, F21 and F2M towards S2, S0, S21 and S2I: currency and deposits of the central bank vs the euro area and the
#   rest of the world are filled from a source (ECB ILM) in the cross-border 007_s121_s12t_ea_agg.R, so no sum is
#   built on them before that source is in.
#
# CURRENCY HELD BY BANKS AND ISSUED BY THE CENTRAL BANK (23 Nov 2026, decided by Stefano)
#   The cash of banks is currency issued by the central bank, and that cell (F21 held by S12T, issuer S121) is in no
#   source. With the rule above the missing piece counted as zero, so the sums gave 'banks hold no currency issued by
#   banks and central bank' against a source total for S12K: Belgium 1999q4, S12K vs S12K 1,372.4 from the source,
#   central bank 10.0, banks 0. Where the source gives the total of the two towards themselves and both other pieces,
#   the missing piece is taken by difference, before the sums:
#       S12T vs S121 = S12K vs S12K - S121 vs S121 - S12T vs S12T        (Belgium: 1,372.4 - 10.0 - 0 = 1,362.4)
#   It rests on the hypothesis the rule already makes, that banks issue no currency (S121 vs S12T counts as zero).
#   onlyna; a negative stock is not written (27 cells on 23 Nov 2026, Italy, where the source total is zero and the
#   central bank holds currency of its own); flows are written with their sign. On 23 Nov 2026: 837 stock cells and
#   819 flow cells per category, all on year ends, like the source total.
#   A difference smaller than 1e-9 in absolute value is the noise of the subtraction and is written as zero (4 stock
#   cells of Malta on 23 Nov 2026, at -5.7e-15, were otherwise read as negative and left empty).
#
# DEPOSITS OF BANKS WITH BANKS UNDER ONE DEBTOR CODE (26 Nov 2026, decided by Stefano)
#   The deposits banks hold with banks sit under two debtor codes: F2M, S12T vs S12T, from the Eurostat annual accounts
#   (domestic 007, year-ends only), and F2M, S12T vs S122, from the ECB BSI (domestic 009, every quarter). For a
#   country the two are close (2024q4, MEUR: FR 2,542,953 and 2,573,102; DE 895,205 and 962,236; IT 197,153 and
#   246,039; ES 133,195 and 130,566). The S12.S12 block at the end sums the cells between S121, S12T, S124, S12Q,
#   S12O, so it found these deposits at year-end only and stepped up at every year-end in every reporter (FR, F2M,
#   S12 vs S12: 682,272 at 2024q3, 3,279,370 at 2024q4, 668,167 at 2025q1; 33 of 36 reporters had S12T vs S12T at
#   2024q4 and not at 2024q3). Before the sums, stocks only:
#     every reporter   S12T vs S12T takes the BSI figure of S12T vs S122 where it is empty; the year-end of 007 stays
#     EA20             S12T vs S12T takes the BSI figure on every quarter where the BSI has it, the year-end included:
#                      for the euro area the year-end of 007 is the sum of the member states (4,066,078 at 2024q4
#                      against 6,645,431 in the BSI, which has the area), as for the other two deposit cells of the
#                      area taken out of 007 on the same day. This one line overwrites (no onlyna) on a single address.
#   EA21 has no BSI figure and keeps the year-end of 007 only. The flows are not touched (see the TO DO).
#
# EURO AREA AS REPORTER, DEPOSITS BETWEEN CENTRAL BANK AND BANKS (26 Nov 2026, decided by Stefano)
#   For a country the deposits of the central bank with itself are small, so the rule above counts the central bank
#   as zero when it is missing towards S121 (and, as issuer, towards S12K). For the euro area that piece is the
#   positions between the central banks of the area (F2M, EA20, S121 vs S121, 2025q3: 3,692,667 MEUR, from the
#   quarterly counterpart file of 011_fill_CP.R). Where that file ends for EA20 (2025q3 for the series with the
#   central bank) the sums were built without it and the series dropped: S121 vs S12K 3,775,144 at 2025q3 and 92,622
#   at 2025q4; S12K vs S121 6,440,650 and 2,636,784; S12K vs S12K 12,908,408 at 2025q3 and 9,873,519 at 2026q1
#   (aall_domestic.rds of 26 Nov 2026 13:11). For EA20 and EA21, on F2M, the central bank now matters when the other
#   side is S121 or S12K, on both sides: with S121 vs S121 missing no sum is written and the cell stays NA (and S12
#   with it, by the rule for S12). This also empties the sums written before 2015, where the quarterly file has no
#   central bank detail yet and the sum was the banks alone.
#
# TO DO
#   - Cross-border chain: 001_prep_aalldomestic.R moves the cells towards S2 and S0 to WRL_REST and W0 without
#     computing any sector sum, and 007 fills S121 after that. S12K and S12 towards the rest of the world for F2, F21
#     and F2M have to be built there, after 007; for the other instruments the sums built here are not recomputed
#     when a cross-border filler changes one of the components. To be designed when the cross-border chain is rerun.
#   - S12.S12 (block of Erza and Stefan at the end): it is the sum of whatever is there in the intra-financial block
#     and it overwrites, the opposite of the rule above. Left as it is, to be discussed with them.
#   - Reserves (deposits of banks at the central bank) count as zero when S121 is missing: ECB ILM as a source.
#   - Instruments are treated one by one: S12 of a narrow instrument can be written while S12 of the broader one is NA
#     and the other way round (decided 19 Nov 2026: each row stands on its own components).
#   - A map of the central bank by reporter for equity and fund shares held abroad would be more accurate than one
#     rule for all (small against large countries); not done, it would be a hand-kept list.
#   - 26 Nov 2026, euro area as reporter, deposits: the rule above is applied to EA20 and EA21 only. EA18 and EA19
#     are not touched: whether their sums between central bank and banks are built without S121 vs S121 was not
#     looked at. The S12.S12 block at the end sums whatever is there, so F2M of EA20, S12 vs S12, still loses the
#     central bank piece from 2025q4 (to be discussed with Erza and Stefan with that block). Why the EA20 series of
#     Eurostat nasq_10_f_cp end in 2025q3 / 2025q4 while EA21 goes on is not known.
#   - 26 Nov 2026, deposits of banks with banks: the flows of F2M, S12T vs S12T, are not filled from the BSI. 007
#     writes there the annual flow on Q4; quarterly BSI flows beside it on the other quarters would count the year
#     twice, and replacing the Q4 figure is a choice not taken. So the flows of F2M, S12 vs S12, still have the
#     year-end piece only. A small year-end difference between the two sources stays in the stocks of the countries
#     (2024q4: FR about 30,000, DE 67,000, IT 49,000, ES 3,000); seen at 2024q4 for these four only. EA21 keeps the
#     year-end step (no BSI figure under EA21).
#   - NEXT LOADING (26 Nov 2026, decided by Stefano): the S12.S12 block is left as it is on the assumption that the
#     next loading of Eurostat nasq_10_f_cp (007_load_counterpart_info.R, cpq_new.rds) brings 2025q4 for EA20. To
#     check then: F2M of EA20, S121 vs S121, S121 vs S12K, S12K vs S121 at 2025q4 come back from the source, and S12
#     vs S12 no longer drops there. Until then, in the dataset of this round, F2M of EA20 S12 vs S12 is lower from
#     2025q4 by the central bank piece (about 3.7 million MEUR, not read on the cell). The same block steps up at
#     2015q1, where the quarterly file starts to have S121 vs S121: not treated.
# ==============================================================================

library(MDstats)
library(MD3)
library(data.table)

data_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

aall <- readRDS(file.path(data_dir, 'intermediate_domestic_data_files/aall_F6.rds')); gc()
stopifnot(identical(names(dimnames(aall)), c('INSTR', 'REF_AREA', 'REF_SECTOR', 'COUNTERPART_SECTOR', 'STO', 'FUNCTIONAL_CAT', 'TIME')))
stopifnot(all(c('S121', 'S12T', 'S12K', 'S124', 'S12Q', 'S12O', 'S12') %in% dimnames(aall)$REF_SECTOR),
          all(c('S121', 'S12T', 'S12K', 'S124', 'S12Q', 'S12O', 'S12') %in% dimnames(aall)$COUNTERPART_SECTOR))

aall[....._T.,onlyna=TRUE]<-aall[....._S.]
gc()

######THE MAPS
THR     <- 2
FOREIGN <- c('S2', 'S0', 'S21', 'S2I')
LATER   <- c('F2', 'F21', 'F2M')

# direct parent of each instrument, and all its ancestors
PAR <- rbind(
  data.table(child = c('F2M', 'F21', 'F22', 'F29'), parent = 'F2'),
  data.table(child = c('F3S', 'F3L'), parent = 'F3'),
  data.table(child = c('F4S', 'F4L'), parent = 'F4'),
  data.table(child = c('F51M', 'F511', 'F512', 'F519'), parent = 'F51'),
  data.table(child = c('F51', 'F52'), parent = 'F5'),
  data.table(child = c('F521', 'F522'), parent = 'F52'),
  data.table(child = c('F61', 'F62', 'F63', 'F64', 'F65', 'F66', 'F6M', 'F6N', 'F6O', 'F6P'), parent = 'F6'),
  data.table(child = c('F81', 'F89'), parent = 'F8'),
  data.table(child = c('F1', 'F2', 'F3', 'F4', 'F5', 'F6', 'F7', 'F8'), parent = 'F'))
UP  <- PAR[, .(mid = child, top = parent)]
A2  <- merge(PAR, UP, by.x = 'parent', by.y = 'mid', allow.cartesian = TRUE)[, .(child, parent = top)]
A3  <- merge(A2, UP, by.x = 'parent', by.y = 'mid', allow.cartesian = TRUE)[, .(child, parent = top)]
ANC <- unique(rbind(PAR, A2, A3))

# where the central bank matters: side, instrument, counterpart
ESS <- rbind(
  data.table(side = 'holder', INSTR = 'F2M',  OTHER = c('S12T', 'S13')),
  data.table(side = 'holder', INSTR = 'F3',   OTHER = c('S13', 'S12T', 'S11', 'S12Q', 'S12O')),
  data.table(side = 'holder', INSTR = 'F3L',  OTHER = c('S13', 'S12T', 'S11', 'S12Q', 'S12O')),
  data.table(side = 'holder', INSTR = 'F3S',  OTHER = c('S13', 'S11', 'S12O')),
  data.table(side = 'holder', INSTR = c('F51M', 'F51', 'F5'), OTHER = 'S11'),
  data.table(side = 'holder', INSTR = 'F81',  OTHER = 'S11'),
  data.table(side = 'holder', INSTR = 'F89',  OTHER = 'S13'),
  data.table(side = 'issuer', INSTR = 'F2M',  OTHER = c('S13', 'S12O')),
  data.table(side = 'issuer', INSTR = 'F3S',  OTHER = c('S13', 'S12T')),
  data.table(side = 'issuer', INSTR = 'F4',   OTHER = 'S12T'),
  data.table(side = 'issuer', INSTR = 'F51M', OTHER = 'S13'),
  data.table(side = 'issuer', INSTR = 'F6',   OTHER = 'S1M'),
  data.table(side = 'holder', CJ(INSTR = c('F3', 'F3L', 'F3S', 'F5', 'F51', 'F511', 'F512', 'F519', 'F51M', 'F52'), OTHER = c('S2', 'S21', 'S2I'))))
ESS <- unique(rbind(ESS, merge(ESS, ANC, by.x = 'INSTR', by.y = 'child', allow.cartesian = TRUE)[, .(side, INSTR = parent, OTHER)]))
ESS <- unique(rbind(ESS,
                    ESS[!(OTHER %in% FOREIGN), .(side, INSTR, OTHER = 'S1')],
                    ESS[, .(side, INSTR, OTHER = 'S0')],
                    ESS[OTHER %in% c('S121', 'S12T'), .(side, INSTR, OTHER = 'S12K')],
                    ESS[OTHER %in% c('S121', 'S12T', 'S124', 'S12Q', 'S12O'), .(side, INSTR, OTHER = 'S12')]))

######THE FUNCTIONS
# query string of one instrument and a set of sectors on one side, every other dimension open, built by dimension name
by_name <- function(x, instr, secdim, secs){
  dn <- dimnames(x); nm <- names(dn)
  q <- rep('', length(nm))
  q[nm == 'INSTR'] <- instr
  q[nm == secdim] <- paste(intersect(secs, dn[[secdim]]), collapse = '+')
  paste(q, collapse = '.')
}

# the observed cells of one instrument, one column per sector of the side (as.data.table(.simple = TRUE) returns the
# observed cells only, so a sector that is NA in a cell is NA in its column)
sectors_wide <- function(x, instr, secdim, secs){
  dt <- as.data.table(x[by_name(x, instr, secdim, secs)], .simple = TRUE)
  if (nrow(dt) == 0) return(NULL)
  dt[, TIME := as.character(TIME)]
  dt <- dt[!is.na(obs_value)]
  if (nrow(dt) == 0) return(NULL)
  keys <- setdiff(names(dt), c(secdim, 'obs_value'))
  w <- dcast(dt, as.formula(paste(paste(keys, collapse = ' + '), '~', secdim)), value.var = 'obs_value')
  miss_cols <- setdiff(secs, names(w))
  if (length(miss_cols) > 0) w[, (miss_cols) := NA_real_]
  w
}

# S12K = S121 + S12T. side = 'holder' sums over REF_SECTOR, side = 'issuer' over COUNTERPART_SECTOR
build_s12k <- function(aall, instr, sd){
  secdim <- if (sd == 'holder') 'REF_SECTOR' else 'COUNTERPART_SECTOR'
  othdim <- if (sd == 'holder') 'COUNTERPART_SECTOR' else 'REF_SECTOR'
  w <- sectors_wide(aall, instr, secdim, c('S121', 'S12T'))
  if (is.null(w)) return(aall)
  if (instr %in% LATER) w <- w[!(w[[othdim]] %in% FOREIGN)]
  if (nrow(w) == 0) return(aall)
  cb_matters <- w[[othdim]] %in% ESS[side == sd & INSTR == instr, OTHER]
  # euro area as reporter (EA20, EA21), deposits: no sum without the central bank piece when the other side is the
  # central bank or banks plus central bank (26 Nov 2026, see the header)
  stopifnot('REF_AREA' %in% names(w))
  cb_matters <- cb_matters | (instr == 'F2M' & w[[othdim]] %in% c('S121', 'S12K') & w[['REF_AREA']] %in% c('EA20', 'EA21'))
  cb_alone   <- instr == 'F1' | (sd == 'issuer' & instr == 'F21')
  w[, obs_value := fifelse(!is.na(S121) & !is.na(S12T), S121 + S12T,
                           fifelse(is.na(S121) & !is.na(S12T) & !cb_matters, S12T,
                                   fifelse(!is.na(S121) & is.na(S12T) & cb_alone, S121, NA_real_)))]
  w <- w[!is.na(obs_value)]
  if (nrow(w) == 0) return(aall)
  w[, c('S121', 'S12T') := NULL]
  aall[by_name(aall, instr, secdim, 'S12K'), usenames = TRUE, onlyna = TRUE] <- as.md3(w)
  aall
}

# the components of S12 that count as zero when missing, per instrument: weight below THR per cent in the complete
# sums (stocks, code _T), then the decisions of 16 Nov 2026 on the issuer side
zero_components <- function(aall, sd){
  secdim <- if (sd == 'holder') 'REF_SECTOR' else 'COUNTERPART_SECTOR'
  othdim <- if (sd == 'holder') 'COUNTERPART_SECTOR' else 'REF_SECTOR'
  dn <- dimnames(aall); nm <- names(dn)
  q <- rep('', length(nm))
  q[nm == secdim] <- paste(intersect(c('S12K', 'S124', 'S12Q', 'S12O'), dn[[secdim]]), collapse = '+')
  q[nm == 'STO'] <- 'LE'
  q[nm == 'FUNCTIONAL_CAT'] <- '_T'
  dt <- as.data.table(aall[paste(q, collapse = '.')], .simple = TRUE)
  dt[, TIME := as.character(TIME)]
  dt <- dt[!is.na(obs_value) & !(dt[[othdim]] %in% c('S12', 'S12K'))]
  keys <- setdiff(names(dt), c(secdim, 'obs_value'))
  w <- dcast(dt, as.formula(paste(paste(keys, collapse = ' + '), '~', secdim)), value.var = 'obs_value')
  miss_cols <- setdiff(c('S12K', 'S124', 'S12Q', 'S12O'), names(w))
  if (length(miss_cols) > 0) w[, (miss_cols) := NA_real_]
  w[, n4 := (!is.na(S12K)) + (!is.na(S124)) + (!is.na(S12Q)) + (!is.na(S12O))]
  w[, tot4 := fifelse(is.na(S12K), 0, abs(S12K)) + fifelse(is.na(S124), 0, abs(S124)) + fifelse(is.na(S12Q), 0, abs(S12Q)) + fifelse(is.na(S12O), 0, abs(S12O))]
  long <- melt(w[, .(INSTR, n4, tot4, S12K, S124, S12Q, S12O)], id.vars = c('INSTR', 'n4', 'tot4'),
               measure.vars = c('S12K', 'S124', 'S12Q', 'S12O'), variable.name = 'component', value.name = 'v')
  sh <- long[, .(zero_pct = 100 * sum(!is.na(v) & v == 0) / sum(!is.na(v)),
                 share_pct = 100 * sum(abs(v[n4 == 4])) / sum(tot4[n4 == 4])), by = .(INSTR, component)]
  sh[, component := as.character(component)]
  sh[, Z := (is.finite(share_pct) & share_pct < THR) | (!is.finite(share_pct) & is.finite(zero_pct) & zero_pct == 100)]
  if (sd == 'issuer') {
    sh[INSTR == 'F4S' & component == 'S12K', Z := TRUE]
    sh[INSTR %in% c('F4', 'F4L') & component == 'S12K', Z := FALSE]
    sh[substr(INSTR, 1, 2) == 'F6', Z := component != 'S12Q']
  }
  sh[, .(side = sd, INSTR, component, Z)]
}

# S12 = S12K + S124 + S12Q + S12O, with S12K as it is after build_s12k (or as the source gives it)
build_s12 <- function(aall, instr, sd){
  secdim <- if (sd == 'holder') 'REF_SECTOR' else 'COUNTERPART_SECTOR'
  othdim <- if (sd == 'holder') 'COUNTERPART_SECTOR' else 'REF_SECTOR'
  w <- sectors_wide(aall, instr, secdim, c('S12K', 'S124', 'S12Q', 'S12O', 'S121', 'S12T'))
  if (is.null(w)) return(aall)
  if (instr %in% LATER) w <- w[!(w[[othdim]] %in% FOREIGN)]
  if (nrow(w) == 0) return(aall)
  zero <- ZERO[side == sd & INSTR == instr & Z == TRUE, component]
  w[, block := is.na(S12K) & (!is.na(S121) | !is.na(S12T))]
  w[, nobs := (!is.na(S12K)) + (!is.na(S124)) + (!is.na(S12Q)) + (!is.na(S12O))]
  w[, miss := (is.na(S12K) & !('S12K' %in% zero)) + (is.na(S124) & !('S124' %in% zero)) + (is.na(S12Q) & !('S12Q' %in% zero)) + (is.na(S12O) & !('S12O' %in% zero))]
  w[, val := fifelse(is.na(S12K), 0, S12K) + fifelse(is.na(S124), 0, S124) + fifelse(is.na(S12Q), 0, S12Q) + fifelse(is.na(S12O), 0, S12O)]
  w[, obs_value := fifelse(!block & nobs > 0 & (miss == 0 | (miss == 1 & val != 0)), val, NA_real_)]
  w <- w[!is.na(obs_value)]
  if (nrow(w) == 0) return(aall)
  w[, c('S12K', 'S124', 'S12Q', 'S12O', 'S121', 'S12T', 'block', 'nobs', 'miss', 'val') := NULL]
  aall[by_name(aall, instr, secdim, 'S12'), usenames = TRUE, onlyna = TRUE] <- as.md3(w)
  aall
}

######CURRENCY HELD BY BANKS AND ISSUED BY THE CENTRAL BANK, BY DIFFERENCE (see the header)
cur <- aall["F21..S12K.S12K..."] - aall["F21..S121.S121..."] - aall["F21..S12T.S12T..."]
cur <- as.data.table(cur, .simple = TRUE, na.rm = TRUE)
stopifnot(all(c('REF_AREA', 'STO', 'FUNCTIONAL_CAT', 'TIME', 'obs_value') %in% names(cur)))
cur[abs(obs_value) < 1e-9, obs_value := 0]
cur <- cur[!is.na(obs_value) & (STO == 'F' | obs_value >= 0), .(REF_AREA, STO, FUNCTIONAL_CAT, TIME, obs_value)]
aall["F21..S12T.S121...", usenames = TRUE, onlyna = TRUE] <- as.md3(cur)
rm(cur); gc()

######DEPOSITS OF BANKS WITH BANKS UNDER ONE DEBTOR CODE (see the header)
dep <- as.data.table(aall["F2M..S12T.S122.LE.."], .simple = TRUE, na.rm = TRUE)
stopifnot(all(c('REF_AREA', 'FUNCTIONAL_CAT', 'TIME', 'obs_value') %in% names(dep)))
dep <- dep[!is.na(obs_value), .(REF_AREA, FUNCTIONAL_CAT, TIME, obs_value)]
stopifnot(nrow(dep) > 0, nrow(dep[REF_AREA == 'EA20']) > 0)
# every reporter: only where S12T vs S12T is empty
aall["F2M..S12T.S12T.LE..", usenames = TRUE, onlyna = TRUE] <- as.md3(dep)
# EA20: the BSI figure on every quarter where the BSI has it (it replaces the year-end of 007, sum of the member states)
aall["F2M.EA20.S12T.S12T.LE..", usenames = TRUE] <- as.md3(dep[REF_AREA == 'EA20', .(FUNCTIONAL_CAT, TIME, obs_value)])
rm(dep); gc()

######SECTOR IDENTITIES AT THE END OF THE DOMESTIC CHAIN
instr_all <- dimnames(aall)$INSTR

# S12K = S121 + S12T, both sides, onlyna
aall <- Reduce(function(a, i) build_s12k(a, i, 'holder'), instr_all, aall)
aall <- Reduce(function(a, i) build_s12k(a, i, 'issuer'), instr_all, aall)
gc()

# S12 = S12K + S124 + S12Q + S12O, both sides, onlyna (S12K built above, so S121 + S12T enter through it)
ZERO <- rbind(zero_components(aall, 'holder'), zero_components(aall, 'issuer'))
aall <- Reduce(function(a, i) build_s12(a, i, 'holder'), instr_all, aall)
aall <- Reduce(function(a, i) build_s12(a, i, 'issuer'), instr_all, aall)
gc()

### Override S12->S12 with the un-netted sum of the full intra-financial-sector 
### block (S121, S12T, S124, S12Q, S12O each-to-each), per Erza/Stefan — full override, no onlyna.
### Where the whole block is NA the sum is NA, and an NA on the right-hand side leaves the cell as it is
### (no zero written in place of a missing value)
aall[..S12.S12...] <- apply(
  aall[..S121+S12T+S124+S12Q+S12O.S121+S12T+S124+S12Q+S12O...],
  c(1,2,5,6,7), function(v) if (all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE)
)

saveRDS(aall, file.path(data_dir, 'intermediate_domestic_data_files/aall_domestic.rds'))