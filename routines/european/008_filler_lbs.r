# 008_filler_lbs.R
# BIS locational banking statistics (LBS) into aa / ll: positions of the reporting banks (written as S122
# and as S12T, see below) by counterpart country and counterpart sector, stocks only, from 1999q1 (first
# quarter of the ECB USD/EUR rate).
# Input : aa_iip_ilm.rds / ll_iip_ilm.rds (output of 007), lbsbuffer/alllbs.rds (output of 018_load_lbs).
# Output: aa_iip_lbs.rds / ll_iip_lbs.rds, dated copies in vintages/.
# Rewritten 5 November 2026 on the colleague's script; the colleague's assumptions are kept
# (see the comments in the allocation block). Comments in English.
#
# 23 Nov 2026, decisions taken by Stefano on 16 Nov 2026 (BIS reporting guidelines, July 2019 edition:
# section 2.5, the banks of the LBS are 'deposit-taking corporations, except the central bank'; Table 6.1,
# S122 = intragroup [I] plus unrelated banks [J], S121 = central banks [M], the bank sector B = I + J + M;
# money market funds are in the non-bank financial sector [F]; the reporting banks are not MFIs):
#  1. who reports is written as S122 AND as S12T, the same value under both, never as S12K (until today
#     every line wrote the reporter as S12K, which includes the central bank). S12T also holds the money
#     market funds, which do not report to the BIS: the S12T rows written here are an approximation by
#     default. The reporters are the internationally active banks only (guidelines, section 2.4)
#  2. the BIS counterpart sector 'banks' (B, central bank included) stays S12K. Approximation: S12K also
#     holds the money market funds, which the BIS has in the non-bank financial sector (BIS F, here
#     S12_ext_S12K)
#  3. the counterpart 'banks without the central bank' (B minus M) is written as S122 and as S12T
#  4. domestic positions (local positions, written on W2): the BIS does not write a series (reporter x
#     instrument x counterpart sector) of which aa / ll already hold at least one cell at W2 under EITHER
#     label, S122 or S12T; such a series is written under NEITHER. A reporter with nothing at W2 gets
#     everything under both labels. Why: filling only the empty quarters of a series the domestic chain
#     has on year-ends gave two levels in the same series (DE, banks towards banks, F: BIS about 2.5 mln
#     on q1 to q3, domestic 1.25 mln on q4).
#
# 24 Nov 2026, decided by Stefano on the run of 23 Nov 2026: rule 4 holds for EVERY counterpart area, not
# only W2 (W0, WRL_REST, the countries and the BIS codes):
#  5. a series is reporter x instrument x counterpart sector x counterpart area. If aa / ll already hold
#     at least one stock cell of it under S122 or S12T, the BIS writes no cell of it, under neither label:
#     not between the quarters already there, not before the first, not after the last. The categories
#     _T and _O are looked at together (the BIS writes the same value on both for F2 and F4 towards the
#     cross-border counterparts): a series held on one of the two is written on neither. On W2 only _T
#     is looked at, as on 16 Nov 2026.
#     Why: the two sources are not comparable. The series already there on W0 are the annual national
#     accounts on year-ends (domestic chain); the BIS covers the internationally active banks only and,
#     before the enhancement of the LBS (first data 2012q2, later for some reporters), its total left out
#     the local positions in local currency. Seen on the run of 23 Nov 2026, total assets towards all
#     counterparts: CH 2012 607,831 on q3 (BIS) against 1,790,326 on q4; DE 2025 10,406,994 against
#     10,927,007; IT 2025 4,092,437 against 3,924,718. Filling the empty quarters gave 18,188 BIS cells
#     in such series on the assets and 7,971 on the liabilities, and S122 (BIS) above S12T (earlier
#     source) on 3,661 and 1,717 cells. The quarters between two values already there are filled later
#     by 019_interpolate_stocks.
# The series not written are saved, with their number of BIS cells (_T), in lbs_series_not_written.rds
# (it replaces lbs_w2_not_written.rds).
# Consequence: the reporters outside the domestic chain (AU, JP, CA ...) no longer have rows with
# holder S12K from the BIS.
#
# Dimension orders relied on by the positional queries below (printed 5 November 2026):
#   aa     : INSTR REF_AREA REF_SECTOR COUNTERPART_SECTOR STO FUNCTIONAL_CAT TIME COUNTERPART_AREA
#   ll     : INSTR COUNTERPART_AREA COUNTERPART_SECTOR REF_SECTOR STO FUNCTIONAL_CAT TIME REF_AREA
#   alllbs : after the cut of the single-code dimensions, 7 dimensions:
#            POS INSTR REF_AREA COUNTERPART_SECTOR COUNTERPART_AREA L_POS_TYPE TIME
#            (L_POS_TYPE: A = all positions, N = cross-border, R = local)
# A stopifnot on each order guards the script.

library(MDstats)
library(MD3)
library(data.table)

data_dir   <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'
script_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/finflows/routines'
static_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/static'

gc()

## Load aa / ll (assets / liabilities split)
aa <- readRDS(file.path(data_dir, 'aa_iip_ilm.rds')); gc()
ll <- readRDS(file.path(data_dir, 'll_iip_ilm.rds')); gc()

stopifnot(identical(names(dimnames(aa)),
                    c('INSTR', 'REF_AREA', 'REF_SECTOR', 'COUNTERPART_SECTOR', 'STO',
                      'FUNCTIONAL_CAT', 'TIME', 'COUNTERPART_AREA')))
stopifnot(identical(names(dimnames(ll)),
                    c('INSTR', 'COUNTERPART_AREA', 'COUNTERPART_SECTOR', 'REF_SECTOR', 'STO',
                      'FUNCTIONAL_CAT', 'TIME', 'REF_AREA')))

## Load BIS LBS data (claims and liabilities), one md3 per reporting country
alllbs <- readRDS(file.path(data_dir, 'lbsbuffer', 'alllbs.rds'))
alllbs <- do.call(rbind, alllbs)

# rows without a number would become Inf in as.md3: dropped here, at the source (none in the buffer
# of 5 Nov 2026; the guard stays)
setattr(alllbs, 'class', c('data.table', 'data.frame'))
stopifnot('_.obs_value' %in% names(alllbs))
alllbs <- alllbs[is.finite(get('_.obs_value'))]

alllbs <- as.md3(alllbs,
                 id.vars = c('L_MEASURE', 'L_POSITION', 'L_INSTR', 'L_DENOM', 'L_CURR_TYPE',
                             'L_PARENT_CTY', 'L_REP_BANK_TYPE', 'L_REP_CTY', 'L_CP_SECTOR',
                             'L_CP_COUNTRY', 'L_POS_TYPE', 'TIME'),
                 obsattr = c('_.obs_status', '_.obs_conf', '_.obs_pre_break'))

# the single-code dimensions (measure, denomination, currency, parent country, bank type) are dropped
alllbs <- alllbs['...........']

stopifnot(identical(names(dimnames(alllbs)),
                    c('L_POSITION', 'L_INSTR', 'L_REP_CTY', 'L_CP_SECTOR', 'L_CP_COUNTRY',
                      'L_POS_TYPE', 'TIME')))

## Exchange rate: LBS are in USD millions, converted to EUR millions with the end-of-period rate.
## The ECB answers 504 regularly (decided 6 Nov 2026): up to three attempts a few seconds apart;
## a successful download is saved to disk (exr_usd_eur.rds); if all attempts fail the saved copy
## is used, with a warning saying its date; if there is no saved copy either, the script stops
## (an aa / ll saved without the fill is worse than a stop).
exr_file <- file.path(data_dir, 'exr_usd_eur.rds')
exr <- NULL
for (attempt in 1:3) {
  exr <- try(mds('ECB/EXR/Q.USD.EUR.SP00.E'), silent = TRUE)
  if (!inherits(exr, 'try-error')) break
  Sys.sleep(10)
}
if (!inherits(exr, 'try-error')) {
  saveRDS(exr, exr_file)
} else if (file.exists(exr_file)) {
  warning('008_filler_lbs: ECB/EXR download failed three times, using the copy saved on ',
          format(file.info(exr_file)$mtime, '%Y-%m-%d'))
  exr <- readRDS(exr_file)
} else {
  stop('008_filler_lbs: ECB/EXR download failed three times and no saved copy exists: ', as.character(exr))
}

alllbs <- alllbs / exr

# The ECB rate starts with the euro (1999q1): before that the division leaves empty cells that
# carry a flag, which MD3 turns into Inf (seen 6 Nov 2026: 7,589 Inf written into 1998q4).
# alllbs is cut to the first quarter of the rate, read from exr, not written by hand.
exr_first <- as.character(dimnames(exr)$TIME)
exr_first <- exr_first[which.min(as.integer(substr(exr_first, 1, 4)) * 4L + as.integer(substr(exr_first, 6, 6)))]
alllbs <- alllbs[paste0('......', exr_first, ':')]

## Rename dimensions (by name)
nms <- names(dimnames(alllbs))
nms[nms == 'L_POSITION']   <- 'POS'
nms[nms == 'L_INSTR']      <- 'INSTR'
nms[nms == 'L_REP_CTY']    <- 'REF_AREA'
nms[nms == 'L_CP_COUNTRY'] <- 'COUNTERPART_AREA'
nms[nms == 'L_CP_SECTOR']  <- 'COUNTERPART_SECTOR'
names(dimnames(alllbs)) <- nms

## Recode instruments. BIS: A all, D debt securities, G loans and deposits, M short-term debt
## securities, I derivatives and other instruments. F2_F4 and F7_F89 are intermediate codes,
## dropped after the allocation below.
map_instr <- c('A' = 'F', 'B' = 'F2_F3_F4', 'D' = 'F3', 'G' = 'F2_F4', 'M' = 'F3S', 'I' = 'F7_F89')
ci <- dimnames(alllbs)$INSTR
ci[ci %in% names(map_instr)] <- map_instr[ci[ci %in% names(map_instr)]]
dimnames(alllbs)$INSTR <- ci

## Recode counterpart sectors. Only the BIS codes with an equivalent are renamed; the others
## (I banks related offices, K unallocated non-financial, P non-financial sectors,
## U unallocated by sector, X residual by sector) keep their BIS name (decided 5 Nov 2026).
## S12_ext_S12K (BIS F, non-bank financial) and S1_ext_S12K (BIS N, non-banks) are the
## colleague's names, kept.
map_sector <- c('A' = 'S1', 'B' = 'S12K', 'C' = 'S11', 'F' = 'S12_ext_S12K',
                'G' = 'S13', 'H' = 'S1M', 'M' = 'S121', 'N' = 'S1_ext_S12K')
cs <- dimnames(alllbs)$COUNTERPART_SECTOR
cs[cs %in% names(map_sector)] <- map_sector[cs[cs %in% names(map_sector)]]
dimnames(alllbs)$COUNTERPART_SECTOR <- cs

## Counterpart areas are ISO2 already. Only 5J (all countries) has an exact equivalent, W0.
## All other BIS codes (countries not yet in aa / ll, BIS aggregates such as 1C, 2B, 5K,
## historical codes) enter aa / ll with their BIS name (decided 5 Nov 2026).
dimnames(alllbs)$COUNTERPART_AREA[dimnames(alllbs)$COUNTERPART_AREA == '5J'] <- 'W0'

## Rename claims to assets
dimnames(alllbs)$POS[dimnames(alllbs)$POS == 'C'] <- 'A'

## BIS code 5C (euro area): kept with its name and, in addition, the EAxx of the period is
## derived from 1999q1 (period-composition rule). 5C occurs as counterpart (reporter 5A only)
## and as reporter (banks' positions vs central banks). Same ea_start table as in 004 and 007;
## the last composition runs to the last period in the data.
ea_start <- data.table(code  = c('EA11', 'EA12', 'EA13', 'EA15', 'EA16', 'EA17', 'EA18', 'EA19', 'EA20', 'EA21'),
                       start = c('1999q1', '2001q1', '2007q1', '2008q1', '2009q1', '2011q1', '2014q1', '2015q1', '2023q1', '2026q1'))
qidx <- function(x) as.integer(substr(x, 1, 4)) * 4L + as.integer(substr(x, 6, 6))
qchr <- function(x) sprintf('%sq%s', substr(x, 1, 4), substr(x, 6, 6))

stopifnot(identical(names(dimnames(alllbs)),
                    c('POS', 'INSTR', 'REF_AREA', 'COUNTERPART_SECTOR', 'COUNTERPART_AREA',
                      'L_POS_TYPE', 'TIME')))

# Each composition runs from its start to the quarter before the next one; the last one to the
# last period in the data. One MD3 assignment per composition, aligned by name (the selected
# single code 5C is dropped on the right, the EAxx code is created on the left).
last_q   <- qchr(as.character(dimnames(alllbs)$TIME))
last_q   <- last_q[which.max(qidx(last_q))]
ea_start <- ea_start[qidx(start) <= qidx(last_q)]
ea_end   <- c(sprintf('%dq%d', (qidx(ea_start$start[-1]) - 2L) %/% 4L, (qidx(ea_start$start[-1]) - 2L) %% 4L + 1L), last_q)

# 5C as counterpart
invisible(Map(function(code, s, e)
  alllbs[paste0('....', code, '..', s, ':', e), usenames = TRUE] <<- alllbs[paste0('....5C..', s, ':', e)],
  ea_start$code, ea_start$start, ea_end))

# 5C as reporter
invisible(Map(function(code, s, e)
  alllbs[paste0('..', code, '....', s, ':', e), usenames = TRUE] <<- alllbs[paste0('..5C....', s, ':', e)],
  ea_start$code, ea_start$start, ea_end))

## Compute S12 and S12T (colleague's lines)
alllbs['...S12...']  <- NA
alllbs['...S12...']  <- alllbs['...S12K...'] + alllbs['...S12_ext_S12K...']
alllbs['...S12T...'] <- NA
alllbs['...S12T...'] <- alllbs['...S12K...'] - alllbs['...S121...']
# banks without the central bank also under S122 (decision 3 of 16 Nov 2026), same value
alllbs['...S122...'] <- NA
alllbs['...S122...'] <- alllbs['...S12T...']

## Calculate remaining instruments
alllbs['.F3L.....'] <- NA
alllbs['.F3L.....'] <- alllbs['.F3.....'] - alllbs['.F3S.....']

## Allocation of F2_F4 (loans and deposits) into F2 and F4 (colleague's assumptions)
# Assume that all loans are held against non-banks
alllbs['A.F4..S1...'] <- NA
alllbs['A.F4..S1...'] <- alllbs['A.F2_F4..S1_ext_S12K...']
alllbs['A.F2..S1...'] <- NA
alllbs['A.F2..S1...'] <- alllbs['A.F2_F4..S1...'] - alllbs['A.F2_F4..S1_ext_S12K...']
# Banks only hold loans vs households
alllbs['A.F4..S1M...'] <- NA
alllbs['A.F4..S1M...'] <- alllbs['A.F2_F4..S1M...']
# Banks only hold loans vs NFCs
alllbs['A.F4..S11...'] <- NA
alllbs['A.F4..S11...'] <- alllbs['A.F2_F4..S11...']
# Banks only hold loans vs government
alllbs['A.F4..S13...'] <- NA
alllbs['A.F4..S13...'] <- alllbs['A.F2_F4..S13...']
# Banks only hold deposits vs banks
alllbs['A.F2..S12K...'] <- NA
alllbs['A.F2..S12K...'] <- alllbs['A.F2_F4..S12K...']
alllbs['A.F2..S121...'] <- NA
alllbs['A.F2..S121...'] <- alllbs['A.F2_F4..S121...']
alllbs['A.F2..S12T...'] <- NA
alllbs['A.F2..S12T...'] <- alllbs['A.F2_F4..S12T...']
alllbs['A.F2..S122...'] <- NA
alllbs['A.F2..S122...'] <- alllbs['A.F2_F4..S122...']
# Assume that banks don't hold any loans on the liability side (only deposits)
alllbs['L.F2.....'] <- NA
alllbs['L.F2.....'] <- alllbs['L.F2_F4.....']

## Drop the intermediate BIS codes after the allocation (brief, 4 Nov 2026)
keep_instr <- setdiff(dimnames(alllbs)$INSTR, c('F2_F4', 'F7_F89'))
alllbs <- alllbs[paste0('.', paste(keep_instr, collapse = '+'), '.....')]
stopifnot(identical(names(dimnames(alllbs)),
                    c('POS', 'INSTR', 'REF_AREA', 'COUNTERPART_SECTOR', 'COUNTERPART_AREA',
                      'L_POS_TYPE', 'TIME')))

### Start filling (only _T, and _O = _T for cross-border F2, F4 only)
### The reporter is written as S122 and as S12T (decision 1 of 16 Nov 2026): each write is there twice,
### once per label, with the same right-hand side.
### Decisions 4 and 5: for each group of counterpart areas the BIS slice goes to a table, the series that
### aa / ll already hold under S122 or S12T are taken out, and what is left is written under both labels.
### The right-hand side is rebuilt from the table, with the same dimensions as the slice.

# aa['F+F2+F4.AT.S12T.S1.LE._T+_O.2022q4.BE']   # colleague's check (reporter was S12K): NA before the fill

# List of cross-border counterpart areas: all BIS counterparts except W0 (decided 5 Nov 2026;
# was the list of counterparts already in aa). Codes absent from aa / ll are created by the assignment.
ca_vec    <- setdiff(dimnames(alllbs)$COUNTERPART_AREA, 'W0')
ca_string <- paste(ca_vec, collapse = '+')

# LBS doesn't distinguish between functional categories: everything goes to _T.
# Rule (Stefano, 6 Nov 2026): the right-hand side carries exactly the codes to be written and
# the left-hand address never names fewer codes than the right in the same dimension (names
# are aligned by the operator: F2 into F2, F3 into F3).

## Assets
# the series aa already holds under S122 or S12T (stocks; _T and _O together, on W2 only _T), read
# before any write. The area code 'NA' is Namibia: if the table reads it as missing it is set back.
lab_aa <- paste(intersect(c('S122', 'S12T'), dimnames(aa)$REF_SECTOR), collapse = '+')
stopifnot(nzchar(lab_aa))
have_aa <- as.data.table(aa[paste0('..', lab_aa, '..LE._T+_O..'), drop = FALSE], .simple = TRUE)
stopifnot(all(c('INSTR', 'REF_AREA', 'COUNTERPART_SECTOR', 'FUNCTIONAL_CAT', 'COUNTERPART_AREA', 'obs_value') %in% names(have_aa)))
have_aa <- have_aa[is.finite(obs_value), .(INSTR, REF_AREA, COUNTERPART_SECTOR, FUNCTIONAL_CAT, COUNTERPART_AREA = as.character(COUNTERPART_AREA))]
have_aa[is.na(COUNTERPART_AREA), COUNTERPART_AREA := 'NA']
have_aa <- unique(have_aa[!(COUNTERPART_AREA == 'W2' & FUNCTIONAL_CAT != '_T'), .(INSTR, REF_AREA, COUNTERPART_SECTOR, COUNTERPART_AREA)])

# W0 (all positions)
bis <- as.data.table(unflag(alllbs['A....W0.A.1999q1:']), .simple = TRUE)
stopifnot(all(c('INSTR', 'REF_AREA', 'COUNTERPART_SECTOR', 'TIME', 'obs_value') %in% names(bis)))
bis <- bis[is.finite(obs_value), .(INSTR, REF_AREA, COUNTERPART_SECTOR, TIME, obs_value)]
nw_aa_w0 <- bis[have_aa[COUNTERPART_AREA == 'W0'], on = .(INSTR, REF_AREA, COUNTERPART_SECTOR), nomatch = NULL][
  , .(bis_cells = .N), by = .(INSTR, REF_AREA, COUNTERPART_SECTOR)]
bis <- bis[!have_aa[COUNTERPART_AREA == 'W0'], on = .(INSTR, REF_AREA, COUNTERPART_SECTOR)]
stopifnot(nrow(bis) > 0)
bis <- as.md3(bis)
aa['..S122..LE._T..W0', usenames = TRUE, onlyna = TRUE] <- bis
aa['..S12T..LE._T..W0', usenames = TRUE, onlyna = TRUE] <- bis

# W2 (local positions)
bis <- as.data.table(unflag(alllbs['A....W0.R.1999q1:']), .simple = TRUE)
stopifnot(all(c('INSTR', 'REF_AREA', 'COUNTERPART_SECTOR', 'TIME', 'obs_value') %in% names(bis)))
bis <- bis[is.finite(obs_value), .(INSTR, REF_AREA, COUNTERPART_SECTOR, TIME, obs_value)]
nw_aa_w2 <- bis[have_aa[COUNTERPART_AREA == 'W2'], on = .(INSTR, REF_AREA, COUNTERPART_SECTOR), nomatch = NULL][
  , .(bis_cells = .N), by = .(INSTR, REF_AREA, COUNTERPART_SECTOR)]
bis <- bis[!have_aa[COUNTERPART_AREA == 'W2'], on = .(INSTR, REF_AREA, COUNTERPART_SECTOR)]
stopifnot(nrow(bis) > 0)
bis <- as.md3(bis)
aa['..S122..LE._T..W2', usenames = TRUE, onlyna = TRUE] <- bis
aa['..S12T..LE._T..W2', usenames = TRUE, onlyna = TRUE] <- bis

# cross-border counterparts (the countries and the BIS codes); _T = _O for F2 and F4 only (deposits and
# loans are other investment)
bis <- as.data.table(unflag(alllbs[paste0('A....', ca_string, '.N.1999q1:')]), .simple = TRUE)
stopifnot(all(c('INSTR', 'REF_AREA', 'COUNTERPART_SECTOR', 'COUNTERPART_AREA', 'TIME', 'obs_value') %in% names(bis)))
bis <- bis[is.finite(obs_value), .(INSTR, REF_AREA, COUNTERPART_SECTOR, COUNTERPART_AREA = as.character(COUNTERPART_AREA), TIME, obs_value)]
bis[is.na(COUNTERPART_AREA), COUNTERPART_AREA := 'NA']
nw_aa_cb <- bis[have_aa, on = .(INSTR, REF_AREA, COUNTERPART_SECTOR, COUNTERPART_AREA), nomatch = NULL][
  , .(bis_cells = .N), by = .(INSTR, REF_AREA, COUNTERPART_SECTOR, COUNTERPART_AREA)]
bis <- bis[!have_aa, on = .(INSTR, REF_AREA, COUNTERPART_SECTOR, COUNTERPART_AREA)]
stopifnot(nrow(bis) > 0, nrow(bis[INSTR %in% c('F2', 'F4')]) > 0)
bis_o <- as.md3(bis[INSTR %in% c('F2', 'F4')])
bis   <- as.md3(bis)
aa[paste0('..S122..LE._T..', ca_string), usenames = TRUE, onlyna = TRUE] <- bis
aa[paste0('..S12T..LE._T..', ca_string), usenames = TRUE, onlyna = TRUE] <- bis
aa['..S122..LE._O..', usenames = TRUE, onlyna = TRUE] <- bis_o
aa['..S12T..LE._O..', usenames = TRUE, onlyna = TRUE] <- bis_o

# WRL_REST (cross-border positions vs all countries): W0 cross-border on the right
bis <- as.data.table(unflag(alllbs['A....W0.N.1999q1:']), .simple = TRUE)
stopifnot(all(c('INSTR', 'REF_AREA', 'COUNTERPART_SECTOR', 'TIME', 'obs_value') %in% names(bis)))
bis <- bis[is.finite(obs_value), .(INSTR, REF_AREA, COUNTERPART_SECTOR, TIME, obs_value)]
nw_aa_wr <- bis[have_aa[COUNTERPART_AREA == 'WRL_REST'], on = .(INSTR, REF_AREA, COUNTERPART_SECTOR), nomatch = NULL][
  , .(bis_cells = .N), by = .(INSTR, REF_AREA, COUNTERPART_SECTOR)]
bis <- bis[!have_aa[COUNTERPART_AREA == 'WRL_REST'], on = .(INSTR, REF_AREA, COUNTERPART_SECTOR)]
stopifnot(nrow(bis) > 0, nrow(bis[INSTR %in% c('F2', 'F4')]) > 0)
bis_o <- as.md3(bis[INSTR %in% c('F2', 'F4')])
bis   <- as.md3(bis)
aa['..S122..LE._T..WRL_REST', usenames = TRUE, onlyna = TRUE] <- bis
aa['..S12T..LE._T..WRL_REST', usenames = TRUE, onlyna = TRUE] <- bis
aa['..S122..LE._O..WRL_REST', usenames = TRUE, onlyna = TRUE] <- bis_o
aa['..S12T..LE._O..WRL_REST', usenames = TRUE, onlyna = TRUE] <- bis_o

not_written_aa <- rbind(nw_aa_w0[, COUNTERPART_AREA := 'W0'], nw_aa_w2[, COUNTERPART_AREA := 'W2'],
                        nw_aa_wr[, COUNTERPART_AREA := 'WRL_REST'], nw_aa_cb, use.names = TRUE)
rm(have_aa, bis, bis_o, nw_aa_w0, nw_aa_w2, nw_aa_wr, nw_aa_cb); gc()

# aa['F+F2+F4.AT.S12T.S1.LE._T+_O.2022q4.BE']   # colleague's check (reporter was S12K): filled now

## Liabilities, same rule
# ll['F+F2.BE.S1.S12T.LE._T+_O.2022q4.AT']       # colleague's check (reporter was S12K): NA before the fill

lab_ll <- paste(intersect(c('S122', 'S12T'), dimnames(ll)$REF_SECTOR), collapse = '+')
stopifnot(nzchar(lab_ll))
have_ll <- as.data.table(ll[paste0('...', lab_ll, '.LE._T+_O..'), drop = FALSE], .simple = TRUE)
stopifnot(all(c('INSTR', 'REF_AREA', 'COUNTERPART_SECTOR', 'FUNCTIONAL_CAT', 'COUNTERPART_AREA', 'obs_value') %in% names(have_ll)))
have_ll <- have_ll[is.finite(obs_value), .(INSTR, REF_AREA, COUNTERPART_SECTOR, FUNCTIONAL_CAT, COUNTERPART_AREA = as.character(COUNTERPART_AREA))]
have_ll[is.na(COUNTERPART_AREA), COUNTERPART_AREA := 'NA']
have_ll <- unique(have_ll[!(COUNTERPART_AREA == 'W2' & FUNCTIONAL_CAT != '_T'), .(INSTR, REF_AREA, COUNTERPART_SECTOR, COUNTERPART_AREA)])

# W0 (all positions)
bis <- as.data.table(unflag(alllbs['L....W0.A.1999q1:']), .simple = TRUE)
stopifnot(all(c('INSTR', 'REF_AREA', 'COUNTERPART_SECTOR', 'TIME', 'obs_value') %in% names(bis)))
bis <- bis[is.finite(obs_value), .(INSTR, REF_AREA, COUNTERPART_SECTOR, TIME, obs_value)]
nw_ll_w0 <- bis[have_ll[COUNTERPART_AREA == 'W0'], on = .(INSTR, REF_AREA, COUNTERPART_SECTOR), nomatch = NULL][
  , .(bis_cells = .N), by = .(INSTR, REF_AREA, COUNTERPART_SECTOR)]
bis <- bis[!have_ll[COUNTERPART_AREA == 'W0'], on = .(INSTR, REF_AREA, COUNTERPART_SECTOR)]
stopifnot(nrow(bis) > 0)
bis <- as.md3(bis)
ll['.W0..S122.LE._T..', usenames = TRUE, onlyna = TRUE] <- bis
ll['.W0..S12T.LE._T..', usenames = TRUE, onlyna = TRUE] <- bis

# W2 (local positions)
bis <- as.data.table(unflag(alllbs['L....W0.R.1999q1:']), .simple = TRUE)
stopifnot(all(c('INSTR', 'REF_AREA', 'COUNTERPART_SECTOR', 'TIME', 'obs_value') %in% names(bis)))
bis <- bis[is.finite(obs_value), .(INSTR, REF_AREA, COUNTERPART_SECTOR, TIME, obs_value)]
nw_ll_w2 <- bis[have_ll[COUNTERPART_AREA == 'W2'], on = .(INSTR, REF_AREA, COUNTERPART_SECTOR), nomatch = NULL][
  , .(bis_cells = .N), by = .(INSTR, REF_AREA, COUNTERPART_SECTOR)]
bis <- bis[!have_ll[COUNTERPART_AREA == 'W2'], on = .(INSTR, REF_AREA, COUNTERPART_SECTOR)]
stopifnot(nrow(bis) > 0)
bis <- as.md3(bis)
ll['.W2..S122.LE._T..', usenames = TRUE, onlyna = TRUE] <- bis
ll['.W2..S12T.LE._T..', usenames = TRUE, onlyna = TRUE] <- bis

# cross-border counterparts; _T = _O for F2 and F4 only
bis <- as.data.table(unflag(alllbs[paste0('L....', ca_string, '.N.1999q1:')]), .simple = TRUE)
stopifnot(all(c('INSTR', 'REF_AREA', 'COUNTERPART_SECTOR', 'COUNTERPART_AREA', 'TIME', 'obs_value') %in% names(bis)))
bis <- bis[is.finite(obs_value), .(INSTR, REF_AREA, COUNTERPART_SECTOR, COUNTERPART_AREA = as.character(COUNTERPART_AREA), TIME, obs_value)]
bis[is.na(COUNTERPART_AREA), COUNTERPART_AREA := 'NA']
nw_ll_cb <- bis[have_ll, on = .(INSTR, REF_AREA, COUNTERPART_SECTOR, COUNTERPART_AREA), nomatch = NULL][
  , .(bis_cells = .N), by = .(INSTR, REF_AREA, COUNTERPART_SECTOR, COUNTERPART_AREA)]
bis <- bis[!have_ll, on = .(INSTR, REF_AREA, COUNTERPART_SECTOR, COUNTERPART_AREA)]
stopifnot(nrow(bis) > 0, nrow(bis[INSTR %in% c('F2', 'F4')]) > 0)
bis_o <- as.md3(bis[INSTR %in% c('F2', 'F4')])
bis   <- as.md3(bis)
ll[paste0('.', ca_string, '..S122.LE._T..'), usenames = TRUE, onlyna = TRUE] <- bis
ll[paste0('.', ca_string, '..S12T.LE._T..'), usenames = TRUE, onlyna = TRUE] <- bis
ll['...S122.LE._O..', usenames = TRUE, onlyna = TRUE] <- bis_o
ll['...S12T.LE._O..', usenames = TRUE, onlyna = TRUE] <- bis_o

# WRL_REST
bis <- as.data.table(unflag(alllbs['L....W0.N.1999q1:']), .simple = TRUE)
stopifnot(all(c('INSTR', 'REF_AREA', 'COUNTERPART_SECTOR', 'TIME', 'obs_value') %in% names(bis)))
bis <- bis[is.finite(obs_value), .(INSTR, REF_AREA, COUNTERPART_SECTOR, TIME, obs_value)]
nw_ll_wr <- bis[have_ll[COUNTERPART_AREA == 'WRL_REST'], on = .(INSTR, REF_AREA, COUNTERPART_SECTOR), nomatch = NULL][
  , .(bis_cells = .N), by = .(INSTR, REF_AREA, COUNTERPART_SECTOR)]
bis <- bis[!have_ll[COUNTERPART_AREA == 'WRL_REST'], on = .(INSTR, REF_AREA, COUNTERPART_SECTOR)]
stopifnot(nrow(bis) > 0, nrow(bis[INSTR %in% c('F2', 'F4')]) > 0)
bis_o <- as.md3(bis[INSTR %in% c('F2', 'F4')])
bis   <- as.md3(bis)
ll['.WRL_REST..S122.LE._T..', usenames = TRUE, onlyna = TRUE] <- bis
ll['.WRL_REST..S12T.LE._T..', usenames = TRUE, onlyna = TRUE] <- bis
ll['.WRL_REST..S122.LE._O..', usenames = TRUE, onlyna = TRUE] <- bis_o
ll['.WRL_REST..S12T.LE._O..', usenames = TRUE, onlyna = TRUE] <- bis_o

not_written_ll <- rbind(nw_ll_w0[, COUNTERPART_AREA := 'W0'], nw_ll_w2[, COUNTERPART_AREA := 'W2'],
                        nw_ll_wr[, COUNTERPART_AREA := 'WRL_REST'], nw_ll_cb, use.names = TRUE)
rm(have_ll, bis, bis_o, nw_ll_w0, nw_ll_w2, nw_ll_wr, nw_ll_cb); gc()

# ll['F+F2.BE.S1.S12T.LE._T+_O.2022q4.AT']       # colleague's check (reporter was S12K): filled now

## the series the BIS did not write (decisions 4 and 5), with the number of BIS cells (_T) of each
saveRDS(list(aa = not_written_aa, ll = not_written_ll), file.path(data_dir, 'lbs_series_not_written.rds'))

## Export
gc()
saveRDS(aa, file.path(data_dir, 'aa_iip_lbs.rds'))
saveRDS(ll, file.path(data_dir, 'll_iip_lbs.rds'))
saveRDS(aa, file.path(data_dir, 'vintages', paste0('aa_iip_lbs_', format(Sys.time(), '%F'), '_.rds')))
saveRDS(ll, file.path(data_dir, 'vintages', paste0('ll_iip_lbs_', format(Sys.time(), '%F'), '_.rds')))

## TO DO (left open, 5 November 2026)
# - F2_F4 is not allocated into F2 / F4 for the BIS sectors kept with their name (I, K, P, U, X):
#   no rule was given; the allocation covers S1, S1M, S11, S13, S12K, S121, S12T only.
# - F7_F89 (BIS I: derivatives and other instruments) is dropped, not allocated to anything.
# - S12T = S12K - S121 relies on BIS M (central banks) being part of BIS B (banks); the colleague
#   noted that B seems larger than M + I ("Banks, unrelated banks" not present) - not verified.
# - Whether 5C is of changing composition was not established from the data: 5A vs 5C exceeds
#   the sum of bilaterals vs the members by ~450-520 bn USD in 2000q4 and 2015q4.
# - ll has a counterpart code 'NA' (Namibia): check it survives as a code and is not read as missing.
# - BIS 'all positions' (L_POS_TYPE A, written to W0) is not the sum of local (R, W2) and cross-border
#   (N, WRL_REST): AT 2022q4 F: W0 1,267,951 vs W2 691,792 + WRL_REST 255,287. Not traced.
# - (24 Nov 2026) NEXT ROUND, decided by Stefano: where the series already there is on year-ends and the
#   BIS has the quarters (total of S122 towards all counterparts, from the LBS enhancement on, comparable
#   reporters only), use the BIS for the profile inside the year, rescaled to the two year-ends, in the
#   place of the straight line of 019_interpolate_stocks. Not designed: from which year, which reporters,
#   assets and liabilities.
# - (24 Nov 2026) for the documentation: the BIS total (W0) has a break in level where a reporter starts
#   to report the local positions in local currency (most at 2012q2; CH 2013q3, JP 2013q4, CA 2014q4).
#   It is inside the series of the reporters that have the BIS only (GB 5,524,787 at 2012q1 and
#   10,630,251 at 2012q2), which are written as they are.
# - (24 Nov 2026) the rule is by series: for a reporter the total F may come from the national accounts
#   while an instrument or a counterpart sector the earlier sources do not have comes from the BIS, at
#   another level, so the pieces may not add up to the total. Not measured.
# - (23 Nov 2026) not explained since 16 Nov 2026: for DE the BIS level of banks towards banks at W2 (about
#   2.5 mln) is that of the domestic S12K holder, twice the domestic S12T; for IT it sits between the two.