
library(MDstats); library(MD3); library(data.table)
`%&%` = function (..., collapse = NULL, recycle0 = FALSE)  .Internal(paste0(list(...), collapse, recycle0))

data_dir   <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'
script_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/finflows/routines'
static_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/static'

##############################################################
########      loading prepared domestic data    ##############
##############################################################
# aa has dimensions: INSTR, REF_AREA, REF_SECTOR, COUNTERPART_SECTOR, STO, FUNCTIONAL_CAT, TIME, COUNTERPART_AREA
# ll has same positional structure, names swapped:
#     INSTR, COUNTERPART_AREA, COUNTERPART_SECTOR, REF_SECTOR, STO, FUNCTIONAL_CAT, TIME, REF_AREA
# Same query on both objects returns the same economic fact:

aa=readRDS(file.path(data_dir,'aa_prep.rds')); gc()
ll=readRDS(file.path(data_dir,'ll_prep.rds')); gc()

##############################################################
########filling of EA aggregate based on ECB QSA##############
##############################################################
# eaaggregate_ecbqsa.rds: ECB QSA euro-area aggregates I7/I8/I9 (-> EA18/EA19/EA20) vis-a-vis W0 (all) and W1 (rest of
# the world), rebuilt by load_ecbqsa_eaaggregates.R. Dimensions: REF_AREA, STO, COUNTERPART_AREA, REF_SECTOR,
# COUNTERPART_SECTOR, ACCOUNTING_ENTRY, INSTR, MATURITY, TIME. W1 goes to WRL_REST and to EXT_EAxx, W0 to W0.
eatemp=readRDS(file.path(data_dir,'eaaggregate_ecbqsa.rds'))
dimnames(eatemp)[['REF_AREA']] = ccode(dimnames(eatemp)[['REF_AREA']],2,'iso2m'); gc()

lookup=c(F2M='F2M.T.',F21='F21.T.', F3='F3.T.',F3S='F3.S.',F3L='F3.L.',F4='F4.T.', F4S='F4.S.',F4L='F4.L.',F511='F511._Z.',
         F51M='F51M._Z.',F52='F52._Z.', F6='F6._Z.',F6N='F6N._Z.',F6O='F6O._Z.', F81='F81.T.', F89='F89.T.', F='F._Z.')

for (i in names(lookup)) {
  aa[i,'EA20',,,,'_T',,'WRL_REST', usenames=TRUE, onlyna=TRUE] = eatemp['EA20..W1...A.' %&% lookup[i] ];
  aa[i,'EA20',,,,'_T',,'EXT_EA20', usenames=TRUE, onlyna=TRUE] = eatemp['EA20..W1...A.' %&% lookup[i] ];
  aa[i,'EA20',,,,'_T',,'W0', usenames=TRUE, onlyna=TRUE] = eatemp['EA20..W0...A.' %&% lookup[i] ];
  aa[i,'EA19',,,,'_T',,'WRL_REST', usenames=TRUE, onlyna=TRUE] = eatemp['EA19..W1...A.' %&% lookup[i] ];
  aa[i,'EA19',,,,'_T',,'EXT_EA19', usenames=TRUE, onlyna=TRUE] = eatemp['EA19..W1...A.' %&% lookup[i] ];
  aa[i,'EA19',,,,'_T',,'W0', usenames=TRUE, onlyna=TRUE] = eatemp['EA19..W0...A.' %&% lookup[i] ];
  aa[i,'EA18',,,,'_T',,'WRL_REST', usenames=TRUE, onlyna=TRUE] = eatemp['EA18..W1...A.' %&% lookup[i] ];
  aa[i,'EA18',,,,'_T',,'EXT_EA18', usenames=TRUE, onlyna=TRUE] = eatemp['EA18..W1...A.' %&% lookup[i] ];
  aa[i,'EA18',,,,'_T',,'W0', usenames=TRUE, onlyna=TRUE] = eatemp['EA18..W0...A.' %&% lookup[i] ]
}
gc()

ea4liab=eatemp['EA20+EA19+EA18..W1+W0...L...'  ]

# same lookup on the liability side (the previous version had F4 twice and no F4L)
for (i in names(lookup)) {
  ll[i,'WRL_REST',,,,'_T',,'EA20', usenames=TRUE, onlyna=TRUE] = ea4liab['EA20..W1...' %&% lookup[i] ];
  ll[i,'EXT_EA20',,,,'_T',,'EA20', usenames=TRUE, onlyna=TRUE] = ea4liab['EA20..W1...' %&% lookup[i] ];
  ll[i,'W0',,,,'_T',,'EA20', usenames=TRUE, onlyna=TRUE] = ea4liab['EA20..W0...' %&% lookup[i] ];
  ll[i,'WRL_REST',,,,'_T',,'EA19', usenames=TRUE, onlyna=TRUE] = ea4liab['EA19..W1...' %&% lookup[i] ];
  ll[i,'EXT_EA19',,,,'_T',,'EA19', usenames=TRUE, onlyna=TRUE] = ea4liab['EA19..W1...' %&% lookup[i] ];
  ll[i,'W0',,,,'_T',,'EA19', usenames=TRUE, onlyna=TRUE] = ea4liab['EA19..W0...' %&% lookup[i] ];
  ll[i,'WRL_REST',,,,'_T',,'EA18', usenames=TRUE, onlyna=TRUE] = ea4liab['EA18..W1...' %&% lookup[i] ];
  ll[i,'EXT_EA18',,,,'_T',,'EA18', usenames=TRUE, onlyna=TRUE] = ea4liab['EA18..W1...' %&% lookup[i] ];
  ll[i,'W0',,,,'_T',,'EA18', usenames=TRUE, onlyna=TRUE] = ea4liab['EA18..W0...' %&% lookup[i] ]
}
gc()

# ECB totals towards the rest of the world, as a table, for the override below (24 Nov 2026, see the header)
dea = as.data.table(eatemp, .simple = TRUE)
stopifnot(all(c('REF_AREA','STO','COUNTERPART_AREA','REF_SECTOR','COUNTERPART_SECTOR','ACCOUNTING_ENTRY','INSTR','MATURITY','TIME','obs_value') %in% names(dea)))
dea = dea[is.finite(obs_value) & COUNTERPART_AREA == 'W1' & REF_AREA %in% c('EA20','EA19','EA18'),
          .(src = paste0(INSTR, '.', MATURITY, '.'), REF_AREA = as.character(REF_AREA), REF_SECTOR = as.character(REF_SECTOR),
            COUNTERPART_SECTOR = as.character(COUNTERPART_SECTOR), STO = as.character(STO), ACCOUNTING_ENTRY = as.character(ACCOUNTING_ENTRY),
            TIME = as.character(TIME), obs_value)]
dea = merge(dea, data.table(INSTR = names(lookup), src = unname(lookup)), by = 'src')
dea[, `:=`(FUNCTIONAL_CAT = '_T', COUNTERPART_AREA = 'WRL_REST')]
rm(eatemp, ea4liab, lookup)


##############################################################
########  item map, lists, aa and ll as data.tables   ########
##############################################################

DIMS_AA = c('INSTR','REF_AREA','REF_SECTOR','COUNTERPART_SECTOR','STO','FUNCTIONAL_CAT','TIME','COUNTERPART_AREA')
DIMS_LL = c('INSTR','COUNTERPART_AREA','COUNTERPART_SECTOR','REF_SECTOR','STO','FUNCTIONAL_CAT','TIME','REF_AREA')
stopifnot(identical(names(dimnames(aa)), DIMS_AA), identical(names(dimnames(ll)), DIMS_LL))
aa_times = as.character(dimnames(aa)$TIME)

# the 27 Eurostat BOP/IIP items the old fillers wrote, with the aa instrument and functional category
ITEMS = data.table(
  bop_item = c('FA','FA__P__F','FA__O__F','FA__D__F','FA__R__F','FA__R__F2','FA__R__F3','FA__F__F7','FA__O__F2','FA__D__F3','FA__P__F3',
               'FA__D__F4','FA__O__F4','FA__P__F5','FA__P__F51','FA__P__F52','FA__D__F511','FA__P__F511','FA__D__F51M','FA__P__F512',
               'FA__O__F519','FA__O__F6','FA__D__F81','FA__O__F81','FA__O__F89','FA__D__F5','FA__D__F51'),
  INSTR = c('F','F','F','F','F','F2','F3','F','F2','F3','F3','F4','F4','F5','F51','F52','F511','F511','F51M','F51M','F51M','F6','F81','F81','F89','F5','F51'),
  FUNCTIONAL_CAT = c('_T','_P','_O','_D','_R','_R','_R','_F','_O','_D','_P','_D','_O','_P','_P','_P','_D','_P','_D','_P','_O','_O','_D','_O','_O','_D','_D'))
stopifnot(!anyDuplicated(ITEMS$bop_item))

CP_BOPEU = c("EXT_EA19","EXT_EA20","EXT_EA21","WRL_REST","EU27","EXT_EU27","EU28","EXT_EU28","BG","BR","CA","CH","NA","CZ","DK","EUI","HK","HR","HU","IN","JP","OFFSHO","PL","RO","RU","SE","GB","US","CN_X_HK")
SSS_BOPEU = c("S1","S121","S122","S123","S12K","S12M","S12T","S13","S1P","S11","S1V","S124","S12Q","S1M")
CP_IIP = c("EXT_EA19","WRL_REST","BG","BR","CA","CH","CN_X_HK","CZ","DK","EUI","EXT_EU27","HK","HR","HU","IN","JP","OFFSHO","PL","RO","RU","SE","GB","US","EXT_EA20","EXT_EA21",
           "IMF","AT","BE","CY","DE","EE","GR","ES","FI","FR","IE","IT","LT","LU","LV","MT","NL","PT","SI","SK","EXT_EU28","EA19","EA20","EA21","EU27","EU28","G20_X_EU27_2020",
           "AR","AU","ID","KR","MX","NO","SA","TR","ZA")
# S12M added on 25 Nov 2026: the other financial corporations together of the Eurostat stocks
# were renamed S12R and then dropped here. They now enter under their source code. 
SSS_IIP_A = c('S121','S12T','S12K','S13','S11','S1M','S124','S12O','S12Q','S1','S12M')
SSS_IIP_L = c('S121','S12T','S13','S11','S1M','S124','S12O','S12Q','S1','S12M')
SSS_BOPIND = c("S1","S121","S122","S123","S12T","S13","S1P","S1V","S12M")      # S12M added on 25 Nov 2026

daa = as.data.table(aa, .simple = TRUE); gc()
stopifnot(setequal(setdiff(names(daa), 'obs_value'), DIMS_AA))
rm(aa); gc()
daa = daa[!is.na(obs_value)]
daa[, TIME := as.character(TIME)]
dll = as.data.table(ll, .simple = TRUE); gc()
stopifnot(setequal(setdiff(names(dll), 'obs_value'), DIMS_LL))
rm(ll); gc()
dll = dll[!is.na(obs_value)]
dll[, TIME := as.character(TIME)]


w = dea[ACCOUNTING_ENTRY == 'A' & TIME %in% aa_times, c(DIMS_AA, 'obs_value'), with = FALSE]
stopifnot(nrow(w) > 0, !anyDuplicated(w, by = DIMS_AA))
n_before = nrow(daa)
daa[w, on = DIMS_AA, obs_value := i.obs_value]
stopifnot(nrow(daa) == n_before)
w = dea[ACCOUNTING_ENTRY == 'L' & TIME %in% aa_times, c(DIMS_LL, 'obs_value'), with = FALSE]
stopifnot(nrow(w) > 0, !anyDuplicated(w, by = DIMS_LL))
n_before = nrow(dll)
dll[w, on = DIMS_LL, obs_value := i.obs_value]
stopifnot(nrow(dll) == n_before)
rm(dea, w, n_before); gc()


wr = dcast(daa[INSTR %in% c('F', 'F21') & REF_AREA %in% c('EA18', 'EA19', 'EA20') & REF_SECTOR == 'S1' & COUNTERPART_SECTOR == 'S1' & FUNCTIONAL_CAT == '_T' &
                 COUNTERPART_AREA %in% c('W0', 'WRL_REST')], INSTR + REF_AREA + STO + TIME ~ COUNTERPART_AREA, value.var = 'obs_value')
stopifnot(all(c('W0', 'WRL_REST') %in% names(wr)))
wr = wr[is.finite(W0) & is.finite(WRL_REST),
        .(INSTR = as.character(INSTR), REF_AREA = as.character(REF_AREA), REF_SECTOR = 'S1', COUNTERPART_SECTOR = 'S1', STO = as.character(STO), FUNCTIONAL_CAT = '_T',
          TIME = as.character(TIME), COUNTERPART_AREA = 'W2', obs_value = W0 - WRL_REST)]
stopifnot(nrow(wr[REF_AREA == 'EA20' & INSTR == 'F']) > 0, nrow(wr[REF_AREA == 'EA20' & INSTR == 'F21']) > 0, !anyDuplicated(wr, by = DIMS_AA))
daa = rbind(daa[!wr, on = DIMS_AA], wr[, c(DIMS_AA, 'obs_value'), with = FALSE], use.names = TRUE)
dll = rbind(dll[!wr, on = DIMS_LL], wr[, c(DIMS_LL, 'obs_value'), with = FALSE], use.names = TRUE)
rm(wr); gc()

##############################################################
########  1. quarterly BOP flows of the EA/EU aggregates  ####
##############################################################

x = readRDS(file.path(data_dir, 'bop_cps_euea.rds'))
stopifnot(identical(names(dimnames(x)), c('geo','partner','sector10','stk_flow','bop_item','TIME')))
d = as.data.table(unflag(x), .simple = TRUE, na.rm = TRUE); rm(x); gc()
d = d[!is.na(obs_value)]
d[, TIME := as.character(TIME)]
d[, geo := ccode(geo, 2, 'iso2m', leaveifNA = TRUE)]
d[, partner := ccode(partner, 2, 'iso2m', leaveifNA = TRUE)]
d = d[TIME %in% aa_times & partner %in% CP_BOPEU & sector10 %in% SSS_BOPEU]
d = merge(d, ITEMS, by = 'bop_item')
d[, `:=`(COUNTERPART_SECTOR = 'S1', STO = 'F')]
setnames(d, c('geo','partner','sector10'), c('REF_AREA','COUNTERPART_AREA','REF_SECTOR'))
w = d[stk_flow == 'ASS', c(DIMS_AA, 'obs_value'), with = FALSE]
w = w[!daa, on = DIMS_AA]
daa = rbind(daa, w, use.names = TRUE)
w = d[stk_flow == 'LIAB', c(DIMS_LL, 'obs_value'), with = FALSE]
w = w[!dll, on = DIMS_LL]
dll = rbind(dll, w, use.names = TRUE)
rm(d, w); gc()

##############################################################
########  2. quarterly and annual IIP stocks  ################
##############################################################

x = readRDS(file.path(data_dir, 'iip_cps.rds'))
stopifnot(identical(names(dimnames(x)), c('STO','geo','partner','sector10','bop_item','TIME')))
dq = as.data.table(unflag(x), .simple = TRUE, na.rm = TRUE); rm(x); gc()
x = readRDS(file.path(data_dir, 'iip_cps_annual.rds'))
stopifnot(identical(names(dimnames(x)), c('STO','geo','partner','sector10','bop_item','TIME')))
da = as.data.table(unflag(x), .simple = TRUE, na.rm = TRUE); rm(x); gc()
dq = dq[!is.na(obs_value)]; da = da[!is.na(obs_value)]
dq[, TIME := as.character(TIME)]; da[, TIME := as.character(TIME)]
# annual end-of-year stocks on the q4 of their year
da = da[!grepl('q', TIME)]
da[, TIME := paste0(TIME, 'q4')]
d = rbind(dq[, PRIORITY := 1L], da[, PRIORITY := 2L], use.names = TRUE); rm(dq, da); gc()
setorder(d, STO, geo, partner, sector10, bop_item, TIME, PRIORITY)
d = unique(d, by = c('STO','geo','partner','sector10','bop_item','TIME'))      # the quarterly observation wins
d[, PRIORITY := NULL]
d[, geo := ccode(geo, 2, 'iso2m', leaveifNA = TRUE)]
d[, partner := ccode(partner, 2, 'iso2m', leaveifNA = TRUE)]
# EU27, rest of the world of all instruments together without the reserve assets (annual item FA__TXR__F, on q4),
# kept aside for the cell "towards residents" of EU27 below (26 Nov 2026, see the header). The item is not in ITEMS,
# so it does not enter aa nor ll
txr = d[bop_item == 'FA__TXR__F' & STO == 'A_LE' & sector10 == 'S1' & geo %in% c('EU27', 'EU27_2020') & partner %in% c('EXT_EU27', 'EXT_EU27_2020') &
          TIME %in% aa_times, .(TIME, TXR = obs_value)]
stopifnot(nrow(txr) > 0, !anyDuplicated(txr$TIME))
d = d[TIME %in% aa_times & partner %in% CP_IIP]
d = merge(d, ITEMS, by = 'bop_item')
d[, `:=`(COUNTERPART_SECTOR = 'S1')]
setnames(d, c('geo','partner','sector10'), c('REF_AREA','COUNTERPART_AREA','REF_SECTOR'))
w = d[STO == 'A_LE' & REF_SECTOR %in% SSS_IIP_A][, STO := 'LE'][, c(DIMS_AA, 'obs_value'), with = FALSE]
w = w[!daa, on = DIMS_AA]
daa = rbind(daa, w, use.names = TRUE)
w = d[STO == 'L_LE' & REF_SECTOR %in% SSS_IIP_L][, STO := 'LE'][, c(DIMS_LL, 'obs_value'), with = FALSE]
w = w[!dll, on = DIMS_LL]
dll = rbind(dll, w, use.names = TRUE)
rm(d, w); gc()

# for the aggregates WRL_REST and EXT_xx are the same thing (extra-area): EXT_xx fills WRL_REST where it is missing
# (QSA, through prep, is kept where it exists, as for the countries)
ext = data.table(REF_AREA = c('EA20','EA19','EU27','EU28'), EXTCODE = c('EXT_EA20','EXT_EA19','EXT_EU27','EXT_EU28'))
w = merge(daa, ext, by.x = c('REF_AREA','COUNTERPART_AREA'), by.y = c('REF_AREA','EXTCODE'))
w[, COUNTERPART_AREA := 'WRL_REST']
w = w[, c(DIMS_AA, 'obs_value'), with = FALSE][!daa, on = DIMS_AA]
daa = rbind(daa, w, use.names = TRUE)
w = merge(dll, ext, by.x = c('REF_AREA','COUNTERPART_AREA'), by.y = c('REF_AREA','EXTCODE'))
w[, COUNTERPART_AREA := 'WRL_REST']
w = w[, c(DIMS_LL, 'obs_value'), with = FALSE][!dll, on = DIMS_LL]
dll = rbind(dll, w, use.names = TRUE)
rm(w, ext); gc()

#
wr = merge(daa[INSTR == 'F' & REF_AREA == 'EU27' & REF_SECTOR == 'S1' & COUNTERPART_SECTOR == 'S1' & STO == 'LE' & FUNCTIONAL_CAT == '_T' &
                 COUNTERPART_AREA == 'W0', .(TIME, W0 = obs_value)], txr, by = 'TIME')
wr = wr[is.finite(W0) & is.finite(TXR),
        .(INSTR = 'F', REF_AREA = 'EU27', REF_SECTOR = 'S1', COUNTERPART_SECTOR = 'S1', STO = 'LE', FUNCTIONAL_CAT = '_T',
          TIME = as.character(TIME), COUNTERPART_AREA = 'W2', obs_value = W0 - TXR)]
stopifnot(nrow(wr) > 0, !anyDuplicated(wr, by = DIMS_AA))
daa = rbind(daa[!wr, on = DIMS_AA], wr[, c(DIMS_AA, 'obs_value'), with = FALSE], use.names = TRUE)
dll = rbind(dll[!wr, on = DIMS_LL], wr[, c(DIMS_LL, 'obs_value'), with = FALSE], use.names = TRUE)
rm(wr, txr); gc()

# restart point (data.tables, not md3)
saveRDS(daa, file.path(data_dir, 'aa_iip_cps_dt_checkpoint.rds'))
saveRDS(dll, file.path(data_dir, 'll_iip_cps_dt_checkpoint.rds'))

##############################################################
########  3. quarterly BOP flows of the countries  ###########
##############################################################

x = readRDS(file.path(data_dir, 'bop_cps.rds'))
stopifnot(identical(names(dimnames(x)), c('STO','geo','partner','sector10','bop_item','TIME')))
d = as.data.table(unflag(x), .simple = TRUE, na.rm = TRUE); rm(x); gc()
d = d[!is.na(obs_value)]
d[, TIME := as.character(TIME)]
d[, geo := ccode(geo, 2, 'iso2m', leaveifNA = TRUE)]
d[, partner := ccode(partner, 2, 'iso2m', leaveifNA = TRUE)]
d = d[TIME %in% aa_times & sector10 %in% SSS_BOPIND]
d = merge(d, ITEMS, by = 'bop_item')
d[, `:=`(COUNTERPART_SECTOR = 'S1')]
setnames(d, c('geo','partner','sector10'), c('REF_AREA','COUNTERPART_AREA','REF_SECTOR'))
w = d[STO == 'ASS'][, STO := 'F'][, c(DIMS_AA, 'obs_value'), with = FALSE]
w = w[!daa, on = DIMS_AA]
daa = rbind(daa, w, use.names = TRUE)
w = d[STO == 'LIAB'][, STO := 'F'][, c(DIMS_LL, 'obs_value'), with = FALSE]
w = w[!dll, on = DIMS_LL]
dll = rbind(dll, w, use.names = TRUE)
rm(d, w); gc()

##############################################################
########  4. EU institutions, BOP flows and IIP stocks  ######
##############################################################

bopeui = readRDS(file.path(data_dir, 'bop_eui.rds'))
iipeui = readRDS(file.path(data_dir, 'iip_eui.rds'))
stopifnot(identical(names(dimnames(bopeui)), c('geo','partner','sectpart','sector10','stk_flow','currency','bop_item','TIME')))
stopifnot(identical(names(dimnames(iipeui)), names(dimnames(bopeui))))
db = as.data.table(unflag(bopeui), .simple = TRUE, na.rm = TRUE); rm(bopeui)
di = as.data.table(unflag(iipeui), .simple = TRUE, na.rm = TRUE); rm(iipeui); gc()
db = db[!is.na(obs_value)]; di = di[!is.na(obs_value)]
db[, TIME := as.character(TIME)]; di[, TIME := as.character(TIME)]
di = di[!grepl('q', TIME)]
di[, TIME := paste0(TIME, 'q4')]
deui = rbind(db, di, use.names = TRUE); rm(db, di); gc()
deui = deui[currency == 'EUR']
setnames(deui, c('geo','partner','sectpart','sector10','bop_item'), c('REF_AREA','COUNTERPART_AREA','COUNTERPART_SECTOR','REF_SECTOR','item'))
deui[, REF_AREA := ccode(REF_AREA, 2, 'iso2m', leaveifNA = TRUE)]
deui[, COUNTERPART_AREA := ccode(COUNTERPART_AREA, 2, 'iso2m', leaveifNA = TRUE)]
deui[COUNTERPART_AREA == 'WORLD', COUNTERPART_AREA := 'WRL_REST']
deui[REF_SECTOR == 'S12M', REF_SECTOR := 'S12R']
deui[, obs_value := obs_value / 1e6]   # EUR -> MEUR
deui = rbind(deui[REF_AREA != 'EUI_X_EAI' & (COUNTERPART_AREA == 'WRL_REST' | COUNTERPART_AREA == 'CN_X_HK' |
                                               (grepl('^[A-Z]{2}$', COUNTERPART_AREA) & COUNTERPART_AREA != 'EA'))],
             deui[REF_AREA == 'EUI_X_EAI' & COUNTERPART_AREA == 'WRL_REST' & COUNTERPART_SECTOR == 'S1'])
deui = deui[TIME %in% aa_times]
eui_map = data.table(
  INSTR = c('F','F','F','F','F','F2','F2','F4','F4','F51M','F51M','F89','F89','F','F','F3','F3','F3S','F3S','F3L','F3L','F51','F51'),
  FUNCTIONAL_CAT = c('_T','_T','_D','_O','_O','_O','_O','_O','_O','_O','_O','_O','_O','_P','_P','_P','_P','_P','_P','_P','_P','_P','_P'),
  STO   = c('F','LE','F','F','LE','F','LE','F','LE','F','LE','F','LE','F','LE','F','LE','F','LE','F','LE','F','LE'),
  item  = c('FA','FA','FA__D__F','FA__O__F','FA__O__F','FA__O__F2','FA__O__F2','FA__O__F4','FA__O__F4','FA__O__F519','FA__O__F519',
            'FA__O__F89','FA__O__F89','FA__P__F','FA__P__F','FA__P__F3','FA__P__F3','FA__P__F3__S','FA__P__F3__S','FA__P__F3__L','FA__P__F3__L','FA__P__F51','FA__P__F51'))
eui_map[, flow_a := fifelse(STO == 'F', 'ASS', 'A_LE')]
eui_map[, flow_l := fifelse(STO == 'F', 'LIAB', 'L_LE')]
ea = merge(deui, eui_map[, .(item, INSTR, FUNCTIONAL_CAT, STO, stk_flow = flow_a)], by = c('item', 'stk_flow'))
w = ea[, c(DIMS_AA, 'obs_value'), with = FALSE]
w = w[!daa, on = DIMS_AA]
daa = rbind(daa, w, use.names = TRUE)
el = merge(deui, eui_map[, .(item, INSTR, FUNCTIONAL_CAT, STO, stk_flow = flow_l)], by = c('item', 'stk_flow'))
w = el[, c(DIMS_LL, 'obs_value'), with = FALSE]
w = w[!dll, on = DIMS_LL]
dll = rbind(dll, w, use.names = TRUE)
rm(deui, eui_map, ea, el, w); gc()

##############################################################
########  back to MD3 and save  ##############################
##############################################################

stopifnot(!anyDuplicated(daa, by = DIMS_AA), !anyDuplicated(dll, by = DIMS_LL))
aa = as.md3(daa); gc()
rm(daa); gc()
aa = aperm(aa, match(DIMS_AA, names(dimnames(aa))))
stopifnot(identical(names(dimnames(aa)), DIMS_AA))
saveRDS(aa, file.path(data_dir, 'aa_iip_cps.rds'))
saveRDS(aa, file.path(data_dir, 'vintages/aa_iip_cps_' %&% format(Sys.time(), '%F') %&% '_.rds'))
rm(aa); gc()

ll = as.md3(dll); gc()
rm(dll); gc()
ll = aperm(ll, match(DIMS_LL, names(dimnames(ll))))
stopifnot(identical(names(dimnames(ll)), DIMS_LL))
saveRDS(ll, file.path(data_dir, 'll_iip_cps.rds'))
saveRDS(ll, file.path(data_dir, 'vintages/ll_iip_cps_' %&% format(Sys.time(), '%F') %&% '_.rds'))
