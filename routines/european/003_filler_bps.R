

library(MDstats); library(MD3); library(data.table)
`%&%` = function (..., collapse = NULL, recycle0 = FALSE)  .Internal(paste0(list(...), collapse, recycle0))

data_dir   <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'
script_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/finflows/routines'
static_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/static'

##############################################################
########      loading prepared domestic data    ##############
##############################################################
# aa: INSTR, REF_AREA, REF_SECTOR, COUNTERPART_SECTOR, STO, FUNCTIONAL_CAT, TIME, COUNTERPART_AREA
# ll: same positions, names swapped (REF_AREA = debtor, COUNTERPART_AREA = creditor)
# BPS liabilities have the debtor as REF_AREA and the creditor as COUNTERPART_AREA,
# so their dimension names already match ll: no swap needed.

aa=readRDS(file.path(data_dir,'aa_iip_cps.rds')); gc()
ll=readRDS(file.path(data_dir,'ll_iip_cps.rds')); gc()

##############################################################
########      ECB BPS: first source of the filling     #######
##############################################################


bpsraw=readRDS(file.path(data_dir,'bps.rds')); gc()

cpkeep=setdiff(dimnames(bpsraw)[['COUNTERPART_AREA']], c('W1X1','W19','A8','R223','R4','R53','R7'))

# the selection is built by dimension NAME, so it does not depend on the order of the 17 raw dimensions
sel=setNames(rep('', length(dimnames(bpsraw))), names(dimnames(bpsraw)))
sel['ADJUSTMENT']='N'; sel['COUNTERPART_AREA']=paste(cpkeep,collapse='+'); sel['FLOW_STOCK_ENTRY']='LE+T'
sel['ACCOUNTING_ENTRY']='A+L'; sel['INT_ACC_ITEM']='FA'; sel['FUNCTIONAL_CAT']='_T+D+P+O+R+F'
sel['UNIT_MEASURE']='EUR'; sel['CURRENCY_DENOM']='_T'; sel['VALUATION']='_X+M+T+N'; sel['TIME']='1998q4:'
bps=bpsraw[paste(sel,collapse='.')]
rm(sel)
rm(bpsraw); gc()


bps=drop(bps); gc()

#### codes to Finflows conventions

# stocks/flows: LE stays LE, transactions T become F; dimension renamed STO as in aa/ll
dimnames(bps)[['FLOW_STOCK_ENTRY']]=c(LE='LE', T='F')[dimnames(bps)[['FLOW_STOCK_ENTRY']]]
names(dimnames(bps))[names(dimnames(bps))=='FLOW_STOCK_ENTRY']='STO'

# functional categories
dimnames(bps)[['FUNCTIONAL_CAT']]=c(`_T`='_T', D='_D', P='_P', O='_O', R='_R', F='_F')[dimnames(bps)[['FUNCTIONAL_CAT']]]

# areas: ECB aggregates and institutions to Finflows codes, countries via ccode
refmap=c(I8='EA19', I9='EA20', I10='EA21', B5='EU28', B6='EU27', `4C`='EIB', `4S`='ESM')
cpmap=c(W1='WRL_REST', `4A`='EUI_X_EAI', D6='EXT_EU27', D5='EXT_EU28',
        K8='EU28_X_EA18', K9='EU28_X_EA19', K10='EU27_X_EA19', K11='EU27_X_EA20', K12='EU27_X_EA21',
        R12='OFFSHO', `1C`='IMF', `9A`='INTORG_X_EUI')

recodearea=function(x,map) {
  i=x %in% names(map)
  x[i]=map[x[i]]
  x[!i]=ccode(x[!i],2,'iso2m',leaveifNA=TRUE)
  x
}

dimnames(bps)[['REF_AREA']]=recodearea(dimnames(bps)[['REF_AREA']],refmap)
dimnames(bps)[['COUNTERPART_AREA']]=recodearea(dimnames(bps)[['COUNTERPART_AREA']],cpmap)
gc()


dbps=as.data.table(bps, .simple=TRUE)
rm(bps); gc()
# .simple = TRUE keeps the status column (obs_status, seen in console on 12 Nov 2026): out before the unique
if ('obs_status' %in% names(dbps)) dbps[, obs_status := NULL]
stopifnot(setequal(setdiff(names(dbps), 'obs_value'), c('REF_AREA','COUNTERPART_AREA','REF_SECTOR','COUNTERPART_SECTOR','STO',
                                                        'ACCOUNTING_ENTRY','FUNCTIONAL_CAT','INSTR_ASSET','MATURITY','VALUATION','TIME')))
dbps[, TIME := as.character(TIME)]
dbps=unique(dbps)
dbps=dbps[!is.na(obs_value)]


ksl = setdiff(names(dbps), c('MATURITY', 'obs_value'))
dsl = merge(dbps[INSTR_ASSET %in% c('F2', 'F3', 'F4', 'F81') & MATURITY == 'S'],
            dbps[INSTR_ASSET %in% c('F2', 'F3', 'F4', 'F81') & MATURITY == 'L'], by = ksl, suffixes = c('_S', '_L'))
dsl[, obs_value := obs_value_S + obs_value_L]
dsl[, MATURITY := 'S_PLUS_L']
dbps = rbind(dbps, dsl[, names(dbps), with = FALSE], use.names = TRUE)
rm(dsl, ksl); gc()

# order of the valuations for one target cell: nominal value last (VN), the others in the order VORD
dbps[, VORD := match(VALUATION, c('_X', 'M', 'T', 'N'))]
stopifnot(!anyNA(dbps$VORD))
dbps[, VN := as.integer(VALUATION == 'N')]

##############################################################
########      instrument map, in the order of precedence #####
##############################################################
# One row per (aa instrument, BPS instrument, maturity, category restriction); ORD is the order of the
# old assignments, which with onlyna is the order of precedence: for one target cell the first row wins.
# FC NA means every functional category; F512 goes to F51M on _P only, F519 to F51M on _O only.
# Last four rows (24 Nov 2026): F2, F3, F4, F81 from the sum of short and long term, after T and _Z.
bmap = data.table(
  INSTR      = c('F','F','F2','F2','F3','F3','F3S','F3L','F4','F4','F4S','F4L','F5','F5','F51','F51','F511','F511',
                 'F51M','F51M','F51M','F51M','F51M','F51M','F52','F52','F6','F6','F7','F7','F81','F81','F89','F89'),
  INSTR_ASSET= c('F','F','F2','F2','F3','F3','F3','F3','F4','F4','F4','F4','F5','F5','F51','F51','F511','F511',
                 'F51M','F51M','F512','F512','F519','F519','F52','F52','F6','F6','F7','F7','F81','F81','F89','F89'),
  MATURITY   = c('T','_Z','T','_Z','T','_Z','S','L','T','_Z','S','L','T','_Z','T','_Z','T','_Z',
                 'T','_Z','T','_Z','T','_Z','T','_Z','T','_Z','T','_Z','T','_Z','T','_Z'),
  FC         = c(NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,NA,
                 NA,NA,'_P','_P','_O','_O',NA,NA,NA,NA,NA,NA,NA,NA,NA,NA))
bmap = rbind(bmap, data.table(INSTR = c('F2', 'F3', 'F4', 'F81'), INSTR_ASSET = c('F2', 'F3', 'F4', 'F81'), MATURITY = 'S_PLUS_L', FC = NA_character_))
bmap[, ORD := .I]
stopifnot(nrow(bmap) == 38)
stopifnot(!anyDuplicated(bmap[, .(INSTR_ASSET, MATURITY, FC)]))

d = merge(dbps, bmap, by = c('INSTR_ASSET', 'MATURITY'), allow.cartesian = TRUE)
d = d[is.na(FC) | FC == FUNCTIONAL_CAT]
rm(dbps); gc()
# one value per target cell, the first in the order of precedence: every valuation but the nominal one
# first, then the order of the map, then the order of the valuations. For F2, F3, F4, F81 this gives: total
# of the source, then short plus long term; a value at nominal value comes after every other valuation.
setorder(d, VN, ORD, VORD)
d = unique(d, by = c('ACCOUNTING_ENTRY','INSTR','REF_AREA','REF_SECTOR','COUNTERPART_SECTOR','STO','FUNCTIONAL_CAT','TIME','COUNTERPART_AREA'))

DIMS_AA = c('INSTR','REF_AREA','REF_SECTOR','COUNTERPART_SECTOR','STO','FUNCTIONAL_CAT','TIME','COUNTERPART_AREA')
DIMS_LL = c('INSTR','COUNTERPART_AREA','COUNTERPART_SECTOR','REF_SECTOR','STO','FUNCTIONAL_CAT','TIME','REF_AREA')
stopifnot(identical(names(dimnames(aa)), DIMS_AA), identical(names(dimnames(ll)), DIMS_LL))

##############################################################
########      assets -> aa                             #######
##############################################################

daa = as.data.table(aa, .simple = TRUE); gc()
stopifnot(setequal(setdiff(names(daa), 'obs_value'), DIMS_AA))
rm(aa); gc()
daa = daa[!is.na(obs_value)]
daa[, TIME := as.character(TIME)]
w = d[ACCOUNTING_ENTRY == 'A', c(DIMS_AA, 'obs_value'), with = FALSE]
w = w[!daa, on = DIMS_AA]
daa = rbind(daa, w, use.names = TRUE)
stopifnot(!anyDuplicated(daa, by = DIMS_AA))
rm(w); gc()
aa = as.md3(daa); gc()
rm(daa); gc()
aa = aperm(aa, match(DIMS_AA, names(dimnames(aa))))
stopifnot(identical(names(dimnames(aa)), DIMS_AA))

##############################################################
########      liabilities -> ll                        #######
##############################################################
# BPS liabilities have the debtor as REF_AREA and the creditor as COUNTERPART_AREA, the sectors likewise:
# the column names already match ll, no swap.

dll = as.data.table(ll, .simple = TRUE); gc()
stopifnot(setequal(setdiff(names(dll), 'obs_value'), DIMS_LL))
rm(ll); gc()
dll = dll[!is.na(obs_value)]
dll[, TIME := as.character(TIME)]
w = d[ACCOUNTING_ENTRY == 'L', c(DIMS_LL, 'obs_value'), with = FALSE]
w = w[!dll, on = DIMS_LL]
dll = rbind(dll, w, use.names = TRUE)
stopifnot(!anyDuplicated(dll, by = DIMS_LL))
rm(w, d); gc()
ll = as.md3(dll); gc()
rm(dll); gc()
ll = aperm(ll, match(DIMS_LL, names(dimnames(ll))))
stopifnot(identical(names(dimnames(ll)), DIMS_LL))

saveRDS(aa,file.path(data_dir, 'aa_bps.rds'))
saveRDS(ll,file.path(data_dir, 'll_bps.rds'))
saveRDS(aa,file.path(data_dir, 'vintages/aa_bps_' %&% format(Sys.time(),'%F') %&% '_.rds'))
saveRDS(ll,file.path(data_dir, 'vintages/ll_bps_' %&% format(Sys.time(),'%F') %&% '_.rds'))

