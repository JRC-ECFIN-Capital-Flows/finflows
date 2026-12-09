

library(MDstats); library(MD3); library(data.table)

data_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

ea_start <- c(EA11 = '1999q1', EA12 = '2001q1', EA13 = '2007q1', EA15 = '2008q1', EA16 = '2009q1',
              EA17 = '2011q1', EA18 = '2014q1', EA19 = '2015q1', EA20 = '2023q1', EA21 = '2026q1')

qnum <- function(q) as.integer(substr(q, 1, 4)) * 4L + as.integer(substr(q, 6, 6))

## load filled iip bop
aa=readRDS(file.path(data_dir,'aa_iip_bsi.rds')); gc()
ll=readRDS(file.path(data_dir,'ll_iip_bsi.rds')); gc()

aa_time <- sprintf('%sq%s', substr(as.character(dimnames(aa)$TIME), 1, 4), substr(as.character(dimnames(aa)$TIME), 6, 6))

## load shs-s data
ash=readRDS(file.path(data_dir,'ash.rds')); gc()

############################################################
##### imputation: euro area, stocks (LE)
#####  shss.EA  <- shs.EA19 where NA
#####  shss.EA19 <- shs.EA19 where NA
############################################################

ash['shss.EA....LE..', onlyna=TRUE] <- ash['shs.EA19....LE..']
ash['shss.EA19....LE..', usenames=TRUE, onlyna=TRUE] <- ash['shs.EA19....LE..']
gc()

saveRDS(ash, file.path(data_dir, 'ash_imputed.rds'))

############################################################
##### prep: shss source only, recode areas, cut to aa
############################################################

shs = ash['shss.......']; gc()
rm(ash); gc()

sh = as.data.table(shs, .simple = TRUE)
sh = sh[!is.na(obs_value), .(INSTR = INSTR_ASSET, REF_AREA, REF_SECTOR, COUNTERPART_SECTOR, STO,
                             TIME = as.character(TIME), COUNTERPART_AREA, obs_value)]
rm(shs); gc()

sh = sh[INSTR %in% dimnames(aa)$INSTR & TIME %in% aa_time]

sh[, EA := names(ea_start)[findInterval(qnum(TIME), qnum(ea_start))]]
sh[, from_EA := REF_AREA == 'EA']
sh[REF_AREA == 'EA', REF_AREA := EA]
sh[COUNTERPART_AREA == 'EA', COUNTERPART_AREA := EA]
sh[COUNTERPART_AREA == 'W1', COUNTERPART_AREA := 'WRL_REST']
sh[, EA := NULL]

# the source has its own EA19 reporter: where the recoded EA lands on it, the
# source's fixed-composition series wins
setorder(sh, from_EA)
sh = unique(sh, by = c('INSTR', 'REF_AREA', 'REF_SECTOR', 'COUNTERPART_SECTOR', 'STO', 'TIME', 'COUNTERPART_AREA'))
sh[, from_EA := NULL]

stopifnot(!anyDuplicated(sh, by = c('INSTR', 'REF_AREA', 'REF_SECTOR', 'COUNTERPART_SECTOR', 'STO', 'TIME', 'COUNTERPART_AREA')))

#FILLING assets
aa[....._T.., usenames=TRUE, onlyna=TRUE] = as.md3(sh)
rm(sh); gc()

#ll was not adjusted but for naming consistency it is saved too
saveRDS(aa,file.path(data_dir,'aa_iip_shss.rds'))
saveRDS(ll,file.path(data_dir,'ll_iip_shss.rds'))

saveRDS(aa,file.path(data_dir,'vintages/aa_iip_shss_' %&% format(Sys.time(),'%F') %&% '_.rds'))
saveRDS(ll,file.path(data_dir,'vintages/ll_iip_shss_' %&% format(Sys.time(),'%F') %&% '_.rds'))