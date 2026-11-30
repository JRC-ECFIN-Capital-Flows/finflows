# Load required packages
library(MDstats)
library(MD3)

# Define paste0 operator
`%&%` = function (..., collapse = NULL, recycle0 = FALSE)  .Internal(paste0(list(...), collapse, recycle0))

# Set data directory
data_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

aall=readRDS(file.path(data_dir, 'intermediate_domestic_data_files/aall_bsi_loans_deposits.rds'))
setkey(aall, NULL)

ash=readRDS(file.path(data_dir, 'ash.rds'))
gc()

# domestic slice (counterpart area W2): REF_AREA, REF_SECTOR, COUNTERPART_SECTOR, STO, INSTR_ASSET, TIME
shss<-ash["shss..W2....."]
names(dimnames(shss))[[5]] = 'INSTR'

# SHSS sector codes -> Finflows nomenclature, on both holder and issuer side:
# S122 (deposit-taking corporations) -> S12T (money market funds hold no securities of these types)
# S12P (other financial institutions) -> S12O
# S128, S129 (components of S12Q), S125A, S1311 (sub-sectors) are not written: their aggregates are in the data
# (the target codes may already exist in the dimension from the SHS part of the merge, so copy with onlyna rather than rename)
shss[".S12T....", onlyna=TRUE] = shss[".S122...."]
shss[".S12O....", onlyna=TRUE] = shss[".S12P...."]
shss["..S12T...", onlyna=TRUE] = shss["..S122..."]
shss["..S12O...", onlyna=TRUE] = shss["..S12P..."]

keep_ref = setdiff(dimnames(shss)$REF_SECTOR, c('S122', 'S12P', 'S128', 'S129', 'S125A', 'S1311'))
keep_cp  = setdiff(dimnames(shss)$COUNTERPART_SECTOR, c('S122', 'S12P', 'S128', 'S129', 'S125A', 'S1311'))
shss = shss[paste0('.', paste(keep_ref, collapse = '+'), '.', paste(keep_cp, collapse = '+'), '...')]

aall[....._T., usenames=TRUE, onlyna=TRUE] <- shss

saveRDS(aall, file.path(data_dir, 'intermediate_domestic_data_files/aall_shss.rds'))