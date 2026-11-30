# Load required packages
library(MDstats)
library(MD3)

# Define paste0 operator
`%&%` = function (..., collapse = NULL, recycle0 = FALSE)  .Internal(paste0(list(...), collapse, recycle0))

# Set data directory
data_dir   <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

aall=readRDS(file.path(data_dir, "intermediate_domestic_data_files/aall_bsi_f5.rds"))
gc()
setkey(aall, NULL)
gc()
bsi_loans_dep= readRDS(file.path(data_dir, "bsi_loans_dep.rds"))

# country codes of the BSI object to the codes of aall (23 Nov 2026, decided by Stefano): EL to GR and UK to GB, so
# that Greece and the United Kingdom are one reporter each in aall, together with the QSA data of step 001 (until
# today the BSI entered under EL and UK). A code ccode does not know keeps its name (leaveifNA)
dimnames(bsi_loans_dep)$REF_AREA = ccode(dimnames(bsi_loans_dep)$REF_AREA, 2, 'iso2m', leaveifNA=TRUE)

bsi_loans=bsi_loans_dep[".A20....1999q1:"]
bsi_dep=bsi_loans_dep[".L20....1999q1:"]
gc()

### fill loans
names(dimnames(bsi_loans))[4] = 'COUNTERPART_SECTOR'
# 26 Nov 2026 (decided by Stefano, same rule as in the cross-border 004_filler_bsi.R; Erza, 20 Nov 2026: between F2M
# and F4 these positions go to F2M). The BSI item 'loans' (A20) of banks includes what they hold with the central
# bank and with other banks, which in the financial accounts are deposits. Seen on 26 Nov 2026
# (check_domestic_007_009_before.R and check_domestic_007_009_origin.R): the ECB QSA gives the loans inside banks
# plus central bank (F4, S12K towards S12K) as a small figure against the BSI one (2022q4: FR 38,507 against
# 3,389,059; IT 76,809 against 533,945), and the deposit cells the BSI figure goes to are empty before this step for
# every reporter and quarter. So the BSI loans towards the central bank (S121), banks (S122) and banks plus central
# bank (S12K) are written as deposits held by banks (F2M, holder S12T), stocks and flows, and the loans cells
# towards these three sectors are no longer written (they stay empty, not zero). Every reporter, the euro area
# aggregates included (decided by Stefano). The loans towards the other sectors are written as before.
# TO DO: DK, HU and SK (decided by Stefano on 26 Nov 2026: same rule as every other country). For them the ECB QSA
#   gives a large part of the BSI figure as loans (2022q4, QSA loans inside S12K against the BSI figure towards S12K:
#   DK 127,402 against 177,353; HU 21,836 against 41,482; SK 6,491 against 12,561), so part of their true loans is
#   now among the deposits. The two sources do not cover the same thing (the QSA cell includes the loans of the
#   central bank to banks, the BSI one does not), so the part cannot be taken out. To review.
# TO DO: the deposits between banks now sit under two debtor codes, S12T towards S12T from the Eurostat annual
#   accounts (007, year-ends) and S12T towards S122 from the BSI (every quarter): to review with 018_sector_aggregates.R.
bank_cp = intersect(c('S121', 'S122', 'S12K'), dimnames(bsi_loans)$COUNTERPART_SECTOR)
other_cp = setdiff(dimnames(bsi_loans)$COUNTERPART_SECTOR, bank_cp)
stopifnot(length(bank_cp) > 0, length(other_cp) > 0)
bank_cp = paste(bank_cp, collapse = '+')
other_cp = paste(other_cp, collapse = '+')
aall[paste0('F4..S12T.', other_cp, '.._T.'),onlyna=TRUE]<-bsi_loans[paste0('.A..', other_cp, '.')]
aall[paste0('F4S..S12T.', other_cp, '.._T.'),onlyna=TRUE]<-bsi_loans[paste0('.F..', other_cp, '.')]
aall[paste0('F2M..S12T.', bank_cp, '.._T.'),onlyna=TRUE]<-bsi_loans[paste0('.A..', bank_cp, '.')]

### fill deposits
names(dimnames(bsi_dep))[4] = 'REF_SECTOR'
aall[F2M...S12T.._T.,onlyna=TRUE]<-bsi_dep[.A...]

aall[F2M.AT..S12T.LE._T.2022q4]
bsi_dep[AT.A.LE..2022q4]

# Check
saveRDS(aall, file.path(data_dir, 'intermediate_domestic_data_files/aall_bsi_loans_deposits.rds'))