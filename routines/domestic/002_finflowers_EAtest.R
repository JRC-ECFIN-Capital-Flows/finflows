# Load required packages
library(MDstats)
library(MD3)

# Set data directory
data_dir   <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

# Load the previously created matrix
aall=readRDS(file.path(data_dir, 'intermediate_domestic_data_files/aall_qsa.rds'))

#Matrix dimensions :
# 1. INSTR: Financial instrument (e.g., F2M for Deposits)
# 2. REF_AREA: Country holding the stock/receiving flow
# 3. REF_SECTOR: Sector of economic activity holding stock/receiving flow
# 4. COUNTERPART_SECTOR: Sector of economic activity of the counterpart
# 5. STO: Stock (LE) or flow (F) indicator
# 6. CUST_BREAKDOWN: Investment intermediation types
# 7. TIME: Quarter

##### Example Austria (AT) #####
# Check who-to-whom relationships :
# Check holdings of Households and NPISH (S1M) in Austria in 2022Q4 (stocks - LE)
aall[.AT..S1M.LE._T.y2022q4]
# Check total financial instruments (F) in Austria with Direct Investment breakdown (FND) in 2022Q4 (stocks)
aall[F.AT...LE.FND.y2022q4]

##### Fill blanks assets #####
# TODOs noted for future implementation:
#!todo: include a check if S0 is zero also  check if S1 is zero or NA (should be not filled)
#!todo: if not S12K or S13 sectors are filled when FI = F21+F2M (should be not filled)
#!todo: check if they are NA or not filled or zero before filling with 0 (rule 3+2) (should be not filled)

### Rule 1: If total economy (S0) assets = 0, then all counterpart sectors should be 0
# If assets for total economy are 0, set all corresponding counterpart sectors to 0
aall[.AT.S12+S12O+S124+S12Q.S0.LE._T.y2022q4]
aall[....._T. ][aall[...S0.._T.]==0, onlyna=TRUE] = 0
aall[.AT.S12+S12O+S124+S12Q.S0.LE._T.y2022q4]
# Diagnostic check: MFI data for Austria in 2023Q4
aall[.AT.S12K..LE._T.2023q4 ]

### Rule 2: Deposits can only be liabilities of banks (S12K) or government (S13)
# Set deposits (F2M) and currency (F21) to 0 for non-bank/non-govt sectors.
# The zero is written without onlyna on purpose: it is an economic hypothesis (ESA 2010 liability restriction,
# documentation section 4.1.1 and Annex 1, Table 24), and a zero here lets the other cells of the matrix be filled.
#
# EXCEPTION (decided by Stefano, 16 Nov 2026): deposits (F2M) issued by non-financial corporations (S11) keep the
# value of the source for Italy, Denmark and the euro area aggregates EA18, EA19, EA20, EA21.
#   Why: where the national compiler classifies a post office giro institution among non-financial corporations,
#     its deposits are liabilities of S11 in the official financial accounts. Regulation (EC) No 1027/2006 of the ECB
#     defines these institutions as post offices of the non-financial corporations sector that receive deposits from
#     non-MFI euro area residents.
#   Italy: the ECB QSA reports these deposits from 2007 (25,038 mn at end 2007, 74,760 mn at end 2025). The figure
#     is identical to the sight deposits 'with other residents' shown as liabilities of non-financial corporations
#     in the Banca d'Italia financial accounts (Conti finanziari, 15 Oct 2026: 70,216 mn at end 2024, 74,760 mn at
#     end 2025). The total of deposits of the source (issuer S1) includes them: from 2007, S1 - S12K - S13 equals
#     the S11 figure every year, so a zero on S11 leaves the issuers below the total by the same amount.
#   Euro area aggregates: they contain the Italian figure (stock of 33 to 36 bn at the median) and must stay the sum
#     of the member states.
#   Denmark: the source reports deposits issued by S11 over the whole period (DKK 6 to 13 bn). Kept as an exception
#     by decision; the Danish source also reports deposits of other non-bank issuers (S125), to be discussed with
#     Stefan and Erza.
#   Not in the exception, the zero of the rule stays: GB (15 quarters up to 2002q2, median 409 mn) and IE (one
#     quarter, 2 mn), the only other reporters where the source has a value on these cells.
#   How: for the reporters of the exception the rule does not touch the cells F2M issued by S11 at all. The source
#     gives these deposits for all holders together (holder S0 only), so the holder breakdown stays empty (it is
#     not known) instead of being set to zero against a positive total.
#   Checks behind the decision: check_domestic_zero_rules.R, check_s11_deposits_IT_DK.R (16 Nov 2026).
pogi_exception = c('IT', 'DK', 'EA18', 'EA19', 'EA20', 'EA21')
stopifnot(all(pogi_exception %in% dimnames(aall)$REF_AREA))
rule2_s11_areas = paste(setdiff(dimnames(aall)$REF_AREA, pogi_exception), collapse = '+')
aall[F2M+F21...S1M+S12O+S12Q+S124.._T.] = 0
aall[F21...S11.._T.] = 0
aall[paste0('F2M.', rule2_s11_areas, '..S11.._T.')] = 0
# Diagnostic check: German MFI deposits in 2023Q1
aall[F2M.DE.S12K..LE._T.2023q1]

### Rule 3: Households and NPISH (S1M) cannot have certain liabilities
# Set to 0: listed shares (F511), investment fund shares (F52), and non-life insurance provisions (F6O)
aall[F511+F52+F6O...S1M.._T.] = 0
# Diagnostic check: S1M liabilities for Austria, Germany, Italy in 2023Q4
aall[.AT+DE+IT.S0.S1M.LE._T.2023q4]

### Rule 4: Investment fund shares (F52) restriction to specific sectors
# Initial diagnostic check for F52 in Austria
aall[F52.AT...LE._T.2023q4 ]
# Check if total F52 matches sum of investment funds and MFIs
aall[F52..S0.S1.LE._T.y2022q4]-rowSums(aall[F52..S0.S124+S12K.LE._T.y2022q4])
# Set F52 liabilities to 0 for sectors that cannot issue them:
# - Non-financial corporations (S11)
# - Other financial institutions (S12O)
# - Insurance corps and Pension Funds (S12Q)
# - General government (S13)
# - Households and NPISH (S1M)
aall[F52...S11+S12O+S12Q+S13+S1M.._T.] = 0
# Additional diagnostic checks
test=aall[F52.AT...LE._T.2023q4 ]
aall[F52.AT...LE._T.2023q4 ]
# Align monetary financial institutions data
aall[F52...S12T.._T.] = aall[F52...S12K.._T.]
# Check if total F52 equals sum of relevant sectors
#tempix= aall[F52..S1.S1.LE._T.]==apply(aall[F52..S1.S124+S12K.LE._T.],c(1,3),sum)

# Final diagnostic checks
# Check MFI data for Austria
aall[.AT.S12K..LE._T.2023q4 ]
aall[.AT..S12K.LE._T.2023q4 ]

### Final checks for S121+S122 (Central bank + Deposit-taking corporations)
# Assets of MFIs vis-à-vis counterpart sectors per financial instrument
aall[.AT.S12K..LE._T.y2022q4]
# Liabilities of MFIs vis-à-vis counterpart sectors per financial instrument
aall[.AT..S12K.LE._T.y2022q4]

saveRDS(aall, file.path(data_dir, 'intermediate_domestic_data_files/aall_qsa_assumptions.rds'))