# Load required packages
library(MDstats)
library(MD3)

# Set data directory
data_dir   <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

# Load data
cpa= readRDS(file.path(data_dir, "cpa_new.rds"))
cpq= readRDS(file.path(data_dir, "cpq_new.rds"))
cpq_fdi= readRDS(file.path(data_dir, "cpq_fdi_new.rds"))
aall= readRDS(file.path(data_dir, "intermediate_domestic_data_files/aall_shss.rds"))
gc()

newnames = c(STK_FLOW='STO', GEO='REF_AREA', SECTOR2='COUNTERPART_SECTOR', SECTOR='REF_SECTOR', NA_ITEM='INSTR')

nn = names(dimnames(cpa));     names(dimnames(cpa))     = ifelse(nn %in% names(newnames), newnames[nn], nn)
nn = names(dimnames(cpq));     names(dimnames(cpq))     = ifelse(nn %in% names(newnames), newnames[nn], nn)
nn = names(dimnames(cpq_fdi)); names(dimnames(cpq_fdi)) = ifelse(nn %in% names(newnames), newnames[nn], nn)

# Eurostat country codes to the codes of aall (23 Nov 2026, decided by Stefano): EL to GR in the two quarterly
# objects, so that Greece is one reporter in aall, together with the QSA data of step 001 (until today they entered
# under EL). The annual object cpa already carries GR. A code ccode does not know keeps its name (leaveifNA)
dimnames(cpq)$REF_AREA = ccode(dimnames(cpq)$REF_AREA, 2, 'iso2m', leaveifNA=TRUE)
dimnames(cpq_fdi)$REF_AREA = ccode(dimnames(cpq_fdi)$REF_AREA, 2, 'iso2m', leaveifNA=TRUE)

### RENAMING STOCKS AND FLOWS
dimnames(cpa)$STO[dimnames(cpa)$STO=='STK'] = 'LE'
dimnames(cpa)$STO[dimnames(cpa)$STO=='TRN'] = 'F'
dimnames(cpq)$STO[dimnames(cpq)$STO=='STK'] = 'LE'
dimnames(cpq)$STO[dimnames(cpq)$STO=='TRN'] = 'F'
dimnames(cpq_fdi)$STO[dimnames(cpq_fdi)$STO=='STK'] = 'LE'
dimnames(cpq_fdi)$STO[dimnames(cpq_fdi)$STO=='TRN'] = 'F'

### RENAMING SECTORS
dimnames(cpa)$REF_SECTOR[dimnames(cpa)$REF_SECTOR=='S14_S15'] = 'S1M'
dimnames(cpa)$COUNTERPART_SECTOR[dimnames(cpa)$COUNTERPART_SECTOR=='S14_S15'] = 'S1M'

dimnames(cpa)$INSTR[dimnames(cpa)$INSTR=='F31'] = 'F3S'
dimnames(cpa)$INSTR[dimnames(cpa)$INSTR=='F32'] = 'F3L'
dimnames(cpa)$INSTR[dimnames(cpa)$INSTR=='F41'] = 'F4S'
dimnames(cpa)$INSTR[dimnames(cpa)$INSTR=='F42'] = 'F4L'

dimnames(cpq)$REF_SECTOR[dimnames(cpq)$REF_SECTOR=='S121_S122_S123'] = 'S12K'
dimnames(cpq)$COUNTERPART_SECTOR[dimnames(cpq)$COUNTERPART_SECTOR=='S121_S122_S123'] = 'S12K'
dimnames(cpq)$REF_SECTOR[dimnames(cpq)$REF_SECTOR=='S125_S126_S127'] = 'S12O'
dimnames(cpq)$COUNTERPART_SECTOR[dimnames(cpq)$COUNTERPART_SECTOR=='S125_S126_S127'] = 'S12O'
dimnames(cpq)$REF_SECTOR[dimnames(cpq)$REF_SECTOR=='S128_S129'] = 'S12Q'
dimnames(cpq)$COUNTERPART_SECTOR[dimnames(cpq)$COUNTERPART_SECTOR=='S128_S129'] = 'S12Q'
dimnames(cpq)$REF_SECTOR[dimnames(cpq)$REF_SECTOR=='S14_S15'] = 'S1M'
dimnames(cpq)$COUNTERPART_SECTOR[dimnames(cpq)$COUNTERPART_SECTOR=='S14_S15'] = 'S1M'

cpa[...F6N...]<-cpa[...F62...]+cpa[...F63_F64_F65...]
cpa[...F2M...]<-cpa[...F22...]+cpa[...F29...]
cpa[...F51M...]<-cpa[...F512...]+cpa[...F519...]
cpa[...F6O...]<-cpa[...F61...]+cpa[...F66...]

cpa=cpa[...F+F21+F2M+F3+F3L+F3S+F4+F4L+F4S+F5+F51+F511+F51M+F52+F6+F6N+F6O+F7+F81+F89+F22+F29+F512+F519...]

### S12R = S12O + S12Q + S124 (counterpart sector, then reference sector)
cpq[.S12R.....] <- cpq[.S12O.....] + cpq[.S12Q.....] + cpq[.S124.....]
cpq[..S12R....] <- cpq[..S12O....] + cpq[..S12Q....] + cpq[..S124....]

### SPLIT ASSETS AND LIABILITIES
cpq_a = cpq[....ASS..]
cpq_l = cpq[....LIAB..]

cpa_a = cpa[....ASS..]
cpa_l = cpa[....LIAB..]

cpq_fdi_a = cpq_fdi[....ASS..]
cpq_fdi_l = cpq_fdi[....LIAB..]

### RENAME REF AND CP SECTORS FOR LIABILITIES (swap)
nn = names(dimnames(cpa_l)); nn[nn=='COUNTERPART_SECTOR'] = 'temp';               names(dimnames(cpa_l)) = nn
nn = names(dimnames(cpa_l)); nn[nn=='REF_SECTOR']         = 'COUNTERPART_SECTOR'; names(dimnames(cpa_l)) = nn
nn = names(dimnames(cpa_l)); nn[nn=='temp']               = 'REF_SECTOR';         names(dimnames(cpa_l)) = nn

nn = names(dimnames(cpq_l)); nn[nn=='COUNTERPART_SECTOR'] = 'temp';               names(dimnames(cpq_l)) = nn
nn = names(dimnames(cpq_l)); nn[nn=='REF_SECTOR']         = 'COUNTERPART_SECTOR'; names(dimnames(cpq_l)) = nn
nn = names(dimnames(cpq_l)); nn[nn=='temp']               = 'REF_SECTOR';         names(dimnames(cpq_l)) = nn

nn = names(dimnames(cpq_fdi_l)); nn[nn=='COUNTERPART_SECTOR'] = 'temp';               names(dimnames(cpq_fdi_l)) = nn
nn = names(dimnames(cpq_fdi_l)); nn[nn=='REF_SECTOR']         = 'COUNTERPART_SECTOR'; names(dimnames(cpq_fdi_l)) = nn
nn = names(dimnames(cpq_fdi_l)); nn[nn=='temp']               = 'REF_SECTOR';         names(dimnames(cpq_fdi_l)) = nn

### ANNUAL IN QUARTERLY (END-OF-THE-YEAR)
cpa_aq=copy(cpa_a); frequency(cpa_aq)='Q'
cpa_lq=copy(cpa_l); frequency(cpa_lq)='Q'

cpa_aq = cpa_aq[".....1999q4:"]
cpa_lq = cpa_lq[".....1999q4:"]


### FILLING. ASSETS FIRST. THEN LIABILITIES
aall[....._T.,onlyna=TRUE]<-cpa_aq[.....]
aall[....._T.,onlyna=TRUE]<-cpq_a[.....]
aall[..S1.S2..FND.,onlyna=TRUE]<-cpq_fdi_a[.....]

aall[....._T.,onlyna=TRUE]<-cpa_lq[.....]
aall[....._T.,onlyna=TRUE]<-cpq_l[.....]
aall[..S2.S1..FND.,onlyna=TRUE]<-cpq_fdi_l[.....]



saveRDS(aall, file.path(data_dir, 'intermediate_domestic_data_files/aall_cp.rds'))