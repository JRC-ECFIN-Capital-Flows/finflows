# Load required packages
library(MDstats)
library(MD3)

# 12 Nov 2026: the full-dataflow download of nasq_10_f_cp died after exactly 60 seconds
# (R default options(timeout = 60) in the fresh worker process). Fix: timeout raised to
# 3600, and each of the three network downloads retried up to 3 times with a 60 second
# pause, as in the exchange rates loader. The data_dir fallback on getwd() is removed:
# hardcoded UNC path as everywhere else (the main exports data_dir into the worker, the
# assignment below just restates the same value).

# Define paste0 operator
`%&%` = function (..., collapse = NULL, recycle0 = FALSE)  .Internal(paste0(list(...), collapse, recycle0))

options(timeout = 3600)

# Set data directory
data_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'

#### LOADING CPQ TOTALS

nasq_10_f_cp <- NULL
for (attempt in 1:3) {
  nasq_10_f_cp <- tryCatch(mds('Estat/nasq_10_f_cp/'), error = function(e) NULL)
  if (!is.null(nasq_10_f_cp)) break
  Sys.sleep(60)
}
if (is.null(nasq_10_f_cp)) stop('Estat/nasq_10_f_cp download failed after 3 attempts')
dimnames(nasq_10_f_cp)

#### CPQ 

cpq_F2M=nasq_10_f_cp[MIO_EUR...STK+TRN..F22_F29..]
cpq_F3=nasq_10_f_cp[MIO_EUR...STK+TRN..F3..]
cpq_F4=nasq_10_f_cp[MIO_EUR...STK+TRN..F4..]
cpq_F511=nasq_10_f_cp[MIO_EUR...STK+TRN..F511..]
cpq_F52=nasq_10_f_cp[MIO_EUR...STK+TRN..F52..]


### create cpq raw 
cpq=add.dim(cpq_F2M, .dimname = 'INSTR', .dimcodes = c('F2M', 'F3', 'F4', 'F511', 'F52'), .fillall = FALSE)
gc()
cpq['F2M......']<-cpq_F2M['.....']
cpq['F3......']<-cpq_F3['.....']
cpq['F4......']<-cpq_F4['.....']
cpq['F511......']<-cpq_F511['.....']
cpq['F52......']<-cpq_F52['.....']

saveRDS(cpq, file=file.path(data_dir, 'cpq_new.rds'))

####  CPQ FDI
cpq_F3_FDI=nasq_10_f_cp[MIO_EUR...STK+TRN..F3_FDI..]
cpq_F4_FDI=nasq_10_f_cp[MIO_EUR...STK+TRN..F4_FDI..]
cpq_F511_FDI=nasq_10_f_cp[MIO_EUR...STK+TRN..F511_FDI..]

cpq_fdi=add.dim(cpq_F3_FDI, .dimname = 'INSTR', .dimcodes = c('F3', 'F4', 'F511'), .fillall = FALSE)
gc()

cpq_fdi['F4......']<-cpq_F4_FDI['.....']
cpq_fdi['F511......']<-cpq_F511_FDI['.....']

### create cpq_fdi raw 
saveRDS(cpq_fdi, file=file.path(data_dir, 'cpq_fdi_new.rds'))

##### plug this in at the end of the nasa_10_f_cp loader....
cpa_raw <- NULL
for (attempt in 1:3) {
  cpa_raw <- tryCatch(mds('EStat/nasa_10_f_cp'), error = function(e) NULL)
  if (!is.null(cpa_raw)) break
  Sys.sleep(60)
}
if (is.null(cpa_raw)) stop('EStat/nasa_10_f_cp download failed after 3 attempts')
cpa=cpa_raw

cpinfo=cpa['STK.S2+S1.S1+S11.F3.ASS+LIAB.MIO_NAC..']

qsinfo <- NULL
for (attempt in 1:3) {
  qsinfo <- tryCatch(MDstats::mds('ECB/QSA/Q.N..W1+W2.S1+S11.S1.N.A+L.LE.F3.T._Z.XDC._T.S.V.N._T'), error = function(e) NULL)
  if (!is.null(qsinfo)) break
  Sys.sleep(60)
}
if (is.null(qsinfo)) stop('ECB/QSA download failed after 3 attempts')



## note for domestic linkages, A and L are the same across QSA and NASA_10_F_CP
# cpinfo[S1.S11.ASS..2022]
# qsinfo[.W2.S11.A.2022q4]

## but not for links with external (S2):
# cpinfo[S2.S1.ASS..2022]
# qsinfo[.W1.S1.A.2022q4]
# qsinfo[.W1.S1.L.2022q4]
# 
# 
#so do the following
ccc=intersect(dimnames(cpinfo)$GEO,dimnames(qsinfo)$REF_AREA)
cmp1=range((cpinfo[S2.S1.ASS..2022][ccc])/(qsinfo[.W1.S1.L.2022q4][ccc]),na.rm = TRUE)
cmp2=range((cpinfo[S2.S1.ASS..2022][ccc])/(qsinfo[.W1.S1.A.2022q4][ccc]),na.rm = TRUE)

if (diff(cmp1)<.1 & diff(cmp2)>.2) {
  #switch S2 around for nasa_10_f_bs, but only for S2 relationships
  
  #xcp=copy(cpinfo)#this is just for demonstration, use the real array loaded from nasa_10_f_bs instead
  cpa=copy(cpa[.....MIO_EUR..])
  temp2=copy(cpa[.S2.S1..ASS..])
  cpa[.S2.S1..ASS..]=cpa[.S2.S1..LIAB..]
  cpa[.S2.S1..LIAB..] = temp2
  
}

dimnames(cpa)[['GEO']] = ccode(dimnames(cpa)[['GEO']],2,'iso2m',leaveifNA=TRUE); gc()

saveRDS(cpa, file=file.path(data_dir, 'cpa_new.rds'))