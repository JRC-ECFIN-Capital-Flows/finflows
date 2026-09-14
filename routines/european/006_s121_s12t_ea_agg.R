library(MDstats); 

# Set data directory
#data_dir= file.path(getwd(),'data')
if (!exists("data_dir")) data_dir = '\\\\s-jrciprnacl01p-cifs-ipsc.jrc.it/ECOFIN/FinFlows/githubrepo/data'
source('\\\\s-jrciprnacl01p-cifs-ipsc.jrc.it/ECOFIN/FinFlows/githubrepo/finflows/routines/utilities.R')
gc()


## load filled iip bop
aa=readRDS(file.path(data_dir,'aa_iip_agg.rds')); gc()
ll=readRDS(file.path(data_dir,'ll_iip_agg.rds')); gc()
gc()

aa2=copy(aa)
ll2=copy(ll)

#####################################################################################################
#####################################################################################################
#####################################################################################################
#####################################################################################################
########### objective 1
######      fill a all F2Ms s fov EA for all S121
#####################################################################################################
#####################################################################################################
#####################################################################################################
#####################################################################################################


###########################
## LOAD ECB's Internal Liquidity Management
## to fill F21
###########################
### Frequency: monthly [M]
### REF_AREA all
### BS Ref Sector: NCBs [N]
### BS Item: 
###  Net claims intra-Eurosystem [A090000]
###  Net claims related to the allocation of euro banknotes within the Eurosystem [A09500]
###  Net claims related to TARGET [A090400]
###  Intra-Eurosystem liabilities  [L100000]
###  Liabilities related to TARGET [L100300]
###  Net liab related to the allocation of euro banknotes within the Eurosystem [L100400]
### Counterpart Area: Euro area changing composition [U2]
### Currency transaction: 
### EUR [EUR]
###  All currencies combined [Z01]
###  All currencies except EUR [Z06]

##data starts in 2016Q2
### after iip before bsi
ncbcash=ncbcashraw=mds('ECB/ILM/M..N.A090500+A090400+A090000+L100000+L100300+L100400.U2.EUR+Z01+Z06')
ncbcash[..EUR., onlyna=TRUE] = ncbcash[..Z01.]
ncbcash[..EUR., onlyna=TRUE] = ncbcash[..Z06.]
ncbq=aggregate(ncbcash[..EUR.],'Q',FUN = end)

### introduce new FINST, it is vis-a-vis EA
### 
# ncbf2[intraclaims..A_LE.] =ncbq[.A090000.]
# ncbf2[intraclaims..L_LE.] =ncbq[.L100000.]

### introduce new FINST for Target2, it is vis-a-vis EA
### 
# ncbf2[T2..A_LE.] =ncbq[.A090400.]
# ncbf2[T2..L_LE.] =ncbq[.L100300.]

##liabilities F2 are the same in _O and _T for S121
ll["F2.EA20.S1.S121.LE._T..",onlyna=TRUE ]<- ll["F2.EA20.S1.S121.LE._O.."]

##filling F2 missing, filling only quarters that should have iip data based on LT example 
q2fill=names(na.omit(aa[F2.LT.S121.S1.LE._O..EA20,as="array"]))
aa["F2..S121.S1.LE._O+_T..EA20",onlyna=TRUE]=ncbq[,"A090000",q2fill]
ll["F2.EA20.S1.S121.LE._O+_T..",onlyna=TRUE]=ncbq[,"L100000",q2fill]

### Currency [cash] fill FINST, it is vis-a-vis EA
aa["F21..S121.S1.LE._O+_T..EA20"]=ncbq[.A090500.]
ll["F21.EA20.S1.S121.LE._O+_T.."]=ncbq[.L100400.]


#################
#### non euro area EU member states
#################
EU27=cgrp(EU27)
EA20=cgrp(ea20)
non_euro_EU <- setdiff(EU27, EA20)
aa[F21.BG+CZ+DK+HU+PL+RO+SE.S121.S1.LE._O..EA20, onlyna=TRUE]=0
ll[F21.EA20.S1.S121.LE._O..BG+CZ+DK+HU+PL+RO+SE,onlyna=TRUE]=0

########
## calculate F2M vis-a-vis EA residually
#assets
########
### if F2 is 0 [not NA!] -> assume that F21+F2M is zero 
temp=aa["F2..S121.S1.LE._O+_T..EA20",as="arr"]
temp[temp>0]=NA
aa["F2M..S121.S1.LE._O+_T..EA20",onlyna=TRUE ]<- aa["F21..S121.S1.LE._O+_T..EA20",onlyna=TRUE ]<- temp
rm(temp)
aa["F2M..S121.S1.LE._O+_TO..EA20",onlyna=TRUE ]=aa["F2..S121.S1.LE._O+_T..EA20"]-aa["F21..S121.S1.LE._O+_T..EA20"]


#liabilities
######## ll["F21.EA20.S1.S121.LE._O+_T.."]
### if F2 is 0 [not NA!] -> assume that F21+F2M is zero 
temp=ll["F2.EA20.S1.S121.LE._O+_T..",as="arr"]
temp[temp>0]=NA
ll["F2M.EA20.S1.S121.LE._O+_T..",onlyna=TRUE ]<- ll["F21.EA20.S1.S121.LE._O+_T..",onlyna=TRUE ]<- temp
rm(temp)
ll["F2M.EA20.S1.S121.LE._O+_T..",onlyna=TRUE ]=ll["F2.EA20.S1.S121.LE._O+_T.."]-ll["F21.EA20.S1.S121.LE._O+_T.."]  

ll["F21.EA20.S1.S121.LE._T..",onlyna=TRUE ]=ll["F21.EA20.S1.S121.LE._O.."]
ll["F2M.EA20.S1.S121.LE._T..",onlyna=TRUE ]=ll["F2M.EA20.S1.S121.LE._O.."]

#### Currency holdings of central banks vis a vis euro area are equal to WRL Rest
aa[F21..S121.S1.LE._O..WRL_REST, onlyna=TRUE]=aa[F21..S121.S1.LE._O..EA20]
aa[F2M..S121.S1.LE._O..WRL_REST, onlyna=TRUE]=aa[F2..S121.S1.LE._O..WRL_REST]-aa[F21..S121.S1.LE._O..WRL_REST]

### calculate residuals
zerofiller=function(x, fillscalar=0){
  temp=copy(x)
  temp[onlyna=TRUE]=fillscalar
  temp}

aa[F2..S121.S1.LE._T..WRL_REST, onlyna=TRUE]=zerofiller(aa[F2..S121.S1.LE._O..WRL_REST])+zerofiller(aa[F2..S121.S1.LE._R..WRL_REST])
ll[F2.WRL_REST.S1.S121.LE._O.., onlyna=TRUE]=zerofiller(ll[F2.WRL_REST.S1.S121.LE._T..])
ll[F2M.WRL_REST.S1.S121.LE._O.., onlyna=TRUE]=zerofiller(ll[F2M.WRL_REST.S1.S121.LE._T..])

aa["F2..S121.S1.LE._T..EA20",onlyna=TRUE ]=aa["F2..S121.S1.LE._O..EA20"]
aa["F21..S121.S1.LE._T..EA20",onlyna=TRUE ]=aa["F21..S121.S1.LE._O..EA20"]
aa["F2M..S121.S1.LE._T..EA20",onlyna=TRUE ]=aa["F2M..S121.S1.LE._O..EA20"]

aa["F2..S121.S1.LE._T..WRL_REST",onlyna=TRUE ]=aa["F2..S121.S1.LE._O..WRL_REST"]
aa["F21..S121.S1.LE._T..WRL_REST",onlyna=TRUE ]=aa["F21..S121.S1.LE._O..WRL_REST"]
aa["F2M..S121.S1.LE._T..WRL_REST",onlyna=TRUE ]=aa["F2M..S121.S1.LE._O..WRL_REST"]


#####################################################################################################
#####################################################################################################
#####################################################################################################
#####################################################################################################
########### objective 1
######      fill a all F2Ms s fov EA for all S11
#####################################################################################################
#####################################################################################################
#####################################################################################################
#####################################################################################################
aa["F2.AT:GR.S11.S1.LE._O.2024q4.EA20"]
aa["F2M.AT:GR.S11.S1.LE._O.2024q4.EA20"]
ll[F2M.AT:GR.S11.S12T.LE._O.2024q4.EA20]

aa["F2M.AT:GR.S1M.S1.LE._O.2024q4.EA20"]
ll[F2M.AT:GR.S1M.S12T.LE._O.2022q4.EA20]

aa["F2M.AT:GR.S13.S1.LE._O.2024q4.EA20"]
ll[F2M.AT:GR.S13.S12T.LE._O.2022q4.EA20]


### check counterpart statistics - already adjusted for the wrong allocation of assets/liab vis-a-vis S2
## see 007_load_counterpart_info
## asset holdings F21 of the domestic economy vis-a-vis RoW
a1=readRDS(file.path(data_dir, "cpa_new.rds")); gc()
a1[STK.S2..F21.ASS..2024]
a1[STK.S2..F21.LIAB..2024]

a2 <- a1["......1999:"]




#####################################################################################################
#####################################################################################################
#####################################################################################################
### basic assumptions for liabilities of in F2 F21 F2M for S12Q+S12O+S11+S1M = 0
#####################################################################################################
#####################################################################################################
#####################################################################################################
ll[F2.WRL_REST.S1.S12Q.LE._O.., onlyna=TRUE]=0
ll[F2.WRL_REST.S1.S12Q.LE._T.., onlyna=TRUE]=0
ll[F21.WRL_REST.S1.S12Q.LE._O.., onlyna=TRUE]=0
ll[F21.WRL_REST.S1.S12Q.LE._T.., onlyna=TRUE]=0
ll[F2M.WRL_REST.S1.S12Q.LE._O.., onlyna=TRUE]=0
ll[F2M.WRL_REST.S1.S12Q.LE._T.., onlyna=TRUE]=0



## Interpolate 



##################
########### objective 2
######      fill a all F3s s fov EA for all S121
##################
aa["F3.AT:GR.S121.S1.LE._P.2024Q4.EA20+WRL_REST"]
aa["F3.AT:GR.S121.S1.LE._T.2024Q4.W2"]



###liabilities
## to discuss: set on 0, if _T is 0 for WRL_REST
ll["F3.EA20.S1.S121.LE._T+_P.2024Q4.BE+DE+EE+IE+GR+ES+FR+HR+IT+CY+LV+LT+LU+MT+NL+AT+PT+SI+SK+FI"]
ll["F3.WRL_REST.S1.S121.LE._T+_P.2024Q4.BE+DE+EE+IE+GR+ES+FR+HR+IT+CY+LV+LT+LU+MT+NL+AT+PT+SI+SK+FI"]

