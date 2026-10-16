library(MDstats); library(MD3)
`%&%` = function (..., collapse = NULL, recycle0 = FALSE)  .Internal(paste0(list(...), collapse, recycle0))

# Set data directory
if (!exists("data_dir")) data_dir = getwd()

##############################################################
## Shared helper: combine a nested list of mds() results   ##
## loadedbitslist is a list of lists (one per country),    ##
## each inner list containing one result per sector.       ##
## Fixed vs original: (1) initialisation now skips         ##
## try-error objects; (2) first element is not merged      ##
## into itself a second time.                              ##
##############################################################

combineloadedbits = function(loadedbitslist) {
  # Flatten nested list (country x sector) into a single list
  flat = unlist(loadedbitslist, recursive = FALSE)
  
  # Keep only successful mds() results
  ok = Filter(function(x) !is(x, 'try-error'), flat)
  
  n_total  = length(flat)
  n_failed = n_total - length(ok)
  if (n_failed > 0) message('combineloadedbits: ', n_failed, '/', n_total, ' calls failed and were skipped')
  if (length(ok) == 0L) stop('combineloadedbits: all ', n_total, ' mds() calls failed — nothing to combine')
  
  # Initialise with the first valid result, then merge the rest one by one
  resmd3 = ok[[1]]
  if (length(ok) > 1L) {
    for (i in seq(2L, length(ok))) {
      message(i, '/', length(ok))
      resmd3 = merge(resmd3, ok[[i]])
    }
  }
  return(resmd3)
}


##############################################################
#### EU and EA balance of payments exposure (aggregates)  ####
#### Source: Eurostat bop_eu6_q                           ####
#### No currency dimension — values always in MIO_EUR     ####
##############################################################

#NO it did not work. Let us load EVERYTHING
# it takes time but it's a way to avoid loading issues
bop_iip= mds('ESTAT/bop_eu6_q/........')

gc()
# and now filter
iamd3eu=bop_iip["..S1.S1+S121+S122+S123+S12K+S12M+S12T+S13+S1P+S1V+S1N+S11+S124+S12Q+S1M.ASS+LIAB.NSA..1999q4:"]

saveRDS(iamd3eu, file.path(data_dir, 'bop_cps_euea.rds'))

gc()

##############################################################
#### Balance of payments + IIP of the EU institutions     ####
#### Sources: Eurostat bop_euins6_q (Q) and bop_euins6_iip (A)
#### Full loads return HTTP 413: at most two dimensions   ####
#### may be left open. Chunked by geo x blocks of 20      ####
#### partners; bop_item fixed to the financial-account    ####
#### items used in the filling script; sector10, sectpart ####
#### and stk_flow left open.                              ####
##############################################################

eui_items=c('FA','FA__D__F','FA__O__F','FA__O__F2','FA__O__F4','FA__O__F519','FA__O__F89','FA__P__F','FA__P__F3','FA__P__F3__S','FA__P__F3__L','FA__P__F51')
# bop_euins6_iip rejects FA__D__F with HTTP 400 (in codelist, but refused on every cell tested, Oct 2026)
eui_items_iip=setdiff(eui_items,'FA__D__F')

# one query per (geo, block of partners); partners joined with '+'
# dimension order: freq.currency.bop_item.sector10.sectpart.stk_flow.partner.geo
euiload=function(geo,blocks,dataflow,freq,items) {
  ll=paste0('Estat/',dataflow,'/',freq,'.EUR.',paste(items,collapse='+'),'....',sapply(blocks,paste,collapse='+'),'.',geo)
  message(Sys.time() , ': loading ',dataflow,' ',geo,'...')
  lapply(as.list(ll), \(x) try(mds(x,drop=FALSE),silent=TRUE))
}

#### quarterly BOP: bop_euins6_q

# populated geo and partner codes read from the data (helpmds lists possible codes, not populated ones)
euibop_a=mds('Estat/bop_euins6_q/Q.EUR.FA__O__F.S1.S1.ASS..',drop=FALSE)
euibop_l=mds('Estat/bop_euins6_q/Q.EUR.FA__O__F.S1.S1.LIAB..',drop=FALSE)
euibop_geo=union(dimnames(euibop_a)$geo,dimnames(euibop_l)$geo)
euibop_partner=union(dimnames(euibop_a)$partner,dimnames(euibop_l)$partner)
rm(euibop_a,euibop_l); gc()

euibop_blocks=split(euibop_partner,ceiling(seq_along(euibop_partner)/20))

euibop_out=lapply(as.list(euibop_geo),euiload,blocks=euibop_blocks,dataflow='bop_euins6_q',freq='Q',items=eui_items)
euibopraw=combineloadedbits(euibop_out)
dim(euibopraw)
saveRDS(euibopraw, file.path(data_dir, 'bop_eui.rds'))
rm(euibop_out); gc()

#### annual IIP: bop_euins6_iip

euiiip_a=mds('Estat/bop_euins6_iip/A.EUR.FA__O__F.S1.S1.A_LE..',drop=FALSE)
euiiip_l=mds('Estat/bop_euins6_iip/A.EUR.FA__O__F.S1.S1.L_LE..',drop=FALSE)
euiiip_geo=union(dimnames(euiiip_a)$geo,dimnames(euiiip_l)$geo)
euiiip_partner=union(dimnames(euiiip_a)$partner,dimnames(euiiip_l)$partner)
rm(euiiip_a,euiiip_l); gc()

# blocks of 10 here: with the 11 items, 20 partners per query makes MDstats fail on the response (15 passes, 20 does not; Oct 2026)
euiiip_blocks=split(euiiip_partner,ceiling(seq_along(euiiip_partner)/10))

euiiip_out=lapply(as.list(euiiip_geo),euiload,blocks=euiiip_blocks,dataflow='bop_euins6_iip',freq='A',items=eui_items_iip)
euiiipraw=combineloadedbits(euiiip_out)
dim(euiiipraw)
saveRDS(euiiipraw, file.path(data_dir, 'iip_eui.rds'))
rm(euiiip_out); gc()

##############################################################
#### Bilateral BOP flows — individual countries           ####
#### Source: Eurostat bop_c6_q                            ####
#### MIO_EUR hardcoded in query string                    ####
##############################################################

countries=c("BE","BG","CZ","DK","DE","EE","IE","EL","ES","FR","HR","IT","CY","LV","LT","LU","HU","MT","NL","AT","PL","PT","RO","SI","SK","FI","SE")
sectors=c("S1","S121","S122","S123","S12T","S13","S1P","S1V")

# bop_item fixed to the financial-account items read by the filler: with bop_item open,
# MDstats no longer parses the response (Oct 2026). FA__D__F51M is not in the bop_c6_q codelist (HTTP 400)
bop_items=c('FA','FA__D__F','FA__D__F3','FA__D__F4','FA__D__F5','FA__D__F51','FA__D__F511','FA__D__F81','FA__F__F7','FA__O__F','FA__O__F2','FA__O__F4','FA__O__F519','FA__O__F6','FA__O__F81','FA__O__F89','FA__P__F','FA__P__F3','FA__P__F5','FA__P__F51','FA__P__F511','FA__P__F512','FA__P__F52','FA__R__F','FA__R__F2','FA__R__F3')

allsecload=function(countries,cpsto='S1.ASS',dataflow='bop_c6_q') {
  ll=paste0("Estat/",dataflow,"/Q.MIO_EUR.",paste(bop_items,collapse='+'),".",sectors,".",cpsto,"..",countries)
  message(Sys.timo() , ': loading ',countries,'...')
  lapply(as.list(ll), \(x) try(mds(x,drop=FALSE),silent=TRUE))
}

aout = lapply(as.list(countries),allsecload,cpsto='S1.ASS')
aia=combineloadedbits(aout)
aia2=drop(aia)

save.image('C:/USers/Public/finflowsbuffer/bopiiploadedstuff.rda')

lout = lapply(as.list(countries), function(x) allsecload(x,cpsto='S1.LIAB'))
lia=combineloadedbits(lout)
lia2=drop(lia)
save.image('C:/USers/Public/finflowsbuffer/bopiiploadedstuff.rda')

iamd3=merge(aia2,lia2,along='STO',newcodes=c('ASS','LIAB'))

saveRDS(iamd3, file.path(data_dir, 'bop_cps.rds'))

gc()

##############################################################
#### Annual bilateral IIP stocks                          ####
#### Source: Eurostat bop_iip6_q (annual frequency)      ####
#### MIO_EUR hardcoded in query string                    ####
##############################################################

countries=c("EA19","EA20","EU27_2020","EU28","BE","BG","CZ","DK","DE","EE","IE","EL","ES","FR","HR","IT","CY","LV","LT","LU","HU","MT","NL","AT","PL","PT","RO","SI","SK","FI","SE")
sectors=c("S1","S11","S121","S12T","S12K", "S13", "S124", "S12O", "S12Q", "S12M", "S1M")

allsecload=function(countries,cpsto='S1.A_LE',dataflow='bop_iip6_q') {
  ll=paste0("Estat/",dataflow,"/A.MIO_EUR..",sectors,".",cpsto,"..",countries)
  message(Sys.timo() , ': loading ',countries,'...')
  lapply(as.list(ll), \(x) try(mds(x,drop=FALSE),silent=TRUE))
}

aout = lapply(as.list(countries),allsecload,cpsto='S1.A_LE')
aaia=combineloadedbits(aout)
aaia2=drop(aaia)

save.image('C:/USers/Public/finflowsbuffer/bopiiploadedstuff.rda')

lout = lapply(as.list(countries), function(x) allsecload(x,cpsto='S1.L_LE'))
llia=combineloadedbits(lout)
llia2=drop(llia)
save.image('C:/USers/Public/finflowsbuffer/bopiiploadedstuff.rda')

iamd3=merge(aaia2,llia2,along='STO',newcodes=c('A_LE','L_LE'))

saveRDS(iamd3, file.path(data_dir, 'iip_cps_annual.rds'))

##############################################################
#### Quarterly bilateral IIP stocks                       ####
#### Source: Eurostat bop_iip6_q (quarterly frequency)   ####
#### MIO_EUR hardcoded in query string                    ####
##############################################################

countries=c("EA19","EA20","EU27_2020","EU28","BE","BG","CZ","DK","DE","EE","IE","EL","ES","FR","HR","IT","CY","LV","LT","LU","HU","MT","NL","AT","PL","PT","RO","SI","SK","FI","SE")
sectors=c("S1","S11","S121","S12T","S12K", "S13", "S124", "S12O", "S12Q", "S12M", "S1M")

# bop_item fixed to bop_items (defined in the bop_c6_q block): with bop_item open the quarterly
# IIP response is no longer parsed by MDstats (Oct 2026); the annual block above still loads all items
allsecload=function(countries,cpsto='S1.A_LE',dataflow='bop_iip6_q') {
  ll=paste0("Estat/",dataflow,"/Q.MIO_EUR.",paste(bop_items,collapse='+'),".",sectors,".",cpsto,"..",countries)
  message(Sys.timo() , ': loading ',countries,'...')
  lapply(as.list(ll), \(x) try(mds(x,drop=FALSE),silent=TRUE))
}

aout = lapply(as.list(countries),allsecload,cpsto='S1.A_LE')
aia=combineloadedbits(aout)
aia2=drop(aia)

save.image('C:/USers/Public/finflowsbuffer/bopiiploadedstuff.rda')

lout = lapply(as.list(countries), function(x) allsecload(x,cpsto='S1.L_LE'))
lia=combineloadedbits(lout)
lia2=drop(lia)
save.image('C:/USers/Public/finflowsbuffer/bopiiploadedstuff.rda')

iamd3=merge(aia2,lia2,along='STO',newcodes=c('A_LE','L_LE'))

saveRDS(iamd3, file.path(data_dir, 'iip_cps.rds'))