# Load required packages
library(MDstats)
library(MD3)


# Set the project directories
if (!exists("data_dir")) data_dir = getwd()


# Define paste0 operator
`%&%` = function (..., collapse = NULL, recycle0 = FALSE)  .Internal(paste0(list(...), collapse, recycle0))



# Country codes for IMF data
ccc='AUT+BEL+BGR+CYP+CZE+DEU+DNK+EST+ESP+FIN+FRA+GBR+GRC+HRV+HUN+IRL+ITA+LTU+LUX+LVA+MLT+NLD+POL+PRT+ROU+SWE+SVN+SVK+G163'
#G163 is euro area!

# Load IMF data
af5 = mds('IMF/IIP/' %&% ccc %&% '.A_P.O_F519_MV+P_F5_MV+P_F51_MV+P_F52_MV+P_F52_S123_MV+P_F5_S121_MV+P_F5_S122_MV+P_F5_S12R_MV+P_F5_S13_MV+P_F5_S1V_MV+P_F5_S1Z_MV.USD.Q',startPeriod = "1999q4")
lf5 = mds('IMF/IIP/' %&% ccc %&% '.L_P.O_F519_MV+P_F5_MV+P_F51_MV+P_F52_MV+P_F52_S123_MV+P_F5_S121_MV+P_F5_S122_MV+P_F5_S12R_MV+P_F5_S13_MV+P_F5_S1V_MV+P_F5_S1Z_MV.USD.Q',startPeriod = "1999q4")

#### Save the two data sources
saveRDS(af5, file.path(data_dir, 'af5.rds'))
saveRDS(lf5, file.path(data_dir, 'lf5.rds'))

#### EXCHANGE RATE!
usd_eur = mds('ECB/EXR/Q.USD.EUR.SP00.E')
#####conversion in euros
#####conversion in euros (millions)
af5_eur=af5/(usd_eur*1e6)
lf5_eur=lf5/(usd_eur*1e6)

saveRDS(af5_eur, file.path(data_dir, 'af5_eur.rds'))
saveRDS(lf5_eur, file.path(data_dir, 'lf5_eur.rds'))


#### EUROSTAT BOP-IIP, EURO AREA AGGREGATES (full bop_eu6_q dataflow)
# Used by 014_fill_unlisted_equity_domestic.R for the EA fallback of F51M liabilities vis-a-vis the rest of the world.
# Eurostat queries: if the first request fails, helpmds on the same query and request again
qq='ESTAT/bop_eu6_q/........'
bop_iip_eu=try(mds(qq), silent=TRUE)
if (inherits(bop_iip_eu, 'try-error')) {invisible(capture.output(suppressMessages(try(helpmds(qq), silent=TRUE)))); bop_iip_eu=mds(qq)}
saveRDS(bop_iip_eu, file.path(data_dir, 'bop_iip_eu.rds'))

#### EUROSTAT BOP-IIP, S12Q LIABILITIES VIS-A-VIS EXTRA-EA20 AND REST OF THE WORLD
# Used by 014_fill_unlisted_equity_domestic.R for F51M liabilities of insurance corporations and pension funds.
qq='Estat/bop_iip6_q/Q.MIO_EUR.FA__D__F51M+FA__O__F519+FA__P__F512.S12Q.S1.L_LE.EXT_EA20+WRL_REST.'
s12q_foreign_liab=try(mds(qq), silent=TRUE)
if (inherits(s12q_foreign_liab, 'try-error')) {invisible(capture.output(suppressMessages(try(helpmds(qq), silent=TRUE)))); s12q_foreign_liab=mds(qq)}
rm(qq)
saveRDS(s12q_foreign_liab, file.path(data_dir, 's12q_foreign_liab.rds'))
