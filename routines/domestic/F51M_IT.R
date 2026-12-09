######################### F51M ITALY  #########################
# Sourced from 014_fill_unlisted_equity_domestic.R (zerofiller, aall, script_dir are in scope).
# Block 1: F51M of S12O vis-a-vis S12T from the Bank of Italy S12V series.
# Block 2: holders of the Bank of Italy capital (F51M.IT.*.S121) from the participants list.
# Bank of Italy, cube TAIF0100: "Altre istituzioni finanziarie, totale attivo verso banche"
# (financial corporations other than central bank and credit institutions, S12V, vis-a-vis banks, S122).
# F51M of S12O vis-a-vis S12T is derived as the residual of that total minus all other instruments.
# File regularly retrieved from
# https://infostat.bancaditalia.it/inquiry/home?spyglass/taxo:CUBESET=&ITEMSELEZ=&OPEN=false/&ep:LC=IT&COMM=BANKITALIA&ENV=LIVE&CTX=DIFF&IDX=1&/view:CUBEIDS=TAIF0100

library(MD3)
library(MDstats)
library(data.table)
library(openxlsx)

static_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/static'

# Header is on row 2; column 1 = observation date (dd/mm/yyyy), column 9 = target series
raw_data = as.data.table(read.xlsx(file.path(static_dir, "bdi_S12V.xlsx"), startRow = 2, colNames = TRUE))
bdi = raw_data[, .(date = .SD[[1]], value = .SD[[9]])]
if (is.numeric(bdi$date)) bdi[, date := format(convertToDate(date), "%d/%m/%Y")]
bdi[, date := as.character(date)]
bdi = bdi[grepl("^\\d{2}/\\d{2}/\\d{4}$", date)]
bdi[, TIME := paste0(substr(date, 7, 10), "q", ceiling(as.integer(substr(date, 4, 5)) / 3))]
bdi[, obs_value := as.numeric(value)]

BDI_S12V_S122 = as.md3(bdi[, .(TIME, obs_value)])

# Total assets of S12V vis-a-vis S122, all instruments (creates the codes F, S12V, S122 in aall)
aall[F.IT.S12V.S122.LE._T.] <- BDI_S12V_S122
aall[F.IT.S12V.S122.LE._S.] <- BDI_S12V_S122

# All other instruments held by S12O in S12K liabilities
all_av_instr = aall[F511.IT.S12O.S12K.LE._S.] + zerofiller(aall[F52.IT.S12O.S12K.LE._S.]) + zerofiller(aall[F2M.IT.S12O.S12K.LE._S.]) +
  zerofiller(aall[F4.IT.S12O.S12K.LE._S.]) + zerofiller(aall[F3.IT.S12O.S12K.LE._S.]) + zerofiller(aall[F6.IT.S12O.S12K.LE._S.]) +
  zerofiller(aall[F7.IT.S12O.S12K.LE._S.]) + zerofiller(aall[F81.IT.S12O.S12K.LE._S.]) + zerofiller(aall[F89.IT.S12O.S12K.LE._S.])

# F51M of S12O vis-a-vis S12T as residual, written on _S and _T
aall[F51M.IT.S12O.S12T.LE._S.] <- aall[F.IT.S12V.S122.LE._S.] - all_av_instr
aall[F51M.IT.S12O.S12T.LE._T.] <- aall[F51M.IT.S12O.S12T.LE._S.]

rm(raw_data, bdi, BDI_S12V_S122, all_av_instr)

######################### F51M ITALY: HOLDERS OF BANK OF ITALY CAPITAL  #########################
# Participants in the capital of the Bank of Italy (7,500 million since the 2014 reform), by statutory category,
# from the annual reports to Parliament (art. 4, c. 6-bis, dl 133/2013) and the current list on bancaditalia.it.
# The Python script reads the PDFs in static_dir/bdi_partecipanti/ and writes bdi_partecipanti_S121.xlsx (sheet 'shares').
# Sector mapping: banks -> S12T; insurers and pension funds -> S12Q; bank foundations -> S12O (S125);
# social security institutions (INPS, casse di previdenza) -> S13.

# Re-run the extraction so that PDFs and the hand-maintained 'mapping' sheet are taken into account; on failure the
# existing xlsx is read (the warning goes to the log)
py_status = system2('C:/ProgramData/Anaconda3/python.exe', shQuote(file.path(script_dir, 'domestic/bdi_partecipanti.py'), type = 'cmd'))
if (py_status != 0) warning('bdi_partecipanti.py exited with status ', py_status, ': reading the existing bdi_partecipanti_S121.xlsx')

# year-end shares (% of capital) by category -> by holder sector
shares = as.data.table(read.xlsx(file.path(static_dir, "bdi_partecipanti_S121.xlsx"), sheet = "shares"))
shares = shares[, .(year = as.integer(year),
                    S12T = as.numeric(banche),
                    S12Q = as.numeric(assicurazioni) + as.numeric(fondi_pensione),
                    S12O = as.numeric(fondazioni),
                    S13  = as.numeric(enti_previdenza))]
shares_long = melt(shares, id.vars = "year", variable.name = "REF_SECTOR", value.name = "share")
shares_long = shares_long[!is.na(share)]
shares_long[, qidx := year * 4L + 4L]                      # year-end share sits on Q4

# quarterly grid from the first year-end available to the last quarter in aall: linear interpolation between Q4s,
# constant after the last year-end, nothing before the first one
qt = dimnames(aall)$TIME
qt = qt[grepl("q", qt)]
grid = data.table(TIME = qt, qidx = as.integer(substr(qt, 1, 4)) * 4L + as.integer(substr(qt, 6, 6)))
grid = grid[qidx >= min(shares_long$qidx)]
shares_q = shares_long[, .(TIME = grid$TIME,
                           share = approx(qidx, share, xout = grid$qidx, rule = c(1, 2))$y), by = REF_SECTOR]

# % of capital -> millions, using the Bank of Italy capital already in aall (MD3 broadcasts the TIME-only object)
shares_q[, REF_SECTOR := as.character(REF_SECTOR)]
BDI_S121_shares = as.md3(shares_q[, .(REF_SECTOR, TIME, obs_value = share / 100)])
BDI_S121_holders = BDI_S121_shares * aall["F51M.IT.S0.S121.LE._T."]

aall["F51M.IT.S12T+S12Q+S12O+S13.S121.LE._T."] <- BDI_S121_holders
aall["F51M.IT.S12T+S12Q+S12O+S13.S121.LE._S."] <- BDI_S121_holders

rm(py_status, shares, shares_long, qt, grid, shares_q, BDI_S121_shares, BDI_S121_holders)