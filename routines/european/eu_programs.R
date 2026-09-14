## ============================================================================
## EU financial assistance: quarterly outstanding loan stocks by programme
## ----------------------------------------------------------------------------
## Sources (all three in data_dir/static):
##   ESM_EFSF.csv  ESM programme database export, in EUR units. Type
##                 "Repayment" holds settled payments, "ScheduledRepayment"
##                 the forward amortisation schedule; only the former is used
##                 here. Sign convention IN THE SOURCE is the opposite of the
##                 one used below (negative = disbursement), so it is flipped
##                 on import.
##   RRF.xlsx      Recovery and Resilience Scoreboard disbursements export, in
##                 EUR units, all positive. Grants are non-repayable and
##                 create no claim, so only the loan component enters.
##   EFSM_BOP.csv  EFSM and BoP flows compiled from the Commission's country
##                 pages, PPS reports, press releases and the Irish and
##                 Portuguese debt agencies, which publish no downloadable
##                 export. Already in EUR billions and in the sign convention
##                 used below. Four repayments whose month is not published
##                 are placed in Q4 of the year by convention; each row
##                 carries its provenance in source_note.
##
## eu_programs.xlsx is NOT used. Its eur_bn column has lost decimal
## separators in a way that is not recoverable record by record: verified
## against the Cyprus ESM series, where the same token maps to 1.00 in some
## rows and 0.10 in others.
##
## Convention: positive flow = funds received by the country, negative flow =
## funds repaid to the institution. Outstanding stock at quarter t =
## cumulative sum of net flows up to and including t.
##
## The series covers realised flows only and stops at the last complete
## calendar quarter. No forward projection is produced.
##
## ----------------------------------------------------------------------------
## Where the source files come from (all retrieved September 2026)
## ----------------------------------------------------------------------------
## ESM_EFSF.csv  downloaded from the ESM programme database, Lending Activity
##               dashboards (loan disbursements and loan repayment profiles):
##               https://www.esm.europa.eu/financial-assistance/programme-database
##
## RRF.xlsx      downloaded from the Recovery and Resilience Scoreboard,
##               disbursements table:
##               https://ec.europa.eu/economy_finance/recovery-and-resilience-scoreboard/disbursements.html
##
## EFSM_BOP.csv  hand collected, no downloadable export exists. Disbursements
##               from the Commission country pages:
##               https://economy-finance.ec.europa.eu/eu-financial-assistance/euro-area-countries/financial-assistance-ireland_en
##               https://economy-finance.ec.europa.eu/eu-financial-assistance/euro-area-countries/financial-assistance-portugal_en
##               https://economy-finance.ec.europa.eu/eu-financial-assistance/non-euro-area-countries/financial-assistance-hungary_en
##               https://economy-finance.ec.europa.eu/eu-financial-assistance/euro-area-countries/financial-assistance-latvia_en
##               https://economy-finance.ec.europa.eu/eu-financial-assistance/non-euro-area-countries/financial-assistance-romania_en
##               Repayments and outstanding balances from the Post-Programme
##               Surveillance reports:
##               https://economy-finance.ec.europa.eu/eu-financial-assistance/euro-area-countries/post-programme-surveillance-reports_en
##               and from:
##               https://commission.europa.eu/news-and-media/news/portugal-makes-early-eu25-billion-repayment-european-financial-stabilisation-mechanism-2025-12-23-0_en
##               https://www.igcp.pt/en/noticias/portugal-early-repays-loans-efsm
##               https://assets.ntma.ie/publication-articles/NTMA-Annual-Report-Financial-Statements-2025.pdf
##               Per-row provenance is in the file's own source_note column.
##
## Outputs:
##   country_program_stock  stock by country x programme x quarter
##   program_stock          stock by programme x quarter (countries summed)
## ============================================================================

library(data.table)
library(readxl)
library(tidyr)

## ----------------------------------------------------------------------------
## 1. Country name to ISO 3166-1 alpha-2 lookup
## ----------------------------------------------------------------------------
## The ESM and RRF exports identify countries by full English name; the rest
## of the pipeline uses ISO2 codes. All EU Member States are covered so that
## future vintages of either export map without amendment.
iso2 <- c(
  "Austria" = "AT", "Belgium" = "BE", "Bulgaria" = "BG", "Croatia" = "HR",
  "Cyprus" = "CY", "Czechia" = "CZ", "Denmark" = "DK", "Estonia" = "EE",
  "Finland" = "FI", "France" = "FR", "Germany" = "DE", "Greece" = "GR",
  "Hungary" = "HU", "Ireland" = "IE", "Italy" = "IT", "Latvia" = "LV",
  "Lithuania" = "LT", "Luxembourg" = "LU", "Malta" = "MT",
  "Netherlands" = "NL", "Poland" = "PL", "Portugal" = "PT",
  "Romania" = "RO", "Slovakia" = "SK", "Slovenia" = "SI", "Spain" = "ES",
  "Sweden" = "SE"
)

## ----------------------------------------------------------------------------
## 2. Import and normalise the ESM/EFSF flows
## ----------------------------------------------------------------------------
esm_efsf_raw <- fread(
  file.path(data_dir, "static", "ESM_EFSF.csv"),
  colClasses = c(
    "Company"      = "character",
    "Country"      = "character",
    "Payment Date" = "character",
    "Type"         = "character",
    "Payment"      = "numeric"
  )
)

setnames(
  esm_efsf_raw,
  c("Company", "Country", "Payment Date", "Type", "Payment"),
  c("program", "country_name", "payment_date", "payment_type", "payment_eur")
)

## "ScheduledRepayment" rows are the published forward amortisation schedule
## running to 2070 and have not occurred; they are dropped
esm_efsf <- esm_efsf_raw[payment_type == "Repayment" & !is.na(payment_eur)]

esm_efsf[, `:=`(
  country = unname(iso2[country_name]),
  program = as.character(program),
  date    = as.Date(payment_date, format = "%d/%m/%Y"),
  ## sign flip: source negative = disbursement, here positive = received
  net_flow_eur_bn = -payment_eur / 1e9
)]

## An unmapped country name would produce NA codes and be dropped silently in
## the aggregation, so such rows are removed explicitly here
esm_efsf <- esm_efsf[!is.na(country) & !is.na(date)]

esm_efsf_flows <- esm_efsf[, .(country, program, date, net_flow_eur_bn)]

## ----------------------------------------------------------------------------
## 3. Import and normalise the RRF flows
## ----------------------------------------------------------------------------
rrf_raw <- as.data.table(
  read_excel(file.path(data_dir, "static", "RRF.xlsx"), sheet = "Sheet1")
)

setnames(
  rrf_raw,
  c("Country", "Date", "Budget Type", "Payment Request Description",
    "Amounts (\u20ac)"),
  c("country_name", "payment_date", "budget_type", "request_description",
    "payment_eur")
)

rrf <- rrf_raw[budget_type == "Loans" & !is.na(payment_eur)]

rrf[, `:=`(
  country = unname(iso2[country_name]),
  program = "RRF",
  date    = as.Date(payment_date),
  ## the RRF export is disbursements only, all positive, already in the sign
  ## convention used here
  net_flow_eur_bn = payment_eur / 1e9
)]

rrf <- rrf[!is.na(country) & !is.na(date)]

rrf_flows <- rrf[, .(country, program, date, net_flow_eur_bn)]

## ----------------------------------------------------------------------------
## 4. Import the EFSM and BoP flows
## ----------------------------------------------------------------------------
## Already in ISO2 codes, EUR billions and the sign convention used here, so
## only type coercion is needed. source_note travels with the file for
## traceability and is dropped at this point.
efsm_bop_raw <- fread(
  file.path(data_dir, "static", "EFSM_BOP.csv"),
  colClasses = c(
    "country"     = "character",
    "program"     = "character",
    "date"        = "character",
    "eur_bn"      = "numeric",
    "source_note" = "character"
  )
)

efsm_bop <- efsm_bop_raw[!is.na(eur_bn)]

efsm_bop[, `:=`(
  date            = as.Date(date, format = "%Y-%m-%d"),
  net_flow_eur_bn = eur_bn
)]

efsm_bop <- efsm_bop[!is.na(country) & !is.na(date)]

efsm_bop_flows <- efsm_bop[, .(country, program, date, net_flow_eur_bn)]

## ----------------------------------------------------------------------------
## 5. Stack the three sources
## ----------------------------------------------------------------------------
## All three tables carry identical column names and types at this point, so
## the bind is a plain row concatenation
all_flows <- rbindlist(
  list(esm_efsf_flows, rrf_flows, efsm_bop_flows), use.names = TRUE
)

all_flows[, `:=`(
  year    = year(date),
  quarter = quarter(date)
)]

## ----------------------------------------------------------------------------
## 6. Aggregate to quarterly net flows by country x programme
## ----------------------------------------------------------------------------
quarterly_flows <- all_flows[
  , .(net_flow_eur_bn = sum(net_flow_eur_bn)),
  by = .(country, program, year, quarter)
]

## ----------------------------------------------------------------------------
## 7. Balance the panel across the full quarterly span
## ----------------------------------------------------------------------------
## Every country-programme pair needs a row in every quarter, with a zero net
## flow where nothing happened, otherwise the cumulative sum in step 8 would
## jump over inactive quarters instead of carrying the stock forward
year_min <- all_flows[, min(year)]
year_max <- all_flows[, max(year)]

quarterly_flows_balanced <- as.data.table(
  complete(
    quarterly_flows,
    year = year_min:year_max,
    quarter = 1:4,
    nesting(country, program),
    fill = list(net_flow_eur_bn = 0)
  )
)

quarterly_flows_balanced[
  , quarter_date := as.Date(sprintf("%d-%02d-01", year, (quarter - 1L) * 3L + 1L))
]

setorder(quarterly_flows_balanced, country, program, year, quarter)

## ----------------------------------------------------------------------------
## 8a. Outstanding stock by country x programme
## ----------------------------------------------------------------------------
country_program_stock <- copy(quarterly_flows_balanced)

country_program_stock[
  , stock_outstanding_eur_bn := cumsum(net_flow_eur_bn),
  by = .(country, program)
]

## ----------------------------------------------------------------------------
## 8b. Outstanding stock by programme (all countries summed)
## ----------------------------------------------------------------------------
program_stock <- quarterly_flows_balanced[
  , .(net_flow_eur_bn = sum(net_flow_eur_bn)),
  by = .(program, year, quarter, quarter_date)
]

setorder(program_stock, program, year, quarter)

program_stock[
  , stock_outstanding_eur_bn := cumsum(net_flow_eur_bn),
  by = program
]

## ----------------------------------------------------------------------------
## 9. Cut both series at the last complete calendar quarter
## ----------------------------------------------------------------------------
## The panel is built to the last year present in the sources; quarters beyond
## the last completed one carry no information and are removed so that the
## series ends on a quarter that is actually over
last_complete_quarter_date <- as.Date(
  sprintf("%d-%02d-01", year(Sys.Date()), (quarter(Sys.Date()) - 1L) * 3L + 1L)
) - 1L

last_complete_quarter_start <- as.Date(
  sprintf(
    "%d-%02d-01",
    year(last_complete_quarter_date),
    (quarter(last_complete_quarter_date) - 1L) * 3L + 1L
  )
)

country_program_stock <- country_program_stock[
  quarter_date <= last_complete_quarter_start,
  .(country, program, year, quarter, quarter_date,
    net_flow_eur_bn, stock_outstanding_eur_bn)
]

program_stock <- program_stock[
  quarter_date <= last_complete_quarter_start,
  .(program, year, quarter, quarter_date,
    net_flow_eur_bn, stock_outstanding_eur_bn)
]