######################### CENTRAL BANKS' HOLDINGS OF ECB CAPITAL (F519, S121 vis-a-vis S2) #########################
# Builds the quarterly paid-up capital of each NCB in the ECB (EUR mn) from the capital keys and the subscribed
# capital, for the F519 fill in 014 (aall[F519..S121.S2.LE._O.]).
# Source: static/ecb_capital.xlsx, sheets ECB_capital (annual paid-up capital, published) and Capital_keys_long
# (capital keys by regime, with the euro-area / non-euro-area group of each NCB).
# Historical regimes keep the agreed quarter mapping; from the 2024 regime onward each regime applies from the
# quarter of its effective date to the quarter before the next one, and the last regime runs to the Q4 of the last
# year in the ECB_capital sheet (2026: Bulgaria joins the euro area, subscribed capital unchanged).

library(data.table)
library(openxlsx)
library(MD3)

data_dir   <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'
static_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/static'

ecb_file_path <- file.path(static_dir, "ecb_capital.xlsx")

### 1. Annual paid-up capital (sheet ECB_capital, header on row 4: Year | Paid-up capital (EUR mn) | Paid-up capital (EUR bn) | Note)
capital_ts <- as.data.table(read.xlsx(ecb_file_path, sheet = "ECB_capital", startRow = 4))
capital_ts <- capital_ts[, .(Year = suppressWarnings(as.integer(Year)),
                             paid_up_eur_mn = as.numeric(`Paid-up.capital.(EUR.mn)`))]
capital_ts <- capital_ts[!is.na(Year)]
last_year <- max(capital_ts$Year)

ecb_total <- capital_ts$paid_up_eur_mn
names(ecb_total) <- as.character(capital_ts$Year)

### 2. Capital keys by regime (sheet Capital_keys_long: Effective_date_label | Effective_date | ISO | Country | Group | Capital_key_pct | Note)
capital_keys_long <- as.data.table(read.xlsx(ecb_file_path, sheet = "Capital_keys_long", startRow = 1))
capital_keys_long[, Capital_key_pct := as.numeric(Capital_key_pct)]
capital_keys_long[, regime_tag := substr(Effective_date, 1, 4)]

### 3. Quarters covered by each regime
# Complete quarterly sequence, 1999q4 to the Q4 of the last year in the ECB_capital sheet
all_quarters <- c("1999q4", sprintf("%dq%d", rep(2000:last_year, each = 4), 1:4))
qidx <- function(q) as.integer(substr(q, 1, 4)) * 4L + as.integer(substr(q, 6, 6))

# Historical regimes, agreed quarter mapping:
#   1999 keys: 1999q4 - 2003q4; 2007 keys: 2004q1 - 2008q4 (extended back to the 2004 enlargement);
#   2009 keys: 2009q1 - 2013q4 (the 1 Jul 2013 HR-accession keys are not used); 2014 keys: 2014q1 - 2018q4;
#   2019 keys: 2019q1 - 2020q1; 2020 keys: 2020q2 - 2023q4 (Brexit; the partial 2020q1 stays on the 2019 keys)
hist_periods <- rbindlist(list(
  data.table(regime_tag = "1999", TIME = all_quarters[qidx(all_quarters) <= qidx("2003q4")]),
  data.table(regime_tag = "2007", TIME = all_quarters[qidx(all_quarters) >= qidx("2004q1") & qidx(all_quarters) <= qidx("2008q4")]),
  data.table(regime_tag = "2009", TIME = all_quarters[qidx(all_quarters) >= qidx("2009q1") & qidx(all_quarters) <= qidx("2013q4")]),
  data.table(regime_tag = "2014", TIME = all_quarters[qidx(all_quarters) >= qidx("2014q1") & qidx(all_quarters) <= qidx("2018q4")]),
  data.table(regime_tag = "2019", TIME = all_quarters[qidx(all_quarters) >= qidx("2019q1") & qidx(all_quarters) <= qidx("2020q1")]),
  data.table(regime_tag = "2020", TIME = all_quarters[qidx(all_quarters) >= qidx("2020q2") & qidx(all_quarters) <= qidx("2023q4")])
))

# Recent regimes (effective date from 1 Jan 2024): from the quarter of the effective date to the quarter before the
# next regime; the last one runs to the end of all_quarters
recent <- unique(capital_keys_long[Effective_date >= "2024-01-01", .(regime_tag, Effective_date)])[order(Effective_date)]
recent[, start_q := sprintf("%sq%d", substr(Effective_date, 1, 4), (as.integer(substr(Effective_date, 6, 7)) - 1L) %/% 3L + 1L)]
recent[, start_idx := qidx(start_q)]
recent[, end_idx := shift(start_idx, type = "lead") - 1L]
recent[is.na(end_idx), end_idx := qidx(all_quarters[length(all_quarters)])]
recent_periods <- recent[, .(TIME = all_quarters[qidx(all_quarters) >= start_idx & qidx(all_quarters) <= end_idx]), by = regime_tag]

time_periods <- rbind(hist_periods, recent_periods)
stopifnot(all(unique(time_periods$regime_tag) %in% unique(capital_keys_long$regime_tag)))
stopifnot(!anyDuplicated(time_periods$TIME))

### 4. Paid-up capital by NCB and quarter: capital key x subscribed capital x paid-up share
result_dt <- merge(time_periods,
                   capital_keys_long[, .(regime_tag, REF_AREA = ISO, capital_key = Capital_key_pct, group = Group)],
                   by = "regime_tag", allow.cartesian = TRUE)
result_dt[, year := as.integer(substr(TIME, 1, 4))]

# Subscribed capital (EUR mn): EUR 5 bn at inception; 5,565 mn after the 2004 enlargement; 5,761 mn after the 2007
# enlargement; 10,761 mn from the 29 Dec 2010 capital increase; 10,825 mn after Croatia's 2013 EU accession (unchanged since)
result_dt[, subscribed := fcase(year <= 2003, 5000,
                                year <= 2006, 5564.669,
                                year <= 2009, 5760.652,
                                year <= 2013, 10760.652,
                                default = 10825.007)]

# Paid-up share: euro-area NCBs pay in full; non-euro-area NCBs 5% until 2003, 7% from 2004 to 2010, 3.75% from 2011
result_dt[, paid_pct := fcase(group == "EA", 1,
                              year <= 2003, 0.05,
                              year <= 2010, 0.07,
                              default = 0.0375)]
result_dt[, obs_value := capital_key * subscribed * paid_pct]

### 4b. Brexit transition (2020q2 - 2022q4): the UK share was reallocated at once, but the euro-area NCBs paid it up in
# two instalments (end-2020, end-2021). Within each transition year the euro-area values are scaled so that their sum
# equals the published total minus the (unchanged) non-euro-area contribution; relative shares among EA NCBs are kept.
transition_quarters <- c(paste0("2020q", 2:4), paste0("2021q", 1:4), paste0("2022q", 1:4))
result_dt[, published := ecb_total[as.character(year)]]
result_dt[TIME %in% transition_quarters & !is.na(published),
          `:=`(ea_sum_raw  = sum(obs_value[group == "EA"]),
               nea_sum_raw = sum(obs_value[group == "NEA"])), by = TIME]
result_dt[TIME %in% transition_quarters & !is.na(published) & group == "EA" & ea_sum_raw > 0,
          obs_value := obs_value * (published - nea_sum_raw) / ea_sum_raw]

### 5. MD3 object and save
result_dt <- result_dt[, .(REF_AREA = as.character(REF_AREA), TIME = as.character(TIME), obs_value = as.numeric(obs_value))]
setorder(result_dt, REF_AREA, TIME)
ecb_capital_md3 <- as.md3(result_dt)

saveRDS(ecb_capital_md3, file.path(data_dir, "ecb_capital_md3.rds"))
write.csv(result_dt, file.path(data_dir, "ecb_capital_quarterly.csv"), row.names = FALSE)