################################################################################
# MAIN FILLER SCRIPT - Finflows - Domestic chain
#
# Rewritten 13 Nov 2026 on the pattern of main_filler_european.R. The chain is
# sequential: the steps run ONE AT A TIME, each in a FRESH R process (Rscript),
# and the chain stops at the first failure. Every script defines its own UNC
# paths (the exists()/getwd() fallbacks were removed on 13 Nov 2026), so
# nothing is injected into their environment.
#
# The plan below is the chain as of 19 Nov 2026 (18 steps, 001 to 018). The
# F51M satellites (interpolate_f51m.R, F51M_IT.R, F51M_balancing.R) are
# sourced by 014 and bdi_partecipanti.py is refreshed from inside F51M_IT.R:
# they are not steps. 012_row_equity_processing.R is the sole owner of
# ecb_capital_md3.rds (the loading-plan twin was retired on 13 Nov 2026); it
# reads no aall and joins the chain only through 014. On 19 Nov 2026 the sector
# identities and the save of aall_domestic.rds left 017_F6.R for a step of their
# own, 018_sector_aggregates.R.
#
# The chain is not purely linear: 004 prepares the NASQ files outside the aall
# thread and 005 merges them; 006 hands 007 the four l*_q files; 012 hands 014
# ecb_capital_md3; 003 hands 015, 016 and 017 xrates_final.rds (the rates that
# convert the ECB QSA extracts downloaded in national currency, added to the
# plan on 14 Nov 2026). The plan records these as chain inputs with the index of
# the producing step, so a resume from step K checks that everything produced
# before K is on disk.
#
# Selection (interactive): the plan is printed, then two questions, start step
# and stop step (Enter = 1 and 18). Non-interactive runs the whole chain.
#
# Pre-flight: before the first step is launched, every external input of the
# selected steps is checked (loading outputs, the static files of 012 and 014,
# the satellite scripts), plus every chain input whose producing step is
# before the start step. Anything missing stops the run before step one, with
# the list.
#
# Logs (all in append, nothing is ever truncated): logs/filling_domestic_log.txt
# for the main; logs/filling_<script>.txt per step, accumulating every run;
# the live console of the step being executed goes to
# logs/filling_<script>_live.txt (overwritten at each run, watch it for
# progress) and is appended to the per-step log when the step ends.
#
# After each step the main checks the exit code AND that every output file
# was rewritten (its mtime changed), so a step that dies without saving is an
# error even if the process exits cleanly.
################################################################################

data_dir   <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'
script_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/finflows/routines'
static_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/static'

if (!dir.exists(script_dir)) stop("Scripts directory not found: ", script_dir)
if (!dir.exists(data_dir))   stop("Data directory not found: ", data_dir)
if (!dir.exists(static_dir)) stop("Static directory not found: ", static_dir)

dir.create(file.path(data_dir, "logs"), showWarnings = FALSE)
dir.create(file.path(data_dir, "intermediate_domestic_data_files"), showWarnings = FALSE)

idf <- "intermediate_domestic_data_files"

################################################################################
# Filling plan: script, outputs (every file the step must rewrite), external
# inputs (files that must pre-exist), chain inputs (files made by an earlier
# step of this plan, named vector: file = producing step index)
################################################################################

steps <- list(
  list(script = "domestic/001_finflowers_combineQSA.R",
       name = "Combine QSA",
       outputs = file.path(idf, "aall_qsa.rds"),
       inputs = file.path(data_dir, "fflist.rds")),
  list(script = "domestic/002_finflowers_EAtest.R",
       name = "EA assumptions",
       outputs = file.path(idf, "aall_qsa_assumptions.rds"),
       chain = c(1L), chain_files = file.path(idf, "aall_qsa.rds")),
  list(script = "domestic/003_exchange_rates_rounding.R",
       name = "Exchange rates and rounding",
       outputs = c(file.path(idf, "aall_rounded.rds"), "xrates_final.rds"),
       inputs = file.path(data_dir, c("eurostat_f3_stocks.rds", "eurostat_f3_flows.rds",
                                      "imf_ecb_exchange_rates.rds")),
       chain = c(2L), chain_files = file.path(idf, "aall_qsa_assumptions.rds")),
  list(script = "domestic/004_nasq_treatment.R",
       name = "NASQ treatment",
       outputs = file.path(idf, c("nasq_processed_assets_stocks.rds", "nasq_processed_assets_flows.rds",
                                  "nasq_processed_liab_stocks.rds", "nasq_processed_liab_flows.rds")),
       inputs = file.path(data_dir, c("domestic_loading_data_files/nasq_F.rds",
                                      "domestic_loading_data_files/nasq_S.rds"))),
  list(script = "domestic/005_fill_nasq_s0_totals.R",
       name = "Fill NASQ S0 totals",
       outputs = file.path(idf, "aall_NASQ.rds"),
       chain = c(3L, 4L, 4L, 4L, 4L),
       chain_files = file.path(idf, c("aall_rounded.rds",
                                      "nasq_processed_assets_stocks.rds", "nasq_processed_assets_flows.rds",
                                      "nasq_processed_liab_stocks.rds", "nasq_processed_liab_flows.rds"))),
  list(script = "domestic/006_fill_nasa_s0_totals.R",
       name = "Fill NASA S0 totals",
       outputs = file.path(idf, c("aall_NASA_S0.rds", "la_q.rds", "lal_q.rds", "lat_q.rds", "latl_q.rds")),
       inputs = file.path(data_dir, c("domestic_loading_data_files/nasa_unconsolidated_stocks_assets.rds",
                                      "domestic_loading_data_files/nasa_unconsolidated_flows_assets.rds",
                                      "domestic_loading_data_files/nasa_unconsolidated_stocks_LIAB.rds",
                                      "domestic_loading_data_files/nasa_unconsolidated_flows_LIAB.rds")),
       chain = c(5L), chain_files = file.path(idf, "aall_NASQ.rds")),
  list(script = "domestic/007_NASA_fill_intrasector.R",
       name = "NASA intrasector fill",
       outputs = file.path(idf, "aall_NASA_intrasector.rds"),
       inputs = file.path(data_dir, c("domestic_loading_data_files/nasa_consolidated_stocks_assets.rds",
                                      "domestic_loading_data_files/nasa_consolidated_flows_assets.rds")),
       chain = c(6L, 6L, 6L, 6L, 6L),
       chain_files = file.path(idf, c("aall_NASA_S0.rds", "la_q.rds", "lal_q.rds", "lat_q.rds", "latl_q.rds"))),
  list(script = "domestic/008_BSI_F5_fill.R",
       name = "BSI F5 fill",
       outputs = file.path(idf, "aall_bsi_f5.rds"),
       inputs = file.path(data_dir, c("bsi_assets.rds", "bsi_liab.rds")),
       chain = c(7L), chain_files = file.path(idf, "aall_NASA_intrasector.rds")),
  list(script = "domestic/009_BSI_F4_F2M_FILL.R",
       name = "BSI loans and deposits fill",
       outputs = file.path(idf, "aall_bsi_loans_deposits.rds"),
       inputs = file.path(data_dir, "bsi_loans_dep.rds"),
       chain = c(8L), chain_files = file.path(idf, "aall_bsi_f5.rds")),
  list(script = "domestic/010_SHSS_FILL_F3_F5.R",
       name = "SHSS F3/F5 fill",
       outputs = file.path(idf, "aall_shss.rds"),
       inputs = file.path(data_dir, "ash.rds"),
       chain = c(9L), chain_files = file.path(idf, "aall_bsi_loans_deposits.rds")),
  list(script = "domestic/011_fill_CP.R",
       name = "Counterpart fill",
       outputs = file.path(idf, "aall_cp.rds"),
       inputs = file.path(data_dir, c("cpa_new.rds", "cpq_new.rds", "cpq_fdi_new.rds")),
       chain = c(10L), chain_files = file.path(idf, "aall_shss.rds")),
  list(script = "domestic/012_row_equity_processing.R",
       name = "ECB capital (F519 input)",
       outputs = "ecb_capital_md3.rds",
       inputs = file.path(static_dir, "ecb_capital.xlsx")),
  list(script = "domestic/013_fill_international_equity_positions.R",
       name = "International equity positions",
       outputs = file.path(idf, "aall_equity_bilateral_imf_gov.rds"),
       inputs = file.path(data_dir, c("af5_eur.rds", "lf5_eur.rds", "af51.rds", "gov_equity.rds")),
       chain = c(11L), chain_files = file.path(idf, "aall_cp.rds")),
  list(script = "domestic/014_fill_unlisted_equity_domestic.R",
       name = "Unlisted equity (F51M)",
       outputs = file.path(idf, "aall_f51m.rds"),
       inputs = c(file.path(data_dir, c("bop_iip_eu.rds", "bopf51ma.rds", "bopf51mq.rds",
                                        "s12q_foreign_liab.rds")),
                  file.path(static_dir, c("bdi_S12V.xlsx", "bdi_partecipanti_S121.xlsx")),
                  file.path(script_dir, c("domestic/interpolate_f51m.R", "domestic/F51M_IT.R",
                                          "domestic/F51M_balancing.R"))),
       chain = c(13L, 12L),
       chain_files = c(file.path(idf, "aall_equity_bilateral_imf_gov.rds"), "ecb_capital_md3.rds")),
  list(script = "domestic/015_F81.R",
       name = "F81 fill",
       outputs = file.path(idf, "aall_f81.rds"),
       inputs = file.path(data_dir, c("tradecredits.rds", "bopf81q.rds", "bopf81a.rds")),
       chain = c(14L, 3L), chain_files = c(file.path(idf, "aall_f51m.rds"), "xrates_final.rds")),
  list(script = "domestic/016_F89.R",
       name = "F89 fill",
       outputs = file.path(idf, "aall_f89.rds"),
       inputs = file.path(data_dir, c("otheraccounts.rds", "bopf89q.rds", "bopf89a.rds")),
       chain = c(15L, 3L), chain_files = c(file.path(idf, "aall_f81.rds"), "xrates_final.rds")),
  list(script = "domestic/017_F6.R",
       name = "F6 fill",
       outputs = file.path(idf, "aall_F6.rds"),
       inputs = file.path(data_dir, c("insurancepensions.rds", "bopf6q.rds", "bopf6a.rds")),
       chain = c(16L, 3L), chain_files = c(file.path(idf, "aall_f89.rds"), "xrates_final.rds")),
  list(script = "domestic/018_sector_aggregates.R",
       name = "S12K, S12 and final aall_domestic",
       outputs = file.path(idf, "aall_domestic.rds"),
       chain = c(17L), chain_files = file.path(idf, "aall_F6.rds"))
)
nsteps <- length(steps)

################################################################################
# Selection: start and stop step
################################################################################

cat("Domestic filling chain:\n")
for (i in seq_len(nsteps)) {
  cat(sprintf("  %2d  %-34s %s\n", i, steps[[i]]$name, basename(steps[[i]]$script)))
}

from <- 1L; to <- nsteps
if (interactive()) {
  ans <- suppressWarnings(as.integer(trimws(readline(sprintf("Start from step (Enter = 1): ")))))
  if (!is.na(ans)) from <- ans
  ans <- suppressWarnings(as.integer(trimws(readline(sprintf("Stop after step (Enter = %d): ", nsteps)))))
  if (!is.na(ans)) to <- ans
}
if (from < 1 || to > nsteps || from > to) stop("Invalid step range: ", from, " to ", to)
cat(sprintf("Running steps %d to %d\n", from, to))

missing_scripts <- character(0)
for (i in from:to) {
  if (!file.exists(file.path(script_dir, steps[[i]]$script))) {
    missing_scripts <- c(missing_scripts, steps[[i]]$script)
  }
}
if (length(missing_scripts) > 0) stop("Script file(s) not found: ", paste(missing_scripts, collapse = ", "))

################################################################################
# Pre-flight: external inputs of the selected steps, and chain inputs whose
# producing step is before the start step, all before step one
################################################################################

missing <- character(0)
for (i in from:to) {
  if (!is.null(steps[[i]]$inputs)) {
    missing <- c(missing, steps[[i]]$inputs[!file.exists(steps[[i]]$inputs)])
  }
  if (!is.null(steps[[i]]$chain)) {
    cf <- file.path(data_dir, steps[[i]]$chain_files)
    need <- steps[[i]]$chain < from
    missing <- c(missing, cf[need & !file.exists(cf)])
  }
}
missing <- unique(missing)
if (length(missing) > 0) {
  stop("Pre-flight failed, missing inputs:\n  ", paste(missing, collapse = "\n  "))
}

################################################################################
# Sequential execution, one fresh R process per step, stop at first failure
################################################################################

rscript <- file.path(R.home('bin'), if (.Platform$OS.type == 'windows') 'Rscript.exe' else 'Rscript')
main_log <- file.path(data_dir, "logs", "filling_domestic_log.txt")
cat(sprintf("[%s] MAIN: STARTING domestic filling steps %d to %d\n",
            format(Sys.time(), "%Y-%m-%d %H:%M:%S"), from, to),
    file = main_log, append = TRUE)

for (i in from:to) {
  scriptfile <- file.path(script_dir, steps[[i]]$script)
  scriptname <- basename(steps[[i]]$script)
  step_log   <- file.path(data_dir, "logs", paste0("filling_", sub("\\.[rR]$", "", scriptname), ".txt"))
  live_log   <- file.path(data_dir, "logs", paste0("filling_", sub("\\.[rR]$", "", scriptname), "_live.txt"))
  outfiles   <- file.path(data_dir, steps[[i]]$outputs)
  pre_mtime  <- file.mtime(outfiles)   # NA where the file does not exist yet
  
  startline <- sprintf("[%s] %s: STARTING (step %d of %d-%d)\n",
                       format(Sys.time(), "%Y-%m-%d %H:%M:%S"), scriptname, i, from, to)
  cat(startline, file = main_log, append = TRUE)
  cat(startline, file = step_log, append = TRUE)
  cat(startline)
  start_time <- Sys.time()
  
  exitcode <- system2(rscript, args = shQuote(scriptfile), stdout = live_log, stderr = live_log)
  
  duration <- round(as.numeric(difftime(Sys.time(), start_time, units = "mins")), 2)
  livelines <- if (file.exists(live_log)) readLines(live_log, warn = FALSE) else character(0)
  if (length(livelines) > 0) cat(livelines, sep = "\n", file = step_log, append = TRUE)
  
  post_mtime <- file.mtime(outfiles)
  rewritten  <- file.exists(outfiles) & (is.na(pre_mtime) | post_mtime > pre_mtime)
  
  if (exitcode == 0 && all(rewritten)) {
    doneline <- sprintf("[%s] %s: COMPLETED (Duration: %s minutes)\n",
                        format(Sys.time(), "%Y-%m-%d %H:%M:%S"), scriptname, duration)
    cat(doneline, file = main_log, append = TRUE)
    cat(doneline, file = step_log, append = TRUE)
    cat(doneline)
  } else {
    reason <- if (exitcode != 0) {
      paste0("exit code ", exitcode)
    } else {
      paste0("output not rewritten: ", paste(basename(outfiles[!rewritten]), collapse = ", "))
    }
    errline <- sprintf("[%s] %s: ERROR (%s, Duration: %s minutes)\n",
                       format(Sys.time(), "%Y-%m-%d %H:%M:%S"), scriptname, reason, duration)
    cat(errline, file = main_log, append = TRUE)
    cat(errline, file = step_log, append = TRUE)
    cat(errline)
    if (length(livelines) > 0) {
      cat("Last console lines of the failed step:\n", file = main_log, append = TRUE)
      cat(tail(livelines, 15), sep = "\n", file = main_log, append = TRUE)
      cat("\n", file = main_log, append = TRUE)
    }
    stop("Domestic filling chain stopped at step ", i, " (", scriptname, "): ", reason,
         ". See ", step_log, ". Resume from step ", i, " after fixing.")
  }
}

cat(sprintf("[%s] MAIN: FINISHED, steps %d to %d completed\n",
            format(Sys.time(), "%Y-%m-%d %H:%M:%S"), from, to),
    file = main_log, append = TRUE)
cat("Domestic filling chain completed.\n")

# Next step: run european/main_filler_european.R to fill cross-border exposures.

################################################################################
# End of Filling Script
################################################################################