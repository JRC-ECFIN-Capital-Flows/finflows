################################################################################
# MAIN LOADING SCRIPT - Finflows - Domestic + Cross-Border
#
# The loaders are mutually independent: they run in parallel, each in its own
# R process (PSOCK cluster, base R 'parallel'). Order matters only for filling.
# All loaders write to data_dir (data/filled); loaded_dir is mapped onto
# data_dir inside the workers for the scripts that still reference it.
#
# ## TO DO: 001_finflowers_loadQSAfromECB.R saves intermediate checkpoints of
# fflist to C:/Users/Public/finflowsbuffer (lines 133 and 193), a local drive
# path against the UNC rule. Kept on purpose: Stefan put it there because
# checkpoint saves to the UNC share are too slow. The final save at the end of
# the script goes to data_dir as usual. The folder must exist on the machine
# that runs the loader.
################################################################################

library(MD3)
library(MDstats)
library(parallel)

`%&%` = function (..., collapse = NULL, recycle0 = FALSE)  .Internal(paste0(list(...), collapse, recycle0))

data_dir   <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/filled'
script_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/finflows/routines'
static_dir <- '\\\\siprsto06p.delta.europa.eu/ECOFIN/FinFlows/githubrepo/data/static'

if (!dir.exists(script_dir)) stop("Scripts directory not found: ", script_dir)
if (!dir.exists(data_dir))   stop("Data directory not found: ", data_dir)
if (!dir.exists(static_dir)) stop("Static directory not found: ", static_dir)

# subfolders the loaders write into without creating them
# (logs: this script; vintages: 009, 020, 021; domestic_loading_data_files: 003, 004)
dir.create(file.path(data_dir, "logs"), showWarnings = FALSE)
dir.create(file.path(data_dir, "vintages"), showWarnings = FALSE)
dir.create(file.path(data_dir, "domestic_loading_data_files"), showWarnings = FALSE)

################################################################################
# Loading plan: script and final output of each loader
# (output = the LAST file each script saves, so that its existence means the
# script ran to the end)
################################################################################

loading_plan <- list(
  
  # DOMESTIC DATA SOURCES
  ecb_qsa = list(
    script = file.path(script_dir, "loading/001_finflowers_loadQSAfromECB.R"),
    output = file.path(data_dir, "fflist.rds"),
    name = "ECB QSA Financial Flows"),
  exchange_rates = list(
    script = file.path(script_dir, "loading/002_load_exchange_rates.R"),
    output = file.path(data_dir, "imf_ecb_exchange_rates.rds"),
    name = "Exchange Rates and Eurostat F3"),
  nasa_data = list(
    script = file.path(script_dir, "loading/003_load_NASA.R"),
    output = file.path(data_dir, "domestic_loading_data_files/nasa_consolidated_flows_LIAB.rds"),
    name = "Eurostat NASA Annual Data"),
  nasq_data = list(
    script = file.path(script_dir, "loading/004_load_NASQ.R"),
    output = file.path(data_dir, "domestic_loading_data_files/nasq_F.rds"),
    name = "Eurostat NASQ Quarterly Data"),
  bsi_mfi = list(
    script = file.path(script_dir, "loading/005_load_BSI_MFI.R"),
    output = file.path(data_dir, "bsi_liab.rds"),
    name = "ECB BSI MFI Holdings"),
  bsi_loans_deposits = list(
    script = file.path(script_dir, "loading/006_load_bsi_loans_dep.R"),
    output = file.path(data_dir, "bsi_loans_dep.rds"),
    name = "ECB BSI Loans and Deposits"),
  counterpart_info = list(
    script = file.path(script_dir, "loading/007_load_counterpart_info.R"),
    output = file.path(data_dir, "cpa_new.rds"),
    name = "Counterpart Information (NASA CP)"),
  shs_data = list(
    script = file.path(script_dir, "loading/008_load_shs_s.R"),
    output = file.path(data_dir, "ash.rds"),
    name = "ECB Securities Holdings Statistics"),
  ecb_ivf = list(
    script = file.path(script_dir, "loading/009_load_ecb_ivf.R"),
    output = file.path(data_dir, "ivf_liab.rds"),
    name = "ECB Investment Funds"),
  intl_equity = list(
    script = file.path(script_dir, "loading/010_load_international_equity_positions.R"),
    output = file.path(data_dir, "s12q_foreign_liab.rds"),
    name = "IMF International Equity Positions"),
  gov_f5 = list(
    script = file.path(script_dir, "loading/011_govF5.R"),
    output = file.path(data_dir, "gov_equity.rds"),
    name = "Government F5 Holdings"),
  # 13 Nov 2026: the ecb_capital entry (loading/012_central_bank_holdings_ECB_F519.R)
  # is retired from the plan. It downloaded nothing (it only read the static
  # ecb_capital.xlsx) and duplicated domestic/012_row_equity_processing.R with an
  # older regime logic hardcoded to 2025q4; both wrote ecb_capital_md3.rds, so the
  # file's content depended on which pipeline ran last. The domestic step is now
  # the sole owner of ecb_capital_md3.rds.
  
  # CROSS-BORDER DATA SOURCES
  f81_f89_f6 = list(
    script = file.path(script_dir, "loading/013_loading_F81_F89_F6.R"),
    output = file.path(data_dir, "insurancepensions.rds"),
    name = "F81, F89, F6 Data"),
  iip_bop = list(
    script = file.path(script_dir, "loading/014_load_iip_bop.R"),
    output = file.path(data_dir, "iip_cps.rds"),
    name = "Eurostat IIP/BOP External Positions"),
  bps = list(
    script = file.path(script_dir, "loading/015_BPS loader.R"),
    output = file.path(data_dir, "bps.rds"),
    name = "ECB BPS"),
  pip = list(
    script = file.path(script_dir, "loading/016_load_pip.R"),
    output = file.path(data_dir, "pipbuffer/allpipresults.rds"),
    name = "IMF Portfolio Investment Positions"),
  fdi = list(
    script = file.path(script_dir, "loading/017_load_fdi.R"),
    output = file.path(data_dir, "fdibuffer/allfdi_pos_ctry.rds"),
    name = "OECD Foreign Direct Investment"),
  lbs = list(
    script = file.path(script_dir, "loading/018_load_lbs.R"),
    output = file.path(data_dir, "lbsbuffer/alllbs.rds"),
    name = "BIS Locational Banking Statistics"),
  dip = list(
    script = file.path(script_dir, "loading/019_load_dip.R"),
    output = file.path(data_dir, "alldipresults.rds"),
    name = "IMF Direct Investment Positions"),
  imf_bop = list(
    script = file.path(script_dir, "loading/020_load_imf_bop.R"),
    output = file.path(data_dir, "imfbopbuffer/allimfbopresults.rds"),
    name = "IMF Balance of Payments"),
  imf_iip = list(
    script = file.path(script_dir, "loading/021_load_imf_iip.R"),
    output = file.path(data_dir, "imfiipbuffer/allimfiipresults.rds"),
    name = "IMF International Investment Position"),
  ecbqsa_eaagg = list(
    script = file.path(script_dir, "loading/022_load_ecbqsa_eaaggregates.R"),
    output = file.path(data_dir, "eaaggregate_ecbqsa.rds"),
    name = "ECB QSA Euro Area Aggregates"),
  # 23 Nov 2026: the FND download, until now sourced by the filler european/001_prep_aalldomestic.R
  # (european/fndloader0.R), is a loader of this plan; the filler only reads fndqsa.rds
  ecbqsa_fnd = list(
    script = file.path(script_dir, "loading/023_load_fndqsa.R"),
    output = file.path(data_dir, "fndqsa.rds"),
    name = "ECB QSA Direct Investment (FND)")
)

################################################################################
# Selection: all choices are collected up front, workers cannot use readline()
################################################################################

selected <- names(loading_plan)
if (interactive()) {
  selected <- character(0)
  for (src in names(loading_plan)) {
    choice <- readline(sprintf("Load %s? Type 'y' to load, Enter to skip: ", loading_plan[[src]]$name))
    if (tolower(trimws(choice)) == "y") selected <- c(selected, src)
  }
}
if (length(selected) == 0) stop("No loader selected")

missing_scripts <- Filter(function(s) !file.exists(s), sapply(loading_plan[selected], `[[`, "script"))
if (length(missing_scripts) > 0) stop("Script file(s) not found: ", paste(missing_scripts, collapse = ", "))

main_log <- file.path(data_dir, "logs", "loading_log.txt")
cat(sprintf("[%s] MAIN: STARTING %d loaders in parallel: %s\n",
            format(Sys.time(), "%Y-%m-%d %H:%M:%S"), length(selected), paste(selected, collapse = ", ")),
    file = main_log)
skipped <- setdiff(names(loading_plan), selected)
if (length(skipped) > 0) {
  cat(sprintf("[%s] MAIN: SKIPPED %s\n", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), paste(skipped, collapse = ", ")),
      file = main_log, append = TRUE)
}

################################################################################
# Parallel execution: one task at a time per free worker (load balancing),
# since loader durations differ by orders of magnitude
################################################################################

cl <- makeCluster(min(length(selected), detectCores()))
clusterEvalQ(cl, { library(MD3); library(MDstats) })
clusterExport(cl, c("data_dir", "script_dir", "static_dir", "%&%"))

status <- parLapplyLB(cl, loading_plan[selected], function(src) {
  script_log <- file.path(data_dir, "logs", "loading_" %&% sub("\\.R$", "", basename(src$script)) %&% ".txt")
  start_time <- Sys.time()
  cat(sprintf("[%s] %s: STARTING\n", format(start_time, "%Y-%m-%d %H:%M:%S"), basename(src$script)), file = script_log)
  
  script_env <- new.env()
  script_env$data_dir   <- data_dir
  script_env$loaded_dir <- data_dir
  script_env$static_dir <- static_dir
  script_env$script_dir <- script_dir
  
  open_sinks <- sink.number()
  result <- tryCatch({ sys.source(src$script, script_env); "COMPLETED" },
                     error = function(e) "ERROR: " %&% conditionMessage(e))
  while (sink.number() > open_sinks) sink()
  
  duration <- round(as.numeric(difftime(Sys.time(), start_time, units = "mins")), 2)
  cat(sprintf("[%s] %s: %s (Duration: %s minutes)\n",
              format(Sys.time(), "%Y-%m-%d %H:%M:%S"), basename(src$script), result, duration),
      file = script_log, append = TRUE)
  result
})

stopCluster(cl)

################################################################################
# Merge per-script logs, check outputs, report failures
################################################################################

for (src in selected) {
  script_log <- file.path(data_dir, "logs", "loading_" %&% sub("\\.R$", "", basename(loading_plan[[src]]$script)) %&% ".txt")
  cat(readLines(script_log), sep = "\n", file = main_log, append = TRUE)
  if (status[[src]] == "COMPLETED" && !file.exists(loading_plan[[src]]$output)) {
    cat(sprintf("[%s] %s: WARNING Expected output not found: %s\n",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), src, loading_plan[[src]]$output),
        file = main_log, append = TRUE)
  }
}

failed <- selected[unlist(status) != "COMPLETED"]
cat(sprintf("[%s] MAIN: FINISHED, %d completed, %d failed %s\n",
            format(Sys.time(), "%Y-%m-%d %H:%M:%S"), length(selected) - length(failed), length(failed),
            paste(failed, collapse = ", ")),
    file = main_log, append = TRUE)

if (length(failed) > 0) {
  stop("Loader(s) failed: ", paste(failed, collapse = ", "), ". See ", main_log)
}

# Next step: run the main filling script.

################################################################################
# End of Loading Script
################################################################################