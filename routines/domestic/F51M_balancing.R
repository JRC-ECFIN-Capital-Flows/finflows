######################### F51M LP BALANCER FUNCTION #########################
# Source this script from your main pipeline script.
#
# Usage:
#   source(file.path(script_dir, "domestic/F51M_balancing.R"))
#   aall <- balance_f51m(aall, countries, periods, w_disc=100, w_pen=1, verbose=TRUE)
#
# Arguments:
#   aall      : the md3 matrix object
#   countries : character vector of REF_AREA codes
#   periods   : character vector of TIME periods (e.g. "1999q4", "2000q1", ...)
#   w_disc    : weight on row/col discrepancies in objective (default 100)
#   w_pen     : weight on deviation from observed values (default 1)
#   verbose   : if TRUE, print per-country-period results; if FALSE, only summary
#
# Performance notes:
#   - strsplit results are cached at startup (not recomputed per solve)
#   - constraint matrix is pre-allocated (no rbind in loop)
#   - row/col membership maps are pre-computed
#   - Inf values are coerced to NA before solving
#   - write-back is batched per country (one md3 assignment per country)
#   - a balancing cell is written back only if observed or if its row/column was constrained (NA stays NA)
#
# Net ceiling on the rows that cannot be closed (17 Nov 2026):
#   A row total (holder towards all residents, holder.S1) enters the LP as an equality with a penalised slack, and
#   only when every fixed cell of the row is observed. Until 17 Nov 2026 a row with the total but with a fixed cell
#   missing had no constraint at all, so its balancing cells were free: the LP used S121.S11 (unlisted equity held
#   by the central bank, issued by S11) to close the S11 column and wrote there values far above the central bank
#   total (IT 2025q4: 215,033 against a total towards all residents of 596; 220 cells in 20 countries).
#   Now such a row gets a hard ceiling: the sum of its balancing cells cannot exceed the row total minus the fixed
#   cells of the row that are observed (a missing fixed cell counts as zero).
#   The complete rows keep the equality with the penalised slack and NO hard ceiling. Tried on 17 Nov 2026 and
#   withdrawn: with a hard ceiling on every row the S11 column no longer closed (IT 8 to 14 per cent of the column
#   from 2013 to 2021, SE up to 9 per cent, also IE, SK, FI) and the gap switched on and off from one year to the
#   next (SE). With the slack the LP closes the column on S12O.S11, which then exceeds its row total in some
#   country-years (36 on the run of 17 Nov 2026: IT 11, SE 7, SK 7, SI 5, FR 3, HR 3). This is a known limit: the
#   row and column totals of those country-years are not consistent with each other, and the LP cannot make them so.
# ============================================================================

library(lpSolve)
library(data.table)

balance_f51m <- function(aall,
                         countries,
                         periods,
                         w_disc   = 100,
                         w_pen    = 1,
                         verbose  = TRUE) {
  
  sub_sectors <- c("S1M","S11","S13","S121","S12T","S124","S12Q","S12O")
  all_sectors <- c("S1", sub_sectors)
  n_sec       <- length(sub_sectors)
  
  # =================================================================
  # (A) BALANCING CELLS — edit here
  # =================================================================
  # S12O.S12T is NOT a balancing cell: it is the S12O row residual fixed in 014 (Bank of Italy value for IT)
  balancing_cells <- c(
    "S1M.S11",
    "S11.S12T",
    "S1M.S12O",
    "S124.S11",
    "S121.S11",
    "S12T.S12O",
    "S11.S12O",
    "S12O.S11",
    "S12O.S12Q",
    "S13.S12O",
    "S1M.S12T",
    "S12Q.S12O",
    "S12Q.S12T",
    "S13.S12T",
    "S124.S12T",
    "S13.S12Q",
    "S124.S12O",
    "S124.S12Q"
  )
  
  n_bal <- length(balancing_cells)
  
  # -----------------------------------------------------------------
  # PRE-COMPUTE: cache strsplit and membership maps once
  # -----------------------------------------------------------------
  bal_parts <- strsplit(balancing_cells, "\\.", fixed = FALSE)
  bal_rows  <- vapply(bal_parts, `[[`, character(1), 1)
  bal_cols  <- vapply(bal_parts, `[[`, character(1), 2)
  
  bal_row_map <- lapply(sub_sectors, function(r) which(bal_rows == r))
  bal_col_map <- lapply(sub_sectors, function(c) which(bal_cols == c))
  names(bal_row_map) <- sub_sectors
  names(bal_col_map) <- sub_sectors
  
  # -----------------------------------------------------------------
  # PRE-COMPUTE: LP variable layout
  # -----------------------------------------------------------------
  x_idx     <- seq_len(n_bal)
  d_idx     <- n_bal + seq_len(n_bal)
  e_idx     <- 2*n_bal + seq_len(n_sec)
  f_idx     <- 2*n_bal + n_sec   + seq_len(n_sec)
  p_idx     <- 2*n_bal + 2*n_sec + seq_len(n_sec)
  q_idx     <- 2*n_bal + 3*n_sec + seq_len(n_sec)
  n_lp_vars <- 2*n_bal + 4*n_sec
  
  obj        <- rep(0, n_lp_vars)
  obj[d_idx] <- w_pen
  obj[e_idx] <- w_disc
  obj[f_idx] <- w_disc
  obj[p_idx] <- w_disc
  obj[q_idx] <- w_disc
  
  n_con_max <- 2*n_sec + 2*n_bal + n_bal + (2*n_bal + 4*n_sec)
  
  zf <- function(x) ifelse(is.na(x), 0, x)
  
  # =================================================================
  # ERROR LOG
  # =================================================================
  error_log <- data.table(
    REF_AREA      = character(),
    TIME          = character(),
    stage         = character(),
    error_message = character()
  )
  
  log_error <- function(country, period, stage, msg) {
    error_log <<- rbind(error_log, data.table(
      REF_AREA      = country,
      TIME          = period,
      stage         = stage,
      error_message = as.character(msg)
    ))
    cat(sprintf("  [%-6s %s] ERROR in %-20s: %s\n",
                country, period, stage, msg))
  }
  
  # -----------------------------------------------------------------
  # HELPER: run balancer for one country/period
  # -----------------------------------------------------------------
  balance_one <- function(aall, country, period) {
    
    slice_id <- sprintf(
      "F51M.%s.%s.%s.LE._T.%s",
      country,
      paste(all_sectors, collapse="+"),
      paste(all_sectors, collapse="+"),
      period
    )
    
    slice_dt <- tryCatch(
      as.data.table(aall[slice_id], .simple=TRUE),
      error = function(e) NULL
    )
    
    if (is.null(slice_dt) || nrow(slice_dt) == 0)
      return(list(status="no_data"))
    
    m_wide <- dcast(slice_dt, REF_SECTOR ~ COUNTERPART_SECTOR,
                    value.var="obs_value")
    m      <- as.matrix(m_wide[, -1, with=FALSE])
    rownames(m) <- m_wide$REF_SECTOR
    
    missing_r <- setdiff(all_sectors, rownames(m))
    missing_c <- setdiff(all_sectors, colnames(m))
    if (length(missing_r) > 0) {
      extra <- matrix(NA, nrow=length(missing_r), ncol=ncol(m),
                      dimnames=list(missing_r, colnames(m)))
      m <- rbind(m, extra)
    }
    if (length(missing_c) > 0) {
      extra <- matrix(NA, nrow=nrow(m), ncol=length(missing_c),
                      dimnames=list(rownames(m), missing_c))
      m <- cbind(m, extra)
    }
    m <- m[all_sectors, all_sectors]
    m[is.infinite(m)] <- NA
    
    obs_vals <- numeric(n_bal)
    for (i in seq_len(n_bal))
      obs_vals[i] <- zf(m[bal_rows[i], bal_cols[i]])
    
    fixed_row <- setNames(numeric(n_sec), sub_sectors)
    fixed_col <- setNames(numeric(n_sec), sub_sectors)
    for (r in sub_sectors) {
      non_bal_cols <- setdiff(sub_sectors, bal_cols[bal_row_map[[r]]])
      fixed_row[r] <- sum(zf(m[r, non_bal_cols]))
    }
    for (c in sub_sectors) {
      non_bal_rows <- setdiff(sub_sectors, bal_rows[bal_col_map[[c]]])
      fixed_col[c] <- sum(zf(m[non_bal_rows, c]))
    }
    
    discrepancy_table <- function(mat) {
      sub     <- mat[sub_sectors, sub_sectors]
      row_sum <- rowSums(zf(sub))
      col_sum <- colSums(zf(sub))
      row_tot <- m[sub_sectors, "S1"]
      col_tot <- m["S1", sub_sectors]
      rbind(rows = row_sum - zf(row_tot),
            cols = col_sum - zf(col_tot))
    }
    
    disc_before <- discrepancy_table(m)
    
    con_mat <- matrix(0, nrow = n_con_max, ncol = n_lp_vars)
    con_dir <- character(n_con_max)
    con_rhs <- numeric(n_con_max)
    crow    <- 0L
    
    # which rows and columns actually get a constraint (used to decide what is written back)
    row_active <- setNames(rep(FALSE, n_sec), sub_sectors)
    col_active <- setNames(rep(FALSE, n_sec), sub_sectors)
    
    for (j in seq_along(sub_sectors)) {
      r <- sub_sectors[j]
      # no constraint when the row total is missing
      if (is.na(m[r, "S1"])) next
      # row total there, but a fixed cell of the row is not observed: no equality (the row cannot be closed), only the
      # net ceiling (17 Nov 2026): the balancing cells of the row cannot exceed the row total minus the fixed cells
      # that are observed. Hard constraint, no slack; never below zero, so the LP stays feasible.
      if (anyNA(m[r, setdiff(sub_sectors, bal_cols[bal_row_map[[r]]])])) {
        crow <- crow + 1L
        con_mat[crow, x_idx[bal_row_map[[r]]]] <- 1
        con_dir[crow] <- "<="
        con_rhs[crow] <- max(0, m[r, "S1"] - fixed_row[r])
        next
      }
      row_active[r] <- TRUE
      crow <- crow + 1L
      con_mat[crow, x_idx[bal_row_map[[r]]]] <- 1
      con_mat[crow, e_idx[j]] <- -1
      con_mat[crow, f_idx[j]] <-  1
      con_dir[crow] <- "="
      con_rhs[crow] <- m[r, "S1"] - fixed_row[r]
    }
    
    for (k in seq_along(sub_sectors)) {
      c <- sub_sectors[k]
      if (is.na(m["S1", c])) next
      if (anyNA(m[setdiff(sub_sectors, bal_rows[bal_col_map[[c]]]), c])) next
      col_active[c] <- TRUE
      crow <- crow + 1L
      con_mat[crow, x_idx[bal_col_map[[c]]]] <- 1
      con_mat[crow, p_idx[k]] <- -1
      con_mat[crow, q_idx[k]] <-  1
      con_dir[crow] <- "="
      con_rhs[crow] <- m["S1", c] - fixed_col[c]
    }
    
    for (i in seq_len(n_bal)) {
      crow <- crow + 1L
      con_mat[crow, x_idx[i]] <-  1; con_mat[crow, d_idx[i]] <- -1
      con_dir[crow] <- "<="; con_rhs[crow] <-  obs_vals[i]
      
      crow <- crow + 1L
      con_mat[crow, x_idx[i]] <- -1; con_mat[crow, d_idx[i]] <- -1
      con_dir[crow] <- "<="; con_rhs[crow] <- -obs_vals[i]
    }
    
    for (i in seq_len(n_bal)) {
      crow <- crow + 1L
      con_mat[crow, x_idx[i]] <- -1
      con_dir[crow] <- "<="; con_rhs[crow] <- 0
    }
    
    for (idx in c(d_idx, e_idx, f_idx, p_idx, q_idx)) {
      crow <- crow + 1L
      con_mat[crow, idx] <- -1
      con_dir[crow] <- "<="; con_rhs[crow] <- 0
    }
    
    con_mat <- con_mat[seq_len(crow), , drop = FALSE]
    con_dir <- con_dir[seq_len(crow)]
    con_rhs <- con_rhs[seq_len(crow)]
    
    lp_res <- lp("min", obj, con_mat, con_dir, con_rhs)
    
    if (lp_res$status != 0)
      return(list(status="lp_failed", disc_before=disc_before))
    
    sol_vals <- lp_res$solution[x_idx]
    
    # a balancing cell is written back only if it was observed, or if its row or its column was constrained;
    # otherwise it stays NA in aall (no zero written in place of a missing value)
    write_mask <- !is.na(m[cbind(bal_rows, bal_cols)]) | row_active[bal_rows] | col_active[bal_cols]
    
    m_sol <- m
    for (i in seq_len(n_bal))
      m_sol[bal_rows[i], bal_cols[i]] <- sol_vals[i]
    
    list(status      = "ok",
         disc_before = disc_before,
         disc_after  = discrepancy_table(m_sol),
         sol_vals    = sol_vals,
         write_mask  = write_mask)
  }
  
  # =================================================================
  # MAIN LOOP
  # =================================================================
  total_pairs     <- length(countries) * length(periods)
  n_ok            <- 0
  n_no_data       <- 0
  n_lp_failed     <- 0
  n_solve_error   <- 0
  sum_disc_before <- 0
  sum_disc_after  <- 0
  
  # KEY FIX: store ALL id columns here, for both _T and _S, so that
  # as.md3(id.vars=...) receives a fully-formed table with no missing columns.
  results_list <- vector("list", total_pairs * 2L)  # *2 for _T and _S
  n_results    <- 0L
  
  cat(sprintf(
    "\n=== F51M LP BALANCER: %d countries x %d periods = %d runs ===\n",
    length(countries), length(periods), total_pairs
  ))
  
  t_start <- proc.time()[["elapsed"]]
  
  for (country in countries) {
    for (period in periods) {
      
      res <- tryCatch(
        balance_one(aall, country, period),
        error = function(e) list(status="solve_error", msg=conditionMessage(e))
      )
      
      if (res$status == "solve_error") {
        n_solve_error <- n_solve_error + 1
        log_error(country, period, "solve", res$msg)
        next
      }
      if (res$status == "no_data") {
        n_no_data <- n_no_data + 1
        if (verbose) cat(sprintf("  [%-6s %s] no data\n", country, period))
        next
      }
      if (res$status == "lp_failed") {
        n_lp_failed <- n_lp_failed + 1
        cat(sprintf("  [%-6s %s] LP FAILED\n", country, period))
        next
      }
      
      # status == "ok": store one data.table per functional category,
      # with every id column already present — no column additions at write-back.
      # Only the cells flagged in write_mask are stored (see balance_one).
      if (any(res$write_mask)) {
        for (fc in c("_T", "_S")) {
          n_results <- n_results + 1L
          results_list[[n_results]] <- data.table(
            INSTR              = "F51M",
            REF_AREA           = country,
            REF_SECTOR         = bal_rows[res$write_mask],
            COUNTERPART_SECTOR = bal_cols[res$write_mask],
            STO                = "LE",
            FUNCTIONAL_CAT     = fc,
            TIME               = period,
            obs_value          = res$sol_vals[res$write_mask]
          )
        }
      }
      
      n_ok <- n_ok + 1
      db <- sum(abs(res$disc_before), na.rm=TRUE)
      da <- sum(abs(res$disc_after),  na.rm=TRUE)
      sum_disc_before <- sum_disc_before + db
      sum_disc_after  <- sum_disc_after  + da
      
      if (verbose) {
        cat(sprintf(
          "  [%-6s %s] disc before=%.2f  after=%.2f  improvement=%.2f\n",
          country, period, db, da, db - da
        ))
        if (db > 0 && da > db)
          cat(sprintf("  WARNING: discrepancy increased for %s %s\n",
                      country, period))
      }
    }
  }
  
  # =================================================================
  # BULK WRITE-BACK — one md3 assignment per country
  # as.md3() now always receives a complete table; no column mutations needed.
  # =================================================================
  if (n_results > 0) {
    cat("\nWriting back results...\n")
    
    all_results_dt <- rbindlist(results_list[seq_len(n_results)])
    
    n_wb_ok    <- 0L
    n_wb_error <- 0L
    
    for (ctry in countries) {
      
      ctry_dt <- all_results_dt[REF_AREA == ctry]
      if (nrow(ctry_dt) == 0) next
      
      ctry_periods <- unique(ctry_dt$TIME)
      
      # as.md3(): table already has every id column — no copy/mutate needed
      writeback_md3 <- tryCatch(
        as.md3(ctry_dt,
               id.vars = c("INSTR","REF_AREA","REF_SECTOR",
                           "COUNTERPART_SECTOR","STO",
                           "FUNCTIONAL_CAT","TIME")),
        error = function(e) {
          for (p in ctry_periods)
            log_error(ctry, p, "writeback_md3", conditionMessage(e))
          NULL
        }
      )
      
      if (is.null(writeback_md3)) {
        n_wb_error <- n_wb_error + length(ctry_periods)
        next
      }
      
      assign_ok <- tryCatch({
        aall[sprintf("F51M.%s.%s.%s.LE._T.%s",
                     ctry,
                     paste(sub_sectors, collapse = "+"),
                     paste(sub_sectors, collapse = "+"),
                     paste(ctry_periods, collapse = "+")),
             usenames = TRUE] <- writeback_md3
        TRUE
      }, error = function(e) {
        for (p in ctry_periods)
          log_error(ctry, p, "writeback_assign", conditionMessage(e))
        FALSE
      })
      
      if (isTRUE(assign_ok)) {
        n_wb_ok <- n_wb_ok + 1L
      } else {
        n_wb_error <- n_wb_error + length(ctry_periods)
      }
    }
    
    cat(sprintf(
      "Write-back complete: %d countries OK, %d country-periods with errors.\n",
      n_wb_ok, n_wb_error
    ))
  }
  
  # =================================================================
  # SUMMARY
  # =================================================================
  
  elapsed <- proc.time()[["elapsed"]] - t_start
  hms_fmt <- sprintf("%02d:%02d:%02d",
                     as.integer(elapsed) %/% 3600L,
                     (as.integer(elapsed) %% 3600L) %/% 60L,
                     as.integer(elapsed) %% 60L)
  
  cat(sprintf("\n=== SUMMARY ===\n"))
  cat(sprintf("  Total elapsed time:  %s (%.1f s)\n", hms_fmt, elapsed))
  cat(sprintf("  Runs OK:             %d\n", n_ok))
  cat(sprintf("  No data:             %d\n", n_no_data))
  cat(sprintf("  LP failed:           %d\n", n_lp_failed))
  cat(sprintf("  Solve errors:        %d\n", n_solve_error))
  cat(sprintf("  Total |disc| before: %.2f\n", sum_disc_before))
  cat(sprintf("  Total |disc| after:  %.2f\n", sum_disc_after))
  cat(sprintf("  Total improvement:   %.2f\n", sum_disc_before - sum_disc_after))
  
  if (nrow(error_log) > 0) {
    cat(sprintf("\n  *** %d error(s) logged — inspect 'f51m_error_log' ***\n",
                nrow(error_log)))
    assign("f51m_error_log", as.data.frame(error_log), envir = .GlobalEnv)
    tryCatch(
      write.csv(as.data.frame(error_log),
                file.path(getwd(), "f51m_error_log.csv"), row.names = FALSE),
      error = function(e) invisible(NULL)
    )
    cat("  Full log saved to f51m_error_log (global) and f51m_error_log.csv\n")
  } else {
    cat("  No errors.\n")
    assign("f51m_error_log",
           data.frame(REF_AREA=character(), TIME=character(),
                      stage=character(), error_message=character()),
           envir = .GlobalEnv)
  }
  
  invisible(aall)
}