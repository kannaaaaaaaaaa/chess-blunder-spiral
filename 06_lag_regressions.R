# ECON 107 | Step 6: Lagged blunder regressions
# Run after 03_build_variables.R. No raw PGN or re-parsing needed.
# Does not change existing data, scripts, tables, or figures.
# Output: lag_results/ (tables, coefficient plots, compact summary to share).
# Required packages: data.table, fixest, ggplot2
# install.packages(c('data.table', 'fixest', 'ggplot2'))

# ---- Settings -------------------------------------------------------
# Change root_override only if neither existing project location is correct.
root_override <- ""
run_rating <- TRUE
run_robustness <- TRUE
run_streak <- TRUE
threads <- 2L

main <- function() {
  packages <- c("data.table", "fixest", "ggplot2")
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) stop("Install packages first: install.packages(c(",
    paste(sprintf('"%s"', missing), collapse = ", "), "))")
  suppressPackageStartupMessages({library(data.table); library(fixest); library(ggplot2)})
  setDTthreads(threads)
  candidates <- unique(c(root_override,
    getwd(), dirname(getwd())))
  candidates <- candidates[nzchar(candidates)]
  valid <- vapply(candidates, function(p) all(file.exists(file.path(p, "data",
    c("moves_vars.rds", "games.rds")))), logical(1))
  if (!any(valid)) stop("Could not find data/moves_vars.rds and data/games.rds. Set root_override at the top.")
  root <- candidates[which(valid)[1]]
  out <- file.path(root, "lag_results")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  message("Working in: ", root)
  message("Reading the unfiltered move-level dataset. This may take a few minutes.")
  m <- readRDS(file.path(root, "data", "moves_vars.rds")); setDT(m)
  games <- readRDS(file.path(root, "data", "games.rds")); setDT(games)
  required <- c("game_id", "pg_id", "ply", "color", "mover", "mover_elo", "speed",
    "blunder", "own_blunder_lag", "opp_blunder_lag", "wp_loss", "cp_before",
    "wp_before", "clk_before", "prev_capture", "in_check", "mistake_plus",
    "blunder_lichess")
  missing <- setdiff(required, names(m))
  if (length(missing)) stop("Missing columns in moves_vars.rds: ", paste(missing, collapse = ", "))
  m[, (setdiff(names(m), required)) := NULL]
  setorder(m, game_id, ply)
  gc()
  counts <- list()
  record <- function(label) {
    counts[[length(counts)+1L]] <<- data.table(step = label, moves = nrow(m),
      games = uniqueN(m$game_id), player_games = uniqueN(m$pg_id), players = uniqueN(m$mover))
    message(label, ": ", format(nrow(m), big.mark = ","), " moves")
  }
  record("All sampled evaluated games")
  # Game-level exclusions cannot create gaps in retained games.
  excluded <- games[white_title %in% "BOT" | black_title %in% "BOT" |
    termination %in% c("Rules infraction", "Abandoned"), game_id]
  m <- m[!game_id %in% excluded & speed %in% c("Bullet", "Blitz", "Rapid")]
  rm(games, excluded); gc()
  record("Human Bullet, Blitz, Rapid; valid terminations")
  # Validate chronological order and alternating colors before shifting.
  bad <- m[, .(bad = any(ply != seq_len(.N)) ||
    any(as.character(color) != ifelse(ply %% 2L == 1L, "white", "black"))), by = game_id][bad == TRUE, .N]
  if (bad > 0L) stop("Found ", bad, " games with invalid ply ordering/color. Do not estimate until fixed.")
  lags <- paste0("lag", 1:5)
  # Each own move = two half-moves (plies). Construct BEFORE dropping rows.
  m[, (lags) := shift(as.integer(blunder), n = 2L * (1:5)), by = game_id]
  if (!identical(m$lag1, as.integer(m$own_blunder_lag)))
    stop("New lag1 does not agree with the existing own_blunder_lag. Check the input data.")
  if (run_robustness) {
    m[, (paste0("mistake_lag", 1:5)) := shift(as.integer(mistake_plus), n = 2L * (1:5)), by = game_id]
    m[, mistake_opp := shift(as.integer(mistake_plus), 1L), by = game_id]
    m[, mistake_y := as.integer(mistake_plus)]
    # A missing engine evaluation is not a confirmed clean Lichess move.
    m[, label_y := fifelse(is.na(wp_loss), NA_integer_, as.integer(blunder_lichess))]
    m[, (paste0("label_lag", 1:5)) := shift(label_y, n = 2L * (1:5)), by = game_id]
    m[, label_opp := shift(label_y, 1L), by = game_id]
  }
  # Reproduce step 4 exactly; earlier moves remain available as lag history.
  m <- m[ply > 10L & !is.na(wp_loss) & !is.na(own_blunder_lag) &
    !is.na(opp_blunder_lag) & abs(cp_before) < 500]
  record("Original step 4 estimation sample")
  # Compare this row count to the old sample log as an additional validation.
  old_log <- file.path(root, "data", "sample_construction.csv")
  if (file.exists(old_log)) {
    old <- fread(old_log)
    if ("moves" %in% names(old) && tail(old$moves, 1) != nrow(m))
      warning("Original step 4 count differs from sample_construction.csv (possibly stale data).")
  }
  m[, `:=`(y = as.integer(blunder), opp = as.integer(opp_blunder_lag),
    wp_band = floor(wp_before / 10),
    log_clock = log1p(pmax(clk_before, 0)))]
  # Use a common complete-case sample for all main specifications.
  usable <- complete.cases(m[, c(lags, "y", "opp", "wp_band", "log_clock", "pg_id", "mover"), with = FALSE]) &
    is.finite(m$log_clock) & is.finite(m$wp_band) & m$clk_before >= 0 & nzchar(as.character(m$mover))
  m <- m[usable]; rm(usable)
  record("Complete outcome, five own lags, opponent lag and controls")
  m[, n_pg := .N, by = pg_id]
  m <- m[n_pg >= 2L]; m[, n_pg := NULL]
  record("Common sample with at least two retained moves per player-game")
  if (!nrow(m)) stop("No usable rows; inspect the source data.")
  # Free columns that are not used by regressions before model fitting.
  drop <- intersect(names(m), c("game_id", "ply", "color", "blunder", "own_blunder_lag", "opp_blunder_lag", "wp_loss", "cp_before", "wp_before", "mistake_plus", "blunder_lichess"))
  m[, (drop) := NULL]; gc()
  # Define rating bins in advance (rating is speed-specific in Lichess).
  m[, rating_group := cut(mover_elo, breaks = c(-Inf,1200,1600,2000,Inf), right = FALSE,
    labels = c("Below 1200", "1200-1599", "1600-1999", "2000+"))]
  m[, streak := 0L]
  m[lag1 == 1L, streak := 1L]
  m[lag1 == 1L & lag2 == 1L, streak := 2L]
  m[lag1 == 1L & lag2 == 1L & lag3 == 1L, streak := 3L]
  # Tables preserve raw percentages and counts for interpretation.
  sample_counts <- rbindlist(counts)
  fwrite(sample_counts, file.path(out, "sample_counts.csv"))
  raw <- rbindlist(lapply(lags, function(l) {
    d <- m[, .(moves = .N, blunder_rate_pct = 100 * mean(y)),
      by = .(exposed = get(l))]
    d[, lag := l]
    d[, .(lag, exposed, moves, blunder_rate_pct)]
  }))
  fwrite(raw, file.path(out, "lag_descriptives.csv"))
  baseline <- m[, .(moves = .N, player_games = uniqueN(pg_id), players = uniqueN(mover),
    blunder_rate_pct = 100 * mean(y), zero_clock_moves = sum(clk_before == 0))]
  fwrite(baseline, file.path(out, "baseline.csv"))
  # ---- Models -------------------------------------------------------
  results <- list(); meta <- list(); tests <- list(); errors <- list()
  fit <- function(name, formula, d = m, section = "Main", joint = FALSE) {
    message("Estimating ", name, " (", format(nrow(d), big.mark = ","), " rows)")
    if (!nrow(d) || uniqueN(d$mover) < 2L) {
      errors[[name]] <<- data.table(model = name, error = "Insufficient observations/clusters")
      return(invisible(NULL))
    }
    if (joint) message("Testing whether lags 2-5 are jointly zero.")
    model <- tryCatch(feols(as.formula(formula), data = d, vcov = ~mover,
      nthreads = threads, mem.clean = TRUE, lean = TRUE), error = identity)
    if (inherits(model, "error")) {
      errors[[name]] <<- data.table(model = name, error = conditionMessage(model))
      warning(name, ": ", conditionMessage(model)); return(invisible(NULL))
    }
    ct <- coeftable(model)
    ci <- tryCatch(confint(model), error = function(e) NULL)
    ci_method <- "fixest confidence interval"
    if (is.null(ci)) {
      # Normal approximation only if the stored model cannot provide its CI.
      crit <- qnorm(.975)
      ci <- cbind(ct[,1] - crit*ct[,2], ct[,1]+crit*ct[,2])
      ci_method <- "Normal approximation using clustered SE"
    }
    results[[name]] <<- data.table(section = section, model = name, term = rownames(ct),
      estimate = ct[,1], std_error = ct[,2], statistic = ct[,3], p_value = ct[,4],
      ci_low = ci[,1], ci_high = ci[,2], ci_method = ci_method)
    r2 <- tryCatch(as.numeric(fitstat(model, "r2", simplify = TRUE)), error = function(e) NA_real_)
    wr2 <- tryCatch(as.numeric(fitstat(model, "wr2", simplify = TRUE)), error = function(e) NA_real_)
    meta[[name]] <<- data.table(section = section, model = name, formula = formula,
      n_input = nrow(d), n_used = nobs(model), player_clusters_input = uniqueN(d$mover),
      player_game_groups_input = uniqueN(d$pg_id), outcome_rate_pct_input = 100 * mean(d[[as.character(as.formula(formula)[[2]])]]),
      r_squared = r2[1], within_r_squared = wr2[1])
    if (joint) {
      w <- tryCatch(wald(model, keep = "^lag[2-5]$", print = FALSE), error = identity)
      if (is.list(w) && all(c("stat","p","df1","df2") %in% names(w)))
        tests[[name]] <<- data.table(model = name, hypothesis = "lag2 = lag3 = lag4 = lag5 = 0",
           statistic = w$stat, p_value = w$p, df1 = w$df1, df2 = w$df2)
      else warning("Joint Wald test unavailable for ", name, "; see coefficient estimates.")
    }
    rm(model); gc(verbose = FALSE); invisible(NULL)
  }
  lag_rhs <- paste(lags, collapse = " + ")
  full <- paste0("y ~ ", lag_rhs, " + opp + log_clock | pg_id + wp_band")
  fit("M1 Raw lag 1", "y ~ lag1")
  fit("M2 One lag controlled", "y ~ lag1 + opp + log_clock | pg_id + wp_band")
  fit("M3 Two lags controlled", "y ~ lag1 + lag2 + opp + log_clock | pg_id + wp_band")
  fit("M4 Five lags no FE", paste0("y ~ ", lag_rhs, " + opp + log_clock + factor(wp_band)"))
  fit("M5 Five lags full", full, joint = TRUE)
  # Comparison without post-lag clock/position/opponent variables (different estimand).
  fit("FE only five lags", paste0("y ~ ", lag_rhs, " | pg_id"), section = "Sensitivity")
  for (s in c("Bullet", "Blitz", "Rapid"))
    fit(s, full, m[speed == s], "Time control")
  if (run_rating) for (g in levels(m$rating_group))
    fit(g, full, m[rating_group == g], "Rating")
  if (run_streak) {
    streak_rates <- m[, .(moves = .N, blunder_rate_pct = 100 * mean(y)), by = streak][order(streak)]
    fwrite(streak_rates, file.path(out, "streak_descriptives.csv"))
    fit("Consecutive own blunders", "y ~ i(streak, ref = 0) + opp + log_clock | pg_id + wp_band", section = "Streak")
  }
  if (run_robustness) {
    # Redefine BOTH current and lagged blunders for threshold/label checks.
    fit("10-point mistake threshold", paste0("mistake_y ~ ",
      paste0("mistake_lag", 1:5, collapse = " + "),
      " + mistake_opp + log_clock | pg_id + wp_band"), section = "Robustness")
    fit("Lichess original labels", paste0("label_y ~ ",
      paste0("label_lag", 1:5, collapse = " + "),
      " + label_opp + log_clock | pg_id + wp_band"), section = "Robustness")
    fit("Exclude clock below 10 seconds", full, m[clk_before >= 10], "Robustness")
    fit("Add capture and check controls", paste0("y ~ ", lag_rhs,
      " + opp + log_clock + prev_capture + in_check | pg_id + wp_band"),
      section = "Robustness")
  }
  # ---- exports ------------------------------------------------------
  if (!length(results)) stop("All regressions failed; inspect the console.")
  coefs <- rbindlist(results, fill = TRUE)
  coefs[, `:=`(estimate_pp = estimate*100, se_pp = std_error*100,
    ci_low_pp = ci_low*100, ci_high_pp = ci_high*100)]
  model_info <- rbindlist(meta, fill = TRUE)
  joint_results <- if (length(tests)) rbindlist(tests) else data.table(note = "No joint test available")
  error_log <- if (length(errors)) rbindlist(errors) else data.table(note = "No model errors")
  fwrite(coefs, file.path(out, "all_coefficients.csv"))
  fwrite(model_info, file.path(out, "model_information.csv"))
  fwrite(joint_results, file.path(out, "joint_tests.csv"))
  fwrite(error_log, file.path(out, "model_errors.csv"))
  # Publication-style table with coefficients in percentage points and clustered SEs.
  main_terms <- c(lags, "opp", "log_clock")
  table_rows <- coefs[section == "Main" & term %in% main_terms]
  table_rows[, cell := sprintf("%.3f%s (%.3f)", estimate_pp,
    ifelse(p_value < .01,"***",ifelse(p_value < .05,"**",ifelse(p_value < .10,"*",""))), se_pp)]
  table5 <- dcast(table_rows, term ~ model, value.var = "cell", fill = "-")
  table5 <- table5[match(intersect(main_terms, table5$term), table5$term)]
  fwrite(table5, file.path(out, "table5_main_regressions.csv"))
  fwrite(coefs[section %in% c("Time control", "Rating") & term %in% lags],
    file.path(out, "heterogeneity_coefficients.csv"))
  fwrite(coefs[section %in% c("Robustness", "Sensitivity") &
    grepl("^(lag|mistake_lag|label_lag)[1-5]$", term)],
    file.path(out, "robustness_coefficients.csv"))
  # Figures: intervals use player-clustered standard errors.
  plot_lags <- function(d, title, filename, group = FALSE) {
    if (!nrow(d)) return(invisible(NULL))
    d <- copy(d); d[, lag := as.integer(sub("^lag", "", term))]
    p <- ggplot(d, aes(lag, estimate_pp, ymin = ci_low_pp, ymax = ci_high_pp)) +
      geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
      scale_x_continuous(breaks = 1:5) +
      labs(title = title, x = "Own moves ago", y = "Change in blunder probability (percentage points)",
        caption = "95% confidence intervals; standard errors clustered by player.\nConditional associations, not proven causal effects.") +
      theme_minimal(base_size = 11) + theme(plot.title = element_text(face = "bold"),
        legend.position = "bottom", plot.caption = element_text(hjust = 0, size = 8))
    if (group) p <- p + geom_line(aes(colour = model, group = model), linewidth = .7) +
      geom_pointrange(aes(colour = model), position = position_dodge(width = .18)) + labs(colour = NULL)
    else p <- p + geom_line(colour = "#0072B2", linewidth = .7) + geom_pointrange(colour = "#0072B2")
    ggsave(file.path(out, filename), p, width = 8, height = 4.8, dpi = 300, bg = "white")
  }
  plot_lags(coefs[model == "M5 Five lags full" & term %in% lags],
    "Figure 5. Blunder association by own-move lag", "figure5_lag_coefficients.png")
  plot_lags(coefs[section == "Time control" & term %in% lags],
    "Figure 6. Lagged blunder associations by time control", "figure6_time_control.png", TRUE)
  if (run_rating) plot_lags(coefs[section == "Rating" & term %in% lags],
    "Figure 7. Lagged blunder associations by player rating", "figure7_rating.png", TRUE)
  # One compact text file contains the numbers needed for the paper write-up.
  summary_path <- file.path(out, "lag_results_summary.txt")
  old_width <- options(width = 160)
  on.exit(options(old_width), add = TRUE)
  capture.output({
    cat("ECON 107 | LAGGED BLUNDER REGRESSIONS\n", format(Sys.time()), "\n\n")
    cat("Definition: >=15 percentage-point loss in win probability; lag k = k own moves ago.\n")
    cat("OLS linear probability models; player-clustered SEs; player-game and 10-point win-probability band FE in controlled models.\n")
    cat("Clock = log(1+seconds remaining); same complete-case main sample.\n")
    cat("Coefficients in the following table are percentage points; SEs and CIs use the same units.\n\n")
    cat("SAMPLE CONSTRUCTION\n"); print(sample_counts)
    cat("\nBASELINE\n"); print(baseline)
    cat("\nDESCRIPTIVE LAG RATES\n"); print(raw)
    cat("\nMAIN REGRESSION TABLE (estimate and SE)\n"); print(table5)
    cat("\nALL MODEL COEFFICIENTS\n"); print(coefs[, .(section, model, term, estimate_pp, se_pp, p_value, ci_low_pp, ci_high_pp)], nrows = nrow(coefs))
    cat("\nMODEL INFORMATION\n"); print(as.data.frame(model_info), row.names = FALSE)
    cat("\nJOINT TESTS\n"); print(joint_results)
    cat("\nMODEL ERRORS\n"); print(error_log)
    if (run_streak) {cat("\nSTREAK RATES (3 = three or more consecutive own blunders)\n"); print(streak_rates)}
    cat("\nInterpretation: current position, clock, and opponent move may be affected by earlier blunders.\n")
    cat("Within-player-game lagged-outcome estimates may have dynamic panel bias, and board difficulty may be unobserved.\n")
    cat("These are conditional associations, not proof of psychological tilt or causal spillovers.\n")
    cat("\nSESSION INFO\n"); print(sessionInfo())
  }, file = summary_path)
  if (length(errors)) warning(length(errors), " model(s) failed. See model_errors.csv and the summary.")
  message("Finished. Upload this small file to ChatGPT: ", summary_path)
  invisible(summary_path)
}
main()
