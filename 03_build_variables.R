# =====================================================================
# 03_build_variables.R
# Step 3: Build the analysis variables at the player-move level.
#
# Input:  data/games.rds, data/moves.rds   (from 02_parse_moves.R)
# Output: data/moves_vars.rds   one row per move, with:
#
#   Who moved      mover, mover_elo, opp_elo, elo_diff, speed, pg_id
#                  (pg_id = player-by-game id, for fixed effects)
#   Position       cp_before   evaluation before the move, mover's view,
#                              capped at +/-1000 (forced mate = +/-1000)
#                  wp_before   mover's win probability before the move
#                  wp_after    ... and after it
#   Move quality   wp_loss     wp_before - wp_after (percentage points)
#                  blunder       wp_loss >= 15   (main definition)
#                  mistake_plus  wp_loss >= 10   (mistake or blunder)
#                  blunder_lichess, mistake_plus_lichess: Lichess's own
#                                "??" / "?"-or-"??" labels (robustness)
#   Clock          clk_before  seconds left when the move started
#                  time_spent  seconds spent on the move
#   Key lags       own_blunder_lag   mover's own previous move was a blunder
#                  own_wp_loss_lag   wp_loss on mover's previous move
#                  opp_blunder_lag   opponent's move just before was one
#                  own_moves_since_blunder  1 = previous own move was a
#                                    blunder, 2 = the one before, ...
#   Sharpness      opp_wp_loss_lag  how much the opponent's last move gave
#                                   away (an opportunity to punish)
#                  prev_capture     opponent's last move was a capture
#                  in_check         mover is in check
#
# Win probability uses Lichess's published formula:
#   wp = 50 + 50 * (2 / (1 + exp(-0.00368208 * cp)) - 1)
# Blunder / mistake thresholds of 15 / 10 points follow Lichess's stated
# cut-offs (0.3 / 0.2 on its -1..1 "winning chances" scale). Lichess's own
# "??"/"?" labels in the PGN agree with these only partly (they depend on
# analysis details not in the export), so they are kept for robustness.
#
# Runtime: about a minute. Peak memory roughly 4-5 GB.
# =====================================================================

library(data.table)

root    <- getwd()
games   <- readRDS(file.path(root, "data", "games.rds"))
moves   <- readRDS(file.path(root, "data", "moves.rds"))
out_rds <- file.path(root, "data", "moves_vars.rds")

setkey(moves, game_id, ply)

# ---- who moved ------------------------------------------------------
moves[games, on = "game_id", `:=`(
  speed    = i.speed,
  inc_sec  = i.inc_sec,
  base_sec = i.base_sec,
  mover    = fifelse(color == "white", i.white, i.black),
  mover_elo = fifelse(color == "white", i.white_elo, i.black_elo),
  opp_elo   = fifelse(color == "white", i.black_elo, i.white_elo))]
moves[, elo_diff := mover_elo - opp_elo]
moves[, pg_id := paste(game_id, color, sep = "_")]

# ---- evaluations and win probability --------------------------------
win_prob <- function(cp) 50 + 50 * (2 / (1 + exp(-0.00368208 * cp)) - 1)

# Evaluation after each move, White's view, capped at +/-1000
moves[, cp_white := pmax(pmin(eval_cp, 1000), -1000)]
moves[!is.na(eval_mate) & eval_mate != 0L,
      cp_white := 1000 * sign(eval_mate)]

side <- fifelse(moves$color == "white", 1, -1)
# The position before a move is the one after the previous ply
moves[, cp_white_before := shift(cp_white), by = game_id]
moves[, `:=`(cp_before = side * cp_white_before,
             cp_after  = side * cp_white)]
moves[, `:=`(wp_before = win_prob(cp_before),
             wp_after  = win_prob(cp_after))]
moves[, wp_loss := wp_before - wp_after]

# ---- move-quality flags ---------------------------------------------
moves[, `:=`(
  blunder      = wp_loss >= 15,
  mistake_plus = wp_loss >= 10,
  blunder_lichess      = !is.na(judgment) & judgment == "blunder",
  mistake_plus_lichess = !is.na(judgment) & judgment %in% c("mistake", "blunder"))]

# ---- clock ----------------------------------------------------------
# clk_sec is the mover's clock after the move, increment included.
# Time left before the move = the mover's clock after their previous
# move (base time for their first move).
moves[, clk_before := shift(clk_sec, 2L), by = game_id]
moves[ply <= 2L, clk_before := as.numeric(base_sec)]
moves[, time_spent := clk_before - clk_sec + inc_sec]
moves[ply <= 2L, time_spent := NA_real_]   # clocks don't run on move 1
n_neg_time <- moves[time_spent < 0, .N]    # reported in the checks below
moves[time_spent < 0, time_spent := 0]

# ---- lags: own previous move and opponent's previous move ------------
moves[, `:=`(own_blunder_lag = shift(blunder, 2L),
             own_wp_loss_lag = shift(wp_loss, 2L),
             opp_blunder_lag = shift(blunder, 1L)), by = game_id]

# How tactical the position is. After the opponent errs, a move that
# fails to punish the error also counts as a blunder, so these matter.
moves[, `:=`(opp_wp_loss_lag = shift(wp_loss, 1L),
             prev_capture    = shift(grepl("x", san, fixed = TRUE), 1L),
             in_check        = shift(grepl("[+#]", san), 1L)), by = game_id]

# Own moves since the mover's most recent blunder (NA if none yet)
moves[, k := seq_len(.N), by = pg_id]
moves[, last_b := shift(fifelse(blunder %in% TRUE, k, NA_integer_)), by = pg_id]
moves[, last_b := nafill(last_b, type = "locf"), by = pg_id]
moves[, own_moves_since_blunder := k - last_b]

# ---- keep the analysis columns --------------------------------------
moves <- moves[, .(game_id, pg_id, ply, move_no, color, mover, mover_elo,
                   opp_elo, elo_diff, speed, base_sec, inc_sec,
                   san, judgment, blunder, mistake_plus,
                   blunder_lichess, mistake_plus_lichess,
                   cp_before, wp_before, wp_after, wp_loss,
                   clk_before, time_spent, offered_draw,
                   own_blunder_lag, own_wp_loss_lag, opp_blunder_lag,
                   opp_wp_loss_lag, prev_capture, in_check,
                   own_moves_since_blunder)]
saveRDS(moves, out_rds)

# ---- checks ---------------------------------------------------------
cat("\n1. Our definition vs Lichess's labels\n")
chk <- moves[!is.na(wp_loss)]
cat("   Moves with an evaluated win-probability loss:",
    format(nrow(chk), big.mark = ","), "\n")
cat("   Blunder rate, our definition:   ",
    round(100 * chk[, mean(blunder)], 2), "%\n")
cat("   Blunder rate, Lichess '??':      ",
    round(100 * chk[, mean(blunder_lichess)], 2), "%\n")
cat("   Lichess '??' moves that we also call blunders:",
    round(chk[blunder_lichess == TRUE, mean(blunder)], 3), "\n")
cat("   Our blunders that Lichess labels '??':        ",
    round(chk[blunder == TRUE, mean(blunder_lichess)], 3), "\n")

cat("\n2. Clock sanity\n")
cat("   Moves with negative time spent (set to 0):", n_neg_time,
    sprintf("(%.3f%% of moves)", 100 * n_neg_time / nrow(moves)), "\n")
print(moves[!is.na(time_spent), .(median_time_spent = median(time_spent),
                                  median_clk_before = median(clk_before)),
            keyby = speed])

cat("\n3. First look at the research question (raw, no controls)\n")
cat("   Blunder rate on a move, by what happened on the move before:\n")
print(dcast(moves[ply > 2 & !is.na(blunder),
                  .(rate = round(100 * mean(blunder), 2)),
                  by = .(speed, prev = fcase(
                    own_blunder_lag, "after own blunder",
                    opp_blunder_lag, "after opponent's blunder",
                    default = "after neither"))],
            speed ~ prev, value.var = "rate"))
