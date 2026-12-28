# =====================================================================
# 04_sample.R
# Step 4: Apply the sample restrictions and record what each one removes.
#
# Input:  data/games.rds, data/moves_vars.rds
# Output: data/analysis_moves.rds     the estimation sample (player-moves)
#         data/sample_construction.csv  rows left after each restriction
#                                       (becomes a table in the paper)
#
# Restrictions, in order:
#   1. Human games only: drop any game with a BOT account.
#   2. Bullet, Blitz and Rapid only (drop UltraBullet, Classical and
#      Correspondence, which are rare and play very differently).
#   3. Drop games that ended by a rules infraction or abandonment.
#   4. Drop each game's first 10 plies (memorised opening moves).
#   5. Keep moves with an evaluation before and after the move, and an
#      evaluation for the mover's previous move and the opponent's
#      previous move (so the lags are defined).
#   6. Drop positions that are already decided: |evaluation| >= 5 pawns
#      before the move (the cut-off used by Adhikari, Anatolyev and
#      Dagaev 2024).
#
# Runtime: about a minute. Peak memory roughly 6 GB.
# =====================================================================

library(data.table)

root  <- getwd()
games <- readRDS(file.path(root, "data", "games.rds"))
moves <- readRDS(file.path(root, "data", "moves_vars.rds"))

decided_cp <- 500   # restriction 6, in centipawns
skip_plies <- 10    # restriction 4

# Running count of what is left after each step
steps <- list()
record <- function(label, m) {
  steps[[length(steps) + 1]] <<- data.table(
    step    = label,
    moves   = nrow(m),
    games   = uniqueN(m$game_id),
    players = uniqueN(m$mover))
  message(sprintf("%-55s %12s moves", label, format(nrow(m), big.mark = ",")))
}

record("All sampled games with engine evaluations", moves)

# 1. Human games only
bot_games <- games[white_title %in% "BOT" | black_title %in% "BOT", game_id]
moves <- moves[!game_id %in% bot_games]
record("Drop games involving a bot account", moves)

# 2. Bullet, Blitz, Rapid
moves <- moves[speed %in% c("Bullet", "Blitz", "Rapid")]
moves[, speed := droplevels(speed)]
record("Keep Bullet, Blitz and Rapid games", moves)

# 3. Normal endings
bad_end <- games[termination %in% c("Rules infraction", "Abandoned"), game_id]
moves <- moves[!game_id %in% bad_end]
record("Drop games ended by rules infraction or abandonment", moves)

# 4. Skip the opening
moves <- moves[ply > skip_plies]
record(sprintf("Drop the first %d plies of each game", skip_plies), moves)

# 5. Evaluations needed for the outcome and the lags
moves <- moves[!is.na(wp_loss) & !is.na(own_blunder_lag) &
               !is.na(opp_blunder_lag)]
record("Keep moves with evaluations for outcome and lags", moves)

# 6. Drop decided positions
moves <- moves[abs(cp_before) < decided_cp]
record(sprintf("Drop decided positions (|evaluation| >= %d pawns)",
               decided_cp / 100), moves)

steps <- rbindlist(steps)
steps[, share_of_moves_kept := round(moves / moves[1], 3)]

# ---- save -----------------------------------------------------------
saveRDS(moves, file.path(root, "data", "analysis_moves.rds"))
fwrite(steps, file.path(root, "data", "sample_construction.csv"))

# ---- checks and a summary -------------------------------------------
stopifnot(!anyNA(moves$blunder), !anyNA(moves$own_blunder_lag),
          all(abs(moves$cp_before) < decided_cp), all(moves$ply > skip_plies))

cat("\nSample construction:\n")
print(steps)
cat("\nEstimation sample by speed:\n")
print(moves[, .(moves = .N, games = uniqueN(game_id),
                blunder_rate_pct = round(100 * mean(blunder), 2),
                own_blunder_lag_pct = round(100 * mean(own_blunder_lag), 2)),
            keyby = speed])
cat("\nPlayer-games (fixed-effect groups):",
    format(uniqueN(moves$pg_id), big.mark = ","), "\n")
cat("Moves per player-game: median",
    moves[, .N, by = pg_id][, median(N)], "\n")
