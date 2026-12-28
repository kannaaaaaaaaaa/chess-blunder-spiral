# =====================================================================
# 02_parse_moves.R
# Step 2: Parse the sampled PGN games into two tidy tables.
#
# Input:  data/sample_eval_games.pgn   (from 01_sample_games.R)
# Output: data/games.rds   one row per game  (headers + derived speed)
#         data/moves.rds   one row per move  (ply, SAN, eval, clock,
#                                             Lichess's own judgment)
#
# Notes on the raw fields
#   - Lichess evaluations are from WHITE's point of view, in pawns.
#     eval_cp stores them in centipawns (pawns x 100). Forced mates are
#     stored separately in eval_mate (e.g. -3 = Black mates in 3).
#     eval_* is the evaluation of the position AFTER the move.
#   - clk_sec is the mover's clock AFTER the move (increment included).
#   - judgment is Lichess's own label from its analysis:
#     "?!" inaccuracy, "?" mistake, "??" blunder, NA otherwise.
#   - offered_draw is TRUE when the mover offered a draw with that move.
#
# Packages: data.table, stringi  (install once with
#   install.packages(c("data.table", "stringi")) )
# Runtime: a few minutes. Peak memory roughly 3-4 GB.
# =====================================================================

library(data.table)
library(stringi)

# ---- settings -------------------------------------------------------
root      <- getwd()
in_pgn    <- file.path(root, "data", "sample_eval_games.pgn")
out_games <- file.path(root, "data", "games.rds")
out_moves <- file.path(root, "data", "moves.rds")
block_lines <- 500000   # lines read per batch (~23,000 games)

header_keys <- c("Event", "Site", "UTCDate", "UTCTime", "White", "Black",
                 "WhiteElo", "BlackElo", "WhiteRatingDiff",
                 "BlackRatingDiff", "WhiteTitle", "BlackTitle", "Result",
                 "TimeControl", "Termination", "ECO", "Opening")

# One move = number, optional "..." (Black), SAN, optional ?!/?/??,
# then a comment holding an optional draw-offer tag, eval and clock.
move_re <- paste0(
  "(\\d+)\\.(\\.\\.)? ([^\\s?!{]+)([?!]{1,2})? ",
  "\\{ (\\[%draw\\] )?(?:\\[%eval ([^\\]]+)\\] )?",
  "(?:\\[%clk ([^\\]]+)\\] )?\\}")

# ---- helpers --------------------------------------------------------
clock_to_sec <- function(x) {          # "1:02:03" -> 3723
  p <- stri_split_fixed(x, ":", simplify = TRUE)
  out <- as.numeric(p[, 1]) * 3600 + as.numeric(p[, 2]) * 60 +
         as.numeric(p[, 3])
  out[is.na(x)] <- NA_real_
  out
}

parse_block <- function(l) {
  is_hdr <- startsWith(l, "[")
  g      <- cumsum(startsWith(l, "[Event "))

  # Headers -> one row per game
  h <- data.table(
    g   = g[is_hdr],
    k   = stri_match_first_regex(l[is_hdr], "^\\[(\\S+) ")[, 2],
    val = stri_match_first_regex(l[is_hdr], '^\\[\\S+ "(.*)"\\]$')[, 2])
  h <- h[k %in% header_keys]
  games <- dcast(h, g ~ k, value.var = "val")

  # Move text -> one row per move
  mv_i <- which(!is_hdr & nzchar(l))
  stopifnot(length(mv_i) == nrow(games))     # one move line per game
  # Lichess writes draw offers as a separate comment before the usual
  # one: "Kf6 { Black offers draw } { [%eval ...] }". Fold each offer
  # into a [%draw] tag inside the move's own comment.
  text <- l[mv_i]
  text <- stri_replace_all_regex(text,
            "\\{ (?:White|Black) offers draw \\} \\{ ", "{ [%draw] ")
  text <- stri_replace_all_regex(text,
            "\\{ (?:White|Black) offers draw \\}", "{ [%draw] }")
  m    <- stri_match_all_regex(text, move_re)
  n    <- vapply(m, nrow, integer(1))
  M    <- do.call(rbind, m)

  moves <- data.table(
    g        = rep(g[mv_i], n),
    move_no  = as.integer(M[, 2]),
    color    = ifelse(is.na(M[, 3]), "white", "black"),
    san      = M[, 4],
    judgment = M[, 5],
    offered_draw = !is.na(M[, 6]),
    eval_raw = M[, 7],
    clk_raw  = M[, 8])

  # Check: every "{ ... }" comment in the text was matched as a move
  games[, n_comments := stri_count_fixed(text, "{")]
  games[, n_parsed   := n]
  list(games = games, moves = moves)
}

# ---- read and parse in batches -------------------------------------
con   <- file(in_pgn, open = "r")
carry <- character(0)
out   <- list()
b     <- 0

repeat {
  new  <- readLines(con, n = block_lines, warn = FALSE, encoding = "UTF-8")
  l    <- c(carry, new)
  mv_i <- which(!startsWith(l, "[") & nzchar(l))
  if (length(mv_i) == 0) break

  # Parse only complete games; carry any partial game to the next batch
  last_mv <- max(mv_i)
  carry   <- l[-seq_len(last_mv)]
  l       <- l[seq_len(last_mv)]

  b <- b + 1
  res <- parse_block(l)
  offset <- if (b == 1) 0L else max(out[[b - 1]]$games$g)
  res$games[, g := g + offset]
  res$moves[, g := g + offset]
  out[[b]] <- res
  message(sprintf("batch %2d: %s games parsed so far", b,
                  format(max(res$games$g), big.mark = ",")))
  if (length(new) < block_lines) break
}
close(con)
if (any(nzchar(carry))) warning("Dropped an incomplete final game")

games <- rbindlist(lapply(out, `[[`, "games"), fill = TRUE)
moves <- rbindlist(lapply(out, `[[`, "moves"))
rm(out)

# ---- clean game table ----------------------------------------------
games[, game_id := sub("^https://lichess.org/", "", Site)]
games[, `:=`(
  white_elo  = as.integer(WhiteElo),
  black_elo  = as.integer(BlackElo),
  white_rating_diff = as.integer(WhiteRatingDiff),
  black_rating_diff = as.integer(BlackRatingDiff),
  date       = as.IDate(UTCDate, format = "%Y.%m.%d"),
  start_time = as.ITime(UTCTime),
  # correspondence games have TimeControl "-", which becomes NA here
  base_sec   = suppressWarnings(as.integer(sub("\\+.*", "", TimeControl))),
  inc_sec    = suppressWarnings(as.integer(sub(".*\\+", "", TimeControl))),
  tournament = grepl("tournament", Event, fixed = TRUE))]

# Lichess speed categories: estimated duration = base + 40 x increment
games[, est_sec := base_sec + 40L * inc_sec]
games[, speed := fcase(est_sec < 30,   "UltraBullet",
                       est_sec < 180,  "Bullet",
                       est_sec < 480,  "Blitz",
                       est_sec < 1500, "Rapid",
                       !is.na(est_sec), "Classical",
                       default = "Correspondence")]
games[, speed := factor(speed, levels = c("UltraBullet", "Bullet", "Blitz",
                        "Rapid", "Classical", "Correspondence"))]

# ---- clean move table ----------------------------------------------
moves[, ply := 2L * (move_no - 1L) + fifelse(color == "black", 2L, 1L)]
moves[, eval_mate := as.integer(fifelse(startsWith(eval_raw, "#"),
                                        sub("#", "", eval_raw), NA_character_))]
moves[, eval_cp := fifelse(startsWith(eval_raw, "#"), NA_real_,
                           100 * suppressWarnings(as.numeric(eval_raw)))]
moves[, clk_sec := clock_to_sec(clk_raw)]
moves[, color := factor(color, levels = c("white", "black"))]
moves[, judgment := factor(fcase(judgment == "?!", "inaccuracy",
                                 judgment == "?",  "mistake",
                                 judgment == "??", "blunder"),
                           levels = c("inaccuracy", "mistake", "blunder"))]

# attach game_id, drop the batch index
moves <- games[, .(g, game_id)][moves, on = "g"]
games[, n_plies := moves[, .N, by = g][games, on = "g", N]]

# ---- checks ---------------------------------------------------------
# 1. Every comment block was parsed as a move
bad <- games[n_comments != n_parsed, .N]
cat(sprintf("Games where parsed moves != comment blocks: %d\n", bad))
stopifnot(bad == 0)
# 2. Plies run 1, 2, 3, ... with no gaps within each game
gaps <- moves[, any(ply != seq_len(.N)), by = g][, sum(V1)]
cat(sprintf("Games with gaps in ply numbering: %d\n", gaps))
stopifnot(gaps == 0)
# 3. Unparseable evaluations
cat(sprintf("Evals present but unparsed: %d\n",
            moves[!is.na(eval_raw) & is.na(eval_cp) & is.na(eval_mate), .N]))

# ---- save -----------------------------------------------------------
games <- games[, .(game_id, date, start_time, event = Event, tournament,
                   white = White, black = Black, white_elo, black_elo,
                   white_rating_diff, black_rating_diff,
                   white_title = WhiteTitle, black_title = BlackTitle,
                   result = Result, termination = Termination,
                   time_control = TimeControl, base_sec, inc_sec, speed,
                   eco = ECO, opening = Opening, n_plies)]
moves <- moves[, .(game_id, ply, move_no, color, san, judgment,
                   eval_cp, eval_mate, clk_sec, offered_draw)]
setkey(games, game_id)
setkey(moves, game_id, ply)

saveRDS(games, out_games)
saveRDS(moves, out_moves)

# ---- summary --------------------------------------------------------
cat(sprintf("\nGames: %s | Moves: %s\n",
            format(nrow(games), big.mark = ","),
            format(nrow(moves), big.mark = ",")))
cat("\nGames by speed:\n");   print(games[, .N, keyby = speed])
cat("\nShare of moves with an evaluation:",
    round(moves[, mean(!is.na(eval_cp) | !is.na(eval_mate))], 3), "\n")
cat("Share of moves with a clock time:  ",
    round(moves[, mean(!is.na(clk_sec))], 3), "\n")
cat("\nLichess judgments (share of all moves):\n")
print(moves[, .(N = .N, share = round(.N / nrow(moves), 4)), keyby = judgment])
