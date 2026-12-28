# =====================================================================
# 01_sample_games.R
# Step 1: Build a working sample from the Lichess Open Database
#         (standard rated games, September 2026).
#
# The full PGN file is ~208 GB, far too large to load into R. This
# script jumps to `n_chunks` evenly spaced points in the file, reads
# `chunk_mb` megabytes at each one, and keeps only the games that carry
# engine evaluations ([%eval ...]). The file is sorted by time, so
# evenly spaced chunks cover the whole month (about one per day).
#
# Output (in data/):
#   sample_eval_games.pgn - the evaluated games, in standard PGN format
#   sample_log.csv        - one row per chunk; useful for the data section
#
# Runtime: roughly 5-15 minutes. Needs ~1.5 GB of free RAM.
# =====================================================================

# ---- settings -------------------------------------------------------
root     <- getwd()
in_file  <- file.path(root, "lichess_db_standard_rated_2026-09.pgn",
                      "lichess_db_standard_rated_2026-09.pgn")
out_dir  <- file.path(root, "data")

n_chunks <- 30    # number of points sampled across the month
chunk_mb <- 200   # megabytes read at each point

# ---- setup ----------------------------------------------------------
stopifnot(file.exists(in_file))
dir.create(out_dir, showWarnings = FALSE)
out_pgn <- file.path(out_dir, "sample_eval_games.pgn")
out_log <- file.path(out_dir, "sample_log.csv")

file_bytes  <- file.size(in_file)
chunk_bytes <- chunk_mb * 1024^2
offsets     <- floor(seq(0, file_bytes - chunk_bytes, length.out = n_chunks))

# First UTCDate header in a game's text
game_date <- function(game) {
  m <- regmatches(game, regexpr('(?<=\\[UTCDate ")[0-9.]+', game,
                                perl = TRUE, useBytes = TRUE))
  if (length(m)) m else NA_character_
}

con_in  <- file(in_file, open = "rb")
con_out <- file(out_pgn, open = "wb")   # "wb" keeps Unix line endings
log     <- vector("list", n_chunks)

# ---- main loop ------------------------------------------------------
for (i in seq_len(n_chunks)) {
  seek(con_in, where = offsets[i], origin = "start")
  text <- rawToChar(readBin(con_in, what = "raw", n = chunk_bytes))

  # Split into games. The first piece starts mid-game and the last may
  # be cut off, so both are dropped.
  pieces <- strsplit(text, "\n\n[Event ", fixed = TRUE, useBytes = TRUE)[[1]]
  rm(text)
  games  <- paste0("[Event ", pieces[-c(1, length(pieces))])
  rm(pieces)
  keep   <- games[grepl("[%eval", games, fixed = TRUE, useBytes = TRUE)]

  writeLines(keep, con_out, sep = "\n\n", useBytes = TRUE)

  log[[i]] <- data.frame(
    chunk           = i,
    offset_gb       = round(offsets[i] / 1024^3, 1),
    first_date      = game_date(games[1]),
    last_date       = game_date(games[length(games)]),
    games_read      = length(games),
    games_with_eval = length(keep)
  )
  message(sprintf("chunk %2d/%d  %s  %7d games read, %6d with evals",
                  i, n_chunks, log[[i]]$first_date,
                  length(games), length(keep)))
}
close(con_in)
close(con_out)

log <- do.call(rbind, log)
write.csv(log, out_log, row.names = FALSE)

# ---- checks ---------------------------------------------------------
# 1. Dates must rise through the month. If they don't, seek() is not
#    working on this machine (R warns that seek can be unreliable on
#    Windows) and the sample is not spread across September.
dates <- as.Date(log$first_date, format = "%Y.%m.%d")
if (anyNA(dates) || is.unsorted(dates)) {
  stop("Chunk dates are missing or out of order; check sample_log.csv")
}

# 2. Every kept game must start with a header and contain evaluations.
#    (Reads back only the first 2,000 games, so it is quick.)
check <- readLines(out_pgn, n = 200000, warn = FALSE)
n_ev  <- sum(startsWith(check, "[Event "))
n_mv  <- sum(grepl("[%eval", check, fixed = TRUE))
if (n_ev == 0 || n_ev != n_mv) {
  stop("Output file looks malformed: header and move-text counts differ")
}

cat(sprintf(paste0(
  "\nDone. Sampled %s to %s (%d chunks).\n",
  "Games read: %s | with evaluations: %s (%.1f%%)\n",
  "Wrote %s (%.0f MB) and %s\n"),
  min(dates), max(as.Date(log$last_date, format = "%Y.%m.%d")), n_chunks,
  format(sum(log$games_read), big.mark = ","),
  format(sum(log$games_with_eval), big.mark = ","),
  100 * sum(log$games_with_eval) / sum(log$games_read),
  basename(out_pgn), file.size(out_pgn) / 1024^2, basename(out_log)))
