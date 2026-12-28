# =====================================================================
# 05_descriptives.R
# Step 5: Summary-statistics tables and descriptive figures for the
#         data section.
#
# Input:  data/games.rds, data/analysis_moves.rds,
#         data/sample_construction.csv
# Output: tables/  Table 1  sample construction
#                  Table 2  game-level summary statistics
#                  Table 3  move-level summary statistics
#                  Table 4  blunder rates after a blunder (conditional means)
#         figures/ Figure 1  blunder rate by previous move, by time control
#                  Figure 2  blunder rate in the moves after a blunder
#                  Figure 3  blunder rate by time left on the clock
#                  Figure 4  blunder rate by win probability before the move
#
# Packages: data.table, ggplot2, modelsummary
#   install.packages(c("ggplot2", "modelsummary"))
# Tables are saved as .html by default (open in a browser, or paste into
# Word). Set tab_ext to "docx" or "tex" if you prefer; docx needs pandoc
# (bundled with RStudio).
# Runtime: about 2 minutes.
# =====================================================================

library(data.table)
library(ggplot2)
library(modelsummary)

root    <- getwd()
tab_ext <- "html"

games <- readRDS(file.path(root, "data", "games.rds"))
moves <- readRDS(file.path(root, "data", "analysis_moves.rds"))
steps <- fread(file.path(root, "data", "sample_construction.csv"))

dir.create(file.path(root, "tables"),  showWarnings = FALSE)
dir.create(file.path(root, "figures"), showWarnings = FALSE)
tab_path <- function(name) file.path(root, "tables", paste0(name, ".", tab_ext))
fig_path <- function(name) file.path(root, "figures", paste0(name, ".png"))

source_note <- "Source: Lichess Open Database, standard rated games, September 2026."

# ---- helpers --------------------------------------------------------
num <- function(x, d = 2) formatC(x, format = "f", digits = d, big.mark = ",")
int <- function(x) formatC(x, format = "d", big.mark = ",")

# Mean, SD, min, max and N for a list of variables
sumstats <- function(dt, vars) {
  rbindlist(lapply(names(vars), function(v) {
    x <- dt[[v]]
    if (is.logical(x)) x <- as.numeric(x)
    x <- x[!is.na(x)]
    data.table(Variable = vars[[v]], Mean = num(mean(x)), SD = num(sd(x)),
               Min = num(min(x)), Max = num(max(x)), N = int(length(x)))
  }))
}

# Rate (%) with a 95% confidence interval, for figures
rate_ci <- function(y) {
  p <- mean(y); n <- length(y); se <- sqrt(p * (1 - p) / n)
  list(rate = 100 * p, lo = 100 * (p - 1.96 * se), hi = 100 * (p + 1.96 * se),
       n = n)
}

# What happened on the move before (mutually exclusive groups)
moves[, prev := factor(fcase(
  own_blunder_lag & opp_blunder_lag, "Both blundered",
  own_blunder_lag,                   "Own previous move a blunder",
  opp_blunder_lag,                   "Opponent's previous move a blunder",
  default =                          "Neither blundered"),
  levels = c("Neither blundered", "Own previous move a blunder",
             "Opponent's previous move a blunder", "Both blundered"))]

pal <- c("Neither blundered" = "#7F7F7F",
         "Own previous move a blunder" = "#D55E00",
         "Opponent's previous move a blunder" = "#0072B2",
         "Bullet" = "#D55E00", "Blitz" = "#0072B2", "Rapid" = "#009E73")

theme_paper <- theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"),
        plot.caption = element_text(hjust = 0, colour = "grey35", size = 8.5),
        legend.position = "bottom", panel.grid.minor = element_blank())

# Figure notes, wrapped to fit the figure width
note <- function(...) paste(strwrap(paste(..., source_note), width = 105),
                            collapse = "\n")

save_fig <- function(p, name) ggsave(fig_path(name), p, width = 7,
                                     height = 4.3, dpi = 300, bg = "white")

# =====================================================================
# Table 1: sample construction
# =====================================================================
t1 <- steps[, .(Step = step, Moves = int(moves), Games = int(games),
                Players = int(players),
                `Share of moves kept` = num(share_of_moves_kept, 3))]
datasummary_df(t1, output = tab_path("table1_sample_construction"),
  title = "Table 1. Sample construction",
  notes = paste("Each row applies one restriction to the rows that survive",
                "the previous one. Decided positions are those the engine",
                "evaluates at 5 pawns or more for either side.", source_note))

# =====================================================================
# Table 2: game-level summary statistics (games in the final sample)
# =====================================================================
g <- games[game_id %in% unique(moves$game_id)]
g[, `:=`(abs_gap = abs(white_elo - black_elo), base_min = base_sec / 60,
         length_moves = n_plies / 2,
         bullet = speed == "Bullet", blitz = speed == "Blitz",
         rapid = speed == "Rapid",
         white_win = result == "1-0", draw = result == "1/2-1/2",
         black_win = result == "0-1",
         on_time = termination == "Time forfeit")]
t2 <- sumstats(g, list(
  white_elo = "White rating", black_elo = "Black rating",
  abs_gap = "Absolute rating gap", base_min = "Base time (minutes)",
  inc_sec = "Increment (seconds)", length_moves = "Game length (moves)",
  bullet = "Bullet", blitz = "Blitz", rapid = "Rapid",
  white_win = "White won", draw = "Draw", black_win = "Black won",
  on_time = "Ended on time", tournament = "Tournament game"))
datasummary_df(t2, output = tab_path("table2_game_summary"),
  title = "Table 2. Summary statistics: games",
  notes = paste("One observation per game in the estimation sample.",
                "Ratings are Lichess Glicko-2 ratings for that time control.",
                "Indicator variables are shown as shares.", source_note))

# =====================================================================
# Table 3: move-level summary statistics (the estimation sample)
# =====================================================================
moves[, pawns_before := cp_before / 100]
t3 <- sumstats(moves, list(
  blunder = "Blunder (win-probability loss >= 15 points)",
  mistake_plus = "Mistake or worse (loss >= 10 points)",
  blunder_lichess = "Blunder, Lichess label (??)",
  wp_loss = "Win-probability loss (points)",
  own_blunder_lag = "Own previous move a blunder",
  opp_blunder_lag = "Opponent's previous move a blunder",
  wp_before = "Win probability before move (%)",
  pawns_before = "Engine evaluation before move (pawns)",
  opp_wp_loss_lag = "Win-probability loss on opponent's previous move",
  prev_capture = "Opponent's previous move a capture",
  in_check = "In check",
  clk_before = "Time left before move (seconds)",
  time_spent = "Time spent on move (seconds)",
  mover_elo = "Mover rating", elo_diff = "Rating gap (mover minus opponent)",
  move_no = "Move number", offered_draw = "Offered a draw"))
datasummary_df(t3, output = tab_path("table3_move_summary"),
  title = "Table 3. Summary statistics: moves",
  notes = paste("One observation per move (player-move) in the estimation",
                "sample. Evaluations and win probabilities are from the",
                "mover's point of view. Win probability uses Lichess's",
                "formula 50 + 50(2 / (1 + exp(-0.00368208 cp)) - 1).",
                source_note))

# =====================================================================
# Table 4: blunder rates after a blunder, raw and within matched cells
# =====================================================================
# Compare each group with "neither" moves in the same cell. Cells:
#   A: speed x win-probability band (20 quantiles) x clock band
#      (10 quantiles within speed)
#   B: A x opponent's previous move a capture x in check
moves[, wp_band  := cut(wp_before, unique(quantile(wp_before, 0:20 / 20)),
                        include.lowest = TRUE)]
moves[, clk_band := cut(clk_before, unique(quantile(clk_before, 0:10 / 10,
                        na.rm = TRUE)), include.lowest = TRUE), by = speed]
moves[, cell_a := .GRP, by = .(speed, wp_band, clk_band)]
moves[, cell_b := .GRP, by = .(cell_a, prev_capture, in_check)]

adj_gap <- function(group, cell) {
  base <- moves[prev == "Neither blundered", .(ctrl = mean(blunder)), by = cell]
  tr   <- moves[prev == group, .(treat = mean(blunder), n = .N), by = cell]
  tr   <- base[tr, on = cell, nomatch = 0]
  100 * tr[, sum(n * (treat - ctrl)) / sum(n)]
}

base_rate <- moves[prev == "Neither blundered", mean(blunder)]
t4 <- moves[, .(Moves = .N, rate = 100 * mean(blunder)), keyby = prev]
t4[, raw := rate - 100 * base_rate]
t4[, adj_a := vapply(as.character(prev), adj_gap, numeric(1), cell = "cell_a")]
t4[, adj_b := vapply(as.character(prev), adj_gap, numeric(1), cell = "cell_b")]
t4[prev == "Neither blundered", c("raw", "adj_a", "adj_b") := NA_real_]
dash <- function(x) fifelse(is.na(x), "-", num(x, 1))
t4_out <- t4[, .(`Previous move` = as.character(prev), Moves = int(Moves),
                 `Blunder rate (%)` = num(rate, 1),
                 `Raw difference` = dash(raw),
                 `Same speed, position and clock` = dash(adj_a),
                 `Also same capture and check` = dash(adj_b))]
datasummary_df(t4_out, output = tab_path("table4_conditional_means"),
  title = "Table 4. Blunder rate by what happened on the previous move",
  notes = paste("Differences are in percentage points relative to moves where",
                "neither player blundered on the previous move. The last two",
                "columns compare each group only with 'neither' moves in the",
                "same cell: time control x 20 win-probability bands x 10",
                "clock bands, then also whether the opponent's previous move",
                "was a capture and whether the mover is in check.", source_note))

# =====================================================================
# Figure 1: blunder rate by previous move, by time control
# =====================================================================
f1 <- moves[prev != "Both blundered", rate_ci(blunder), by = .(speed, prev)]
p1 <- ggplot(f1, aes(speed, rate, fill = prev)) +
  geom_col(position = position_dodge(0.8), width = 0.75) +
  geom_errorbar(aes(ymin = lo, ymax = hi), position = position_dodge(0.8),
                width = 0.2, linewidth = 0.4) +
  geom_text(aes(label = num(rate, 1), y = hi + 1),
            position = position_dodge(0.8), size = 3) +
  scale_fill_manual(values = pal, name = NULL) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  labs(title = "Figure 1. Blunder rate by what happened on the previous move",
       x = NULL, y = "Blunder rate (%)",
       caption = note("Notes: A blunder loses 15+ points of win probability.",
                       "Bars show 95% confidence intervals. Moves where both",
                       "players blundered are omitted.")) +
  theme_paper
save_fig(p1, "figure1_blunder_after_blunder")

# =====================================================================
# Figure 2: blunder rate in the moves after a blunder
# =====================================================================
f2 <- moves[!is.na(own_moves_since_blunder) & own_moves_since_blunder <= 10,
            rate_ci(blunder), by = own_moves_since_blunder]
no_prior <- moves[is.na(own_moves_since_blunder), 100 * mean(blunder)]
p2 <- ggplot(f2, aes(own_moves_since_blunder, rate)) +
  geom_hline(yintercept = no_prior, linetype = "dashed", colour = "grey40") +
  annotate("text", x = 10, y = no_prior, vjust = -0.6, hjust = 1, size = 3,
           label = sprintf("No earlier blunder in the game: %.1f%%", no_prior)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#D55E00", alpha = 0.2) +
  geom_line(colour = "#D55E00", linewidth = 0.8) +
  geom_point(colour = "#D55E00", size = 1.8) +
  scale_x_continuous(breaks = 1:10) +
  labs(title = "Figure 2. Blunder rate in the moves after a player's own blunder",
       x = "Own moves since the player's most recent blunder",
       y = "Blunder rate (%)",
       caption = note("Notes: 1 = the move right after a blunder. Shaded band",
                       "is a 95% confidence interval. All time controls pooled.")) +
  theme_paper
save_fig(p2, "figure2_decay_after_blunder")

# =====================================================================
# Figure 3: blunder rate by time left on the clock
# =====================================================================
clk_breaks <- c(0, 5, 10, 15, 20, 30, 45, 60, 90, 120, 180, 300, 600, Inf)
moves[, clk_bin := cut(clk_before, clk_breaks, right = FALSE)]
f3 <- moves[!is.na(clk_bin), c(rate_ci(blunder), x = median(clk_before)),
            by = .(speed, clk_bin)][n >= 500]
p3 <- ggplot(f3, aes(pmax(x, 1), rate, colour = speed)) +
  geom_line(linewidth = 0.8) + geom_point(size = 1.6) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.4) +
  scale_x_log10(breaks = c(1, 5, 10, 30, 60, 120, 300, 600),
                labels = c("1", "5", "10", "30", "60", "120", "300", "600")) +
  scale_colour_manual(values = pal, name = NULL) +
  labs(title = "Figure 3. Blunder rate by time left on the clock",
       x = "Seconds left before the move (log scale)", y = "Blunder rate (%)",
       caption = note("Notes: Points are clock bins (median time left in each",
                       "bin); bins with fewer than 500 moves are omitted. Bars",
                       "show 95% confidence intervals.")) +
  theme_paper
save_fig(p3, "figure3_blunder_by_clock")

# =====================================================================
# Figure 4: blunder rate by win probability before the move
# =====================================================================
moves[, wp_bin5 := floor(wp_before / 5) * 5 + 2.5]
f4 <- moves[prev != "Both blundered", rate_ci(blunder),
            by = .(prev, wp_bin5)][n >= 500]
p4 <- ggplot(f4, aes(wp_bin5, rate, colour = prev)) +
  geom_line(linewidth = 0.8) + geom_point(size = 1.6) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.4) +
  scale_colour_manual(values = pal, name = NULL) +
  labs(title = "Figure 4. Blunder rate by the mover's win probability before the move",
       x = "Win probability before the move (%, 5-point bins)",
       y = "Blunder rate (%)",
       caption = note("Notes: All time controls pooled. Bins with fewer than",
                       "500 moves are omitted. Bars show 95% confidence",
                       "intervals.")) +
  guides(colour = guide_legend(nrow = 1)) +
  theme_paper
save_fig(p4, "figure4_blunder_by_position")

# ---- numbers to quote in the text -----------------------------------
cat("\nTable 4 (unformatted):\n"); print(t4[, .(prev, Moves, rate = round(rate, 2),
    raw = round(raw, 2), adj_a = round(adj_a, 2), adj_b = round(adj_b, 2))])
cat("\nFigure 2 values:\n"); print(f2[order(own_moves_since_blunder),
    .(own_moves_since_blunder, rate = round(rate, 2), n)])
cat("Blunder rate with no earlier own blunder in the game:", round(no_prior, 2), "\n")
cat("\nFiles written to", file.path(root, "tables"), "and",
    file.path(root, "figures"), "\n")
