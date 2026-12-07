# 12_band_followups.R
# Follow-up checks on the intraday gap and the no-arbitrage band. All POST-HOC:
# chosen after seeing 10_basis_mid.R results.
#
# Plain-English version:
#  1. Same minutes: compare the trade-price gap and the midpoint gap on exactly
#     the same minutes, so the two numbers differ only by how they are measured.
#  2. Direction: split band crossings into "buy token, sell stock" (a buy trade
#     far below the stock) and "sell token, buy stock" (a sell trade far above).
#  3. Duration: how many CONSECUTIVE minutes a gap stays outside the band. A
#     minute with no token trade, or a traded minute inside the band, ends it.
#  4. Heat maps: gap size and band crossings by time of day (15-min buckets).
#  5. Groups: ETFs vs crypto-linked stocks vs other single stocks (descriptive).
#  6. Across tokens: correlation of trade count with the median midpoint gap.
#
# Inputs:  output/mid_minute.rds, output/last_minute.rds, output/band_minute.rds,
#          output/persistence.csv (all from 10_basis_mid.R), output/trade_size.csv (05)
# Outputs (all in output/): same_minute.csv, band_direction.csv, band_runs.csv,
#   heat_gap.csv, heat_band.csv, group_tokens.csv, group_compare.csv, corr_trades_gap.csv,
#   fig_heat_band.png, followups_log.txt

library(data.table); library(ggplot2)

# ---- CONFIG ----
FEE_MAIN  <- 0.08        # % per token trade: Kraken Pro xStocks taker fee, lowest tier
                         # (kraken.com/pro/fees, accessed 2026-11-24)
BLOCK_MIN <- 15          # heat-map bucket width, minutes from 09:30
MIN_CELL  <- 30          # heat-map cells with fewer minutes are left blank
ETF       <- c("SPY", "QQQ")
CRYPTO    <- c("COIN", "MSTR", "CRCL", "HOOD")
# ----------------------------------------------------

mid <- readRDS("output/mid_minute.rds")
lst <- readRDS("output/last_minute.rds")
bm  <- readRDS("output/band_minute.rds")
# Three periods, as in 10_basis_mid.R: "all" (main), "excl. episode", "episode".
by_period <- function(d) rbind(copy(d)[, period := "all"],
                               d[episode == FALSE][, period := "excl. episode"],
                               d[episode == TRUE][, period := "episode"])
group_of <- function(s) fcase(s %in% ETF, "ETF", s %in% CRYPTO, "Crypto-linked",
                              default = "Other single stock")

# ---- 1) Same minutes: trade-price gap vs midpoint gap ----
# Every midpoint minute is a minute where the token traded, so it has a
# last-trade gap too. Midpoint minutes are the busier ones (both sides traded).
sm <- merge(mid[, .(symbol, bar, episode, mid_gap)], lst, by = c("symbol", "bar"))
stopifnot(nrow(sm) == nrow(mid))
same <- by_period(sm)[, .(minutes = .N,
               med_abs_trade = median(abs(g_last)), med_abs_mid = median(abs(mid_gap)),
               p95_abs_trade = quantile(abs(g_last), 0.95),
               p95_abs_mid   = quantile(abs(mid_gap), 0.95),
               share_trade_gt_0.5 = mean(abs(g_last) > 0.5),
               share_mid_gt_0.5   = mean(abs(mid_gap) > 0.5)),
           by = .(symbol, period)]
setorder(same, period, med_abs_mid)
fwrite(same, "output/same_minute.csv")

# ---- 2) Direction of band crossings (conservative out_range test) ----
# Denominator = all minutes in the band test, as in band.csv.
dirn <- by_period(bm)[, .(minutes = .N, share_out = mean(out),
               share_buy_token = mean(out_buy), share_sell_token = mean(out_sell),
               n_buy_token = sum(out_buy), n_sell_token = sum(out_sell)),
           by = .(fee, symbol, period)]
setorder(dirn, fee, period, -share_out)
fwrite(dirn, "output/band_direction.csv")

# ---- 3) Run lengths in consecutive minutes ----
# Within a token-day, in time order: a flagged minute continues a run only if
# the previous traded minute was also flagged AND exactly 60 s earlier.
setorder(bm, fee, symbol, date, bar)
run_lengths <- function(flag) {
  x <- bm[, .(fee, symbol, episode, date, bar, f = get(flag))]
  x[, cont := f & shift(f, fill = FALSE) & (bar - shift(bar, fill = -Inf)) == 60,
    by = .(fee, symbol, date)]
  x[, run := cumsum(f & !cont), by = .(fee, symbol, date)]
  x[f == TRUE, .(len = .N), by = .(fee, symbol, episode, date, run)]
}
run_stats <- function(r) r[, .(runs = .N, med_len = as.numeric(median(len)),
                               mean_len = mean(len), p90_len = as.numeric(quantile(len, 0.9)),
                               max_len = max(len), share_len1 = mean(len == 1))]
runs <- by_period(rbindlist(lapply(c(any = "out"),
                                   run_lengths), idcol = "direction"))
runs_tab <- rbind(runs[, run_stats(.SD), by = .(direction, fee, symbol, period)],
                  runs[, run_stats(.SD), by = .(direction, fee, period)][, symbol := "ALL (pooled)"])
setorder(runs_tab, direction, fee, period, symbol)
fwrite(runs_tab, "output/band_runs.csv")

# ---- 4) Time-of-day heat maps (all days) ----
bm[, mod := {lt <- as.POSIXlt(as.POSIXct(bar, origin = "1970-01-01", tz = "UTC"),
                             tz = "America/New_York"); lt$hour * 60 + lt$min}]
mid[, block := (mod - 570) %/% BLOCK_MIN]
bm[,  block := (mod - 570) %/% BLOCK_MIN]
heat_gap  <- mid[, .(n = .N, value = median(abs(mid_gap))), by = .(symbol, block)]
heat_band <- bm[fee == FEE_MAIN, .(n = .N, value = 100 * mean(out)),
                by = .(symbol, block)]
fwrite(heat_gap, "output/heat_gap.csv"); fwrite(heat_band, "output/heat_band.csv")

# Shared styling (matches 10_basis_mid.R). Sequential single-hue fill,
# light = small, dark = large; blank cells = too few minutes.
theme_heat <- theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank(),
        plot.title = element_text(face = "bold"), plot.title.position = "plot",
        plot.background = element_rect(fill = "white", colour = NA),
        strip.text.y = element_text(angle = 0, hjust = 0),
        axis.text.x = element_text(angle = 90, vjust = 0.5, size = 7))
heat_plot <- function(h, title, subtitle, fill_lab) {
  h <- copy(h)[n < MIN_CELL, value := NA_real_]
  h[, `:=`(group = factor(group_of(symbol), c("ETF", "Crypto-linked", "Other single stock")),
           start = sprintf("%02d:%02d", (570 + block * BLOCK_MIN) %/% 60,
                           (570 + block * BLOCK_MIN) %% 60))]
  ggplot(h, aes(start, symbol, fill = value)) +
    geom_tile(colour = "white", linewidth = 0.6) +
    facet_grid(group ~ ., scales = "free_y", space = "free_y") +
    scale_fill_gradient(low = "#e8f0fb", high = "#0d3b78", na.value = "white",
                        name = fill_lab) +
    labs(title = title, subtitle = subtitle, x = "Start of 15-minute bucket (ET)", y = NULL) +
    theme_heat
}
ggsave("output/fig_heat_band.png",
       heat_plot(heat_band, "Gaps That Clear Estimated Trading Costs, by Time of Day",
                 sprintf("%% of Minutes Outside the Band at a %.2f%% fee", FEE_MAIN),
                 "% of minutes"),
       width = 10, height = 5.5, dpi = 300, device = ragg::agg_png)

# ---- 5) ETFs vs crypto-linked vs other (descriptive; no test; all days) ----
pers <- fread("output/persistence.csv")[period == "all", .(symbol, half_life_min)]
tok <- Reduce(function(a, b) merge(a, b, by = "symbol", all.x = TRUE), list(
  mid[, .(med_abs_mid = median(abs(mid_gap))), by = symbol],
  dcast(bm[fee %in% c(0.08, 0.10, 0.25), .(share = mean(out)), by = .(symbol, fee)],
        symbol ~ paste0("share_out_fee", fee), value.var = "share"),
  runs[direction == "any" & period == "all" & fee == FEE_MAIN,
       .(med_run_len = as.numeric(median(len))), by = symbol],
  pers))
tok[, group := group_of(symbol)]
setorder(tok, group, med_abs_mid)
fwrite(tok, "output/group_tokens.csv")
num <- setdiff(names(tok), c("symbol", "group"))
grp <- tok[, c(list(tokens = paste(symbol, collapse = " ")),
               lapply(.SD, median, na.rm = TRUE)), by = group, .SDcols = num]
fwrite(grp, "output/group_compare.csv")

# ---- 6) Trade count vs median midpoint gap across tokens (descriptive, n = 14) ----
# Trade counts come from 05_trade_size.R (full sample, all hours).
tc <- merge(same[period == "all", .(symbol, med_abs_mid)],
            fread("output/trade_size.csv")[, .(symbol, trades)], by = "symbol")
ct_s <- suppressWarnings(cor.test(tc$trades, tc$med_abs_mid, method = "spearman"))
ct_p <- cor.test(tc$trades, tc$med_abs_mid)
corr_tab <- data.table(method = c("spearman", "pearson"), n = nrow(tc),
                       estimate = c(ct_s$estimate, ct_p$estimate),
                       p_value  = c(ct_s$p.value, ct_p$p.value))
fwrite(corr_tab, "output/corr_trades_gap.csv")

# ---- Log ----
sink("output/followups_log.txt")
cat("12_band_followups.R run", format(Sys.time()), "(all POST-HOC)\n")
cat("\n== 1) Same minutes: trade-price vs midpoint gap ==\n"); print(same, digits = 3)
cat("\n== 2) Direction of band crossings ==\n"); print(dirn, digits = 3)
cat("\n== 3) Run lengths (consecutive minutes), pooled ==\n")
print(runs_tab[symbol == "ALL (pooled)"], digits = 3)
cat("\n== 3) Run lengths, any direction, fee", FEE_MAIN, ", by token ==\n")
print(runs_tab[direction == "any" & fee == FEE_MAIN & symbol != "ALL (pooled)"], digits = 3)
cat("\n== 5) Per token (all days) ==\n"); print(tok, digits = 3)
cat("\n== 5) Group medians ==\n"); print(grp, digits = 3)
cat("\n== 6) Trade count vs median midpoint gap ==\n"); print(corr_tab, digits = 3)
sink()
cat(readLines("output/followups_log.txt"), sep = "\n")
