# 22_weekend_tracker.R
# Weekend / holiday tracker: while the stock market is closed, how far do
# tokens drift from the last tradable stock price, and does that drift
# forecast where the stock opens?
#
# Plain-English version:
#  1. Take the weekend/holiday rows from 20_weekend_panel.R and keep the
#     token-windows that have both a token move and a stock gap.
#  2. Attach the BTC move over the same hours, and the SPYx token's own move
#     as a "market" control.
#  3. Regressions: stock gap at the open on the token's closed-hours move.
#     Slope 0 = the token move tells us nothing; slope 1 = it passes through
#     one-for-one. Standard errors clustered by weekend.
#  4. Scatter figure for slides.
#
# Inputs:  output/weekend_panel.rds, btc_data/btc_checkpoints.csv (optional)
# Outputs: output/weekend_regressions.txt, output/fig_weekend_scatter.png

library(data.table); library(sandwich); library(lmtest)
library(ggplot2); library(scales)

# ---- CONFIG (decide BEFORE running) ----
REGRESSOR   <- "drift_K"    # "r_tok" = token close->K move; "drift_K" = token at K vs stock close
DROP_TOKENS <- c("AMZN", "COIN", "INTC", "META", "MRVL")  # ~0 weekend trades
CRYPTO      <- c("COIN", "MSTR", "CRCL", "HOOD")
# --------------------------------------------------------------------------

p <- readRDS("output/weekend_panel.rds")[type != "overnight" & !(symbol %in% DROP_TOKENS)]
p[, x := get(REGRESSOR)]

# BTC move over the same closed hours (close C0 -> K), if downloaded
if (file.exists("btc_data/btc_checkpoints.csv")) {
  btc <- fread("btc_data/btc_checkpoints.csv")
  p[, btc_C0 := btc$btc[match(t_C0, btc$t_check)]]
  p[, btc_K  := btc$btc[match(t_K,  btc$t_check)]]
  p[, r_btc  := 100 * (btc_K / btc_C0 - 1)]
} else {
  cat("NOTE: no BTC file yet; run 21_btc_checkpoints.R. BTC specs skipped.\n")
  p[, r_btc := NA_real_]
}

# Market control: SPYx's own closed-hours move in the same window
p[, r_mkt := x[symbol == "SPY"][1], by = window_id]
p[, crypto := symbol %in% CRYPTO]

d <- p[!is.na(x) & !is.na(r_stk_gap)]
cat("Usable token-windows:", nrow(d), "| weekends:", uniqueN(d$window_id),
    "| tokens:", uniqueN(d$symbol), "\n")

# ---- 3) Regressions, clustered by weekend ----
fit_show <- function(f, data, label) {
  m  <- lm(f, data = data)
  V  <- vcovCL(m, cluster = data$window_id)
  ct <- coeftest(m, vcov. = V)
  b  <- coef(m)["x"]; se <- sqrt(V["x", "x"])
  # data has no missing values in the model columns, so every row is used
  out <- c(paste0("== ", label, " =="),
           paste("N =", nobs(m), "| clusters =", uniqueN(data$window_id),
             "| R2 =", round(summary(m)$r.squared, 3)),
           capture.output(ct)[-(1:3)],
           sprintf("Test slope = 1: t = %.2f", (b - 1) / se), "")
  cat(out, sep = "\n"); out
}
res <- fit_show(r_stk_gap ~ x, d, "1) stock gap ~ token move")
if (any(!is.na(d$r_btc))) {
  d2 <- d[!(symbol %in% c("SPY", "QQQ")) & !is.na(r_btc) & !is.na(r_mkt)]
  res <- c(res,
    fit_show(r_stk_gap ~ x + r_btc + r_mkt, d2, "2) + BTC and SPYx controls"),
    fit_show(r_stk_gap ~ x * crypto + r_btc + r_mkt, d2, "3) crypto-linked interaction"))
}
writeLines(c(paste("Regressor:", REGRESSOR, "| dropped:", paste(DROP_TOKENS, collapse = ",")), res),
           "output/weekend_regressions.txt")

# ---- 4) Figure: token closed-hours move vs stock gap at the open ----
blue <- "#2a78d6"; orange <- "#eb6834"   # reference palette slots 1 and 2
ink  <- "#0b0b0b"; ink2 <- "#52514e"; grid_col <- "#e6e5e1"
d[, group := factor(fifelse(crypto, paste0("Crypto-linked (", paste(setdiff(CRYPTO, DROP_TOKENS), collapse = ", "), ")"),
                            "Other stocks and ETFs"))]
lim <- quantile(abs(c(d$x, d$r_stk_gap)), 0.995)
# Fitted line from regression 1 (all tokens, no controls), for comparison with
# the dashed one-for-one line. coord_equal keeps the label angle true to the slope.
fit1 <- coef(lm(r_stk_gap ~ x, data = d))

fig <- ggplot(d, aes(x, r_stk_gap, colour = group)) +
  geom_hline(yintercept = 0, colour = grid_col) + geom_vline(xintercept = 0, colour = grid_col) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = ink2, linewidth = 0.5) +
  annotate("text", x = lim * 0.95, y = lim * 0.95, label = "token move = stock gap",
           hjust = 1, vjust = -0.6, angle = 45, size = 3.2, colour = ink2) +
  geom_abline(slope = fit1[2], intercept = fit1[1], colour = ink, linewidth = 0.8) +
  annotate("text", x = lim * 0.95, y = fit1[1] + fit1[2] * lim * 0.95,
           label = sprintf("fitted slope = %.2f", fit1[2]),
           hjust = 1, vjust = 1.6, angle = atan(fit1[2]) * 180 / pi, size = 3.2, colour = ink) +
  geom_point(size = 2.4, alpha = 0.75, stroke = 0) +
  scale_colour_manual(values = c(orange, blue), name = NULL) +
  scale_x_continuous(labels = function(v) paste0(v, "%")) +
  scale_y_continuous(labels = function(v) paste0(v, "%")) +
  coord_equal(xlim = c(-lim, lim), ylim = c(-lim, lim)) +
  labs(title = "Do Weekend Token Moves Predict Where the Stock Opens?",
       x = if (REGRESSOR == "r_tok") "Token move while market closed (%)" else "Token Sunday 20:00 price vs Friday stock close (%)",
       y = "Stock gap, close to next open (%)") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", colour = ink, size = 15),
        plot.subtitle = element_text(colour = ink2),
        plot.caption = element_text(colour = ink2, hjust = 0, size = 9),
        plot.title.position = "plot", plot.caption.position = "plot",
        legend.position = "top", legend.justification = "left",
        legend.text = element_text(colour = ink),
        axis.text = element_text(colour = ink2), axis.title = element_text(colour = ink2, size = 10),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = grid_col, linewidth = 0.4),
        plot.background = element_rect(fill = "white", colour = NA))
ggsave("output/fig_weekend_scatter.png", fig, width = 8, height = 8.4, dpi = 300,
       device = ragg::agg_png)
