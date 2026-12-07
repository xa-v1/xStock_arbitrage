# 24_weekend_followups.R
# POST-HOC follow-up to the weekend test, asked for in review (2026-12-05).
# Run 20_weekend_panel.R first.
#
# Plain-English version:
#  Token by token: how far off was each token's Sunday-night price from
#  Monday's open? Raw misses are bigger for volatile stocks (MSTR, CRCL) just
#  because their opens move more, so we also scale the miss by the size of the
#  typical opening gap, and count how often the token beat the naive
#  "open = Friday close" guess. Only 9 tokens trade on weekends: descriptive only.
#
# Inputs:  output/weekend_panel.rds
# Outputs: output/weekend_token_compare.csv

library(data.table)

# ---- CONFIG (same as 22/23) ----
DROP_TOKENS <- c("AMZN", "COIN", "INTC", "META", "MRVL")
# -----------------------------------------------

p <- readRDS("output/weekend_panel.rds")[type != "overnight" & !(symbol %in% DROP_TOKENS)]
d <- p[!is.na(drift_K) & !is.na(r_stk_gap)]   # same rows as 22_weekend_tracker.R
d[, miss := r_stk_gap - drift_K]

wk <- d[, .(windows      = .N,
            med_abs_gap  = median(abs(r_stk_gap)),          # how much the open moves
            med_abs_miss = median(abs(miss)),               # how far off the token was
            rel_miss     = median(abs(miss)) / median(abs(r_stk_gap)),
            beat_naive   = mean(abs(miss) < abs(r_stk_gap))), # token closer than Friday close
        by = symbol]
setorder(wk, -rel_miss)
fwrite(wk, "output/weekend_token_compare.csv")
print(wk, digits = 3)
