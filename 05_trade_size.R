# 05_trade_size.R
# Descriptive table: how big are xStock trades on Kraken?
#
# Plain-English version:
#  Each Kraken trade row has a price (USD per token) and a volume (tokens), so
#  price * vol is the dollar size of that trade. For each token we report the
#  number of trades, total and per-day dollar volume, the median trade size,
#  and the share of trades under $100.
#  Uses the same cleaned trades as the data-quality count in the paper (all
#  unique trades, no date cutoff).
#
# Caveat: Kraken records each fill separately, so one order that fills against
#  several resting orders appears as several trades. These are fill sizes and
#  understate order sizes.
#
# Inputs:  clean/kraken_trades.rds (from 02_clean_kraken.R)
# Outputs: output/trade_size.csv

library(data.table)

tr <- readRDS("clean/kraken_trades.rds")
tr[, usd := price * vol]

ts <- tr[, .(trades        = .N,
             total_usd_m   = round(sum(usd) / 1e6, 1),
             usd_per_day_k = round(sum(usd) / (diff(range(t)) / 86400) / 1e3, 1),
             median_usd    = round(median(usd)),
             share_under_100 = round(mean(usd < 100), 3)),
         by = symbol][order(-total_usd_m)]

fwrite(ts, "output/trade_size.csv")
print(ts)
