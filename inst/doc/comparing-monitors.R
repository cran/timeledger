## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 7,
                      fig.height = 3)

## -----------------------------------------------------------------------------
library(timeledger)
ext <- function(f) system.file("extdata", f, package = "timeledger")
hea <- read_wfdb_header(ext("04015.hea"))
atr <- read_wfdb_ann(ext("04015.atr"))
qrs <- read_wfdb_ann(ext("04015.qrs"))
beats <- wfdb_beats(qrs, hea$fs)
c(fs = hea$fs, hours = hea$n_samples / hea$fs / 3600, beats = nrow(beats),
  last_beat_hours = max(beats$time) / 3600)

## -----------------------------------------------------------------------------
ref <- wfdb_rhythm_intervals(atr, "04015", hea$fs, hea$n_samples)
head(ref)
table(ref$label)

## -----------------------------------------------------------------------------
bt <- beats$time
rr <- diff(bt)
ends <- seq(64, length(rr), by = 8)
stat <- t(vapply(ends, function(e) {
  x <- rr[(e - 63):e]
  c(nrmssd = sqrt(mean(diff(x)^2)) / mean(x),
    implausible = mean(x < 0.3 | x > 2))
}, numeric(2)))
resp_a <- ifelse(stat[, "nrmssd"] > 0.1, "positive", "negative")
resp_b <- ifelse(stat[, "implausible"] > 0.05, "abstain", resp_a)
T_end <- hea$n_samples / hea$fs
pred <- rbind(
  tl_from_windows("04015", "A", decided_at = bt[ends + 1], response = resp_a,
                  until = max(bt)),
  tl_from_windows("04015", "B", decided_at = bt[ends + 1], response = resp_b,
                  reason = ifelse(resp_b == "abstain", "implausible RR", NA),
                  until = max(bt)))
obs <- data.frame(record = "04015", start = c(0, min(bt), max(bt)),
                  end = c(min(bt), max(bt), T_end),
                  status = c("unavailable", "available", "unavailable"),
                  reason = c("beats not started", NA, "beat stream ended"))

## -----------------------------------------------------------------------------
rec <- tl_records("04015", 0, T_end, fs = hea$fs, n_samples = hea$n_samples)
led <- tl_ledger(rec, ref, pred, observation = obs, event = "(AFIB",
                 unknown = "(unlabelled)", missing = "abstain")
all(tl_check(led)$ok)
summary(led, by = c("response"))

## -----------------------------------------------------------------------------
cmp <- tl_compare(led, c("A", "B"), policy = "one_to_one",
                  min_episode_time = 30)
cmp$table[cmp$table$metric %in% c("answer_coverage", "answered_sensitivity",
                                  "full_capture", "episode_sensitivity",
                                  "false_alarms_per_known_hour",
                                  "burden_diff_pp"), ]
cmp$discarded[, c("detector", "known_time_discarded", "event_time_discarded",
                  "episodes_discarded")]

## ----fig.alt = "Timeline of record 04015 showing reference AF, the responses of policies A and B, and the time included in the shared comparison."----
# The shared ledger has the same rows as `led`; its reference-known rows are
# the time used by the shared comparison.
plot(led, from = 0, to = 4 * 3600, time_scale = 3600, xlab = "hours",
     include = list(`shared time` = cmp$shared_ledger$reference != "unknown"))

## -----------------------------------------------------------------------------
m <- cmp$own_match
fa <- m$alarms[m$alarms$detector == "B" & m$alarms$status == "false", ]
head(fa[, c("alarm_id", "start", "end", "positive_time")])
tl_explain(led, m, alarm = fa$alarm_id[1])[, c("start", "end", "reference",
                                               "response", "issued_at")]

## -----------------------------------------------------------------------------
tmp <- tempfile(fileext = ".tst")
write_wfdb_rhythm(tmp, pred[pred$detector == "B", ], fs = hea$fs)
str(wfdb_epicmp_af(atr, read_wfdb_ann(tmp), n_samples = hea$n_samples,
                   fs = hea$fs))

## ----eval = FALSE-------------------------------------------------------------
# cb <- tl_contributions(led, cmp$own_match)
# tl_bootstrap(cb, c("full_capture", "false_alarms_per_known_hour"), B = 2000)

