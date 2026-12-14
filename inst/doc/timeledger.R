## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## -----------------------------------------------------------------------------
library(timeledger)

## -----------------------------------------------------------------------------
fx <- tl_fixture("acceptance")
fx$reference
fx$predictions

## -----------------------------------------------------------------------------
led <- tl_ledger(fx$records, fx$reference, fx$predictions,
                 event = "AF", time_unit = "min")
led
tl_check(led)

## -----------------------------------------------------------------------------
gap <- fx$predictions[-7, ]    # drop the last row: [80, 100) is now uncovered
led_gap <- tl_ledger(fx$records, fx$reference, gap, time_unit = "min")
tl_trace(led_gap, "rec1", 75, 100)[, c("start", "end", "response",
                                       "response_source")]

## -----------------------------------------------------------------------------
m <- tl_match(led, policy = "one_to_one")
met <- tl_metrics(led, m, level = "pooled")
met[met$metric %in% c("answer_coverage", "answered_sensitivity",
                      "full_capture", "episode_sensitivity",
                      "false_alarms_per_answered_hour",
                      "pred_burden_answered", "ref_burden_answered",
                      "burden_bound_lower", "burden_bound_upper"),
    c("metric", "estimate", "numerator", "denominator", "unit")]

## -----------------------------------------------------------------------------
met[grepl("^missed_", met$metric), c("metric", "estimate", "unit")]

## -----------------------------------------------------------------------------
m$alarms[, c("alarm_id", "start", "end", "status", "episode_id")]
fa <- m$alarms$alarm_id[m$alarms$status == "false"]
tl_explain(led, m, alarm = fa)[, c("start", "end", "reference", "response",
                                   "decision")]
tl_explain(led, m, episode = "rec1:e002")[, c("start", "end", "response",
                                              "response_reason")]

## -----------------------------------------------------------------------------
fx2 <- tl_fixture("acceptance")
fx2$predictions <- data.frame(record = "rec1", detector = "D",
                              start = c(0, 15, 50), end = c(15, 50, 100),
                              response = c("negative", "positive", "negative"))
led2 <- tl_ledger(fx2$records, fx2$reference, fx2$predictions, time_unit = "min")
one <- tl_metrics(led2, tl_match(led2, policy = "one_to_one"), "pooled")
any <- tl_metrics(led2, tl_match(led2, policy = "any_overlap"), "pooled")
c(one_to_one = one$estimate[one$metric == "episode_sensitivity"],
  any_overlap = any$estimate[any$metric == "episode_sensitivity"])

## -----------------------------------------------------------------------------
bm <- tl_fixture("burden_mismatch")
led3 <- tl_ledger(bm$records, bm$reference, bm$predictions, time_unit = "min")
tl_get(tl_metrics(led3), c("burden_error_min", "full_capture"))[
  , c("metric", "estimate")]

## -----------------------------------------------------------------------------
seiz <- tl_ledger(tl_records("eeg1", 0, 3600),
                  data.frame(record = "eeg1", start = c(0, 1200, 1260),
                             end = c(1200, 1260, 3600),
                             label = c("bckg", "seiz", "bckg")),
                  data.frame(record = "eeg1", detector = "model",
                             start = c(0, 1230, 1300), end = c(1230, 1300, 3600),
                             response = c("negative", "positive", "negative")),
                  event = "seiz")
tl_get(tl_metrics(seiz, tl_match(seiz)), c("full_capture", "episode_sensitivity"))[
  , c("metric", "estimate", "numerator", "denominator")]

