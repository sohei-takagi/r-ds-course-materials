# 第 26 章　時系列の交差検証
# 第 2 部　統計的推測と予測

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# 三つの期間 ----

library(tidyverse)

bike <- readr::read_csv(file = "data/bike-day.csv", show_col_types = FALSE) |>
  rename(date = dteday) |>
  arrange(date)
stopifnot(all(diff(bike$date) == 1))

bike <- bike |>
  mutate(
    lag1 = lag(cnt),
    lag7 = lag(cnt, n = 7),
    day_type = factor(workingday, levels = c(0, 1))
  ) |>
  drop_na(lag1, lag7)

starts <- seq(as.Date("2012-07-01"), as.Date("2012-11-01"), by = "month")
schedule <- tibble(
  start = starts,
  next_start = seq(as.Date("2012-08-01"), as.Date("2012-12-01"), by = "month")
) |>
  mutate(
    training_first = min(bike$date),
    training_last = start - 1,
    validation_last = next_start - 1,
    training_days = as.integer(start - training_first),
    validation_days = as.integer(next_start - start)
  )

schedule |>
  select(training_last, start, validation_last, validation_days)

periods <- bind_rows(
  schedule |>
    transmute(month = start, from = training_first, to = training_last, role = "Training"),
  schedule |>
    transmute(month = start, from = start, to = validation_last, role = "Validation")
) |>
  mutate(fold = factor(format(month, "%Y-%m"), levels = rev(format(starts, "%Y-%m"))))

periods |>
  filter(month == starts[1])

ggplot(periods, aes(x = from, y = fold, xend = to, yend = fold, color = role)) +
  geom_segment(linewidth = 4.5, lineend = "butt") +
  scale_color_manual(values = c(Training = "#38868c", Validation = "#ce773a")) +
  scale_x_date(date_breaks = "4 months", date_labels = "%Y-%m") +
  labs(x = "Date", y = "Validation month", color = NULL) +
  theme(legend.position = "bottom")

# 7 月から 8 月へ ----

start <- as.Date("2012-08-01")
end <- as.Date("2012-09-01")

training <- filter(bike, date < start)
validation <- filter(bike, date >= start, date < end)

tibble(
  training_last = max(training$date),
  validation_first = min(validation$date),
  validation_last = max(validation$date),
  training_days = nrow(training),
  validation_days = nrow(validation)
)

past_fit <- lm(formula = cnt ~ lag1 + lag7, data = training)
day_fit <- lm(formula = cnt ~ lag1 + lag7 + day_type, data = training)

august <- validation |>
  transmute(
    date, actual = cnt, previous_day = lag1,
    past_counts = as.numeric(predict(past_fit, newdata = validation)),
    calendar = as.numeric(predict(day_fit, newdata = validation))
  )
august

august |>
  pivot_longer(
    cols = c(previous_day, past_counts, calendar),
    names_to = "method", values_to = "estimate"
  ) |>
  group_by(method) |>
  summarize(days = n(), mae = mean(abs(estimate - actual)))

# 月ごとの計算 ----

predict_month <- function(data, start) {
  end <- seq(start, by = "month", length.out = 2)[2]
  training <- filter(data, date < start)
  validation <- filter(data, date >= start, date < end)

  past_fit <- lm(formula = cnt ~ lag1 + lag7, data = training)
  day_fit <- lm(formula = cnt ~ lag1 + lag7 + day_type, data = training)

  validation |>
    transmute(
      month = start, date, actual = cnt, previous_day = lag1,
      past_counts = as.numeric(predict(past_fit, newdata = validation)),
      calendar = as.numeric(predict(day_fit, newdata = validation))
    )
}

august_again <- predict_month(bike, as.Date("2012-08-01"))
all.equal(select(august_again, -month), august)

validation_data <- filter(bike, date < as.Date("2012-12-01"))
by_month <- map(starts, function(start) predict_month(validation_data, start))

map_int(by_month, nrow)
forecasts <- list_rbind(by_month)
count(forecasts, month)

forecasts |>
  summarize(
    first = min(date),
    last = max(date),
    rows = n(),
    dates = n_distinct(date)
  )

errors <- forecasts |>
  pivot_longer(
    cols = c(previous_day, past_counts, calendar),
    names_to = "method", values_to = "estimate"
  ) |>
  mutate(error = estimate - actual)

monthly <- errors |>
  group_by(month, method) |>
  summarize(
    days = n(),
    mae = mean(abs(error)),
    .groups = "drop"
  )

monthly |>
  pivot_wider(names_from = method, values_from = mae)

ggplot(monthly, aes(x = month, y = mae, color = method, shape = method)) +
  geom_line() +
  geom_point(size = 2.4) +
  scale_x_date(date_breaks = "1 month", date_labels = "%m") +
  labs(x = "Month (2012)", y = "MAE (rentals)", color = NULL, shape = NULL) +
  theme(legend.position = "bottom")

# モデルを選ぶ ----

ranking <- errors |>
  group_by(method) |>
  summarize(
    days = n(),
    mae = mean(abs(error)),
    rmse = sqrt(mean(error^2))
  ) |>
  arrange(mae)
ranking

monthly |>
  group_by(method) |>
  summarize(
    avg_by_day = weighted.mean(mae, days),
    avg_by_month = mean(mae)
  ) |>
  left_join(select(ranking, method, from_all_days = mae), by = "method") |>
  mutate(across(where(is.numeric), ~ sprintf("%.2f", .x)))

# 12 月の評価 ----

final_training <- filter(bike, date < as.Date("2012-12-01"))
december <- filter(bike, date >= as.Date("2012-12-01"))

final_fit <- lm(formula = cnt ~ lag1 + lag7 + day_type, data = final_training)
final_result <- december |>
  transmute(
    date, actual = cnt, previous_day = lag1,
    calendar = as.numeric(predict(final_fit, newdata = december))
  )

final_result |>
  pivot_longer(
    cols = c(previous_day, calendar),
    names_to = "method", values_to = "estimate"
  ) |>
  group_by(method) |>
  summarize(days = n(), mae = mean(abs(estimate - actual)))

# 演習 ----

# 1. 9 月を検証する行を `schedule` から取り出し，学習の最終日，検証の初日と最終日を示してください。9 月 2 日の `lag1` は，いつ初めて分かりますか。

# 問 1 のコード

# 回答
#

# 2. `monthly` で，曜日の区分を使った回帰（`calendar`）の MAE が最も大きかった月を調べましょう。次に，`errors` からその月の同じ方法の予測を取り出し，絶対誤差が大きかった 3 日を示してください。いちばん外れた日には，実際の貸出は何件で，何件と予測していましたか。

# 問 2 のコード

# 回答
#

# 3. 方法ごとに「その月で最小の MAE だった回数」を数えましょう。最も多く勝った方法と，153 日分を平均して選んだ方法を，比較条件を書いて報告してください。

# 問 3 のコード

# 回答
#

# 4. 12 月中に，使う回帰式を毎朝作り直したいとします。本文の評価のどこを書き換える必要がありますか。前日までの値を説明変数として更新することと，係数を更新することを分けて説明しましょう。

# 問 4 のコード

# 回答
#

# 検証期間の重なり（補足） ----

overlap <- crossing(
  issued = as.Date(c("2012-07-02", "2012-07-09")),
  ahead = 1:14
) |>
  mutate(target = issued + ahead)

overlap |>
  count(target, name = "forecasts") |>
  count(forecasts, name = "dates")

overlap |>
  filter(target == as.Date("2012-07-10"))

# 検証月を詳しく見る（補足） ----

october <- errors |>
  filter(month == as.Date("2012-10-01"), method == "calendar") |>
  mutate(absolute_error = abs(error))

october |>
  arrange(desc(absolute_error)) |>
  select(date, actual, estimate, error) |>
  slice_head(n = 5)

bike |>
  filter(between(date, as.Date("2012-10-26"), as.Date("2012-11-01"))) |>
  select(date, casual, registered, cnt, workingday, weathersit)

# 翌日の貸出件数の予測範囲（補足） ----

october_start <- as.Date("2012-10-01")
summer_errors <- errors |>
  filter(date < october_start)

summer_errors |>
  group_by(method) |>
  summarize(days = n(), mae = mean(abs(error))) |>
  arrange(mae)

offsets <- summer_errors |>
  filter(method == "calendar") |>
  mutate(offset = actual - estimate) |>
  summarize(
    q10 = quantile(offset, probs = 0.10),
    q90 = quantile(offset, probs = 0.90)
  )
offsets

daily_ranges <- errors |>
  filter(method == "calendar", date >= october_start, date < as.Date("2012-12-01")) |>
  transmute(
    date, month, actual, estimate,
    lower = estimate + offsets$q10,
    upper = estimate + offsets$q90,
    inside = between(actual, lower, upper)
  )

daily_ranges |>
  select(date, estimate, lower, upper, actual, inside)

daily_ranges |>
  filter(month == october_start) |>
  ggplot(aes(x = date)) +
  geom_linerange(aes(ymin = lower, ymax = upper), color = "grey55") +
  geom_point(aes(y = actual, shape = inside), size = 2.3) +
  scale_shape_manual(
    values = c("TRUE" = 16, "FALSE" = 17),
    breaks = c(TRUE, FALSE), labels = c("Inside", "Outside")
  ) +
  scale_x_date(date_breaks = "1 week", date_labels = "%m/%d") +
  labs(x = "Date (2012)", y = "Daily rentals", shape = NULL) +
  theme(legend.position = "bottom")

daily_ranges |>
  group_by(month) |>
  summarize(
    days = n(), inside = sum(inside),
    below = sum(actual < lower), above = sum(actual > upper)
  )

# 1. `daily_ranges` から 10 月 29 日を取り出し，実績が下限を何件下回ったかを調べてください。10〜11 月の結果を見て幅を広げたら，新しい幅の成績はいつのデータで確かめられるでしょうか。

# 問 1 のコード

# 回答
#

# 学習期間の長さ（補足） ----

predict_recent <- function(data, start, days) {
  end <- seq(start, by = "month", length.out = 2)[2]
  training <- filter(data, date >= start - days, date < start)
  validation <- filter(data, date >= start, date < end)

  model <- lm(formula = cnt ~ lag1 + lag7 + day_type, data = training)
  validation |>
    transmute(
      month = start, date, actual = cnt,
      estimate = as.numeric(predict(model, newdata = validation))
    )
}

recent <- starts |>
  map(function(start) predict_recent(validation_data, start, days = 90)) |>
  list_rbind()
recent |>
  group_by(month) |>
  summarize(days = n(), mae_recent = mean(abs(estimate - actual))) |>
  left_join(
    monthly |>
      filter(method == "calendar") |>
      select(month, mae_all = mae),
    by = "month"
  )

# 1. 次に，`predict_recent()` の `days` に 180 を渡してみましょう。各月の予測に何日分の記録を使いましたか。7〜11 月の同じ 153 日について，過去 90 日で学習した場合と MAE を比べてください。

# 問 1 のコード

# 回答
#

# どの係数が変わったか ----

aug_start <- as.Date("2012-08-01")
train_all <- filter(validation_data, date < aug_start)
train_recent <- filter(validation_data, date >= aug_start - 90, date < aug_start)

all_fit <- lm(formula = cnt ~ lag1 + lag7 + day_type, data = train_all)
recent_fit <- lm(formula = cnt ~ lag1 + lag7 + day_type, data = train_recent)

tibble(
  term = names(coef(all_fit)),
  all_history = unname(coef(all_fit)),
  last_90_days = unname(coef(recent_fit))
)

august_inputs <- validation_data |>
  filter(between(date, as.Date("2012-08-01"), as.Date("2012-08-05")))

august_inputs |>
  transmute(
    date, actual = cnt,
    full_history = as.numeric(predict(all_fit, newdata = august_inputs)),
    recent = as.numeric(predict(recent_fit, newdata = august_inputs))
  )

# 1 週間先までの予測（補足） ----

# 最初の 1 週間 ----

daily_counts <- validation_data |>
  select(date, cnt)

first_sunday <- as.Date("2012-07-01")
first_plan <- tibble(
  issued = first_sunday,
  ahead = 1:7
) |>
  mutate(
    target = issued + ahead,
    same_weekday = target - 7
  )

first_plan

at_issue <- daily_counts |>
  rename(issued = date, latest = cnt)

a_week_earlier <- daily_counts |>
  rename(same_weekday = date, last_week = cnt)

first_forecasts <- first_plan |>
  left_join(at_issue, by = "issued", relationship = "many-to-one") |>
  left_join(a_week_earlier, by = "same_weekday", relationship = "many-to-one")

first_forecasts |>
  select(issued, ahead, target, latest, same_weekday, last_week)

outcomes <- daily_counts |>
  rename(target = date, actual = cnt)

first_forecasts |>
  left_join(outcomes, by = "target", relationship = "many-to-one") |>
  transmute(
    target,
    actual,
    error_latest = latest - actual,
    error_week = last_week - actual
  )

# 日曜日を動かす ----

sundays <- seq(first_sunday, as.Date("2012-11-18"), by = "week")

make_week_plan <- function(issue_dates) {
  crossing(issued = issue_dates, ahead = 1:7) |>
    mutate(
      target = issued + ahead,
      same_weekday = target - 7
    ) |>
    left_join(at_issue, by = "issued", relationship = "many-to-one") |>
    left_join(a_week_earlier, by = "same_weekday", relationship = "many-to-one") |>
    left_join(outcomes, by = "target", relationship = "many-to-one")
}

weekly_plans <- make_week_plan(sundays)

weekly_plans |>
  summarize(
    forecasts_issued = n_distinct(issued),
    targets = n_distinct(target),
    rows = n(),
    last_target = max(target),
    missing = sum(is.na(latest) | is.na(last_week) | is.na(actual))
  )

error_by_horizon <- function(plans) {
  plans |>
    pivot_longer(
      cols = c(latest, last_week),
      names_to = "method",
      values_to = "estimate"
    ) |>
    group_by(ahead, method) |>
    summarize(
      days = n(),
      mae = mean(abs(estimate - actual)),
      .groups = "drop"
    )
}

weekly_errors <- error_by_horizon(weekly_plans)
weekly_errors |>
  pivot_wider(names_from = method, values_from = mae)

ggplot(weekly_errors, aes(x = ahead, y = mae, color = method, shape = method)) +
  geom_line() +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = 1:7) +
  labs(
    x = "Days after Sunday",
    y = "MAE (rentals)",
    color = NULL,
    shape = NULL
  ) +
  theme(legend.position = "bottom")

weekly_plans |>
  filter(ahead == 7) |>
  summarize(
    weeks = n(),
    identical_forecasts = sum(latest == last_week)
  )

# 毎晩発表するとき ----

every_day <- seq(min(sundays), max(sundays), by = "day")
daily_plans <- make_week_plan(every_day)

daily_plans |>
  filter(target == as.Date("2012-07-08")) |>
  arrange(issued) |>
  select(issued, ahead, target, latest, last_week, actual)

daily_errors <- error_by_horizon(daily_plans)

daily_errors |>
  filter(ahead %in% c(1, 3, 7)) |>
  pivot_wider(names_from = method, values_from = mae)

daily_plans |>
  count(issued, target) |>
  filter(n > 1)

daily_plans |>
  count(target, name = "issues") |>
  count(issues, name = "dates")

# 予測の対象日をそろえる ----

daily_plans |>
  filter(ahead %in% c(1, 7)) |>
  group_by(ahead) |>
  summarize(first = min(target), last = max(target), days = n())

daily_plans |>
  group_by(target) |>
  filter(n() == 7) |>
  ungroup() |>
  error_by_horizon() |>
  filter(method == "last_week") |>
  select(ahead, days, mae)

# 検証期間の選び方（補足） ----

# 1. `starts` を 8 月から 11 月までに限ると，候補の順位はどうなりますか。対象期間を替えたことを明記して最初の結果と比べ，どちらを本来の問いに対する答えとして示すか説明してください。

# 問 1 のコード

# 回答
#

# 2. 学内の売店から「商品の明日の販売個数を知りたい」と相談されました。この章の表では自転車全体の貸出しか分かりません。商品別の売上を記録する表の 1 行，曜日・欠品日の扱い，検証期間，基準となる予測を具体的に提案してください。

# 問 2 のコード

# 回答
#
