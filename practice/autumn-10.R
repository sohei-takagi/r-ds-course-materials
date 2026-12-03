# 第 25 章　予測誤差の評価
# 第 2 部　統計的推測と予測

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# 学習期間と評価期間 ----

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
  )

train <- bike |>
  filter(date < as.Date("2012-07-01")) |>
  drop_na(lag1, lag7)

july <- bike |>
  filter(between(date, as.Date("2012-07-01"), as.Date("2012-07-31")))

bind_rows(training = train, july = july, .id = "period") |>
  group_by(period) |>
  summarize(
    first = min(date),
    last = max(date),
    days = n(),
    missing = sum(is.na(lag1) | is.na(lag7))
  )

# 回帰式で予測する ----

fit <- lm(formula = cnt ~ lag1 + lag7 + day_type, data = train)
round(coef(fit), digits = 3)

predictions <- july |>
  transmute(
    date, day_type,
    actual = cnt,
    training_mean = mean(train$cnt),
    previous_day = lag1,
    previous_week = lag7,
    regression = as.numeric(predict(fit, newdata = july))
  )

predictions

first_day <- july |>
  slice_head(n = 1) |>
  select(lag1, lag7, day_type)

first_day
predict(fit, newdata = first_day)

# 誤差の向きと大きさ ----

predictions |>
  slice_head(n = 4) |>
  transmute(
    date, actual,
    estimate = round(regression),
    error = round(regression - actual),
    absolute_error = round(abs(regression - actual))
  )

small <- tibble(
  date = as.Date(c("2012-07-01", "2012-07-02")),
  actual = c(100, 150),
  estimate = c(110, 140)
) |>
  mutate(error = estimate - actual)

small
small |>
  summarize(
    mean_error = mean(error),
    mae = mean(abs(error))
  )

# 同じ 31 日で比べる ----

daily_errors <- predictions |>
  pivot_longer(
    cols = c(training_mean, previous_day, previous_week, regression),
    names_to = "method",
    values_to = "estimate"
  ) |>
  mutate(
    error = estimate - actual,
    absolute_error = abs(error)
  )

daily_errors |>
  filter(date == as.Date("2012-07-01")) |>
  select(date, method, actual, estimate, error)

accuracy <- daily_errors |>
  group_by(method) |>
  summarize(
    days = n(),
    missing = sum(is.na(estimate)),
    mean_error = mean(error),
    mae = mean(absolute_error),
    median_absolute = median(absolute_error)
  ) |>
  arrange(mae)

accuracy

# 日ごとの外れ方 ----

lines <- predictions |>
  select(date, actual, previous_day, regression) |>
  pivot_longer(
    cols = c(actual, previous_day, regression),
    names_to = "series", values_to = "rentals"
  )

july_sundays <- seq(as.Date("2012-07-01"), as.Date("2012-07-31"), by = "1 week")

ggplot(lines, aes(x = date, y = rentals, color = series, linetype = series)) +
  geom_line(linewidth = 0.8) +
  scale_color_manual(values = c(
    actual = "grey15", previous_day = "#bd571a", regression = "#146672"
  )) +
  scale_x_date(breaks = july_sundays, date_labels = "%m/%d") +
  labs(x = "Date", y = "Rentals", color = NULL, linetype = NULL) +
  theme(legend.position = "bottom")

predictions |>
  filter(between(date, as.Date("2012-07-21"), as.Date("2012-07-23"))) |>
  select(date, day_type, actual, previous_day, regression)

regression_errors <- daily_errors |>
  filter(method == "regression")

ggplot(regression_errors, aes(x = date, y = error)) +
  geom_hline(yintercept = 0, color = "grey55") +
  geom_segment(aes(xend = date, yend = 0), color = "#8caeb2") +
  geom_point(size = 2, color = "#125662") +
  scale_x_date(breaks = july_sundays, date_labels = "%m/%d") +
  labs(x = "Date", y = "Estimate minus actual")

regression_errors |>
  summarize(
    too_high = sum(error > 0),
    too_low = sum(error < 0),
    exact = sum(error == 0),
    average_error = mean(error),
    over_1000 = sum(absolute_error > 1000)
  )

# 演習 ----

# 1. 7 月 4 日について，前日の件数，先週の件数，回帰式のうち，どれが実測に最も近いか求めましょう。予測値と誤差を同じ表に示してください。

# 問 1 のコード

# 回答
#

# 2. 回帰の絶対誤差が大きかった上位 3 日を，図の中で探してください。そのうち，前日の件数を使った予測でも 1,000 件を超えて外れたのはどの日ですか。

# 問 2 のコード

# 回答
#

# 3. 今度は祝日以外の日に限って，前日の件数と回帰のどちらを使うか考えます。7 月 4 日を除いた 30 日で，実測に近かった日数と MAE をそれぞれ求めてください。どちらで比べても同じ方法が選ばれるでしょうか。

# 問 3 のコード

# 回答
#

# 4. 7 月 1 日にまとめて 1 か月分の貸出を予測した成績だ，と友人がこの結果を紹介しました。係数を決めた日と，各日の入力がそろう日を示して書き直してください。

# 問 4 のコード

# 回答
#

# 大きな誤差（補足） ----

example_errors <- tibble(
  method = rep(c("even", "one_large"), each = 4),
  error = c(100, -100, 100, -100, 0, 0, 0, 400)
)

example_errors |>
  group_by(method) |>
  summarize(
    mae = mean(abs(error)),
    rmse = sqrt(mean(error^2))
  )

daily_errors |>
  filter(method %in% c("previous_day", "regression")) |>
  group_by(method) |>
  summarize(
    mae = mean(absolute_error),
    rmse = sqrt(mean(error^2)),
    worst = max(absolute_error),
    median_absolute = median(absolute_error)
  )

# 同じ日どうしを比べる ----

paired <- daily_errors |>
  filter(method %in% c("previous_day", "regression")) |>
  select(date, method, absolute_error) |>
  pivot_wider(names_from = method, values_from = absolute_error) |>
  mutate(improvement = previous_day - regression)

paired |>
  arrange(desc(improvement)) |>
  slice_head(n = 4)

paired |>
  arrange(improvement) |>
  slice_head(n = 4)

paired |>
  summarize(
    wins = sum(improvement > 0),
    losses = sum(improvement < 0),
    ties = sum(improvement == 0),
    mean_gain = mean(improvement),
    difference = mean(previous_day) - mean(regression)
  )

# 1 日の影響 ----

without_one <- daily_errors |>
  filter(method %in% c("previous_day", "regression")) |>
  group_by(method) |>
  summarize(
    all_days = mean(absolute_error),
    other_days = mean(absolute_error[date != as.Date("2012-07-22")]),
    days_other = sum(date != as.Date("2012-07-22"))
  )
without_one

# 予測が外れた日の比較 ----

# 1. `daily_errors` から，絶対誤差が 1,000 件を超えた日を取り出してください。該当する日付と日数を 4 通りの予測方法ごとに調べましょう。基準を 500 件に下げると，日数の少ない順に並べた結果は変わりますか。

# 問 1 のコード

# 回答
#

# 2. 貸出を 1 件少なく見積もると 2 点，多く見積もると 1 点の損失になると仮定します。`if_else(error < 0, -2 * error, error)` を使って 7 月の 1 日あたりの損失を求め，4 通りの方法を比べてください。MAE で比べたときと順位は同じでしょうか。実際の配車でどちらの外れ方がどれほど困るのかは，誰に聞けば分かりそうですか。

# 問 2 のコード

# 回答
#

# 平日と週末・祝日（補足） ----

by_day_type <- daily_errors |>
  filter(method %in% c("previous_day", "regression")) |>
  group_by(day_type, method) |>
  summarize(
    days = n(),
    mean_actual = mean(actual),
    mae = mean(absolute_error),
    .groups = "drop"
  )

by_day_type

by_day_type |>
  group_by(method) |>
  summarize(
    equal_group_weight = mean(mae),
    equal_day_weight = weighted.mean(mae, days)
  )

# 予測が欠けた日（補足） ----

delivery <- predictions |>
  transmute(
    date, actual, previous_day,
    regression = if_else(date == as.Date("2012-07-22"), NA_real_, regression)
  ) |>
  pivot_longer(
    cols = c(previous_day, regression),
    names_to = "method", values_to = "estimate"
  ) |>
  mutate(absolute_error = abs(estimate - actual))

delivery |>
  group_by(method) |>
  summarize(
    requested = n(),
    delivered = sum(!is.na(estimate)),
    mae_available = mean(absolute_error, na.rm = TRUE)
  )

common_dates <- delivery |>
  group_by(date) |>
  summarize(all_delivered = all(!is.na(estimate))) |>
  filter(all_delivered)

delivery |>
  semi_join(common_dates, by = "date") |>
  group_by(method) |>
  summarize(days = n(), mae = mean(absolute_error))

delivery |>
  select(date, actual, method, estimate) |>
  pivot_wider(names_from = method, values_from = estimate) |>
  mutate(with_backup = coalesce(regression, previous_day)) |>
  summarize(
    backup_days = sum(is.na(regression)),
    days = n(),
    mae_with_backup = mean(abs(with_backup - actual))
  )

# 1. `delivery` を作るコードの 7 月 22 日を 25 日に替えてください。回帰の予測が届いた 30 日間の MAE と，届かなかった日を前日の件数で補った 31 日間の MAE を計算し直しましょう。22 日が欠けた場合と結果が違う理由を，両日の実績と予測値から説明してください。

# 問 1 のコード

# 回答
#

# 一時利用と登録利用（発展） ----

member_days <- bike |>
  select(date, day_type, casual, registered) |>
  pivot_longer(
    cols = c(casual, registered),
    names_to = "member", values_to = "rentals"
  ) |>
  group_by(member) |>
  arrange(date, .by_group = TRUE) |>
  mutate(
    previous_day = lag(rentals),
    previous_week = lag(rentals, 7)
  ) |>
  ungroup()

member_days |>
  filter(between(date, as.Date("2012-06-30"), as.Date("2012-07-01"))) |>
  arrange(date, member)

# 区分別の回帰 ----

predict_member <- function(member_type) {
  rows <- member_days |>
    filter(member == member_type) |>
    drop_na(previous_day, previous_week)
  training <- filter(rows, date < as.Date("2012-07-01"))
  july <- filter(rows, between(date, as.Date("2012-07-01"), as.Date("2012-07-31")))

  fit <- lm(formula = rentals ~ previous_day + previous_week + day_type, data = training)
  july |>
    transmute(
      date, member,
      actual = rentals, baseline = previous_day,
      model = as.numeric(predict(fit, newdata = july))
    )
}

casual_predictions <- predict_member("casual")
registered_predictions <- predict_member("registered")
by_member <- bind_rows(casual_predictions, registered_predictions)

by_member |>
  filter(date == as.Date("2012-07-01"))

by_member |>
  group_by(member) |>
  summarize(
    days = n(),
    average_rentals = mean(actual),
    mae_baseline = mean(abs(baseline - actual)),
    mae_model = mean(abs(model - actual))
  )

relative <- by_member |>
  group_by(member) |>
  summarize(
    total_observed = sum(actual),
    total_absolute = sum(abs(model - actual)),
    fraction = total_absolute / total_observed
  )
relative

# 1. `by_member` を 7 月 1〜15 日と 16〜31 日に分け，それぞれの期間で区分別の回帰の MAE を求めてください。`relative` と同じ式で求めた割合と，計算に使った日数も表に加えます。どちらの区分のずれが大きいかを，件数と割合の両方で比べましょう。

# 問 1 のコード

# 回答
#

# 二つの誤差の合計 ----

part_errors <- by_member |>
  mutate(error = model - actual) |>
  select(date, member, error) |>
  pivot_wider(names_from = member, values_from = error) |>
  mutate(
    total_error = casual + registered,
    absolute_total = abs(total_error),
    separate_total = abs(casual) + abs(registered)
  )

part_errors |>
  filter(date == as.Date("2012-07-11"))

part_errors |>
  summarize(
    opposite_signs = sum(sign(casual) != sign(registered)),
    mae_on_total = mean(absolute_total),
    sum_of_two_maes = mean(separate_total),
    any_larger = any(absolute_total > separate_total + 1e-8)
  )

# 図で比べる ----

error_range <- range(part_errors$casual, part_errors$registered)
ggplot(part_errors, aes(x = casual, y = registered)) +
  geom_hline(yintercept = 0, color = "grey70") +
  geom_vline(xintercept = 0, color = "grey70") +
  geom_abline(intercept = 0, slope = -1, linetype = 2, color = "grey45") +
  geom_point(color = "#146672", size = 2) +
  geom_text(
    data = filter(part_errors, date == as.Date("2012-07-11")),
    label = "7/11", hjust = -0.3
  ) +
  coord_equal(xlim = error_range, ylim = error_range) +
  labs(x = "Casual rental error", y = "Registered rental error")

part_errors |>
  arrange(absolute_total) |>
  select(date, casual, registered, total_error, separate_total) |>
  slice_head(n = 3)

# 2. `part_errors` から，一時利用と登録利用の誤差の符号が同じ日をすべて取り出し，`absolute_total` と `separate_total` を比べてください。符号が違う日にはどうなりますか。その違いを先ほどの散布図の点を使って説明しましょう。

# 問 2 のコード

# 回答
#

# 必要な個数を決める（発展） ----

plans <- tibble(
  day = 1:10,
  requests = c(42, 48, 65, 31, 80, 72, 50, 47, 35, 68),
  near = c(45, 45, 60, 35, 70, 70, 50, 50, 40, 60),
  higher = c(50, 50, 70, 40, 80, 80, 55, 55, 45, 70)
)

plans

bread <- plans |>
  pivot_longer(
    cols = c(near, higher),
    names_to = "plan", values_to = "prepared"
  ) |>
  mutate(
    error = prepared - requests,
    leftover = pmax(error, 0),
    unfilled = pmax(-error, 0)
  )

bread |>
  filter(day == 2)

bread_summary <- bread |>
  group_by(plan) |>
  summarize(
    total_left = sum(leftover),
    total_short = sum(unfilled),
    mae = mean(abs(error))
  )
bread_summary

# 余った場合と足りない場合 ----

bread_summary |>
  mutate(
    equal_cost = total_left + total_short,
    higher_cost_if_short = total_left + 3 * total_short
  )

costs <- crossing(
  bread_summary,
  cost_of_shortage = c(0.5, 1, 1.5, 2, 3)
) |>
  mutate(loss = total_left + cost_of_shortage * total_short)

costs |>
  select(cost_of_shortage, plan, loss) |>
  pivot_wider(names_from = plan, values_from = loss)

# 1. 売れ残ったパンを翌日も販売できるとします。まずは余りの損失を 1 個 0.5 点，不足の損失を 1 個 3 点として，`bread_summary` から二つの案の損失を求めてください。実際に翌日へ持ち越す個数まで計算するなら，ほかに何を記録すればよいでしょうか。

# 問 1 のコード

# 回答
#

# 売れた数と欲しかった数 ----

receipts <- bread |>
  filter(plan == "near") |>
  mutate(
    sold = pmin(requests, prepared),
    compare_to_sales = abs(prepared - sold),
    compare_to_requests = abs(prepared - requests)
  )

receipts |>
  select(day, prepared, requests, sold, compare_to_sales, compare_to_requests)

receipts |>
  summarize(
    recorded_sales = sum(sold),
    requested = sum(requests),
    unfilled = sum(requests - sold),
    sales_mae = mean(compare_to_sales),
    requests_mae = mean(compare_to_requests)
  )

# 仕入れの見直し ----

# 2. 「用意したパンは全部売れたから，仕入れはちょうどよかった」と店員が言いました。`receipts` で，全数売れたのに足りなかった日を一つ探してください。その日の仕入れ数，販売数，客が求めた数はいくつでしたか。レジの記録だけだったら，どこまで分かったでしょうか。

# 問 2 のコード

# 回答
#

# 報告用の表（補足） ----

report <- daily_errors |>
  filter(method %in% c("previous_day", "regression")) |>
  group_by(method) |>
  summarize(
    from = min(date), to = max(date),
    days = n(),
    mae_rentals = mean(abs(error)),
    days_short = sum(error < 0),
    large_errors = sum(abs(error) > 1000)
  )
report

report |>
  mutate(mae_rentals = round(mae_rentals, digits = 1)) |>
  select(method, days, mae_rentals, days_short, large_errors)

# 手計算で読み直す ----

check_dates <- as.Date(c("2012-07-01", "2012-07-02", "2012-07-03", "2012-07-22"))

four_days <- daily_errors |>
  filter(date %in% check_dates, method %in% c("previous_day", "regression")) |>
  select(date, method, actual, estimate, error, absolute_error) |>
  arrange(method, date)

four_days |>
  mutate(across(c(estimate, error, absolute_error), function(x) round(x, digits = 1)))

four_days |>
  group_by(method) |>
  summarize(
    days = n(),
    total_absolute = sum(absolute_error),
    mae_from_sum = total_absolute / days,
    mae_direct = mean(abs(error))
  )

# 1. `report` を見て，配車の担当者に 7 月の結果を 3 文以内で伝えてください。予測を出した時点，比べた方法，対象の日数，誤差の単位が分かるようにしましょう。8 月以降についても同じことが言えるでしょうか。

# 問 1 のコード

# 回答
#
