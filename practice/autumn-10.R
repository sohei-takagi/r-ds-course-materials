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
round(coef(fit), 3)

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

# 2. 回帰の絶対誤差が大きい順に 3 日を取り出し，図の中で探してください。同じ日付について前日の件数を使う方法も大きく外れていますか。

# 問 2 のコード

# 回答
#

# 3. 前日の件数を使う方法より回帰が実測に近かった日を数えてください。勝った日が多いことと，MAE が小さいことは同じでしょうか。外れが大きい日を一つ取り上げて説明してください。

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

# 曜日による違い（補足） ----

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

# 予測が外れた日の比較（補足） ----

# 1. 絶対誤差が 1,000 件を超えた日（`abs(error) > 1000`）を，大きく外れた日とします。4 方法についてその日数を求め，どの方法のどの日に限られたかを調べてください。基準を 500 件に変えると順位は変わりますか。

# 問 1 のコード

# 回答
#

# 2. 欠けた日を 7 月 22 日から 25 日に替え，予測がそろった日だけの MAE と，前日で補った MAE を求めてください。予測が欠けたのはどちらも 1 日です。MAE が変わる理由を，それぞれの日の貸出件数から説明しましょう。

# 問 2 のコード

# 回答
#

# 3. 見込みが実績より 1 件少ないと困る度合いを 2，多いときは 1 として，1 日の損失を `if_else(error < 0, -2 * error, error)` で計算します。31 日で平均したときの順位を求め，MAE の順位と比較してください。この重みは架空の条件です。実際に決めるには誰にどのようなことを尋ねたいですか。

# 問 3 のコード

# 回答
#

# 4. 7 月の結果を 3 文以内で報告してください。予測する時点，比較方法，対象の日数と単位を含め，まだ確かめていない月の成績まで言い切らないようにします。

# 問 4 のコード

# 回答
#

# 一時利用と登録利用（補足） ----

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

# 必要な個数を決める（補足） ----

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
  mutate(mae_rentals = round(mae_rentals, 1)) |>
  select(method, days, mae_rentals, days_short, large_errors)

# 手計算で読み直す ----

check_dates <- as.Date(c("2012-07-01", "2012-07-02", "2012-07-03", "2012-07-22"))

four_days <- daily_errors |>
  filter(date %in% check_dates, method %in% c("previous_day", "regression")) |>
  select(date, method, actual, estimate, error, absolute_error) |>
  arrange(method, date)

four_days |>
  mutate(across(c(estimate, error, absolute_error), function(x) round(x, 1)))

four_days |>
  group_by(method) |>
  summarize(
    days = n(),
    total_absolute = sum(absolute_error),
    mae_from_sum = total_absolute / days,
    mae_direct = mean(abs(error))
  )

# 評価と使い道（補足） ----

# 1. `part_errors` から，二つの区分の誤差の符号が同じ日をすべて取り出してください。その日の `absolute_total` と `separate_total` を比較し，符号が違う日との違いを図で説明してください。

# 問 1 のコード

# 回答
#

# 2. `by_member` について，7 月の最初の 15 日と残りの 16 日を分けて MAE を求めてください。件数の大きい区分と，利用規模に対する誤差の大きい区分はどちらでしょう。各区間に何日分の記録があるかも添えます。

# 問 2 のコード

# 回答
#

# 3. 売店の例で，不足の重みを変えずに「余りのうち半分は翌日にも使える」と仮定します。日々の細かな在庫を追う場合と，余りの損失を単純に半分とみなす場合では，集めておきたい列はどう違いますか。まず単純な場合を計算してみましょう。

# 問 3 のコード

# 回答
#

# 4. 「レジの記録では全数売れたから，仕入れはちょうどよかった」という説明について，`receipts` から反例になる日を探しましょう。欲しかった数を観測していない店で何が言えて何が言えないか，表の 1 行と結び付けて説明してください。

# 問 4 のコード

# 回答
#
