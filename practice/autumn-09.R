# 第 24 章　予測時点と説明変数
# 第 2 部　統計的推測と予測

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# 日別の貸出記録 ----

library(tidyverse)

bike <- readr::read_csv(file = "data/bike-day.csv", show_col_types = FALSE) |>
  rename(date = dteday) |>
  arrange(date)

bike |>
  select(date, casual, registered, cnt)

bike |>
  summarize(
    first = min(date),
    last = max(date),
    rows = n(),
    dates = n_distinct(date),
    missing_counts = sum(is.na(cnt)),
    different_totals = sum(cnt != casual + registered)
  )

# いつ何が分かるか ----

bike |>
  transmute(date, actual = cnt, from_parts = casual + registered) |>
  summarize(
    days = n(),
    exact = sum(actual == from_parts)
  )

# 前日の件数 ----

first_days <- bike |>
  select(date, cnt) |>
  slice_head(n = 4)

first_days |>
  mutate(previous = dplyr::lag(cnt))

history <- bike |>
  mutate(
    lag1 = lag(cnt),
    lag7 = lag(cnt, n = 7)
  ) |>
  select(date, workingday, cnt, lag1, lag7)

history

history |>
  summarize(
    unavailable_yesterday = sum(is.na(lag1)),
    unavailable_last_week = sum(is.na(lag7))
  )

# 基準となる予測 ----

first_week <- history |>
  filter(between(date, as.Date("2011-01-08"), as.Date("2011-01-14"))) |>
  mutate(
    error_day = lag1 - cnt,
    error_week = lag7 - cnt
  )

first_week |>
  select(date, cnt, lag1, lag7, error_day, error_week)

daily_lines <- first_week |>
  select(date, actual = cnt, previous_day = lag1, previous_week = lag7) |>
  pivot_longer(
    cols = c(actual, previous_day, previous_week),
    names_to = "series", values_to = "rentals"
  )

daily_lines |>
  filter(date == as.Date("2011-01-08"))

ggplot(daily_lines, aes(x = date, y = rentals, color = series, linetype = series)) +
  geom_line(linewidth = 0.85) +
  geom_point(size = 1.6) +
  scale_x_date(date_breaks = "1 day", date_labels = "%m/%d") +
  scale_color_manual(values = c(
    actual = "grey20", previous_day = "#116b72", previous_week = "#b85113"
  )) +
  labs(x = "Date", y = "Rentals", color = NULL, linetype = NULL) +
  theme(legend.position = "bottom")

# 行の順序と日付 ----

# 逆順の表 ----

first_days |>
  arrange(desc(date)) |>
  mutate(
    other_date = lag(date),
    other_count = lag(cnt)
  )

first_days |>
  arrange(date) |>
  mutate(previous_date = lag(date), previous = lag(cnt)) |>
  arrange(desc(date))

# 抜けた日 ----

short <- first_days |>
  filter(date != as.Date("2011-01-02")) |>
  mutate(
    previous_date = lag(date),
    previous = lag(cnt),
    gap_days = as.integer(date - previous_date)
  )
short

short |>
  mutate(previous_day = if_else(gap_days == 1L, previous, NA_real_))

short |>
  select(date, cnt) |>
  complete(date = seq(min(date), max(date), by = "day")) |>
  arrange(date) |>
  mutate(lag1 = lag(cnt))

# 日付で結ぶ ----

available <- short |>
  select(record_date = date, recorded_count = cnt)

short |>
  transmute(date, cnt, wanted_date = date - 1) |>
  left_join(
    available,
    by = join_by(wanted_date == record_date),
    relationship = "many-to-one"
  )

# どこまで先を予測するか ----

issued <- as.Date("2012-06-30")
request <- tibble(
  issued = issued,
  date = issued + 1:7
) |>
  mutate(
    horizon = as.integer(date - issued),
    yesterday = date - 1,
    last_week = date - 7,
    yesterday_known = yesterday <= issued,
    last_week_known = last_week <= issued
  )

request |>
  select(date, horizon, yesterday_known, last_week_known)

known <- bike |>
  filter(date <= issued) |>
  select(record_date = date, observed = cnt)

week_ahead <- request |>
  select(issued, date, last_week) |>
  left_join(
    known,
    by = join_by(last_week == record_date),
    relationship = "many-to-one"
  ) |>
  rename(estimate = observed)

week_ahead

week_ahead |>
  left_join(select(bike, date, actual = cnt), by = "date") |>
  mutate(error = estimate - actual)

# 演習 ----

# 1. 1 月 9 日の予測で使った二つの過去の日付を挙げ，予測値・実測値・誤差を示してください。二つのルールのうち，どちらが何件だけ実測に近かったでしょうか。

# 問 1 のコード

# 回答
#

# 2. 「抜けた日」の例で，`first_days` から除く日を 1 月 2 日から 3 日に替えて `short` を作り直します。「日付で結ぶ」の `available` も新しい `short` から作ってください。`lag()` で一つ前の行の件数を取った結果と，日付で前日の件数を調べた結果は，どの行で異なりますか。

# 問 2 のコード

# 回答
#

# 3. 2012 年 6 月 30 日の夜に，7 月 4 日の貸出件数を 1 週間前の件数で予測します。`bike` から 6 月 27 日と 7 月 4 日の 2 行を取り出し，`weekday`，`holiday`，`workingday` を並べてください。曜日が同じなら，祝日の区分も同じでしょうか。

# 問 3 のコード

# 回答
#

# 4. 6 月 30 日の夜に 7 月 1〜10 日をまとめて予測するとします。先週の同じ曜日の実測だけで予測できるのは何日分でしょうか。`request` のコードを直して，利用できない値の元の日付を示してください。

# 問 4 のコード

# 回答
#

# 過去 3 日の平均（補足） ----

moving <- bike |>
  arrange(date) |>
  mutate(
    day_1 = lag(cnt, 1),
    day_2 = lag(cnt, 2),
    day_3 = lag(cnt, 3),
    previous_three = (day_1 + day_2 + day_3) / 3
  )
moving |>
  filter(date <= as.Date("2011-01-06")) |>
  select(date, cnt, day_1, day_2, day_3, previous_three)

moving |>
  mutate(centred = (lag(cnt) + cnt + lead(cnt)) / 3) |>
  select(date, day_1, cnt, previous_three, centred)

# 一つ先の実測を隠す ----

cutoff <- as.Date("2011-01-07")
hidden <- bike |>
  filter(date <= cutoff + 2) |>
  transmute(
    date,
    known_count = if_else(date <= cutoff, cnt, NA_real_)
  ) |>
  mutate(
    previous = lag(known_count),
    previous_three = (lag(known_count, 1) + lag(known_count, 2) +
                      lag(known_count, 3)) / 3,
    centred = (lag(known_count) + known_count + lead(known_count)) / 3
  )

hidden |>
  filter(date >= cutoff) |>
  select(date, known_count, previous, previous_three, centred)

# 1. `first_week` に `moving` の `previous_three` を日付で結び，2011 年 1 月 8〜14 日の実績と，前日，前週の同じ曜日，直前 3 日間の平均による予測を並べてください。実績に最も近い方法が異なる日を二つ選び，それぞれの予測に使った日付を確かめましょう。

# 問 1 のコード

# 回答
#

# 区分別の記録（補足） ----

members <- bike |>
  select(date, casual, registered) |>
  pivot_longer(
    cols = c(casual, registered),
    names_to = "member", values_to = "rentals"
  ) |>
  arrange(date, member)

members

members |>
  mutate(previous_row = lag(rentals))

member_history <- members |>
  group_by(member) |>
  arrange(date, .by_group = TRUE) |>
  mutate(
    previous_date = lag(date),
    previous = lag(rentals)
  ) |>
  ungroup()

member_history |>
  filter(date <= as.Date("2011-01-03")) |>
  arrange(date, member)

parts_check <- member_history |>
  group_by(date) |>
  summarize(from_parts = sum(previous)) |>
  left_join(select(history, date, lag1), by = "date")

parts_check |>
  filter(is.na(from_parts) != is.na(lag1) | from_parts != lag1)

# 先に抽出するとどうなるか ----

july_first <- as.Date("2012-07-01")
july_last <- as.Date("2012-07-31")

selected_first <- bike |>
  filter(between(date, july_first, july_last)) |>
  mutate(from_july = lag(cnt)) |>
  select(date, from_july)

history |>
  filter(between(date, july_first, july_last)) |>
  left_join(selected_first, by = "date") |>
  select(date, cnt, lag1, from_july)

# 区分ごとに抜けた日 ----

# 1. `members` から 2011 年 1 月 2 日の一時利用の行だけを除きます。`member_history` と同じ手順で前日の件数を求めると，1 月 3 日の一時利用には何日の件数が入るでしょうか。次に，利用区分と日付の両方を使い，ちょうど 1 日前の記録を結んでください。登録利用の結果も比べましょう。

# 問 1 のコード

# 回答
#

# 気温を予測する（補足） ----

weather <- read_csv(file = "data/kanagawa-temperature.csv", show_col_types = FALSE) |>
  arrange(date)

weather |>
  summarize(
    first = min(date), last = max(date),
    days = n_distinct(date),
    consecutive = all(diff(date) == 1)
  )

with_past <- weather |>
  mutate(
    previous_date = lag(date),
    yesterday_yokohama = lag(yokohama_max_c),
    yesterday_ebina = lag(ebina_max_c)
  )

with_past |>
  filter(between(date, as.Date("2024-07-31"), as.Date("2024-08-02"))) |>
  select(date, previous_date, yesterday_ebina, yokohama_max_c)

# 比べるための二つの式 ----

weather_train <- with_past |>
  filter(date < as.Date("2024-08-01")) |>
  drop_na(yesterday_yokohama, yesterday_ebina)

august <- with_past |>
  filter(date >= as.Date("2024-08-01"))

same_day_fit <- lm(
  formula = ebina_max_c ~ yokohama_max_c,
  data = weather_train
)
previous_fit <- lm(
  formula = ebina_max_c ~ yesterday_yokohama + yesterday_ebina,
  data = weather_train
)

weather_check <- august |>
  transmute(
    date, previous_date,
    actual = ebina_max_c,
    using_same_day = as.numeric(predict(same_day_fit, newdata = august)),
    using_previous_day = as.numeric(predict(previous_fit, newdata = august)),
    repeat_ebina = yesterday_ebina
  )

weather_check

weather_accuracy <- weather_check |>
  pivot_longer(
    cols = c(using_same_day, using_previous_day, repeat_ebina),
    names_to = "method",
    values_to = "estimate"
  ) |>
  group_by(method) |>
  summarize(
    days = n(),
    mean_absolute_c = mean(abs(estimate - actual))
  )

weather_accuracy

# 1. 横浜の前日の記録を加えると，海老名の翌日の予測は実測に近づくでしょうか。`weather_train` を使い，`yesterday_ebina` だけを説明変数とする回帰式を作ってください。`previous_fit` と同じ 8 月の 31 日を予測し，それぞれの絶対誤差の平均を ℃ で比べましょう。

# 問 1 のコード

# 回答
#

# 目的によって表を分ける ----

night_inputs <- august |>
  transmute(
    target_date = date,
    information_through = previous_date,
    yesterday_yokohama,
    yesterday_ebina
  )

issued_estimates <- night_inputs |>
  mutate(estimate = as.numeric(predict(previous_fit, newdata = night_inputs)))

weather_outcomes <- weather |>
  transmute(target_date = date, actual = ebina_max_c)

issued_estimates |>
  left_join(weather_outcomes, by = "target_date", relationship = "one-to-one") |>
  select(information_through, target_date, estimate, actual)

# 同じ値を図で追う ----

first_ten <- weather_check |>
  filter(date <= as.Date("2024-08-10")) |>
  select(date, actual, repeat_ebina) |>
  pivot_longer(
    cols = c(actual, repeat_ebina),
    names_to = "series", values_to = "temperature"
  )

ggplot(first_ten, aes(x = date, y = temperature, color = series, shape = series)) +
  geom_line() +
  geom_point(size = 2) +
  scale_x_date(date_breaks = "2 days", date_labels = "%m/%d") +
  scale_color_manual(values = c(actual = "grey25", repeat_ebina = "#126570")) +
  labs(x = "Day being predicted", y = "Daily maximum (°C)", color = NULL, shape = NULL) +
  theme(legend.position = "bottom")

# 予報の発表時刻（補足） ----

bulletins <- tibble(
  target_date = as.Date(c(
    "2024-08-01", "2024-08-01", "2024-08-01",
    "2024-08-02", "2024-08-02", "2024-08-03"
  )),
  issued_at = as.POSIXct(c(
    "2024-07-31 12:00", "2024-07-31 19:00", "2024-07-31 21:00",
    "2024-08-01 07:00", "2024-08-01 21:00", "2024-08-03 07:00"
  ), tz = "Asia/Tokyo"),
  forecast_c = c(34, 33, 31, 34, 32.5, 33)
)

cutoffs <- tibble(
  target_date = as.Date("2024-08-01") + 0:2,
  deadline = as.POSIXct(c(
    "2024-07-31 20:00", "2024-08-01 20:00", "2024-08-02 20:00"
  ), tz = "Asia/Tokyo")
)
bulletins
cutoffs

bulletins |>
  filter(
    target_date == as.Date("2024-08-01"),
    issued_at <= as.POSIXct("2024-07-31 20:00", tz = "Asia/Tokyo")
  ) |>
  arrange(desc(issued_at)) |>
  slice_head(n = 1)

as_of_deadline <- cutoffs |>
  left_join(
    bulletins,
    by = join_by(target_date, closest(deadline >= issued_at)),
    relationship = "many-to-one"
  )
as_of_deadline

latest <- bulletins |>
  group_by(target_date) |>
  slice_max(issued_at, n = 1, with_ties = FALSE) |>
  ungroup() |>
  transmute(target_date, latest_time = issued_at, latest_c = forecast_c)

as_of_deadline |>
  left_join(latest, by = "target_date") |>
  select(target_date, forecast_c, latest_c)

# 時刻の重複 ----

bulletins |>
  count(target_date, issued_at, name = "versions") |>
  filter(versions > 1)

# 締切を変えた予測 ----

# 1. `cutoffs` の締切を前夜 18 時に替え，`as_of_deadline` を作り直してください。22 時を締切とした場合も試します。8 月 1〜3 日の各日について使える予報を並べると，締切を遅らせて値が変わったのはどの日でしょうか。使える予報がなかった日も確かめてください。

# 問 1 のコード

# 回答
#

# 2. 駅の乗客数，学食の販売食数，荷物の配達個数から一つ選びましょう。その日の合計が確定する 2 時間前に，一日の合計を知らせるよう頼まれました。3 日分の表を作り，曜日，前日の合計，締切時点の途中集計，最終的な合計を記入してください。締切までに分かる列と，予測の答え合わせに使う列はどれでしょうか。

# 問 2 のコード

# 回答
#
