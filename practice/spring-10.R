# 第 10 章　時系列の可視化
# 第 1 部　データの整理と可視化

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# 月別データ ----

library(tidyverse)
start(co2)
end(co2)
frequency(co2)

head(co2, 12)

dates <- seq(from = as.Date("1959-01-01"), by = "month", length.out = length(co2))
carbon <- tibble(date = dates, ppm = as.numeric(co2))
as.data.frame(head(carbon))

# 季節変動 ----

first_two_years <- carbon |>
  filter(date < as.Date("1961-01-01"))

ggplot(first_two_years, aes(x = date, y = ppm)) +
  geom_line(color = "#276778") +
  geom_point(size = 1.7) +
  scale_x_date(
    breaks = seq(as.Date("1959-01-01"), as.Date("1960-12-01"), by = "3 months"),
    date_labels = "%Y-%m"
  ) +
  labs(x = "Month", y = "CO2 (ppm)")

may_1959 <- carbon$ppm[carbon$date == as.Date("1959-05-01")]
oct_1959 <- carbon$ppm[carbon$date == as.Date("1959-10-01")]
may_1960 <- carbon$ppm[carbon$date == as.Date("1960-05-01")]
c(may_to_october = oct_1959 - may_1959, may_to_may = may_1960 - may_1959)

# 前月差と前年同月差 ----

carbon |>
  slice_head(n = 4) |>
  mutate(previous_ppm = lag(ppm)) |>
  as.data.frame()

calendar <- seq(min(carbon$date), max(carbon$date), by = "month")
identical(carbon$date, calendar)

changes <- carbon |>
  mutate(
    previous = lag(ppm),
    last_year = lag(ppm, 12),
    month_change = ppm - previous,
    year_change = ppm - last_year
  )
two_decimals <- function(x) sprintf("%.2f", x)
changes |>
  filter(date == as.Date("1960-05-01")) |>
  mutate(across(-date, two_decimals))

# 前月比と増減率 ----

changes |>
  filter(date == as.Date("1960-05-01")) |>
  transmute(
    date,
    previous,
    ppm,
    index_pct = 100 * ppm / previous,
    growth_pct = 100 * (ppm - previous) / previous
  ) |>
  mutate(across(-date, two_decimals))

# 欠損値と補間 ----

early_1964 <- carbon |>
  filter(date >= as.Date("1964-01-01"), date <= as.Date("1964-05-01")) |>
  mutate(interpolated = date > as.Date("1964-01-01") & date < as.Date("1964-05-01"))
as.data.frame(early_1964)
sum(is.na(early_1964$ppm))

ggplot(early_1964, aes(x = date, y = ppm)) +
  geom_line(color = "grey55") +
  geom_point(aes(shape = interpolated), size = 3) +
  scale_shape_manual(values = c("FALSE" = 16, "TRUE" = 1),
                     labels = c("Endpoint", "Interpolated"), name = NULL) +
  scale_x_date(date_breaks = "1 month", date_labels = "%m") +
  labs(x = "Month in 1964", y = "CO2 (ppm)") +
  theme(legend.position = "bottom")

# 記録がない月の追加 ----

endpoints <- early_1964 |>
  filter(!interpolated) |>
  select(date, ppm)
five_months <- tibble(date = seq(as.Date("1964-01-01"),
                                 as.Date("1964-05-01"), by = "month"))
left_join(five_months, endpoints, by = "date", relationship = "one-to-one") |>
  mutate(previous = lag(ppm))

# 長期の変化 ----

ggplot(carbon, aes(x = date, y = ppm)) +
  geom_line(color = "#276778", linewidth = 0.55) +
  labs(x = "Year", y = "CO2 (ppm)")

annual <- carbon |>
  mutate(year = year(date)) |>
  group_by(year) |>
  summarize(
    months = n(),
    mean_ppm = mean(ppm),
    low_ppm = min(ppm),
    high_ppm = max(ppm)
  )
annual |>
  filter(year %in% c(1959, 1964, 1997)) |>
  mutate(across(ends_with("_ppm"), two_decimals))

ggplot(annual, aes(x = year, y = mean_ppm)) +
  geom_linerange(aes(ymin = low_ppm, ymax = high_ppm), color = "grey65") +
  geom_point(color = "#276778", size = 1.6) +
  labs(x = "Year", y = "CO2 (ppm)")

# 演習 ----

# 1. 1959 年 5 月から 6 月までの濃度の差と増減率を求めます。どちらの月の濃度を分母にしたか，単位と一緒に示してください。

# 問 1 のコード

# 回答
#

# 2. 1959 年と 1997 年で 1 月どうし，10 月どうしを比べ，濃度の差を求めます。別の季節を比べたときに入る違いは，どの図を使うと説明しやすいでしょうか。

# 問 2 のコード

# 回答
#

# 3. 1964 年の濃度の平均を，全 12 か月で求めた場合と，補間した月を除いた 9 か月で求めた場合とで比べましょう。どの月が抜けているかを確かめ，他の年の 12 か月分の平均と比べるときの注意点を説明してください。

# 問 3 のコード

# 回答
#

# 日ごとの気温と移動平均（発展） ----

# 並びと間隔 ----

weather <- read_csv(file = "data/kanagawa-temperature.csv", show_col_types = FALSE) |>
  arrange(date)
weather |>
  summarize(
    first = min(date),
    last = max(date),
    rows = n(),
    days = n_distinct(date)
  )

weather |>
  mutate(gap_days = as.integer(date - lag(date))) |>
  filter(!is.na(gap_days)) |>
  count(gap_days)

week_one <- weather |>
  slice_head(n = 7) |>
  select(date, yokohama_max_c)
week_one

mean(week_one$yokohama_max_c[1:3])
mean(week_one$yokohama_max_c[2:4])

# 窓の位置 ----

weekly <- weather |>
  mutate(
    trailing_3 = (lag(yokohama_max_c, n = 2) + lag(yokohama_max_c) + yokohama_max_c) / 3,
    centred_3 = (lag(yokohama_max_c) + yokohama_max_c + lead(yokohama_max_c)) / 3
  )
weekly |>
  select(date, yokohama_max_c, trailing_3, centred_3) |>
  slice_head(n = 5) |>
  mutate(across(c(trailing_3, centred_3), two_decimals))

weekly |>
  summarize(
    no_trailing = sum(is.na(trailing_3)),
    no_centred = sum(is.na(centred_3))
  )

# 7 日間の移動平均 ----

weekly <- weekly |>
  mutate(trailing_7 = as.numeric(stats::filter(yokohama_max_c, rep(1 / 7, 7),
                                              sides = 1)))
weekly |>
  select(date, yokohama_max_c, trailing_7)

c(from_daily_values = mean(week_one$yokohama_max_c),
  first_complete_window = weekly$trailing_7[7])

ggplot(weekly, aes(x = date)) +
  geom_line(aes(y = yokohama_max_c), color = "grey65", linewidth = 0.55) +
  geom_line(
    data = filter(weekly, !is.na(trailing_7)),
    mapping = aes(y = trailing_7),
    color = "#175C72", linewidth = 1
  ) +
  scale_x_date(
    breaks = seq(as.Date("2024-06-01"), as.Date("2024-08-31"), by = "2 weeks"),
    date_labels = "%m/%d"
  ) +
  labs(x = "Date in 2024", y = "Daily maximum (°C)")

weekly |>
  slice_max(yokohama_max_c, n = 1, with_ties = TRUE) |>
  select(date, yokohama_max_c, trailing_7)
weekly |>
  filter(!is.na(trailing_7)) |>
  slice_max(trailing_7, n = 1, with_ties = TRUE) |>
  select(date, yokohama_max_c, trailing_7)

# 移動平均に使う日 ----

# 1. 6 月 10 日の `trailing_3` と `centred_3` が使う日付をそれぞれ書き出し，元の 3 行の平均と照合してください。6 月 10 日の夜に計算できるのはどちらでしょうか。

# 問 1 のコード

# 回答
#

# 2. 直近 7 日平均を，`sides = 2` の中央 7 日平均に変更します。平均が付かない日を両端で数え，端の値を 0 で埋めたら，夏の図の形がどう変わるか説明します。

# 問 2 のコード

# 回答
#

# 3. 横浜と海老名の 2 地点について直近 7 日の平均を比較するなら，海老名の 6 月 20 日の資料区分をどう扱いますか。採用した場合と，その日の気温を欠損値として扱った場合で，6 月 20〜26 日のどの平均に影響が出るか確かめましょう。

# 問 3 のコード

# 回答
#

# 月の重み（補足） ----

weather <- read_csv(file = "data/kanagawa-temperature.csv", show_col_types = FALSE)
monthly_temp <- weather |>
  mutate(month = month(date)) |>
  group_by(month) |>
  summarize(days = n(), mean_c = mean(yokohama_max_c))
monthly_temp

c(equal_months = mean(monthly_temp$mean_c),
  equal_days = weighted.mean(monthly_temp$mean_c, monthly_temp$days),
  from_raw_days = mean(weather$yokohama_max_c))

# 気温の前月比 ----

celsius <- c(20, 25)
fahrenheit <- celsius * 9 / 5 + 32
c(ratio_in_celsius = celsius[2] / celsius[1],
  ratio_in_fahrenheit = fahrenheit[2] / fahrenheit[1])

# 月ごとの比較 ----

# 1. 気温について，月ごとの最高値を 3 か月で平均した量と，日最高気温を 92 日で平均した量を計算してください。どの期間から何個の数を取り出したかを，それぞれ説明します。

# 問 1 のコード

# 回答
#

# 2. `co2` に戻りましょう。最初の 24 か月を描いた折れ線，39 年分を通して描いた折れ線，年ごとの平均を点で示した図があります。季節変動と長期的な濃度の上昇を説明するには，どの図を使いますか。二つ選び，それぞれに期間と単位が分かる図注を付けてください。

# 問 2 のコード

# 回答
#

# 季節ごとの基準（発展） ----

# 華氏から摂氏へ ----

nottingham <- tibble(
  date = seq(as.Date("1920-01-01"), by = "month", length.out = length(nottem)),
  fahrenheit = as.numeric(nottem)
) |>
  mutate(
    year = year(date),
    month = month(date),
    celsius = (fahrenheit - 32) * 5 / 9
  )
nottingham |>
  select(date, fahrenheit, celsius)

nottingham |>
  slice_max(celsius, n = 3, with_ties = TRUE) |>
  select(date, fahrenheit, celsius)

# 月別の平均からの差 ----

month_reference <- nottingham |>
  group_by(month) |>
  summarize(years = n(), reference_c = mean(celsius))
month_reference

departures <- nottingham |>
  left_join(month_reference, by = "month", relationship = "many-to-one") |>
  mutate(departure_c = celsius - reference_c)
departures |>
  filter(year == 1920, month %in% c(1, 7)) |>
  select(date, celsius, reference_c, departure_c)

departures |>
  slice_max(departure_c, n = 3, with_ties = TRUE) |>
  select(date, celsius, reference_c, departure_c)

# 1 年を重ねて描く ----

ggplot(nottingham, aes(x = month, y = celsius)) +
  geom_line(aes(group = year), color = "grey58", alpha = 0.5) +
  geom_line(
    data = month_reference,
    mapping = aes(y = reference_c),
    color = "#1D6278", linewidth = 1.2
  ) +
  scale_x_continuous(breaks = 1:12) +
  labs(x = "Month", y = "Monthly mean (°C)")

# 月を格子に並べる ----

ggplot(departures, aes(x = month, y = year, fill = departure_c)) +
  geom_tile(color = "white", linewidth = 0.13) +
  scale_x_continuous(breaks = 1:12, expand = expansion(mult = 0)) +
  scale_y_continuous(breaks = seq(1920, 1939, by = 2), expand = expansion(mult = 0)) +
  scale_fill_gradient2(
    low = "#236B86", mid = "white", high = "#AC4826",
    midpoint = 0, name = "Difference (°C)"
  ) +
  labs(x = "Month", y = "Year") +
  theme(legend.position = "bottom")

departures |>
  group_by(month) |>
  summarize(observations = n(), mean_departure = round(mean(departure_c), digits = 8))

# 基準期間を替える ----

reference_1920s <- nottingham |>
  filter(year < 1930) |>
  group_by(month) |>
  summarize(reference_1920s_c = mean(celsius))
later <- nottingham |>
  filter(year >= 1930) |>
  left_join(reference_1920s, by = "month", relationship = "many-to-one") |>
  mutate(difference_c = celsius - reference_1920s_c)
later |>
  group_by(month) |>
  summarize(mean_change = round(mean(difference_c), digits = 2))

# 基準を変えた比較 ----

# 1. 2 月の `reference_c` を使って，気温が最も低かった 2 月の年月と平均との差を求めます。全 240 か月で最も低い月と同じでしょうか。

# 問 1 のコード

# 回答
#

# 2. 華氏のまま月平均との差を計算し，摂氏で求めた差と比較してください。個々の温度を換算するときには 32 を引き，差を換算するときには 32 を引かずに済む理由を，二つの式の引き算で示します。

# 問 2 のコード

# 回答
#

# 3. `aes()` の `fill = departure_c` を `fill = celsius` に替え，凡例の見出しも `"Monthly mean (°C)"` に替えてください。月平均気温を表すときも，0 ℃ を境に色を変えるのがよいでしょうか。季節による気温の違いと，例年の同じ月からのずれは，それぞれどちらの図で読み取りやすいか比べましょう。

# 問 3 のコード

# 回答
#

# 4. マウナロアの `co2` に戻り，1959〜1968 年の各月の平均を基準に，1990 年代の各月の差を描いてください。長期的な変化を含む系列では，どの期間を基準としたかが特に大切になる理由を説明します。

# 問 4 のコード

# 回答
#

# 間隔のそろわない記録（発展） ----

# 時刻と観察区間 ----

room <- tibble(
  time = as.POSIXct(c("2024-06-03 10:00", "2024-06-03 10:05",
                      "2024-06-03 10:55"), tz = "Asia/Tokyo"),
  people = c(2, 12, 2)
)
end_time <- as.POSIXct("2024-06-03 11:00", tz = "Asia/Tokyo")
room

intervals <- room |>
  arrange(time) |>
  mutate(
    until = lead(time, default = end_time),
    minutes = as.numeric(difftime(until, time, units = "mins"))
  )
intervals

# 階段状の線 ----

room_path <- bind_rows(room, tibble(time = end_time, people = last(room$people)))
time_scale <- scale_x_datetime(
  breaks = seq(room$time[1], end_time, by = "15 mins"),
  date_labels = "%H:%M", timezone = "Asia/Tokyo"
)

ggplot(room_path, aes(x = time, y = people)) +
  geom_step(direction = "hv", linewidth = 0.9, color = "#236778") +
  geom_point(data = room, size = 2.4, color = "#234951") +
  time_scale +
  scale_y_continuous(limits = c(0, 14), breaks = c(0, 2, 6, 10, 12)) +
  labs(x = "Local time", y = "People in the room")

# 時間を重みにした平均 ----

intervals |>
  summarize(
    records = n(), total_minutes = sum(minutes), person_minutes = sum(people * minutes),
    mean_per_record = mean(people), mean_per_minute = person_minutes / total_minutes
  )

intervals |>
  group_by(people) |>
  summarize(records = n(), minutes_in_room = sum(minutes)) |>
  mutate(
    record_share = records / sum(records),
    duration_share = minutes_in_room / sum(minutes_in_room)
  )

# 分ごとの表 ----

minute_grid <- tibble(
  minute = seq(room$time[1], end_time - 60, by = "1 min")
)
minute_counts <- minute_grid |>
  left_join(room, by = join_by(closest(minute >= time)))
minute_counts |>
  filter(format(minute, "%H:%M", tz = "Asia/Tokyo") %in%
           c("10:04", "10:05", "10:54", "10:55"))

minute_counts |>
  summarize(
    minutes = n(),
    mean_people = mean(people),
    crowded_minutes = sum(people >= 10)
  )

# 観察の開始時刻 ----

from <- as.POSIXct("2024-06-03 10:10", tz = "Asia/Tokyo")
to <- as.POSIXct("2024-06-03 10:50", tz = "Asia/Tokyo")
room |>
  filter(time >= from, time < to)

clipped <- intervals |>
  mutate(start_inside = pmax(time, from), end_inside = pmin(until, to)) |>
  filter(start_inside < end_inside) |>
  mutate(minutes_inside = as.numeric(difftime(end_inside, start_inside,
                                               units = "mins")))
clipped |>
  select(start_inside, end_inside, people, minutes_inside)

# 同じ値の追記 ----

extra_reading <- tibble(
  time = as.POSIXct("2024-06-03 10:30", tz = "Asia/Tokyo"),
  people = 12
)
with_extra <- bind_rows(room, extra_reading) |>
  arrange(time) |>
  mutate(
    until = lead(time, default = end_time),
    minutes = as.numeric(difftime(until, time, units = "mins"))
  )
with_extra |>
  summarize(
    record_mean = mean(people),
    duration_mean = weighted.mean(people, minutes)
  )

# 人数と滞在時間 ----

# 1. 10 時 50 分から 11 時 00 分までに，何人が何分間いたかを手で書いてください。`from` と `to` を変え，区間を切り取る計算で確かめます。

# 問 1 のコード

# 回答
#

# 2. 「定員 10 人を超えた時間は 83.3 %」という文について，基準を `> 10` としたのか `>= 10` としたのかを確認し，どの状態の人数を 10 人に変えると両者の答えが分かれるか試してください。

# 問 2 のコード

# 回答
#

# 3. 終了時刻を 11 時 15 分に延ばした場合，計算に必要になる仮定を一つ挙げましょう。11 時以降も記録機器が動いていた場合と，11 時に電源を切った場合を区別します。

# 問 3 のコード

# 回答
#

# 4. 毎時の乗客数，駅を通った人の累計，1 時間に駅を通った人数について，それぞれを線で結ぶときの解釈を述べてください。ある時刻の状態，そこまでの累積，区間内の件数の違いに注目します。

# 問 4 のコード

# 回答
#

# 駅の月別乗車人員（発展） ----

# 月合計と 1 日平均 ----

station <- read_csv(file = "data/mitsuzawa-boardings.csv", show_col_types = FALSE)
station

station <- station |>
  mutate(
    year = year(date),
    month = month(date),
    days = days_in_month(date),
    per_day = boardings / days
  )
station |>
  filter(year == 2024, month %in% c(2, 3)) |>
  select(date, boardings, days, per_day)

station_changes <- station |>
  arrange(date) |>
  mutate(
    change_month = boardings - lag(boardings),
    change_day = per_day - lag(per_day)
  )
station_changes |>
  filter(change_month > 0, change_day < 0) |>
  select(date, change_month, change_day)

# 暦年の合計 ----

station_years <- station |>
  group_by(year) |>
  summarize(
    months = n(),
    days = sum(days),
    year_total = sum(boardings),
    low_month = min(boardings),
    high_month = max(boardings)
  )
station_years

station |>
  filter(year == 2024) |>
  summarize(
    equal_months = mean(per_day),
    equal_days = sum(boardings) / sum(days),
    weighted = weighted.mean(x = per_day, w = days)
  ) |>
  mutate(across(everything(), ~ round(.x, digits = 1)))

# 同じ月の比較 ----

two_years <- station |>
  filter(year %in% c(2024, 2025)) |>
  mutate(series = as.character(year))

ggplot(two_years, aes(x = month, y = boardings, color = series, shape = series)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2.2) +
  scale_x_continuous(breaks = 1:12) +
  scale_y_continuous(labels = scales::label_comma()) +
  scale_color_manual(values = c("2024" = "#236778", "2025" = "#A45525")) +
  labs(x = "Month", y = "Monthly boardings", color = "Year", shape = "Year")

station_index <- two_years |>
  group_by(year) |>
  mutate(index = 100 * boardings / mean(boardings)) |>
  ungroup()
station_index |>
  filter(month %in% c(2, 5, 6)) |>
  select(year, month, boardings, index)

ggplot(station_index, aes(x = month, y = index, color = series, shape = series)) +
  geom_hline(yintercept = 100, linetype = "dashed", color = "grey50") +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2.2) +
  scale_x_continuous(breaks = 1:12) +
  scale_color_manual(values = c("2024" = "#236778", "2025" = "#A45525")) +
  labs(x = "Month", y = "Monthly average = 100", color = "Year", shape = "Year")

# 年度別の集計 ----

fiscal_months <- station |>
  mutate(fiscal_year = if_else(month >= 4, year, year - 1))
fiscal_months |>
  filter(date >= as.Date("2025-02-01"), date <= as.Date("2025-05-01")) |>
  select(date, fiscal_year, boardings)

station_fiscal <- fiscal_months |>
  group_by(fiscal_year) |>
  summarize(
    first_month = min(date),
    last_month = max(date),
    months = n(),
    total = sum(boardings)
  )
station_fiscal

# 月合計と年度合計 ----

# 1. 2024 年 2 月から 3 月への変化を，月合計と 1 日平均のそれぞれについて増加率で表してください。基準になる月と単位を添え，二つの増加率の符号が違う理由を説明しましょう。

# 問 1 のコード

# 回答
#

# 2. 2024 年の合計から 2024 年度の合計を求めるには，どの 3 か月分を引き，どの 3 か月分を足せばよいでしょうか。元の 36 行から必要な乗車人員を取り出し，市の年度別の表と照合してください。

# 問 2 のコード

# 回答
#

# 3. 2024 年について，月合計が最大の月と，1 日平均が最大の月をそれぞれ求め，人数と日数を示してください。先ほどの図の縦軸を `per_day` に替えて，比べたい月がどこにあるか確かめましょう。

# 問 3 のコード

# 回答
#

# 4. 2025 年 1 月末の時点で，その年の月平均を 100 とする 1 月の指数は求められるでしょうか。過去のデータだけを使って前の年の同じ月と比較する場合は，どの 2 か月の記録があれば計算できますか。

# 問 4 のコード

# 回答
#
