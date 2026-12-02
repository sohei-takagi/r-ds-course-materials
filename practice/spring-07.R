# 第 7 章　データの整然化
# 第 1 部　データの整理と可視化

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# 整然データ ----

# 地点を行に並べた表 ----

library(tidyverse)
wide <- tribble(
  ~station,   ~m04, ~m05, ~m06, ~m07,
  "Yokohama", 14.5, 18.8, 21.8, 25.6,
  "Sapporo",   7.3, 13.0, 17.0, 21.1
)
wide

names(wide)
wide |>
  filter(station == "Yokohama") |>
  select(station, m06)

# 2 か月だけの表 ----

two_months <- wide |>
  select(station, m04, m05)
two_months

# 横長から縦長へ ----

# `pivot_longer()` ----

two_long <- two_months |>
  pivot_longer(
    cols = c(m04, m05),
    names_to = "month_label",
    values_to = "temp_c"
  )
two_long

two_months |>
  filter(station == "Sapporo") |>
  select(m05)
two_long |>
  filter(station == "Sapporo", month_label == "m05") |>
  select(temp_c)

# 同じ種類の列を選ぶ ----

wide |>
  select(starts_with("m"))

long_labels <- wide |>
  pivot_longer(
    cols = starts_with("m"),
    names_to = "month_label",
    values_to = "temp_c"
  )
long_labels

long_labels |>
  count(station)
long_labels |>
  count(month_label)

long_labels |>
  count(station, month_label)

wrong_months <- long_labels |>
  mutate(
    month_label = case_when(
      station == "Yokohama" & month_label == "m06" ~ "m05",
      station == "Sapporo" & month_label == "m05" ~ "m06",
      .default = month_label
    )
  )

wrong_months |>
  count(month_label)

wrong_months |>
  count(station, month_label) |>
  complete(station, month_label, fill = list(n = 0L)) |>
  filter(n != 1)

# 月を数値にする ----

labels <- c("m04", "m05", "m06", "m07")
sub("^m", "", labels)
as.integer(sub("^m", "", labels))

weather <- long_labels |>
  mutate(month = as.integer(sub("^m", "", month_label))) |>
  select(station, month, temp_c)
weather

weather_direct <- wide |>
  pivot_longer(
    cols = starts_with("m"),
    names_to = "month",
    names_prefix = "m",
    names_transform = list(month = as.integer),
    values_to = "temp_c"
  )
identical(weather, weather_direct)

# 地点別の推移 ----

# 月を横軸に取る ----

station_plot <- ggplot(
  weather,
  aes(x = month, y = temp_c, color = station, shape = station)
) +
  scale_color_manual(values = c(Sapporo = "#286786", Yokohama = "#9b492c")) +
  scale_x_continuous(breaks = 4:7) +
  labs(
    x = "Month",
    y = "Mean temperature (°C)",
    color = "Station",
    shape = "Station"
  )
station_plot + geom_point(size = 3)

station_plot +
  geom_line(aes(group = station), linewidth = 0.8) +
  geom_point(size = 3)

# `pivot_wider()` ----

by_month <- weather |>
  pivot_wider(
    id_cols = month,
    names_from = station,
    values_from = temp_c
  )
by_month

gaps <- by_month |>
  mutate(gap_c = Yokohama - Sapporo)
gaps

gaps |>
  summarize(
    change_yokohama = Yokohama[month == 7] - Yokohama[month == 4],
    change_sapporo = Sapporo[month == 7] - Sapporo[month == 4],
    change_gap = gap_c[month == 7] - gap_c[month == 4]
  )

# 元の配置に戻す ----

recovered <- long_labels |>
  pivot_wider(
    id_cols = station,
    names_from = month_label,
    values_from = temp_c
  )
recovered
identical(wide, recovered)

# 欠損値を含む表（補足） ----

# 空欄のある例 ----

library_wide <- tibble(
  desk = c("North", "South"),
  day1 = c(12L, 7L),
  day2 = c(0L, NA_integer_),
  day3 = c(9L, 5L)
)
library_wide

library_long <- library_wide |>
  pivot_longer(
    cols = starts_with("day"),
    names_to = "day",
    names_prefix = "day",
    names_transform = list(day = as.integer),
    values_to = "loans"
  )
library_long |>
  filter(day == 2)

# 値のない行 ----

with_missing <- library_long |>
  count(desk)
without_missing <- library_long |>
  filter(!is.na(loans)) |>
  count(desk)
with_missing
without_missing

library_long |>
  group_by(desk) |>
  summarize(
    scheduled = n(),
    reported = sum(!is.na(loans)),
    known_loans = sum(loans, na.rm = TRUE)
  )

# 配置の選択 ----

# 1. 北窓口の 3 日間の貸出件数を日順に並べます。

# 問 1 のコード

# 回答
#

# 2. 報告された件数が 7 件以上だった「窓口と日」の組をすべて選びます。`loans >= 7` を一度書けば済む配置はどちらでしょう。

# 問 2 のコード

# 回答
#

# 3. 1 日ごとに，北と南の両方の件数が分かった日だけの合計を作ります。2 日目の合計を 0 件と書いてよいですか。

# 問 3 のコード

# 回答
#

library_long |>
  group_by(day) |>
  summarize(
    desks = n(),
    reported = sum(!is.na(loans)),
    total = sum(loans)
  )

# 演習 ----

# セルの行き先 ----

# 1. 横浜の 7 月の 25.6 ℃ を，`wide`，`weather`，`by_month` の三つの表から取り出してください。それぞれ「どの行，どの列」で選べるかを先に書き出します。

# 問 1 のコード

# 回答
#

# 2. `weather` を `arrange(month, station)` で並べ替えます。`Sapporo` の 6 月の値を並べ替えの前後で照合してください。行番号と，地点・月の組のどちらを頼りにすると同じ値を見つけられるでしょう。

# 問 2 のコード

# 回答
#

# 3. `data/library-loans.csv` を読み込み，17 館の 3 年分（2022〜2024 年度）の貸出総数を，館名・年度・貸出冊数の 3 列に並べ直してください。1 館の 1 年度分を 1 行にすると何行になるでしょうか。できた表から好きな館の 1 年度分を選び，年報の「ウ 貸出冊数」と照合しましょう。横浜市立図書館年報の利用統計（冊子 13 ページ）
# https://www.city.yokohama.lg.jp/kurashi/kyodo-manabi/library/unei/Annual-report/nenpou2025.files/0195_20250707.pdf#page=2

# 問 3 のコード

# 回答
#

# 気温と降水量（補足） ----

measurements <- tibble(
  station = rep(c("Yokohama", "Sapporo"), each = 4),
  month = rep(c(4, 4, 5, 5), 2),
  measure = rep(c("temp_c", "rain_mm"), 4),
  value = c(14.5, 143.1, 18.8, 152.6, 7.3, 54.6, 13.0, 55.5)
)
measurements

climate <- measurements |>
  pivot_wider(
    id_cols = c(station, month),
    names_from = measure,
    values_from = value
  )
climate

# 図書館の年度別貸出（補足） ----

loans <- read_csv(file = "data/library-loans.csv", show_col_types = FALSE)
names(loans)
loans

# 3 年分の総数 ----

annual_wide <- loans |>
  select(library, starts_with("total_"))
annual_wide

annual_long <- annual_wide |>
  pivot_longer(
    cols = starts_with("total_"),
    names_to = "fiscal_year",
    names_prefix = "total_",
    names_transform = list(fiscal_year = as.integer),
    values_to = "loan_count"
  )
annual_long |>
  filter(library == "鶴見") |>
  arrange(fiscal_year)

annual_long |>
  count(fiscal_year)
annual_long |>
  count(library, fiscal_year) |>
  filter(n != 1)

annual_long |>
  group_by(fiscal_year) |>
  summarize(libraries = n(), loans = sum(loan_count)) |>
  arrange(fiscal_year)

# 年度が限られた内訳 ----

trial <- loans |>
  filter(library == "鶴見") |>
  pivot_longer(
    cols = starts_with("total_"),
    names_to = "label",
    values_to = "loan_count"
  )
trial

# 1. 実際に `sum(trial$general_2024)` を計算し，元表の鶴見の一般書 213,408 冊と比べます。何倍になるかを，`pivot_longer()` が作った行数で説明してください。

# 問 1 のコード

# 回答
#

# 2. 保土ケ谷図書館の 2024 年度について，一般書と児童書の冊数を足し，総数と照合してください。2023 年度の内訳も，この表から確かめられるでしょうか。

# 問 2 のコード

# 回答
#

# 3. 17 館について，2023 年度から 2024 年度への増減を表にします。`annual_long` から始め，`pivot_wider()` で「1 行 1 館，年度は列」を作ります。元の `annual_wide` からなら一度の引き算で済むこととも照合してください。

# 問 3 のコード

# 回答
#

loan_changes <- annual_long |>
  pivot_wider(
    id_cols = library,
    names_from = fiscal_year,
    names_prefix = "fy_",
    values_from = loan_count
  ) |>
  mutate(change = fy_2024 - fy_2023)
loan_changes |>
  select(library, fy_2023, fy_2024, change) |>
  arrange(desc(change)) |>
  head(3)

# 指標と月が入った列名（補足） ----

climate_wide <- tibble(
  station = c("Yokohama", "Sapporo"),
  temp_m04 = c(14.5, 7.3), rain_m04 = c(143.1, 54.6),
  temp_m05 = c(18.8, 13.0), rain_m05 = c(152.6, 55.5)
)
climate_wide

climate_cells <- climate_wide |>
  pivot_longer(
    cols = -station,
    names_to = c("measure", "month_label"),
    names_sep = "_",
    values_to = "reading"
  )
climate_cells

climate_cells |>
  filter(station == "Yokohama", month_label == "m04")

climate_pair <- climate_cells |>
  pivot_wider(
    id_cols = c(station, month_label),
    names_from = measure,
    values_from = reading
  ) |>
  rename(temp_c = temp, rain_mm = rain)
climate_pair

# 一度の整形で指標を分ける ----

climate_direct <- climate_wide |>
  pivot_longer(
    cols = -station,
    names_to = c(".value", "month_label"),
    names_sep = "_"
  ) |>
  rename(temp_c = temp, rain_mm = rain)
climate_direct
identical(climate_direct, climate_pair)

# 1. `names_to = c("month_label", "measure")` と順序だけを入れ替え，途中の `climate_cells` に相当する表を作ります。`month_label` の列に何が入ったかを見て，元の列名の読み順のどこが食い違ったかを説明してください。

# 問 1 のコード

# 回答
#

# 2. `climate_pair` から，4 月と 5 月の横浜の降水量の差を求めます。増加が 9.5 mm になるかを元の公式表でも確かめてください。札幌の気温の変化と同じ単位で比較できるでしょうか。

# 問 2 のコード

# 回答
#

# 3. `climate_direct` の `temp_c` を横軸，`rain_mm` を縦軸にすると，4 個の点はそれぞれ何を表すでしょう。地点だけでなく，月も指定しなければどの点か決まらない理由を記してください。

# 問 3 のコード

# 回答
#

# 1 セルに複数の値が来る場合（補足） ----

room_readings <- tibble(
  room = c("East", "East", "East", "East", "West", "West"),
  time = c("09:00", "09:00", "15:00", "15:00", "09:00", "15:00"),
  sensor = c("A", "B", "A", "B", "C", "C"),
  temp_c = c(21.0, 21.4, 24.2, 24.6, 20.8, 23.0)
)
room_readings

room_readings |>
  count(room, time) |>
  filter(n > 1)
room_readings |>
  count(room, sensor, time) |>
  filter(n > 1)

room_readings |>
  pivot_wider(
    id_cols = c(room, sensor),
    names_from = time,
    values_from = temp_c
  )

room_means <- room_readings |>
  group_by(room, time) |>
  summarize(
    n_sensors = n(),
    mean_c = mean(temp_c),
    .groups = "drop"
  )
room_means
room_means |>
  pivot_wider(
    id_cols = room,
    names_from = time,
    values_from = mean_c
  )

readings_with_d <- room_readings |>
  add_row(room = "West", time = "09:00", sensor = "D", temp_c = 21.2)
readings_with_d |>
  filter(room == "West")

# 1. `readings_with_d` を使って，温度計ごとの表と部屋ごとの平均表を作ってください。西の部屋の 9 時には，何台の測定値があり，平均は何 ℃ でしたか。

# 問 1 のコード

# 回答
#

# 2. 温度計 D は 15 時に測定していません。温度計ごとの表の空欄に 0 ℃ を入れてしまうと，西の部屋の 15 時の平均はどう変わりますか。

# 問 2 のコード

# 回答
#

# 3. もとの 6 行の `room_readings` に戻ります。温度計ごとに並べ替えた 3 行の表と，部屋ごとの平均を並べた 2 行の表のうち，元の六つの温度を読み取れるのはどちらでしょうか。

# 問 3 のコード

# 回答
#

# 記録のない組合せ（補足） ----

scheduled <- tibble(
  room = c("East", "East", "West", "West", "South"),
  time = c("09:00", "15:00", "09:00", "15:00", "09:00"),
  temp_c = c(21.0, 24.2, 20.8, NA_real_, 21.7)
)
scheduled
scheduled |>
  pivot_wider(names_from = time, values_from = temp_c)

scheduled |>
  pivot_wider(names_from = time, values_from = temp_c, values_fill = 0)

votes <- tibble(
  group = c("Morning", "Morning", "Morning", "Evening", "Evening", "Evening"),
  film = c("A", "A", "B", "B", "C", "C")
)
votes_by_film <- votes |>
  count(group, film, name = "ballots")
votes_by_film

vote_table <- votes_by_film |>
  pivot_wider(names_from = film, values_from = ballots, values_fill = 0)
vote_table

vote_table |>
  mutate(total = A + B + C)
count(votes, group)

# 二つの表でグループごとの総数が一致します。「ある作品が 0 票だった」と言えるのは，投票の記録がすべて提出されたという前提があるからです。もし夕方の投票用紙が一部未提出なら，「今のところ集計した票がない」と「0 票に確定した」は区別しなければなりません。

# 1. 室温の `scheduled` で行が存在していた組合せを確かめる列 `was_scheduled = TRUE` を作り，温度とは別に横へ広げてみてください。行がなかった組だけ `FALSE` で埋めれば，「測定予定だったか」を残した表が作れます。

# 問 1 のコード

# 回答
#

# 2. 映画の例で，夕方の C の票を集計するときに誤って 1 行除いたとします。`values_fill = 0` の結果を見ただけで，この取りこぼしは発見できるでしょうか。投票者数との照合に何の役割があったかを述べてください。

# 問 2 のコード

# 回答
#

# 3. `wide` の気温の表，図書館の貸出の表，投票の表から一つを選び，空欄を見たときに確認すべきことを 1 文で説明します。その欄は，数値の記録があるはずの欄か，そもそも記録の対象だったかを区別してください。

# 問 3 のコード

# 回答
#
