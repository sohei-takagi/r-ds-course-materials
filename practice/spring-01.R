# 第 1 章　R によるデータの可視化
# 第 1 部　データの整理と可視化

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# R の実行 ----

# コードと実行結果 ----

27.1 - 25.7

# データの読み込み ----

library(tidyverse)

weather <- readr::read_csv(
  file = "data/kanagawa-temperature.csv",
  show_col_types = FALSE
)
weather

# 1 行が表すもの ----

dim(weather)
tail(weather, 3)

# 散布図の作成 ----

# 点の座標 ----

first_day <- dplyr::slice_head(weather, n = 1)
first_day

names(weather)
first_day$yokohama_max_c
first_day$ebina_max_c

# 軸と点 ----

ggplot(data = first_day)

day_axes <- ggplot(
  data = first_day,
  mapping = aes(x = yokohama_max_c, y = ebina_max_c)
)
day_axes

day_axes +
  geom_point()

day_axes +
  geom_point(size = 3, color = "#126478") +
  coord_fixed(xlim = c(20, 40), ylim = c(20, 40)) +
  labs(x = "Yokohama (°C)", y = "Ebina (°C)")

# 対角線と気温差 ----

# 二日分の点 ----

two_days <- slice_head(weather, n = 2)
two_days

ggplot(
  data = two_days,
  mapping = aes(x = yokohama_max_c, y = ebina_max_c)
) +
  geom_abline(slope = 1, intercept = 0, color = "grey55") +
  geom_point(size = 3, color = "#126478") +
  coord_fixed(xlim = c(22, 29), ylim = c(22, 29)) +
  labs(x = "Yokohama (°C)", y = "Ebina (°C)")

# 同じ単位の散布図 ----

# 92 日分の散布図 ----

# 引数名の省略 ----

# 書き方の例
# ggplot(
#   data = two_days,
#   mapping = aes(x = yokohama_max_c, y = ebina_max_c)
# ) +
#   geom_point()

# 書き方の例
# ggplot(two_days, aes(x = yokohama_max_c, y = ebina_max_c)) +
#   geom_point()

# 全期間の表示 ----

all_days_plot <- ggplot(weather, aes(x = yokohama_max_c, y = ebina_max_c)) +
  geom_abline(slope = 1, intercept = 0, color = "grey55") +
  geom_point(size = 2.5, alpha = 0.7, color = "#126478") +
  coord_fixed(xlim = c(20, 40), ylim = c(20, 40)) +
  labs(x = "Yokohama (°C)", y = "Ebina (°C)")
all_days_plot

# 点と観測日の対応 ----

dplyr::filter(weather, date == as.Date("2024-07-20"))
dplyr::filter(weather, date == as.Date("2024-07-15"))

# 演習 ----

# 散布図の読み取り ----

# 1. 6 月 3 日の 1 行を出し，横浜と海老名の値を順に読みましょう。散布図では点は対角線の上，下，線上のどこに位置しますか。どちらの気温からどちらを引けば，その判断と同じ符号になるかも記してください。

# 問 1 のコード

# 回答
#

# 2. 両地点の気温が等しければ，点は図のどこに来るでしょうか。予想を書いたら，先ほどの `filter()` の日付を `"2024-07-29"` に替えてください。横浜と海老名の気温を読み，その日の点を図で探してみましょう。

# 問 2 のコード

# 回答
#

# 3. 7 月 15 日と 20 日を比較します。それぞれの日でどちらの地点が何 ℃ 高かったかを求め，対角線の上下のどちらに点があるかを説明してください。

# 問 3 のコード

# 回答
#

# 操作の確認 ----

target_date <- as.Date("2024-06-03")
filter(weather, date == target_date)

# 地点間の気温差（発展） ----

# 気温差の計算 ----

weather_gap <- dplyr::mutate(
  weather,
  gap_c = round(ebina_max_c - yokohama_max_c, digits = 1)
)
gap_c <- weather_gap$gap_c
head(gap_c, 6)
length(gap_c)

first_week <- weather_gap |>
  slice_head(n = 7) |>
  select(date, yokohama_max_c, ebina_max_c, gap_c)
first_week

# 日数の集計 ----

head(gap_c > 0, 7)
sum(gap_c > 0)
sum(gap_c == 0)
sum(gap_c < 0)

equal_days <- weather_gap |>
  filter(gap_c == 0) |>
  select(date, yokohama_max_c, ebina_max_c)
equal_days

# 横浜が同じ気温だった日 ----

same_yokohama <- filter(weather, yokohama_max_c == 34.1)
select(same_yokohama, date, yokohama_max_c, ebina_max_c)

all_days_plot +
  geom_vline(xintercept = 34.1, linetype = "dashed", color = "#595959") +
  geom_point(
    data = same_yokohama,
    shape = 21,
    size = 3.4,
    stroke = 0.8,
    color = "#333333",
    fill = "white"
  )

range(same_yokohama$ebina_max_c)
max(same_yokohama$ebina_max_c) - min(same_yokohama$ebina_max_c)

# 最大の地点差 ----

weather_gap |>
  slice_max(abs(gap_c), n = 1) |>
  select(date, yokohama_max_c, ebina_max_c, gap_c)

# 月別の散布図（発展） ----

# 6 月と 8 月の違い ----

weather_month <- weather |>
  mutate(month = format(date, "%m"))
count(weather_month, month)

june <- filter(weather_month, month == "06")
august <- filter(weather_month, month == "08")
head(june, 2)
head(august, 2)

ggplot(weather_month, aes(x = yokohama_max_c, y = ebina_max_c)) +
  geom_abline(slope = 1, intercept = 0, color = "grey55") +
  geom_point(size = 1.8, alpha = 0.75, color = "#126478") +
  facet_wrap(~ month, nrow = 1) +
  scale_x_continuous(breaks = c(20, 25, 30, 35, 40)) +
  scale_y_continuous(breaks = c(20, 25, 30, 35, 40)) +
  coord_fixed(xlim = c(20, 40), ylim = c(20, 40)) +
  labs(x = "Yokohama (°C)", y = "Ebina (°C)")

# 点の色と月の対応 ----

month_axes <- ggplot(weather_month, aes(x = yokohama_max_c, y = ebina_max_c)) +
  geom_abline(slope = 1, intercept = 0, color = "grey55") +
  coord_fixed(xlim = c(20, 40), ylim = c(20, 40)) +
  labs(x = "Yokohama (°C)", y = "Ebina (°C)")

month_axes +
  geom_point(color = "grey40", size = 2.4)

month_axes +
  geom_point(aes(color = month, shape = month), size = 2.4) +
  scale_color_manual(
    values = c("06" = "#0072B2", "07" = "#D55E00", "08" = "#009E73")
  ) +
  theme(legend.position = "bottom")

# 月による日数の違い ----

june |>
  summarize(
    ebina_higher = sum(ebina_max_c > yokohama_max_c),
    same = sum(ebina_max_c == yokohama_max_c),
    yokohama_higher = sum(ebina_max_c < yokohama_max_c)
  )

august |>
  summarize(
    ebina_higher = sum(ebina_max_c > yokohama_max_c),
    same = sum(ebina_max_c == yokohama_max_c),
    yokohama_higher = sum(ebina_max_c < yokohama_max_c)
  )

# 観測値の読み方（補足） ----

# 観測値に付いた印 ----

count(weather, ebina_quality)
filter(weather, ebina_quality != "normal")

weather |>
  filter(ebina_quality == "normal") |>
  summarize(
    included = n(), ebina_higher = sum(ebina_max_c > yokohama_max_c),
    same = sum(ebina_max_c == yokohama_max_c), yokohama_higher = sum(ebina_max_c < yokohama_max_c)
  )

# 測定場所と比較対象 ----

# コードと図の点検（補足） ----

# 同じ図が表示されるとき ----

day_number <- 1
chosen_day <- slice(weather, day_number)
select(chosen_day, date, yokohama_max_c, ebina_max_c)

day_number <- 2
day_number
select(chosen_day, date, yokohama_max_c, ebina_max_c)

chosen_day <- slice(weather, day_number)
select(chosen_day, date, yokohama_max_c, ebina_max_c)

# 表名と列名 ----

exists("weather")
names(weather)

weather |>
  select(date, yokohama_max_c)

# 軸に対応する列 ----

ggplot(two_days, aes(x = ebina_max_c, y = yokohama_max_c)) +
  geom_abline(slope = 1, intercept = 0, color = "grey55") +
  geom_point(size = 3, color = "#126478") +
  coord_fixed(xlim = c(22, 29), ylim = c(22, 29)) +
  labs(x = "Ebina (°C)", y = "Yokohama (°C)")

# 気温差と点の位置（補足） ----

# 1. `gap_c` の最大値を探すことと，海老名の日最高気温の最大値を探すことは，何を比べている点で違いますか。この夏について両方の行を出し，もし日付が同じでも理由は別であることを説明してください。

# 問 1 のコード

# 回答
#

# 2. 横軸を海老名，縦軸を横浜としたとき，7 月 15 日の点は対角線のどちら側でしょうか。表から 2 地点の気温を出し，軸を入れ替えた図で確かめます。6 月の 2 日分を使った図のどの部分を替えればよいでしょう。

# 問 2 のコード

# 回答
#

# 3. あなたに「横浜の最高気温から，その日の海老名の最高気温を 0.1 ℃ まで言い当てられるか」という質問が来たとします。散布図で，横が近いのに縦が異なる点を探し，どの程度までなら見当を付けられそうかを自分の言葉で説明してください。

# 問 3 のコード

# 回答
#

# 予報と観測値 ----

practice_days <- weather |>
  slice_head(n = 5) |>
  select(date, yokohama_max_c) |>
  mutate(forecast_c = c(25, 25, 24, 24, 27))
practice_days

ggplot(practice_days, aes(x = forecast_c, y = yokohama_max_c)) +
  geom_abline(slope = 1, intercept = 0, color = "grey55") +
  geom_point(size = 3, color = "#126478") +
  coord_fixed(xlim = c(23, 28), ylim = c(23, 28)) +
  labs(x = "Practice forecast (°C)", y = "Observed in Yokohama (°C)")

practice_days <- practice_days |>
  mutate(actual_minus_forecast_c = round(yokohama_max_c - forecast_c, digits = 1))
select(practice_days, date, forecast_c, yokohama_max_c, actual_minus_forecast_c)

round(mean(practice_days$actual_minus_forecast_c), digits = 2)
mean(abs(practice_days$actual_minus_forecast_c))

# 1. 3 日目と 4 日目の予報はともに 24 ℃ です。表から二つの観測値を取り出し，散布図でどの組を表しているか説明してください。

# 問 1 のコード

# 回答
#

# 2. 実習用の 2 日目の予報を 25 ℃ から 24 ℃ へ変えたら，何個の点が，どの方向に動くでしょう。表をコピーし，`revised$forecast_c[2] <- 24` として図を描き直します。横浜の観測値は変えません。

# 問 2 のコード

# 回答
#

# 3. 「この 5 日について予報と観測の差の平均は 0 だった」という速報を読む人が，五つの予報すべてが当たったと思わないよう，数値か観測日の例を一つ添えて書き直しましょう。

# 問 3 のコード

# 回答
#

# 30 ℃ 以上の日 ----

threshold_plot <- ggplot(weather, aes(x = yokohama_max_c, y = ebina_max_c)) +
  geom_vline(xintercept = 30, color = "grey45") +
  geom_hline(yintercept = 30, color = "grey45") +
  geom_point(size = 2.3, alpha = 0.75, color = "#176a7c") +
  coord_fixed(xlim = c(20, 40), ylim = c(20, 40)) +
  labs(x = "Yokohama (°C)", y = "Ebina (°C)")
threshold_plot

weather |>
  filter(yokohama_max_c >= 30, ebina_max_c < 30) |>
  select(date, yokohama_max_c, ebina_max_c)

weather |>
  filter(yokohama_max_c < 30, ebina_max_c >= 30) |>
  select(date, yokohama_max_c, ebina_max_c)

heat_flags <- weather |>
  mutate(
    yokohama_hot = yokohama_max_c >= 30,
    ebina_hot = ebina_max_c >= 30
  )
heat_flags |>
  count(yokohama_hot, ebina_hot, name = "days")

c(among_yokohama = 58 / (58 + 3), among_ebina = 58 / (58 + 1))

# 1. 元の 92 日を分母に使うなら，`58 / 92` は何を表すでしょう。「何日のうち，どんな日だったか」が分かるように日本語で書いてください。

# 問 1 のコード

# 回答
#

# 2. 境界を両軸とも 35 ℃ へ動かします。図で線を移した後，`mutate()` の条件も変えて 4 通りの日数を求めてください。図の変更だけでは日数の表は更新されません。

# 問 2 のコード

# 回答
#

# 3. 30 ℃ 以上かどうかの判定が一致する日は，対角線の上に気温が等しい点として載る日と同じでしょうか。4 つの領域のどこで判断するかと，6 月 1 日の値を使って説明しましょう。

# 問 3 のコード

# 回答
#

# 点の重なり ----

rounded_days <- weather |>
  mutate(
    yokohama_whole_c = round(yokohama_max_c),
    ebina_whole_c = round(ebina_max_c)
  )
rounded_days |>
  filter(date %in% as.Date(c("2024-07-04", "2024-07-07"))) |>
  select(date, yokohama_max_c, ebina_max_c, yokohama_whole_c, ebina_whole_c)

rounded_axes <- ggplot(rounded_days, aes(x = yokohama_whole_c, y = ebina_whole_c)) +
  coord_equal(xlim = c(20, 40), ylim = c(20, 40)) +
  labs(x = "Yokohama (°C)", y = "Ebina (°C)")
rounded_axes +
  geom_point(color = "#276778", size = 2.5)

days_per_point <- rounded_days |>
  count(yokohama_whole_c, ebina_whole_c, name = "days", sort = TRUE)
head(days_per_point)
c(positions = nrow(days_per_point), days = sum(days_per_point$days))

rounded_axes +
  geom_count(color = "#276778") +
  scale_size_area(name = "Days", breaks = c(1, 2, 4, 8), max_size = 5.5) +
  theme(legend.position = "bottom")

rounded_days |>
  summarize(
    observed = sum(yokohama_max_c >= 35),
    rounded = sum(yokohama_whole_c >= 35)
  )
rounded_days |>
  filter(yokohama_max_c < 35, yokohama_whole_c >= 35) |>
  select(date, yokohama_max_c, yokohama_whole_c)

rounded_days |>
  filter(yokohama_whole_c == 35, ebina_whole_c == 36) |>
  select(date, yokohama_max_c, ebina_max_c)
