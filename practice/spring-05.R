# 第 5 章　グループ別の集計
# 第 1 部　データの整理と可視化

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# グループの指定 ----

# 日別の表 ----

library(tidyverse)
air <- as_tibble(airquality) |>
  select(Month, Day, Ozone)
air

# 一つの月の平均 ----

may <- air |>
  filter(Month == 5)
may
nrow(may)

may |>
  summarize(
    days = n(),
    measured = sum(!is.na(Ozone)),
    mean_ppb = mean(Ozone, na.rm = TRUE)
  )

# 月によるグループ化 ----

by_month <- air |>
  group_by(Month)
by_month
group_vars(by_month)
n_groups(by_month)
nrow(by_month)

by_month |>
  summarize(days = n())

# 集計の前後 ----

monthly <- by_month |>
  summarize(
    days = n(),
    measured = sum(!is.na(Ozone)),
    total_ppb = sum(Ozone, na.rm = TRUE),
    mean_ppb = mean(Ozone, na.rm = TRUE)
  )
monthly

monthly |>
  select(Month, total_ppb, measured) |>
  mutate(check_mean = total_ppb / measured)

# 平均と記録日数 ----

# 濃度の記録がある日の割合 ----

coverage <- monthly |>
  mutate(
    missing = days - measured,
    measured_pct = 100 * measured / days
  )
coverage |>
  select(Month, days, measured, missing, measured_pct)

coverage |>
  filter(measured_pct < 50) |>
  select(Month, measured, days, mean_ppb)

# 日数の図 ----

ggplot(coverage, aes(x = factor(Month))) +
  geom_col(aes(y = days), width = 0.65, fill = "#d6e5e6") +
  geom_col(aes(y = measured), width = 0.65, fill = "#327488") +
  geom_text(aes(y = measured, label = measured), vjust = 1.4, color = "white") +
  scale_y_continuous(breaks = seq(0, 30, by = 5)) +
  labs(x = "Month (1973)", y = "Days")

# 平均の順位 ----

ranked <- coverage |>
  arrange(desc(mean_ppb)) |>
  select(Month, measured, days, mean_ppb)
ranked

august_mean <- monthly$mean_ppb[monthly$Month == 8]
july_mean <- monthly$mean_ppb[monthly$Month == 7]
august_mean - july_mean
round(august_mean - july_mean, digits = 1)
round(august_mean, digits = 1) - round(july_mean, digits = 1)

# グループと列名 ----

by_month |>
  summarize(
    from_group = mean(Ozone, na.rm = TRUE),
    from_table = mean(air$Ozone, na.rm = TRUE)
  )

air |>
  summarize(
    days = n(),
    measured = sum(!is.na(Ozone)),
    mean_ppb = mean(Ozone, na.rm = TRUE)
  )

# 日別の値と月別の値（補足） ----

# 日ごとの記録を残す集計 ----

daily_comparison <- air |>
  group_by(Month) |>
  mutate(
    monthly_mean = mean(Ozone, na.rm = TRUE),
    difference = Ozone - monthly_mean
  ) |>
  ungroup()
daily_comparison

nrow(daily_comparison)
nrow(monthly)
daily_comparison |>
  filter(Month == 6, Day %in% c(7, 9, 13))

air |>
  group_by(Month) |>
  slice_head(n = 2) |>
  select(Month, Day)
air |>
  slice_head(n = 2) |>
  select(Month, Day)

# 月平均との差 ----

daily_comparison |>
  group_by(Month) |>
  summarize(
    measured = sum(!is.na(difference)),
    above_month_mean = sum(difference > 0, na.rm = TRUE)
  )

daily_comparison |>
  filter(Month == 5) |>
  arrange(desc(Ozone)) |>
  slice_head(n = 4)

peak_days <- daily_comparison |>
  filter(!is.na(Ozone)) |>
  group_by(Month) |>
  slice_max(order_by = Ozone, n = 1) |>
  ungroup() |>
  select(Month, Day, Ozone, monthly_mean, difference)
peak_days

# 集計後のグループ ----

by_record <- air |>
  mutate(recorded = !is.na(Ozone)) |>
  group_by(Month, recorded)

month_counts <- by_record |>
  summarize(days = n())
group_vars(month_counts)
month_counts |>
  filter(Month == 6)

month_counts |>
  mutate(total = sum(days), pct = 100 * days / total) |>
  filter(Month == 6, recorded)

all_counts <- by_record |>
  summarize(days = n(), .groups = "drop")
length(group_vars(all_counts))

all_counts |>
  mutate(total = sum(days), pct = 100 * days / total) |>
  filter(Month == 6, recorded)

# 割合の分母 ----

# 濃度が 60 ppb を超えた日 ----

air |>
  filter(Month == 7, Day >= 15, Day <= 20) |>
  mutate(above_60 = Ozone > 60)

threshold <- 60
above <- air |>
  group_by(Month) |>
  summarize(
    days = n(),
    measured = sum(!is.na(Ozone)),
    high = sum(Ozone > threshold, na.rm = TRUE)
  ) |>
  mutate(
    missing = days - measured,
    pct_measured = 100 * high / measured
  )
above

# 確認できた日と暦の日 ----

above |>
  filter(Month == 6) |>
  transmute(
    high, measured, days,
    among_measured_pct = 100 * high / measured,
    confirmed_among_all_pct = 100 * high / days
  )

# 超過日の割合の下限と上限 ----

bounds <- above |>
  mutate(
    min_high = high,
    max_high = high + missing,
    min_pct = 100 * min_high / days,
    max_pct = 100 * max_high / days
  )
bounds |>
  select(Month, days, measured, min_high, max_high, min_pct, max_pct)

bounds |>
  mutate(width_pct = max_pct - min_pct) |>
  select(Month, missing, days, width_pct)

# 範囲を表示する図 ----

ggplot(bounds, aes(x = factor(Month))) +
  geom_linerange(aes(ymin = min_pct, ymax = max_pct), linewidth = 1.1, color = "#327488") +
  geom_point(aes(y = min_pct), shape = 1, size = 2.7) +
  geom_point(aes(y = max_pct), shape = 16, size = 2.7) +
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, by = 20)) +
  labs(x = "Month (1973)", y = "Days above 60 ppb (%)")

# 絞り込みと分母の順序 ----

only_high <- air |>
  filter(Ozone > 60)
only_high |>
  count(Month, name = "high")

only_high |>
  group_by(Month) |>
  summarize(rows_left = n(), high = sum(Ozone > 60)) |>
  mutate(high_pct = 100 * high / rows_left)

air |>
  filter(Ozone > 120) |>
  count(Month, name = "high")
air |>
  group_by(Month) |>
  summarize(
    measured = sum(!is.na(Ozone)),
    high = sum(Ozone > 120, na.rm = TRUE)
  )

# 演習 ----

# 月別の表 ----

# 1. `monthly` から 6 月の行を取り出します。`days` と `measured` を見て，6 月の日数と，そのうちオゾン濃度の記録がある日数を読み取ってください。`total_ppb` をどちらの日数で割ればよいでしょうか。手で計算し，`mean_ppb` と比べましょう。

# 問 1 のコード

# 回答
#

# 2. しきい値を 80 ppb に上げると，60 ppb のときよりも超過日数が多くなる月はあるでしょうか。先に予想し，月別に数え直します。`above` を作ったコードをコピーし，`threshold <- 80` に替えます。新しい表には `above_80` と名前を付けて，元の `above` と比べてください。

# 問 2 のコード

# 回答
#

# 3. `air` から 8 月の行を選び，`Ozone` の大きい順に並べます。`slice(1:3)` で先頭の 3 行を取り出すと，何日の記録でしょうか。月別の `monthly` では，この問いに答えるのに必要な列のうち，どれが残っていませんか。

# 問 3 のコード

# 回答
#

# 横浜の気温の月別集計 ----

weather <- read_csv(file = "data/kanagawa-temperature.csv", show_col_types = FALSE)
weather_by_month <- weather |>
  mutate(month = format(date, "%m")) |>
  group_by(month)
weather_by_month |>
  summarize(
    days = n(),
    mean_c = mean(yokohama_max_c),
    hot_days = sum(yokohama_max_c >= 35)
  )

# 1. 6 月，7 月，8 月の日数を足して，全表の行数に戻るか確認します。次に，「8 月の横浜は，7 月より猛暑日が多かった」という文の根拠となる 2 個の度数を挙げてください。

# 問 1 のコード

# 回答
#

# 2. 月の分け方と日数の数え方はそのままにして，海老名でも日最高気温の平均と猛暑日の日数を求めてください。横浜について書いた文の「横浜」だけを「海老名」に替えても，結果と一致しますか。

# 問 2 のコード

# 回答
#

filter(weather, ebina_quality == "quasi-normal")

# 3. この行の日付と気温を気象庁の表で確かめてください。問 2 で求めた平均にはこの日の値も含まれます。そのことが読み手に伝わるように，出所を添えて注記を書きましょう。気象庁の 6 月の日最高気温
# https://www.data.jma.go.jp/stats/etrn/view/daily_h1.php?prec_no=46&block_no=00&year=2024&month=6&day=&view=p3

# 問 3 のコード

# 回答
#

# 月別平均から全期間の平均へ ----

# アドバンストクラスでは，授業でここまで計算します。月別の平均から 5 か月全体の平均へ戻せるでしょうか。まず，5 行の `mean_ppb` の単純平均を求め，日別の元の表から求めた平均と比べます。

mean(monthly$mean_ppb)
mean(air$Ozone, na.rm = TRUE)

sum(monthly$total_ppb)
sum(monthly$measured)
sum(monthly$total_ppb) / sum(monthly$measured)
weighted.mean(monthly$mean_ppb, w = monthly$measured)

# 集計表の照合（補足） ----

from_months <- monthly |>
  summarize(
    all_days = sum(days),
    known_days = sum(measured),
    ozone_total = sum(total_ppb)
  )
from_days <- air |>
  summarize(
    all_days = n(),
    known_days = sum(!is.na(Ozone)),
    ozone_total = sum(Ozone, na.rm = TRUE)
  )
bind_rows(monthly_table = from_months, daily_table = from_days, .id = "source")

double_june <- bind_rows(monthly, filter(monthly, Month == 6))
double_june |>
  summarize(
    all_days = sum(days),
    known_days = sum(measured),
    ozone_total = sum(total_ppb)
  )
double_june |>
  count(Month) |>
  filter(n != 1)

# 1. 今度は 6 月が抜けた表 `filter(monthly, Month != 6)` を作ります。暦の日数と濃度の記録がある日数がそれぞれいくつ足りなくなるか，6 月の行を見て予想し，集計し直してください。

# 問 1 のコード

# 回答
#

# 2. 暦の日数，濃度の記録がある日数，60 ppb を超えた記録がある日数について，`high <= measured` と `measured <= days` が 5 行とも成り立つかを確認します。両方が成り立っても，1 問目のような月の抜けを発見できるでしょうか。

# 問 2 のコード

# 回答
#

# 3. 同じ期間の報告書に「6 月のオゾン濃度は平均約 29.4 ppb。計 30 日を使用」とありました。自分の表のどの 2 列を見せれば，読み手に必要な修正を伝えられるでしょう。修正後の 1 文も書いてください。

# 問 3 のコード

# 回答
#

above |>
  filter(high > measured | measured > days) |>
  select(Month, high, measured, days)
