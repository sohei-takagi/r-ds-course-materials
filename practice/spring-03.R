# 第 3 章　条件抽出と欠損値
# 第 1 部　データの整理と可視化

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# 条件と論理値 ----

# 比較の結果 ----

returns <- c(4, 0, 7, 2, 5)
returns >= 4

returns > 4
returns == 0
returns != 0

day <- c("Mon", "Tue", "Wed", "Thu", "Fri")
data.frame(day, returns, four_or_more = returns >= 4)

four_or_more <- returns >= 4
returns[four_or_more]
day[four_or_more]
which(four_or_more)

# 条件の組合せ ----

at_least_two <- returns >= 2
at_most_five <- returns <= 5
data.frame(
  day, returns, at_least_two, at_most_five,
  in_range = at_least_two & at_most_five
)

day[returns < 2 | returns > 5]
day[!(returns >= 2 & returns <= 5)]

# 欠損値 ----

# 0 と NA ----

returns_with_na <- c(4, 0, NA, 2, 5)
returns_with_na == 0
is.na(returns_with_na)

returns_with_na == NA
day[is.na(returns_with_na)]
day[!is.na(returns_with_na)]

# 日数の数え方 ----

length(returns_with_na)
sum(!is.na(returns_with_na))
returns_with_na >= 4
sum(returns_with_na >= 4, na.rm = TRUE)

mean(returns_with_na)
mean(returns_with_na, na.rm = TRUE)
sum(returns_with_na, na.rm = TRUE) / length(returns_with_na)

# 大気の観測表 ----

# 観測場所と単位 ----

library(tidyverse)
air <- as_tibble(airquality)
dim(air)
names(air)
air

# 列と行の抽出 ----

air |>
  select(Month, Day, Ozone)
head(air$Ozone, 6)

air |>
  mutate(is_may = Month == 5) |>
  slice(29:33) |>
  select(Month, Day, Ozone, is_may)

may <- air |>
  filter(Month == 5)
dim(may)
may |>
  select(Month, Day, Ozone)

# 測定値のある日 ----

may_known <- !is.na(may$Ozone)
sum(may_known)
sum(!may_known)
may |>
  filter(is.na(Ozone)) |>
  select(Month, Day, Ozone)

mean(may$Ozone)
may |>
  filter(!is.na(Ozone)) |>
  summarize(measured_mean = mean(Ozone))
mean(may$Ozone, na.rm = TRUE)

total_ppb <- sum(may$Ozone, na.rm = TRUE)
c(total = total_ppb, available = sum(may_known), calendar = nrow(may))
c(measured_mean = total_ppb / sum(may_known), divided_by_31 = total_ppb / nrow(may))

# 散布図の欠損値 ----

air |>
  filter(Month == 5 & (Day == 5 | Day == 6)) |>
  select(Month, Day, Solar.R, Ozone)

ggplot(may, aes(x = Solar.R, y = Ozone)) +
  geom_point() +
  labs(x = "Solar radiation (Langleys)", y = "Ozone (ppb)")

# 演習 ----

# 6 月の観測 ----

# 1. `air` から，6 月の日だけを選んで `june` という表を作ります。最初の日と最後の日を取り出し，両方とも `Month` が 6 であることを確かめてください。

# 問 1 のコード

# 回答
#

# 2. `nrow(june)` を求め，次に `sum(!is.na(june$Ozone))` を求めます。いずれも「日数」ですが，それぞれ何を数えましたか。

# 問 2 のコード

# 回答
#

# 3. 6 月のオゾン濃度について，測定値を得られた日の平均を出します。対象，日数，単位を添えて 1 文にしてください。

# 問 3 のコード

# 回答
#

june <- filter(air, Month == 6)
june |>
  slice(c(1, nrow(june))) |>
  select(Month, Day, Ozone)
c(calendar_days = nrow(june), measured_days = sum(!is.na(june$Ozone)))

# 条件の書き分け ----

# 1. 5 月 25 日から 31 日までを選ぶ条件を書きます。5 月の `may` から選ぶ場合と，5 か月が入った `airquality` から選ぶ場合の違いを確かめてください。

# 問 1 のコード

# 回答
#

# 2. 5 月のうち，オゾン濃度と日射量の少なくとも一方が欠けた日を取り出し，次に両方が欠けた日を取り出しましょう。`|` と `&` はどちらに使いますか。

# 問 2 のコード

# 回答
#

# 3. 「7 月で，オゾン濃度が 25 ppb 未満または 90 ppb を超える」と分かる日を探します。表全体を使う場合は，どこにかっこを付けると「7 月である」が両方の条件にかかるかを考えてください。

# 問 3 のコード

# 回答
#

may |>
  filter(is.na(Ozone) | is.na(Solar.R)) |>
  select(Day, Ozone, Solar.R)
may |>
  filter(is.na(Ozone) & is.na(Solar.R)) |>
  select(Day, Ozone, Solar.R)

# 複数の条件で行を選ぶ（補足） ----

# 条件に NA が入る場合 ----

many_returns <- returns_with_na >= 4
many_returns
day[many_returns]

recorded <- !is.na(returns_with_na)
confirmed <- recorded & many_returns
data.frame(day, returns = returns_with_na, recorded, many_returns, confirmed)
day[confirmed]

sum(recorded)
sum(confirmed)
sum(many_returns, na.rm = TRUE)

# 月を二つ選ぶ ----

first_days <- air |>
  filter(Day <= 2) |>
  select(Month, Day, Ozone)

first_days |>
  filter(Month == 5 | Month == 7)

selected_months <- c(5, 7)
first_days |>
  filter(Month %in% selected_months)

first_days |>
  select(Month, Day) |>
  mutate(
    compare_to = rep(selected_months, times = 5),
    same = Month == selected_months,
    in_months = Month %in% selected_months
  )

first_days |>
  filter(Month %in% c(6, 9))

first_days |>
  filter(Month %in% c(6, 9), !is.na(Ozone))

# 条件を満たした観測日 ----

high_ozone <- may |>
  filter(Ozone > 60) |>
  select(Month, Day, Ozone, Temp)
high_ozone

high_ozone |>
  mutate(temp_c = (Temp - 32) * 5 / 9)
nrow(high_ozone)
sum(!may_known)

# かっこの範囲 ----

may_extremes <- air |>
  filter(Month == 5, Ozone < 20 | Ozone > 60)
may_extremes |>
  select(Month, Day, Ozone)

with_broad_condition <- air |>
  filter(Month == 5 & Ozone < 20 | Ozone > 60)
count(with_broad_condition, Month)

with_parentheses <- air |>
  filter(Month == 5 & (Ozone < 20 | Ozone > 60))
identical(may_extremes, with_parentheses)

# 濃度が不明な日の分類 ----

classified <- air |>
  mutate(
    ozone_status = case_when(
      is.na(Ozone) ~ "Unknown",
      Ozone > 60 ~ "Above",
      .default = "At or below"
    )
  )
classified |>
  select(Month, Day, Ozone, ozone_status)

classified |>
  filter(Month == 6) |>
  count(ozone_status)

# 集計に使う行（補足） ----

# 欠損値の位置 ----

may |>
  select(Day, Ozone, Solar.R)
ozone_missing <- is.na(may$Ozone)
solar_missing <- is.na(may$Solar.R)
table(ozone_missing, solar_missing)

both_known <- !ozone_missing & !solar_missing
c(ozone = sum(!ozone_missing), solar = sum(!solar_missing), both = sum(both_known))
may |>
  filter(!is.na(Ozone), is.na(Solar.R)) |>
  select(Day, Ozone, Solar.R)

# 全列がそろった行 ----

may_check <- may |>
  mutate(complete = complete.cases(may)) |>
  select(Day, Ozone, Solar.R, complete)
may_check

from_ozone <- mean(may$Ozone, na.rm = TRUE)
from_all_columns <- may_check |>
  filter(complete) |>
  pull(Ozone) |>
  mean()
c(ozone_only = from_ozone, all_columns_complete = from_all_columns)

complete_ozone <- complete.cases(select(air, Ozone))
complete_pair <- complete.cases(select(air, Ozone, Solar.R))
complete_table <- complete.cases(air)
c(ozone = sum(complete_ozone), ozone_and_solar = sum(complete_pair),
  all_columns = sum(complete_table))

# 項目別の欠損値の個数 ----

head(is.na(airquality))
colSums(is.na(airquality))

missing_per_day <- rowSums(is.na(airquality))
table(missing_per_day)
sum(missing_per_day > 0)

air |>
  filter(missing_per_day == 2) |>
  select(Month, Day, Ozone, Solar.R)

# 全部の値が欠けた期間 ----

early_june <- air |>
  filter(Month == 6, Day <= 6)
select(early_june, Month, Day, Ozone, Temp)

sum(!is.na(early_june$Ozone))
sum(early_june$Ozone, na.rm = TRUE)
mean(early_june$Ozone, na.rm = TRUE)

air |>
  filter(Month == 6, Day == 7) |>
  select(Month, Day, Ozone)

# 値が記録されていない日（発展） ----

calendar <- air |>
  select(Month, Day, Ozone) |>
  mutate(status = if_else(is.na(Ozone), "Missing", "Recorded"))
count(calendar, Month, status)

ggplot(calendar, aes(x = Day, y = factor(Month, levels = 9:5), fill = status)) +
  geom_tile(color = "white", linewidth = 0.4) +
  geom_text(
    data = filter(calendar, status == "Missing"),
    label = "×", color = "white", size = 2.6
  ) +
  scale_fill_manual(values = c(Missing = "#285b71", Recorded = "#d7e7e9")) +
  scale_x_continuous(breaks = c(1, 5, 10, 15, 20, 25, 31)) +
  labs(x = "Day", y = "Month", fill = NULL) +
  theme(legend.position = "bottom")

# オゾン濃度の記録と気温（発展） ----

june_weather <- air |>
  filter(Month == 6) |>
  mutate(
    ozone_record = if_else(is.na(Ozone), "Missing", "Recorded"),
    temp_c = (Temp - 32) * 5 / 9
  )
june_weather |>
  filter(Day %in% c(9, 11)) |>
  select(Day, Ozone, ozone_record, Temp, temp_c)

june_weather |>
  filter(Temp >= 85) |>
  select(Day, Temp, temp_c, Ozone, ozone_record)

june_weather |>
  group_by(ozone_record) |>
  summarize(
    days = n(),
    mean_temp_f = mean(Temp),
    mean_temp_c = mean(temp_c)
  )

ggplot(june_weather, aes(x = Day, y = temp_c)) +
  geom_line(color = "grey63", linewidth = 0.5) +
  geom_point(aes(shape = ozone_record, color = ozone_record), size = 2.5) +
  scale_shape_manual(values = c(Missing = 1, Recorded = 16)) +
  scale_color_manual(values = c(Missing = "#965137", Recorded = "#22687a")) +
  scale_x_continuous(breaks = c(1, 5, 10, 15, 20, 25, 30)) +
  labs(
    x = "Day in June 1973",
    y = "Daily maximum (°C)",
    shape = "Ozone",
    color = "Ozone"
  ) +
  theme(legend.position = "bottom")

# 6 月の気温 ----

# 1. `june_weather` で，`Temp >= 85` を満たす日と `temp_c >= 30` を満たす日は同じでしょうか。30 ℃ を °F に換算してから，それぞれの条件で日付を取り出して確かめてください。

# 問 1 のコード

# 回答
#

# 2. 6 月 21 日から 30 日までを取り出し，気温の値がそろっていることと，オゾン濃度に一つも値がないことを別々に確かめます。この期間の平均を求められるのは，この 2 列のうちどちらでしょう。

# 問 2 のコード

# 回答
#

# 3. 「気温が高い日にはオゾン濃度の記録がない」といえるでしょうか。6 月の表から反例となる日を一つ挙げ，その日の気温とオゾン濃度を示してください。何 °F 以上を高温としたかも書きましょう。

# 問 3 のコード

# 回答
#
