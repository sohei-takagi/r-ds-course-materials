# 第 4 章　分布と代表値
# 第 1 部　データの整理と可視化

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# 度数分布 ----

# 1 週間の気温 ----

library(tidyverse)
weather <- read_csv(file = "data/kanagawa-temperature.csv", show_col_types = FALSE)
week <- weather |>
  slice_head(n = 7) |>
  select(date, yokohama_max_c)
week

filter(week, yokohama_max_c < 25)

filter(week, yokohama_max_c >= 25 & yokohama_max_c < 30)

# 階級と度数 ----

limits <- c(20, 25, 30, 35, 40)
week_grouped <- week |>
  mutate(interval = cut(yokohama_max_c, breaks = limits, right = FALSE))
week_grouped

count(week_grouped, interval, .drop = FALSE)

# ひと夏の度数分布 ----

temp_c <- weather$yokohama_max_c
length(temp_c)
sum(is.na(temp_c))
range(temp_c)

summer_counts <- weather |>
  mutate(interval = cut(yokohama_max_c, breaks = limits, right = FALSE)) |>
  count(interval, .drop = FALSE)
summer_counts
sum(summer_counts$n)

39 + 22
sum(temp_c >= 30)
round(100 * sum(temp_c >= 30) / length(temp_c), digits = 1)

# ヒストグラム ----

# 棒の位置と高さ ----

temp_plot <- ggplot(weather, aes(x = yokohama_max_c))
temp_plot +
  geom_histogram(
    binwidth = 5,
    boundary = 20,
    closed = "left",
    fill = "#368497",
    color = "white"
  ) +
  scale_x_continuous(breaks = limits) +
  labs(x = "Yokohama daily maximum (°C)", y = "Days")

# 境界の値 ----

weather |>
  filter(yokohama_max_c == 35) |>
  select(date, yokohama_max_c)
c(at_least_35 = sum(temp_c >= 35), above_35 = sum(temp_c > 35))

# 階級の幅 ----

temp_plot +
  geom_histogram(
    binwidth = 2,
    boundary = 20,
    closed = "left",
    fill = "#368497",
    color = "white"
  ) +
  scale_x_continuous(breaks = seq(22, 38, by = 2)) +
  coord_cartesian(xlim = c(21, 39), ylim = c(0, 30), expand = FALSE) +
  labs(x = "Yokohama daily maximum (°C)", y = "Days")

table(cut(temp_c, breaks = seq(22, 38, by = 2), right = FALSE))
sum(temp_c >= 34 & temp_c < 36)

# 境界を 1 ℃ ずらす ----

even_edges <- seq(22, 38, by = 2)
odd_edges <- seq(21, 39, by = 2)
table(cut(temp_c, breaks = even_edges, right = FALSE))
table(cut(temp_c, breaks = odd_edges, right = FALSE))

temp_plot +
  geom_histogram(
    binwidth = 2,
    boundary = 21,
    closed = "left",
    fill = "#368497",
    color = "white"
  ) +
  scale_x_continuous(breaks = seq(21, 39, by = 2)) +
  coord_cartesian(xlim = c(21, 39), ylim = c(0, 30), expand = FALSE) +
  labs(x = "Yokohama daily maximum (°C)", y = "Days")

# 平均値と中央値 ----

# 日最高気温の平均 ----

sum(week$yokohama_max_c)
sum(week$yokohama_max_c) / nrow(week)
mean(week$yokohama_max_c)

mean(temp_c)
round(mean(temp_c), digits = 1)

# 気温を小さい順に並べる ----

sorted_week <- sort(week$yokohama_max_c)
sorted_week
sorted_week[4]
median(week$yokohama_max_c)

sorted_temp <- sort(temp_c)
sorted_temp[c(46, 47)]
mean(sorted_temp[c(46, 47)])
median(temp_c)

# 一日の値の影響 ----

trial_c <- week$yokohama_max_c
trial_c[1] <- 257
sort(trial_c)
rbind(
  original = c(mean = mean(week$yokohama_max_c), median = median(week$yokohama_max_c)),
  changed = c(mean = mean(trial_c), median = median(trial_c))
)

# 平均とばらつき（補足） ----

# 7 日間の比較 ----

july_week <- weather |>
  filter(date >= as.Date("2024-07-06"), date <= as.Date("2024-07-12")) |>
  select(date, yokohama_max_c)
august_week <- weather |>
  filter(date >= as.Date("2024-08-22"), date <= as.Date("2024-08-28")) |>
  select(date, yokohama_max_c)
july_week
august_week

july_week |>
  summarize(days = n(), lowest = min(yokohama_max_c), highest = max(yokohama_max_c))
august_week |>
  summarize(days = n(), lowest = min(yokohama_max_c), highest = max(yokohama_max_c))

bind_rows(
  July = july_week,
  August = august_week,
  .id = "week"
) |>
  group_by(week) |>
  summarize(
    total = sum(yokohama_max_c),
    mean_c = mean(yokohama_max_c),
    span_c = max(yokohama_max_c) - min(yokohama_max_c),
    sd_c = sd(yokohama_max_c)
  )

july_c <- july_week$yokohama_max_c
squared_gaps <- (july_c - mean(july_c))^2
sqrt(sum(squared_gaps) / 7)
sqrt(sum(squared_gaps) / 6)

# 一つずつの観測点 ----

weekly_points <- bind_rows(
  "July 6-12" = july_week,
  "August 22-28" = august_week,
  .id = "period"
)
ggplot(weekly_points, aes(x = yokohama_max_c, y = period)) +
  geom_vline(xintercept = mean(july_week$yokohama_max_c), linetype = "dashed") +
  geom_point(size = 3.2, alpha = 0.8, color = "#286979") +
  scale_x_continuous(breaks = seq(26, 38, by = 2)) +
  labs(x = "Yokohama daily maximum (°C)", y = NULL)

# 中央値と範囲 ----

tibble(
  position = 1:7,
  july_c = sort(july_week$yokohama_max_c),
  august_c = sort(august_week$yokohama_max_c)
)

# 四分位数 ----

# 中央の半分 ----

quartiles <- quantile(temp_c, probs = c(0.25, 0.5, 0.75))
quartiles
IQR(temp_c)

counts <- c(
  below = sum(temp_c < quartiles[1]),
  middle = sum(temp_c >= quartiles[1] & temp_c <= quartiles[3]),
  above = sum(temp_c > quartiles[3])
)
counts

sorted_week
median(sorted_week[1:3])
quantile(sorted_week, probs = 0.25)

# 箱ひげ図 ----

weather <- weather |>
  mutate(month = format(date, "%m"))
count(weather, month)

ggplot(weather, aes(x = month, y = yokohama_max_c)) +
  geom_boxplot(width = 0.48, fill = "#b8dce0", color = "#204957") +
  labs(x = "Month (2024)", y = "Yokohama daily maximum (°C)")

august_days <- weather |>
  filter(month == "08") |>
  arrange(yokohama_max_c) |>
  select(date, yokohama_max_c)
august_days

august_temp <- august_days$yokohama_max_c
lower_quartile <- quantile(august_temp, probs = 0.25, names = FALSE)
lower_quartile
IQR(august_temp)
lower_quartile - 1.5 * IQR(august_temp)

weather |>
  group_by(month) |>
  summarize(median_c = median(yokohama_max_c), iqr_c = IQR(yokohama_max_c))

# 演習 ----

# ヒストグラムの読み取り ----

# 1. 階級の幅が 5 ℃ の図から，25 ℃ 以上 35 ℃ 未満の日が何日あったかを読み取ってください。次に `sum(temp_c >= 25 & temp_c < 35)` で確かめます。二つの棒のうち，どの範囲の日数を足したかを書き添えましょう。

# 問 1 のコード

# 回答
#

temp_plot +
  geom_histogram(
    binwidth = 1,
    boundary = 20,
    closed = "left",
    fill = "#368497",
    color = "white"
  ) +
  scale_x_continuous(breaks = seq(22, 38, by = 2)) +
  scale_y_continuous(breaks = seq(0, 16, by = 4)) +
  labs(x = "Yokohama daily maximum (°C)", y = "Days")

# 2. 「階級の幅」で描いた図の `binwidth` を変え，見本と同じ幅の棒を描いてください。横軸の目盛りは 2 ℃ 刻みのままです。最も高い棒には，何 ℃ 以上何 ℃ 未満の日が何日入っていますか。

# 問 2 のコード

# 回答
#

# 3. 階級の幅が 2 ℃ の図を二つ見比べましょう。35 ℃ 以上の日数が棒の高さから分かるのは，偶数の気温で区切った図と，奇数の気温で区切った図のどちらでしょうか。それぞれの図で 35 ℃ の位置を確かめてください。

# 問 3 のコード

# 回答
#

one_degree <- cut(temp_c, breaks = seq(22, 38, by = 1), right = FALSE)
sort(table(one_degree), decreasing = TRUE)[1:4]

# 代表値から書く一文 ----

weather |>
  filter(month %in% c("07", "08")) |>
  group_by(month) |>
  summarize(
    mean_c = mean(yokohama_max_c), median_c = median(yokohama_max_c),
    max_c = max(yokohama_max_c)
  )

# 1. 表を基に，平均値について 1 文，最高の日について 1 文を書いてください。「横浜」「日最高気温」「2024 年」を一度は入れます。

# 問 1 のコード

# 回答
#

# 2. 7 月と 8 月の中央値の差を求めます。月内のばらつきと比べてどれくらいかを箱ひげ図で確認し，中央値を比較するだけでは読み落とす特徴を一つ挙げてください。

# 問 2 のコード

# 回答
#

# 3. 毎日測った数字の中に含まれている必要があるのは，平均値，中央値，最大値のうちどれでしょう。92 日分の気温について `median(temp_c) %in% temp_c` の結果と，定義の両方を使って考えてください。

# 問 3 のコード

# 回答
#

# 期間別の度数と割合（補足） ----

period_counts <- weather |>
  mutate(
    period = if_else(month == "08", "8 月", "6〜7 月"),
    interval = cut(yokohama_max_c, breaks = limits, right = FALSE)
  ) |>
  count(period, interval, name = "days", .drop = FALSE)
period_counts

period_counts |>
  group_by(period) |>
  mutate(
    total_days = sum(days),
    percent = round(100 * days / total_days, digits = 1)
  ) |>
  ungroup()

# 日付順と気温順（補足） ----

ggplot(week, aes(x = date, y = yokohama_max_c)) +
  geom_line(color = "#368497") +
  geom_point(size = 2.5, color = "#205568") +
  scale_x_date(date_breaks = "1 day", date_labels = "%m/%d") +
  labs(x = "Date (2024)", y = "Yokohama daily maximum (°C)")

reversed_c <- rev(week$yokohama_max_c)
week |>
  mutate(reversed = reversed_c)
table(cut(reversed_c, breaks = limits, right = FALSE))

# 累積度数と割合（発展） ----

thresholds_c <- c(25, 30, 35)
c(sum(temp_c <= 25), sum(temp_c <= 30), sum(temp_c <= 35))

at_or_below <- c(sum(temp_c <= 25), sum(temp_c <= 30), sum(temp_c <= 35))
data.frame(
  threshold_c = thresholds_c,
  days_at_or_below = at_or_below,
  percent_at_or_below = round(100 * at_or_below / length(temp_c), digits = 1)
)

at_most <- ecdf(temp_c)
at_most(thresholds_c)
at_most(35) * length(temp_c)

ggplot(weather, aes(x = yokohama_max_c)) +
  stat_ecdf(geom = "step", linewidth = 0.8, color = "#286779") +
  geom_vline(xintercept = 35, linetype = "dotted") +
  geom_point(
    data = data.frame(x = 35, y = at_most(35)),
    mapping = aes(x = x, y = y),
    inherit.aes = FALSE, size = 2.8, color = "#713329"
  ) +
  scale_y_continuous(breaks = seq(0, 1, by = 0.25)) +
  labs(x = "Yokohama daily maximum (°C)", y = "Proportion at or below")

# 1. `sum(temp_c < 35)` と `sum(temp_c <= 35)` を比べ，35.0 ℃ の直前と直後で縦の値がどれだけ違うかを，日数と割合で説明してください。

# 問 1 のコード

# 回答
#

# 2. `at_most(median(temp_c))` を求めます。この夏の中央値 32.25 ℃ の位置で割合がいくつになるか，46 番目と 47 番目の観測値も使って説明してください。

# 問 2 のコード

# 回答
#

# 3. 「2024 年 6 月から 8 月の横浜では，観測した日のおよそ 8 割で日最高気温が 35 ℃ 以下だった」という説明を，92 日の表で確かめてください。同じ文の「以下」を「未満」に替えたら，分子はいくつに変わるでしょう。

# 問 3 のコード

# 回答
#
