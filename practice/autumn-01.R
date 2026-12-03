# 第 16 章　無作為抽出と標本平均
# 第 2 部　統計的推測と予測

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# 母集団と標本 ----

library(tidyverse)

bike <- readr::read_csv(file = "data/bike-day.csv", show_col_types = FALSE)
bike |>
  select(dteday, cnt)
bike |>
  summarize(days = n(), average = mean(cnt))

# 日付と行番号 ----

dates <- bike$dteday
calendar <- seq(as.Date("2011-01-01"), as.Date("2012-12-31"), by = "day")
c(
  rows = nrow(bike),
  unique_dates = n_distinct(dates),
  duplicated_dates = sum(duplicated(dates)),
  missing_days = sum(!calendar %in% dates)
)
table(is.na(bike$cnt))

repeated_count <- bike$cnt[which(duplicated(bike$cnt))[1]]
bike |>
  filter(cnt == repeated_count) |>
  select(dteday, cnt)
bike |>
  summarize(days = n(), different_counts = n_distinct(cnt))

# 小さな母集団での数え上げ ----

four_days <- c(2, 4, 7, 11)
pairs <- combn(x = seq_along(four_days), m = 2)
pairs
pair_means <- apply(
  X = pairs,
  MARGIN = 2,
  FUN = function(ids) mean(four_days[ids])
)
pair_means
mean(pair_means)

mean(pair_means > 6)
mean(abs(pair_means - 6) >= 2)

# 標本平均の分布 ----

set.seed(411)
selected <- sample.int(n = nrow(bike), size = 30, replace = FALSE)
selected_days <- bike |>
  slice(selected)
selected_days |>
  select(dteday, cnt)
selected_days |>
  summarize(average = mean(cnt))

draw_mean <- function(n) {
  rows <- sample.int(n = nrow(bike), size = n, replace = FALSE)
  mean(bike$cnt[rows])
}
set.seed(411)
draws_10 <- replicate(1500, draw_mean(10))
draws_30 <- replicate(1500, draw_mean(30))
draws_90 <- replicate(1500, draw_mean(90))

draws <- data.frame(n10 = draws_10, n30 = draws_30, n90 = draws_90)
round(rbind(center = sapply(draws, mean), spread = sapply(draws, sd)), digits = 1)

draw_table <- as_tibble(draws) |>
  tidyr::pivot_longer(
    cols = everything(), names_to = "sample_size", values_to = "sample_mean"
  ) |>
  mutate(sample_size = factor(
    sample_size, levels = c("n10", "n30", "n90"), labels = c("10", "30", "90")
  ))

ggplot(draw_table, aes(x = sample_size, y = sample_mean)) +
  geom_boxplot(fill = "#aed2dd", width = 0.55) +
  geom_hline(yintercept = mean(bike$cnt), linetype = "dashed") +
  labs(x = "Number of sampled days", y = "Mean daily rentals") +
  theme_minimal(base_size = 12)

# 反復回数と標本の大きさ ----

set.seed(31)
means_by_loop <- numeric(5)
for (i in seq_along(means_by_loop)) {
  means_by_loop[i] <- draw_mean(30)
}
means_by_loop

set.seed(31)
means_by_replicate <- replicate(5, draw_mean(30))
all.equal(means_by_loop, means_by_replicate)

same_draw <- replicate(5, {
  set.seed(31)
  draw_mean(30)
})
c(distinct = n_distinct(same_draw), sd = sd(same_draw))

set.seed(161)
sizes <- c(30, 90)
designs <- data.frame(
  sample_days = sizes,
  simulated_spread = sapply(sizes, function(n) sd(replicate(2000, draw_mean(n)))),
  observed_days_per_survey = sizes
)
designs

# 有限母集団での標準誤差 ----

population_size <- nrow(bike)
population_spread <- sd(bike$cnt)
n_days <- c(10, 30, 60, 90, 731)
finite_se <- population_spread / sqrt(n_days) * sqrt(1 - n_days / population_size)
data.frame(n_days, standard_error = round(finite_se, digits = 1))

sample_counts <- bike$cnt[selected]
estimated_se <- sd(sample_counts) / sqrt(length(sample_counts)) *
  sqrt(1 - length(sample_counts) / nrow(bike))
c(mean_rentals = mean(sample_counts),
  daily_sd = sd(sample_counts), mean_se = estimated_se)

# 抽出の偏り ----

bike |>
  arrange(dteday) |>
  slice_head(n = 30) |>
  summarize(days = n(), average = mean(cnt))

bike |>
  group_by(yr) |>
  summarize(days = n(), average = mean(cnt), .groups = "drop")

# 曜日を決めた調査 ----

weekly <- lapply(1:7, function(first) seq(first, nrow(bike), by = 7))
weekly_summary <- data.frame(
  first_date = bike$dteday[1:7],
  number_of_days = sapply(weekly, length),
  mean_rentals = sapply(weekly, function(i) mean(bike$cnt[i]))
)
weekly_summary

# 平日と休日の抽出 ----

bike |>
  count(workingday, holiday, name = "days")

bike |>
  group_by(workingday) |>
  summarize(days = n(), average = mean(cnt), .groups = "drop")

bike |>
  group_by(holiday) |>
  summarize(days = n(), average = mean(cnt), .groups = "drop")

off_days <- which(bike$workingday == 0)
on_days <- which(bike$workingday == 1)
set.seed(314)
off_draws <- replicate(1200, {
  ids <- sample(off_days, size = 30, replace = FALSE)
  mean(bike$cnt[ids])
})
round(
  c(
    all_days_target = mean(bike$cnt),
    off_days_target = mean(bike$cnt[off_days]),
    center_of_off_draws = mean(off_draws),
    spread_of_off_draws = sd(off_draws)
  ),
  digits = 1
)

# 抽出数と重み ----

set.seed(315)
off_sample <- sample(off_days, size = 15)
on_sample <- sample(on_days, size = 15)
estimates <- c(
  off = mean(bike$cnt[off_sample]),
  on = mean(bike$cnt[on_sample])
)
sizes_in_population <- c(off = length(off_days), on = length(on_days))
c(
  sampled_thirty = mean(bike$cnt[c(off_sample, on_sample)]),
  equally_weighted = mean(estimates),
  calendar_weighted = weighted.mean(estimates, sizes_in_population)
)

# 年ごとの抽出 ----

year_summary <- bike |>
  group_by(yr) |>
  summarize(days = n(), average = mean(cnt), .groups = "drop")
year_summary
weighted.mean(year_summary$average, w = year_summary$days)

counts_by_year <- split(bike$cnt, bike$yr)
year_sizes <- year_summary$days

set.seed(251)
stratified <- replicate(1000, {
  estimates <- sapply(counts_by_year, function(counts) {
    mean(sample(counts, size = 15, replace = FALSE))
  })
  weighted.mean(estimates, w = year_sizes)
})
c(center = mean(stratified), spread = sd(stratified))

# 偏りと外れの大きさ ----

set.seed(252)
from_first_year <- replicate(1000, mean(sample(counts_by_year[[1]], 90)))
from_both_years <- replicate(1000, draw_mean(30))
target_mean <- mean(bike$cnt)

compare_estimates <- function(estimates, target) {
  errors <- estimates - target
  c(center = mean(estimates), bias = mean(errors),
    spread = sd(estimates), rmse = sqrt(mean(errors^2)))
}
round(rbind(first_year_90 = compare_estimates(from_first_year, target_mean),
            both_years_30 = compare_estimates(from_both_years, target_mean)), digits = 1)

# 一部の日の記録が届かない場合（補足） ----

weather_groups <- bike |>
  dplyr::group_by(weathersit) |>
  dplyr::summarize(
    days = dplyr::n(),
    mean_rentals = mean(cnt),
    .groups = "drop"
  )
weather_groups

set.seed(318)
asked <- sample.int(n = nrow(bike), size = 40)
response <- bike |>
  slice(asked) |>
  select(dteday, weathersit, cnt) |>
  mutate(received = weathersit == 1, reported = if_else(received, cnt, NA_real_))
response
response |>
  summarize(
    requested = n(), received = sum(received),
    average_if_all_replied = mean(cnt),
    average_of_replies = mean(reported, na.rm = TRUE)
  )

k <- sum(response$received)
set.seed(319)
random_return <- replicate(1500, {
  returned <- sample.int(nrow(response), size = k)
  mean(response$cnt[returned])
})
c(
  random_return_center = mean(random_return),
  target_for_40 = mean(response$cnt),
  weather_based_return = mean(response$reported, na.rm = TRUE)
)

# 回収できない場合の範囲 ----

five_days <- c(20, 40, 60, NA, NA)
known_sum <- sum(five_days, na.rm = TRUE)
missing_n <- sum(is.na(five_days))
c(
  replies_only = mean(five_days, na.rm = TRUE),
  minimum_for_five = (known_sum + 0 * missing_n) / length(five_days),
  maximum_for_five = (known_sum + 100 * missing_n) / length(five_days)
)

# 調査日数の見積もり（補足） ----

se_for_n <- function(n, population_sd, population_n) {
  population_sd * sqrt((1 - n / population_n) / n)
}
cost_table <- data.frame(days = c(10, 30, 60, 90, 180))
cost_table$standard_error <- se_for_n(
  cost_table$days, sd(bike$cnt), nrow(bike)
)
cost_table$se_after_one_more <- se_for_n(
  cost_table$days + 1, sd(bike$cnt), nrow(bike)
)
cost_table$decrease <- cost_table$standard_error - cost_table$se_after_one_more
round(cost_table, digits = 2)

candidate_days <- seq_len(nrow(bike))
needed_days <- function(assumed_sd, goal_se) {
  estimated <- se_for_n(candidate_days, assumed_sd, nrow(bike))
  candidate_days[which(estimated <= goal_se)[1]]
}
assumed_spread <- c(1500, sd(bike$cnt), 2200)
data.frame(
  assumed_daily_sd = round(assumed_spread),
  required_days = sapply(assumed_spread, needed_days, goal_se = 200)
)

# 平均から合計と割合へ（補足） ----

sample_mean <- mean(bike$cnt[selected])
estimated_total <- nrow(bike) * sample_mean
round(
  c(
    observed_sum_for_30 = sum(bike$cnt[selected]),
    estimated_for_731 = estimated_total,
    actual_for_731 = sum(bike$cnt)
  )
)

# 混雑日の割合 ----

is_busy <- bike$cnt > 6000
tibble(count = bike$cnt, busy = is_busy)
c(
  busy_days = sum(is_busy),
  share_all = mean(is_busy),
  share_sample = mean(is_busy[selected])
)

set.seed(316)
sample_busy_share <- replicate(1800, {
  selected_rows <- sample.int(n = nrow(bike), size = 30)
  mean(is_busy[selected_rows])
})
busy_distribution <- as.data.frame(table(round(30 * sample_busy_share)))
names(busy_distribution) <- c("busy_days_among_30", "number_of_samples")
busy_distribution

# 貸出件数の割合と日の割合 ----

stopifnot(all(bike$registered + bike$casual == bike$cnt))
c(
  zero_rental_days = sum(bike$cnt == 0),
  event_weighted = sum(bike$registered) / sum(bike$cnt),
  day_weighted = mean(bike$registered / bike$cnt)
)

tiny <- data.frame(day = 1:2, registered = c(9, 9), total = c(10, 90))
tiny$daily_share <- tiny$registered / tiny$total
c(
  share_of_all_rentals = sum(tiny$registered) / sum(tiny$total),
  average_of_daily_shares = mean(tiny$daily_share),
  daily_shares_weighted_by_rentals = weighted.mean(tiny$daily_share, w = tiny$total)
)

# 演習 ----

# 15〜20 分で，記録係への依頼文と，その根拠になる表を作ってください。

# 1. `draw_mean(60)` を 1,500 回繰り返し，平均の中心と標準偏差を求めます。標本平均の標準偏差が 30 日のときより大きいか，小さいか，90 日のときとはどうかを予想してから結果を確かめます。

# 問 1 のコード

# 回答
#

# 2. 「祝日なら 10 日分を調べられる」と言われました。`holidays <- filter(bike, holiday == 1)` として，その 21 日のうち重複しない 10 日を選び，貸出件数の平均を記録します。これを 1,500 回繰り返し，標本平均の中心を祝日全体の日平均，2 年間の日平均と比べてください。

# 問 2 のコード

# 回答
#

# 3. 依頼主が知りたいのが「2 年間の日平均」の場合と「祝日の日平均」の場合に分けて，どの範囲から何日分の記録を頼むかを説明してください。1 問目または 2 問目で得た数値を添えます。

# 問 3 のコード

# 回答
#

# 検算 ----

n_check <- 60
sd(bike$cnt) / sqrt(n_check) * sqrt(1 - n_check / nrow(bike))
