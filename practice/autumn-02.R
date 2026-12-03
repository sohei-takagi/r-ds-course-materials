# 第 17 章　ブートストラップ
# 第 2 部　統計的推測と予測

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# 復元抽出 ----

library(tidyverse)

cards <- c(2, 4, 9)
outcomes <- tidyr::expand_grid(first = cards, second = cards, third = cards) |>
  mutate(average = (first + second + third) / 3)
outcomes
outcomes |>
  count(average = round(average, digits = 2), name = "ways")

# 同じ日が何回選ばれるか ----

chosen <- c(1, 1, 3)
data.frame(draw = seq_along(chosen), card = chosen, count = cards[chosen])
tabulate(chosen, nbins = 3)
mean(cards[chosen])
weighted.mean(cards, w = tabulate(chosen, nbins = 3))

patterns <- expand_grid(first = 1:3, second = 1:3, third = 1:3)
unique_cards <- apply(patterns, MARGIN = 1, FUN = n_distinct)
table(unique_cards)
sum(unique_cards == 3) / nrow(patterns)

# 復元と反復の区別 ----

set.seed(73)
without_replacement <- replicate(10, mean(sample(x = cards, size = 3, replace = FALSE)))
with_replacement <- replicate(10, mean(sample(x = cards, size = 3, replace = TRUE)))
round(rbind(without_replacement, with_replacement), digits = 2)

# ブートストラップによる区間推定 ----

bike <- readr::read_csv(file = "data/bike-day.csv", show_col_types = FALSE)
set.seed(412)
rows <- sample.int(nrow(bike), size = 30, replace = FALSE)
sample_days <- bike |>
  slice(rows)
observed <- sample_days$cnt
sample_days |>
  summarize(days = n(), average = mean(cnt), sd = sd(cnt))

set.seed(413)
boot_means <- replicate(4000, {
  rows <- sample.int(length(observed), size = length(observed), replace = TRUE)
  mean(observed[rows])
})
limits <- quantile(boot_means, c(0.025, 0.975))
round(c(bootstrap_se = sd(boot_means), limits))

tibble(mean_rentals = boot_means) |>
  ggplot(aes(x = mean_rentals)) +
  geom_histogram(bins = 25, fill = "#b7d8ca", color = "white") +
  geom_vline(xintercept = limits, linetype = "dashed", linewidth = 0.7) +
  geom_vline(xintercept = mean(observed), linewidth = 0.8) +
  labs(x = "Resampled mean daily rentals", y = "Number of resamples") +
  theme_minimal(base_size = 12)

# 分位点の取り出し方 ----

eleven <- sort(boot_means[1:11])
round(eleven, digits = 1)
c(second = eleven[2], middle = eleven[6], tenth = eleven[10])
quantile(eleven, c(0.1, 0.5, 0.9))

# 観測日の範囲との比較 ----

interval_for_days <- quantile(observed, c(0.025, 0.975))
interval_for_mean <- quantile(boot_means, c(0.025, 0.975))
round(rbind(observed_day = interval_for_days,
            resampled_mean = interval_for_mean))

# 標準誤差との照合 ----

n <- length(observed)
population_n <- nrow(bike)
independent_se <- sd(observed) / sqrt(n)
finite_se <- independent_se * sqrt(1 - n / population_n)
data.frame(
  method = c("resampling", "independent", "finite population"),
  standard_error = round(c(sd(boot_means), independent_se, finite_se), digits = 1)
)

# シミュレーション回数の点検 ----

bootstrap_mean <- function(values, repetitions) {
  n <- length(values)
  replicate(repetitions, {
    rows <- sample.int(n, size = n, replace = TRUE)
    mean(values[rows])
  })
}

set.seed(94)
all_draws <- bootstrap_mean(observed, 4000)
runs <- c(80, 400, 2000, 4000)
endpoints <- t(sapply(runs, function(b) {
  quantile(all_draws[seq_len(b)], c(0.025, 0.975))
}))
data.frame(repetitions = runs, lower = round(endpoints[, 1]),
           upper = round(endpoints[, 2]))

# 統計量の選び方（補足） ----

set.seed(822)
boot_stats <- replicate(2000, {
  indices <- sample.int(length(observed), size = length(observed), replace = TRUE)
  one_sample <- observed[indices]
  c(mean = mean(one_sample), median = median(one_sample))
})
dim(boot_stats)
round(boot_stats[, 1:4], digits = 1)

stat_interval <- function(values) {
  c(
    lower = unname(quantile(values, 0.025)),
    middle = unname(median(values)),
    upper = unname(quantile(values, 0.975)),
    different_values = n_distinct(values)
  )
}
round(t(apply(boot_stats, 1, stat_interval)), digits = 1)
c(observed_mean = mean(observed), observed_median = median(observed))

stat_table <- tibble(Mean = boot_stats["mean", ], Median = boot_stats["median", ]) |>
  tidyr::pivot_longer(everything(), names_to = "statistic", values_to = "rentals")
observed_stats <- tibble(
  statistic = c("Mean", "Median"), rentals = c(mean(observed), median(observed))
)

ggplot(stat_table, aes(x = rentals, y = statistic)) +
  geom_boxplot(fill = "#a7c9d1", width = 0.5) +
  geom_point(data = observed_stats, shape = 18, size = 3, color = "#203f4b") +
  labs(x = "Daily rentals", y = NULL) +
  theme_minimal(base_size = 12) +
  theme(plot.margin = margin(5.5, 15, 5.5, 5.5))

# 最大値の例 ----

set.seed(823)
boot_max <- replicate(1500, {
  rows <- sample.int(length(observed), size = length(observed), replace = TRUE)
  max(observed[rows])
})
c(
  sample_max = max(observed),
  highest_bootstrap_max = max(boot_max),
  all_days_max = max(bike$cnt),
  share_equal_to_sample_max = mean(boot_max == max(observed))
)

# まれな出来事の割合 ----

no_shortage <- rep(0, 10)
one_shortage <- c(1, rep(0, 9))
set.seed(824)
share_no <- bootstrap_mean(no_shortage, 2000)
share_one <- bootstrap_mean(one_shortage, 2000)
rbind(
  none_seen = quantile(share_no, c(0.025, 0.5, 0.975)),
  one_seen = quantile(share_one, c(0.025, 0.5, 0.975))
)

# 標本の集め方と区間の限界 ----

# 区間の被覆率 ----

one_survey <- function(counts, days = 30, repetitions = 500) {
  rows <- sample.int(length(counts), size = days, replace = FALSE)
  survey_values <- counts[rows]
  boot <- bootstrap_mean(survey_values, repetitions)
  c(estimate = mean(survey_values),
    lower = unname(quantile(boot, 0.025)),
    upper = unname(quantile(boot, 0.975)))
}
set.seed(213)
surveys <- t(replicate(120, one_survey(bike$cnt)))
head(round(surveys), n = 3)

truth <- mean(bike$cnt)
contains_mean <- surveys[, "lower"] <= truth & truth <= surveys[, "upper"]
c(covered = sum(contains_mean), trials = length(contains_mean),
  proportion = mean(contains_mean))

shown <- as_tibble(surveys) |>
  mutate(survey = row_number(), covered = contains_mean) |>
  slice_head(n = 25)

ggplot(shown, aes(y = survey)) +
  geom_vline(xintercept = truth, linetype = "dashed") +
  geom_segment(
    aes(x = lower, xend = upper, yend = survey, color = covered),
    linewidth = 0.8
  ) +
  geom_point(aes(x = estimate, shape = covered)) +
  scale_shape_manual(values = c("FALSE" = 17, "TRUE" = 16)) +
  scale_color_manual(values = c("FALSE" = "#ac4f28", "TRUE" = "#33667a")) +
  scale_y_reverse(breaks = c(1, 5, 10, 15, 20, 25), minor_breaks = NULL) +
  labs(x = "Mean daily rentals", y = "Survey") +
  guides(color = "none", shape = "none") +
  theme_minimal(base_size = 12)

shown |>
  filter(survey %in% c(1, 22)) |>
  select(survey, lower, upper, covered) |>
  mutate(across(c(lower, upper), round)) |>
  as.data.frame()

# 母集団を代表しない標本 ----

january_days <- head(bike$cnt, n = 30)
set.seed(420)
january_boot <- bootstrap_mean(january_days, 2000)
c(center = mean(january_days), quantile(january_boot, c(0.025, 0.975)))

# 対応を保った再標本化（補足） ----

paired <- sample_days |>
  select(dteday, registered, casual) |>
  mutate(difference = registered - casual)
paired
paired |>
  summarize(
    mean_of_daily_differences = mean(difference),
    difference_of_two_means = mean(registered) - mean(casual)
  )

set.seed(826)
i <- sample.int(nrow(paired), size = nrow(paired), replace = TRUE)
paired[i[1:5], ]
c(
  by_differences = mean(paired$difference[i]),
  by_columns = mean(paired$registered[i]) - mean(paired$casual[i])
)

set.seed(827)
both_methods <- replicate(2500, {
  i <- sample.int(nrow(paired), nrow(paired), replace = TRUE)
  j <- sample.int(nrow(paired), nrow(paired), replace = TRUE)
  c(
    paired_days = mean(paired$registered[i] - paired$casual[i]),
    separate_columns = mean(paired$registered[i] - paired$casual[j])
  )
})
round(
  cbind(
    mean_difference = rowMeans(both_methods),
    standard_error = apply(both_methods, 1, sd)
  ),
  digits = 1
)

# 同じ人の複数回の記録 ----

commute <- tibble(
  person = rep(1:4, each = 2),
  day = rep(1:2, times = 4),
  minutes = c(12, 14, 33, 35, 47, 51, 66, 70)
)
commute
by_person <- commute |>
  group_by(person) |>
  summarize(minutes = mean(minutes), .groups = "drop")
by_person

set.seed(828)
person_boot <- bootstrap_mean(by_person$minutes, 2000)
row_boot <- bootstrap_mean(commute$minutes, 2000)
probs <- c(0.025, 0.5, 0.975)
round(
  rbind(
    student_unit = quantile(person_boot, probs = probs),
    row_unit = quantile(row_boot, probs = probs)
  ),
  digits = 1
)

# 連続した観測の再標本化（補足） ----

sales <- tibble(
  day = 1:8,
  pair = rep(1:4, each = 2),
  units = c(12, 14, 30, 32, 55, 57, 18, 20)
)
sales |>
  group_by(pair) |>
  summarize(
    first_day = min(day), last_day = max(day),
    first_count = first(units), second_count = last(units),
    average = mean(units), .groups = "drop"
  )

set.seed(829)
chosen_pairs <- sample(1:4, size = 4, replace = TRUE)
tibble(draw = 1:4, pair = chosen_pairs) |>
  left_join(sales, by = "pair", relationship = "many-to-many") |>
  arrange(draw, day)

pair_means <- sales |>
  group_by(pair) |>
  summarize(average = mean(units), .groups = "drop")
set.seed(830)
by_pair <- bootstrap_mean(pair_means$average, 3000)
by_day <- bootstrap_mean(sales$units, 3000)
tibble(pair = by_pair, day = by_day) |>
  pivot_longer(everything(), names_to = "unit", values_to = "estimate") |>
  group_by(unit) |>
  summarize(
    center = mean(estimate), standard_error = sd(estimate),
    lower = quantile(estimate, 0.025), upper = quantile(estimate, 0.975),
    .groups = "drop"
  )

# 平均の分布と 1 日の分布 ----

sampled_counts <- tibble(
  quantity = "Observed day", rentals = observed
)
resampled_means <- tibble(
  quantity = "Resampled mean", rentals = boot_means
)
for_plot <- bind_rows(sampled_counts, resampled_means) |>
  mutate(quantity = factor(quantity, levels = c("Observed day", "Resampled mean")))
for_plot |>
  count(quantity)

ggplot(for_plot, aes(x = rentals)) +
  geom_histogram(binwidth = 400, boundary = 0, fill = "#79abb9", color = "white") +
  facet_wrap(vars(quantity), ncol = 1, scales = "free_y") +
  labs(x = "Daily rentals", y = "Number of values in bin") +
  theme_minimal(base_size = 12)

# 標準誤差を使う区間 ----

point <- mean(observed)
boot_se <- sd(boot_means)
intervals <- tibble(
  method = c("Percentile", "Symmetric"),
  lower = c(unname(quantile(boot_means, 0.025)), point - 1.96 * boot_se),
  upper = c(unname(quantile(boot_means, 0.975)), point + 1.96 * boot_se)
) |>
  mutate(width = upper - lower, left = point - lower, right = upper - point)
intervals

event_sales <- c(9, 10, 8, 11, 12, 10, 9, 11, 100)
set.seed(831)
event_results <- replicate(3000, {
  resample <- sample(event_sales, size = length(event_sales), replace = TRUE)
  c(events = sum(resample == 100), average = mean(resample))
})
as_tibble(t(event_results)) |>
  group_by(events) |>
  summarize(
    repetitions = n(), low_mean = min(average), high_mean = max(average),
    .groups = "drop"
  )

# 二つの乱数の役割 ----

interval_check <- function(survey_seed, resample_seed) {
  set.seed(survey_seed)
  sampled <- bike |>
    slice_sample(n = 30)
  set.seed(resample_seed)
  means <- bootstrap_mean(sampled$cnt, 2000)
  tibble(
    first_date_drawn = sampled$dteday[1],
    observed_mean = mean(sampled$cnt),
    lower = unname(quantile(means, 0.025)),
    upper = unname(quantile(means, 0.975))
  )
}
bind_rows(
  same_a = interval_check(100, 10),
  same_b = interval_check(100, 10),
  different_resampling = interval_check(100, 20),
  different_observations = interval_check(200, 10),
  .id = "run"
)

# 演習 ----

# 15〜20 分で「今回の区間は何に対するものか」を調べます。

# 1. `mean(bike$cnt)` で 731 日の貸出件数の平均を求めてください。全 731 日から無作為に選んだ 30 日で作った区間 `limits` は，この平均を含みますか。この 1 回の結果から，同じ調査を繰り返せば区間の 95 % が全日平均を含むといえるでしょうか。理由も説明してください。

# 問 1 のコード

# 回答
#

# 2. `july <- filter(bike, yr == 1, mnth == 7)` で 2012 年 7 月の記録をすべて取り出し，その月の日平均を求めてください。次に，`set.seed(9002)` を実行し，`bootstrap_mean(july$cnt, 4000)` の 2.5 % 点と 97.5 % 点を求めます。この区間は 2 年間の全日平均を含みますか。引き直すとき，どの日が選ばれ得たでしょうか。

# 問 2 のコード

# 回答
#

# 3. 2012 年 7〜8 月の日平均を知りたい場合と，2 年間の日平均を知りたい場合で，くじに入れる日付はどう変わりますか。それぞれについて調査対象と抽出方法を一文ずつ提案してください。

# 問 3 のコード

# 回答
#

# 検算 ----

july_check <- bike |>
  filter(yr == 1, mnth == 7)
july_check |>
  summarize(first = min(dteday), last = max(dteday), days = n(), average = mean(cnt))

set.seed(9002)
quantile(bootstrap_mean(july_check$cnt, 4000), c(0.025, 0.975))
