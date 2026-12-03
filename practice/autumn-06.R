# 第 21 章　残差と予測区間
# 第 2 部　統計的推測と予測

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# 実測値と残差 ----

library(tidyverse)

weather <- readr::read_csv(file = "data/kanagawa-temperature.csv", show_col_types = FALSE) |>
  arrange(date)
fit <- lm(formula = ebina_max_c ~ yokohama_max_c, data = weather)
weather <- weather |>
  mutate(fitted = as.numeric(fitted(fit)), residual = as.numeric(residuals(fit)))
weather |>
  select(date, yokohama_max_c, ebina_max_c, fitted, residual) |>
  filter(date %in% as.Date(c("2024-06-01", "2024-06-02"))) |>
  mutate(across(c(fitted, residual), function(x) round(x, digits = 2))) |>
  as.data.frame()

c(mean_residual = mean(weather$residual),
  mean_absolute_residual = mean(abs(weather$residual)))

# 残差の大きさ ----

four <- weather |>
  slice_head(n = 4) |>
  mutate(absolute = abs(residual), squared = residual^2)
four |>
  select(ebina_max_c, fitted, residual, absolute, squared) |>
  mutate(across(everything(), ~ round(.x, digits = 2)))

error_summary <- function(errors) {
  c(
    signed_mean = mean(errors),
    mean_absolute = mean(abs(errors)),
    root_mean_square = sqrt(mean(errors^2)),
    largest_absolute = max(abs(errors))
  )
}
round(
  rbind(first_four = error_summary(four$residual),
        all_days = error_summary(weather$residual)),
  digits = 2
)

rbind(
  four_small = error_summary(c(-1, -1, 1, 1)),
  one_large = error_summary(c(0, 0, 0, 4))
)

within_half <- abs(weather$residual) <= 0.5
within_one <- abs(weather$residual) <= 1
data.frame(
  tolerance_deg_c = c(0.5, 1),
  within = c(sum(within_half), sum(within_one)),
  total = nrow(weather),
  share = c(mean(within_half), mean(within_one))
)

# 全体のばらつきと残差 ----

mean_only_error <- weather$ebina_max_c - mean(weather$ebina_max_c)
total_ss <- sum(mean_only_error^2)
residual_ss <- sum(weather$residual^2)
c(
  mean_only_ss = total_ss,
  regression_ss = residual_ss,
  fraction_remaining = residual_ss / total_ss,
  r_squared = 1 - residual_ss / total_ss
)

# 残差プロット ----

ggplot(weather, aes(x = yokohama_max_c, y = residual)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_point(alpha = 0.7, color = "#23536b") +
  labs(x = "Yokohama (deg C)", y = "Residual (deg C)") +
  theme_minimal(base_size = 12)

# 日付順の残差 ----

ggplot(weather, aes(x = date, y = residual)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line(linewidth = 0.45, color = "#829ba6") +
  geom_point(size = 1.3, color = "#23536b") +
  scale_x_date(
    breaks = as.Date(c(
      "2024-06-01", "2024-06-15", "2024-07-01", "2024-07-15",
      "2024-08-01", "2024-08-15", "2024-08-31"
    )),
    date_labels = "%m/%d"
  ) +
  labs(x = "Date (month/day)", y = "Residual (deg C)") +
  theme_minimal(base_size = 12)

# 日付への照合 ----

large_days <- weather |>
  arrange(desc(abs(residual))) |>
  slice_head(n = 5) |>
  select(date, yokohama_max_c, ebina_max_c, fitted, residual, ebina_quality) |>
  mutate(across(c(fitted, residual), ~ round(.x, digits = 2)))
large_days

# 月ごとのずれ ----

weather <- weather |>
  mutate(month = format(date, "%Y-%m"))
monthly <- weather |>
  group_by(month) |>
  summarize(
    days = n(), average = mean(residual),
    mean_absolute = mean(abs(residual)), sd = sd(residual),
    .groups = "drop"
  )
monthly

# 隣り合う日の残差 ----

daily <- weather |>
  arrange(date)
adjacent <- daily |>
  transmute(yesterday = lag(residual), today = residual) |>
  tidyr::drop_na(yesterday)
nrow(adjacent)
adjacent
cor(adjacent$yesterday, adjacent$today)

set.seed(2406)
shuffled <- daily[sample(seq_len(nrow(daily))), ]
shuffled_fit <- lm(formula = ebina_max_c ~ yokohama_max_c, data = shuffled)
round(rbind(original = coef(fit), shuffled = coef(shuffled_fit)), digits = 4)
c(
  date_order = cor(adjacent$yesterday, adjacent$today),
  shuffled_order = cor(head(shuffled$residual, -1), tail(shuffled$residual, -1))
)

# 残差の曲がりと広がり（補足） ----

set.seed(2601)
x_model <- seq(23, 37, length.out = 80)
noise <- rnorm(length(x_model))
examples <- tibble(
  x = x_model,
  straight = 0.5 + x + 0.5 * noise,
  curved = 0.5 + x + 0.06 * (x - 30)^2 + 0.5 * noise,
  increasing_spread = 0.5 + x + (0.15 + 0.1 * (x - 23)) * noise
) |>
  tidyr::pivot_longer(
    cols = -x, names_to = "pattern", values_to = "outcome"
  ) |>
  mutate(pattern = factor(
    pattern, levels = c("straight", "curved", "increasing_spread")
  ))
examples |>
  group_by(pattern) |>
  summarize(days = n(), from = min(x), to = max(x), .groups = "drop")

example_residuals <- examples |>
  group_by(pattern) |>
  mutate(residual = as.numeric(residuals(lm(formula = outcome ~ x)))) |>
  ungroup()
example_residuals |>
  select(pattern, x, outcome, residual) |>
  filter(x == min(x))

ggplot(example_residuals, aes(x = x, y = residual)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_point(size = 1.1, alpha = 0.75, color = "#23536b") +
  facet_wrap(
    vars(pattern), nrow = 1,
    labeller = as_labeller(c(
      straight = "Straight", curved = "Curved", increasing_spread = "Wider spread"
    ))
  ) +
  labs(x = "Input (deg C)", y = "Residual (deg C)") +
  theme_minimal(base_size = 11)

# 数値での確認 ----

pattern_summary <- example_residuals |>
  mutate(region = case_when(
    x < 27 ~ "low", x > 33 ~ "high", .default = "middle"
  )) |>
  group_by(pattern, region) |>
  summarize(
    days = n(), center = mean(residual), spread = sd(residual),
    .groups = "drop"
  )
pattern_summary |>
  mutate(across(c(center, spread), ~ round(.x, digits = 2)))

# 曲がりに項を足す ----

curved_days <- example_residuals |>
  filter(pattern == "curved") |>
  mutate(distance_squared = (x - 30)^2)
curved_fit <- lm(formula = outcome ~ x + distance_squared, data = curved_days)
curved_days |>
  mutate(residual_curve = as.numeric(residuals(curved_fit))) |>
  summarize(
    straight_rmse = sqrt(mean(residual^2)),
    curved_rmse = sqrt(mean(residual_curve^2)),
    estimated_quadratic_term = unname(coef(curved_fit)["distance_squared"])
  )

# 気温の記録に戻る ----

temperature_bins <- weather |>
  mutate(
    group = cut(
      yokohama_max_c, breaks = c(20, 25, 30, 35, 40),
      right = FALSE, include.lowest = TRUE
    )
  ) |>
  group_by(group) |>
  summarize(
    days = n(), center = mean(residual), spread = sd(residual),
    .groups = "drop"
  )
temperature_bins |>
  mutate(across(c(center, spread), ~ round(.x, digits = 2)))

# 信頼区間と予測区間 ----

at_30 <- data.frame(yokohama_max_c = 30)
mean_interval <- predict(fit, newdata = at_30, interval = "confidence", level = 0.95)
day_interval <- predict(fit, newdata = at_30, interval = "prediction", level = 0.95)
round(rbind(mean_temp = mean_interval[1, ], one_day = day_interval[1, ]), digits = 2)

# 区間の幅 ----

x <- weather$yokohama_max_c
n <- length(x)
s_xx <- sum((x - mean(x))^2)
residual_sd <- sqrt(sum(weather$residual^2) / (n - 2))
c(
  n = n, mean_x = mean(x), sum_of_squares_x = s_xx,
  from_formula = residual_sd, from_lm = sigma(fit)
)

x0 <- 30
h0 <- 1 / n + (x0 - mean(x))^2 / s_xx
mean_se <- residual_sd * sqrt(h0)
one_day_se <- residual_sd * sqrt(1 + h0)
c(h0 = h0, mean_se = mean_se, one_day_se = one_day_se)

t_value <- qt(0.975, df = n - 2)
estimate <- unname(predict(fit, newdata = at_30))
interval_from_se <- function(center, standard_error, t_value) {
  c(
    lwr = center - t_value * standard_error,
    fit = center,
    upr = center + t_value * standard_error
  )
}
round(
  rbind(
    mean = interval_from_se(estimate, mean_se, t_value),
    day = interval_from_se(estimate, one_day_se, t_value)
  ),
  digits = 2
)

# 気温に応じた区間 ----

grid <- data.frame(yokohama_max_c = seq(min(x), max(x), length.out = 100))
mean_band <- predict(fit, newdata = grid, interval = "confidence")
day_band <- predict(fit, newdata = grid, interval = "prediction")
endpoints <- c(1, which.min(abs(grid$yokohama_max_c - mean(x))), nrow(grid))
round(
  data.frame(
    x = grid$yokohama_max_c[endpoints],
    mean_width = mean_band[endpoints, "upr"] - mean_band[endpoints, "lwr"],
    day_width = day_band[endpoints, "upr"] - day_band[endpoints, "lwr"]
  ),
  digits = 2
)

bands <- tibble(
  x = grid$yokohama_max_c,
  mean_lower = mean_band[, "lwr"] - mean_band[, "fit"],
  mean_upper = mean_band[, "upr"] - mean_band[, "fit"],
  day_lower = day_band[, "lwr"] - day_band[, "fit"],
  day_upper = day_band[, "upr"] - day_band[, "fit"]
)
ggplot(bands, aes(x = x)) +
  geom_ribbon(aes(ymin = day_lower, ymax = day_upper, fill = "One day")) +
  geom_ribbon(aes(ymin = mean_lower, ymax = mean_upper, fill = "Mean")) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_point(
    data = weather,
    mapping = aes(x = yokohama_max_c, y = residual),
    size = 1.2, color = "#323e40"
  ) +
  scale_fill_manual(values = c("Mean" = "#91bbc7", "One day" = "#d7e5ea")) +
  labs(
    x = "Yokohama (deg C)", y = "Difference from fitted line (deg C)",
    fill = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

# 別の期間での確かめ方（補足） ----

early <- weather |>
  filter(date < as.Date("2024-08-01"))
later <- weather |>
  filter(date >= as.Date("2024-08-01"))
early_fit <- lm(formula = ebina_max_c ~ yokohama_max_c, data = early)
later_interval <- predict(
  early_fit, newdata = later, interval = "prediction", level = 0.95
)
later |>
  bind_cols(as_tibble(later_interval)) |>
  mutate(error = ebina_max_c - fit, inside = between(ebina_max_c, lwr, upr)) |>
  summarize(
    fitted_days = nrow(early), checked_days = n(),
    mean_error = mean(error), mean_absolute = mean(abs(error)),
    in_interval = sum(inside)
  )

# 区間の被覆率（補足） ----

set.seed(2606)
toy <- data.frame(x = x, true_mean = 0.5 + x)
toy$outcome <- toy$true_mean + rnorm(nrow(toy), mean = 0, sd = 0.8)
toy_fit <- lm(formula = outcome ~ x, data = toy)
target <- data.frame(x = 30)
round(predict(toy_fit, newdata = target, interval = "confidence"), digits = 2)
round(predict(toy_fit, newdata = target, interval = "prediction"), digits = 2)

mean_ci <- predict(toy_fit, newdata = target, interval = "confidence")
day_pi <- predict(toy_fit, newdata = target, interval = "prediction")
new_day <- 30.5 + rnorm(1, sd = 0.8)
c(
  true_mean = 30.5, new_day = new_day,
  mean_in_mean_ci = mean_ci[1, "lwr"] <= 30.5 & 30.5 <= mean_ci[1, "upr"],
  day_in_day_pi = day_pi[1, "lwr"] <= new_day & new_day <= day_pi[1, "upr"]
)

in_interval <- function(value, limits) {
  unname(limits[1, "lwr"] <= value & value <= limits[1, "upr"])
}
one_trial <- function() {
  y <- 0.5 + x + rnorm(length(x), sd = 0.8)
  fit <- lm(formula = y ~ x)
  ci <- predict(fit, newdata = target, interval = "confidence")
  pi_day <- predict(fit, newdata = target, interval = "prediction")
  new_day <- 30.5 + rnorm(1, sd = 0.8)
  c(
    mean_in_ci = in_interval(30.5, ci),
    day_in_pi = in_interval(new_day, pi_day),
    day_in_ci = in_interval(new_day, ci)
  )
}
set.seed(2607)
covered <- replicate(400, one_trial())
data.frame(
  covered = rowSums(covered),
  trials = ncol(covered),
  share = rowMeans(covered)
)

# 特定の日の影響 ----

largest_error <- which.max(abs(weather$residual))
quality_flag <- which(weather$ebina_quality != "normal")
weather[
  c(largest_error, quality_flag),
  c("date", "yokohama_max_c", "ebina_max_c", "ebina_quality", "residual")
]

variants <- list(
  all_days = weather,
  without_largest_error = weather[-largest_error, ],
  normal_only = subset(weather, ebina_quality == "normal")
)
check_variant <- function(d) {
  local_fit <- lm(formula = ebina_max_c ~ yokohama_max_c, data = d)
  interval <- predict(local_fit, newdata = at_30, interval = "prediction")
  c(
    days = nrow(d),
    estimate = unname(interval[1, "fit"]),
    width = unname(interval[1, "upr"] - interval[1, "lwr"])
  )
}
round(t(sapply(variants, check_variant)), digits = 3)

# 残差の単位 ----

weather$ebina_max_f <- 32 + 1.8 * weather$ebina_max_c
fit_f <- lm(formula = ebina_max_f ~ yokohama_max_c, data = weather)
c(
  largest_conversion_error = max(abs(residuals(fit_f) - 1.8 * weather$residual)),
  rmse_deg_f = sqrt(mean(residuals(fit_f)^2)),
  rmse_deg_c = sqrt(mean(weather$residual^2)),
  r2_f = summary(fit_f)$r.squared, r2_c = summary(fit)$r.squared
)

# 何についての区間か ----

# 演習 ----

# 15〜20 分を目安に，横浜が暑かった日に海老名の気温をどこまで説明できるかを確かめます。

# 1. `slice_min(weather, residual, n = 1)` と `slice_max(weather, residual, n = 1)` で，残差が最も小さい日と大きい日を取り出します。それぞれ海老名の実測値から当てはめ値を引き，どちらの日に回帰式が高めに見積もったか確かめてください。次に片方の日を選び，日付順の残差の図で前日と翌日の点を探します。どちらも選んだ日と同じ側にありますか。残差 0 の破線を基準に説明してください。

# 問 1 のコード

# 回答
#

# 2. `data.frame(yokohama_max_c = c(26, 36))` に対する二種類の区間を作ります。区間の幅は `upr - lwr` で求まります。横浜が同じ気温でも，平均と別の 1 日とで値の幅が違う理由を書いてください。

# 問 2 のコード

# 回答
#

# 3. 横浜の最高気温が 29〜31 ℃ だった日に絞り，日数と，実際の海老名の気温の最小・最大を求めます。この範囲と，横浜がちょうど 30 ℃ のときの予測区間が一致する必要はあるでしょうか。比較対象と，値の求め方をそれぞれ確かめて答えてください。

# 問 3 のコード

# 回答
#

# 検算 ----

bind_rows(
  slice_min(weather, residual, n = 1, with_ties = FALSE),
  slice_max(weather, residual, n = 1, with_ties = FALSE)
) |>
  transmute(
    date, observed = ebina_max_c, estimate = round(fitted, digits = 2),
    residual = round(residual, digits = 2)
  ) |>
  as.data.frame()

weather |>
  filter(between(yokohama_max_c, 29, 31)) |>
  summarize(
    days = n(), days_at_30 = sum(yokohama_max_c == 30),
    lowest = min(ebina_max_c), highest = max(ebina_max_c)
  )
