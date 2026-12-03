# 第 20 章　単回帰分析
# 第 2 部　統計的推測と予測

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

library(tidyverse)

weather <- readr::read_csv(file = "data/kanagawa-temperature.csv", show_col_types = FALSE)
weather

# 日付による対応 ----

weather <- weather |>
  arrange(date)
weather |>
  summarize(
    rows = n(), dates = n_distinct(date),
    complete_pairs = sum(!is.na(yokohama_max_c) & !is.na(ebina_max_c)),
    first_date = min(date), last_date = max(date)
  )
tibble(gap_days = as.integer(diff(weather$date))) |>
  count(gap_days, name = "pairs")

weather <- weather |>
  mutate(ebina_minus_yokohama = ebina_max_c - yokohama_max_c)
weather |>
  select(date, yokohama_max_c, ebina_max_c, ebina_minus_yokohama)
weather |>
  mutate(comparison = case_when(
    ebina_minus_yokohama < 0 ~ "Ebina lower",
    ebina_minus_yokohama > 0 ~ "Ebina higher",
    .default = "Equal"
  )) |>
  count(comparison, name = "days")

# 見積もりの比較 ----

three <- weather |>
  slice_head(n = 3) |>
  mutate(
    error_a = ebina_max_c - yokohama_max_c,
    error_b = ebina_max_c - (yokohama_max_c + 1)
  )
three |>
  select(date, error_a, error_b)
three |>
  summarize(A = sum(error_a^2), B = sum(error_b^2))

# 全期間での比較 ----

x <- weather$yokohama_max_c
y <- weather$ebina_max_c
loss <- function(actual, estimate) {
  sum((actual - estimate)^2)
}
round(
  c(
    ebina_average = loss(y, mean(y)),
    yokohama = loss(y, x),
    yokohama_plus_one = loss(y, x + 1)
  ),
  digits = 2
)

shift <- mean(y - x)
offsets <- c(-0.5, 0, shift, 0.5, 1)
offset_table <- data.frame(
  offset = offsets,
  sum_of_squares = sapply(offsets, function(offset) loss(y, x + offset))
)
round(offset_table, digits = 3)

# 最小二乗法 ----

fit <- lm(formula = ebina_max_c ~ yokohama_max_c, data = weather)
coef(fit)

temp_range <- c(22, 39)
temperature_plot <- ggplot(weather, aes(x = yokohama_max_c, y = ebina_max_c)) +
  geom_point(alpha = 0.6, color = "#244c61") +
  coord_fixed(ratio = 1, xlim = temp_range, ylim = temp_range) +
  labs(x = "Yokohama (deg C)", y = "Ebina (deg C)") +
  theme_minimal(base_size = 12)

temperature_plot

temperature_plot +
  geom_smooth(
    method = "lm", formula = y ~ x, se = FALSE,
    linewidth = 1.15, color = "#a34422"
  ) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", linewidth = 0.55) +
  geom_text(
    data = filter(weather, date == as.Date("2024-06-01")),
    label = "6/1", hjust = 1.2, vjust = -0.4
  )

first_fitted <- unname(fitted(fit)[1])
round(c(observed = y[1], fitted = first_fitted, residual = y[1] - first_fitted), digits = 2)

# base R で回帰直線を引く ----

plot(
  ebina_max_c ~ yokohama_max_c, data = weather,
  xlim = temp_range, ylim = temp_range, asp = 1,
  xlab = "Yokohama (deg C)", ylab = "Ebina (deg C)"
)
abline(fit)

# 傾きの選択 ----

mean_x <- mean(x)
mean_y <- mean(y)
c(yokohama_mean = mean_x, ebina_mean = mean_y)
slope_candidates <- c(0, 0.8, 0.9, 1, unname(coef(fit)[2]), 1.1, 1.2)
compare_slope <- function(slope) {
  intercept <- mean_y - slope * mean_x
  loss(y, intercept + slope * x)
}
slope_table <- data.frame(
  slope = slope_candidates,
  intercept = mean_y - slope_candidates * mean_x,
  sum_of_squares = sapply(slope_candidates, compare_slope)
)
round(slope_table, digits = 3)

fine_slopes <- seq(0.8, 1.2, length.out = 101)
tibble(slope = fine_slopes, sum_of_squares = sapply(slope, compare_slope)) |>
  ggplot(aes(x = slope, y = sum_of_squares)) +
  geom_line(linewidth = 0.8, color = "#23536b") +
  annotate(
    "point", x = unname(coef(fit)[2]), y = sum(residuals(fit)^2),
    size = 3, color = "#ab4b27"
  ) +
  labs(x = "Slope (deg C per deg C)", y = "Sum of squared errors") +
  theme_minimal(base_size = 12)

# 手計算と係数 ----

small_fit <- data.frame(x = three$yokohama_max_c, y = three$ebina_max_c)
small_fit$dx <- small_fit$x - mean(small_fit$x)
small_fit$dy <- small_fit$y - mean(small_fit$y)
small_fit$product <- small_fit$dx * small_fit$dy
small_fit$square_x <- small_fit$dx^2
round(small_fit, digits = 3)

small_slope <- sum(small_fit$product) / sum(small_fit$square_x)
small_intercept <- mean(small_fit$y) - small_slope * mean(small_fit$x)
round(
  rbind(
    by_hand = c(small_intercept, small_slope),
    by_lm = coef(lm(formula = y ~ x, data = small_fit))
  ),
  digits = 4
)

slope_full <- cov(x, y) / var(x)
round(
  c(
    from_covariance = slope_full,
    from_lm = unname(coef(fit)["yokohama_max_c"]),
    intercept = mean(y) - slope_full * mean(x)
  ),
  digits = 4
)

same_temperature <- weather |>
  filter(yokohama_max_c == 24) |>
  select(date, yokohama_max_c, ebina_max_c)
same_temperature
var(same_temperature$yokohama_max_c)

# 回帰式による見積もり ----

conditions <- tibble(yokohama_max_c = c(28, 30, 32))
conditions <- conditions |>
  mutate(estimated_ebina = as.numeric(predict(fit, newdata = conditions)))
conditions |>
  mutate(estimated_ebina = round(estimated_ebina, digits = 2))
range(weather$yokohama_max_c)

# 切片の読み方 ----

weather$yokohama_from_30 <- weather$yokohama_max_c - 30
centered_fit <- lm(formula = ebina_max_c ~ yokohama_from_30, data = weather)
round(coef(centered_fit), digits = 4)
c(
  at_30 = unname(coef(centered_fit)[1]),
  original_prediction = unname(predict(
    fit, newdata = data.frame(yokohama_max_c = 30)
  ))
)

x_at_28 <- data.frame(yokohama_max_c = 28)
centered_at_28 <- data.frame(yokohama_from_30 = 28 - 30)
rbind(
  original = predict(fit, newdata = x_at_28),
  centered = predict(centered_fit, newdata = centered_at_28)
)

# 回帰と近傍の平均 ----

sum(x == 30)
band_summary <- function(width) {
  keep <- abs(x - 30) <= width
  c(
    days = sum(keep),
    mean_ebina = if (any(keep)) mean(y[keep]) else NA_real_
  )
}
widths <- c(0, 0.5, 1, 2)
data.frame(width_deg_c = widths, t(sapply(widths, band_summary)))

# 丸め方と表示桁数 ----

exact <- coef(fit)
manual_check <- tibble(yokohama_max_c = c(24, 30, 36)) |>
  mutate(
    using_three_decimals = round(exact[1], digits = 3) +
      round(exact[2], digits = 3) * yokohama_max_c,
    model_value = unname(exact[1]) + unname(exact[2]) * yokohama_max_c,
    difference = using_three_decimals - model_value
  )
manual_check

# 絶対値を使った誤差 ----

gaps <- y - x
offset_grid <- sort(unique(c(seq(-0.5, 0.5, by = 0.05), mean(gaps), median(gaps))))
offset_results <- tibble(offset = offset_grid) |>
  mutate(
    squared_loss = vapply(offset, function(a) sum((gaps - a)^2), numeric(1)),
    absolute_loss = vapply(offset, function(a) sum(abs(gaps - a)), numeric(1))
  )
offset_results |>
  slice_min(squared_loss, n = 1)
offset_results |>
  slice_min(absolute_loss, n = 1)

three_gaps <- c(0, 0, 6)
tibble(offset = c(0, 2)) |>
  mutate(
    sum_squares = vapply(offset, function(a) sum((three_gaps - a)^2), numeric(1)),
    sum_absolute = vapply(offset, function(a) sum(abs(three_gaps - a)), numeric(1))
  )

# 説明変数と目的変数 ----

reverse_fit <- lm(formula = yokohama_max_c ~ ebina_max_c, data = weather)
a <- unname(coef(fit)[1])
b <- unname(coef(fit)[2])
c(
  algebraic_inverse = (30 - a) / b,
  refitted_yokohama = unname(predict(
    reverse_fit, newdata = data.frame(ebina_max_c = 30)
  ))
)
c(inverse_slope = 1 / b, refitted_slope = unname(coef(reverse_fit)[2]))

c(
  y_from_x_correlation = cor(y, x),
  x_from_y_correlation = cor(x, y),
  sx = sd(x),
  sy = sd(y)
)

# 同じ日の組が崩れた場合 ----

by_temp <- data.frame(
  x_sorted = sort(weather$yokohama_max_c),
  y_sorted = sort(weather$ebina_max_c)
)
round(
  rbind(
    matched_date = c(
      mean_x = mean(x), mean_y = mean(y), correlation = cor(x, y)
    ),
    sorted_separately = c(
      mean_x = mean(by_temp$x_sorted), mean_y = mean(by_temp$y_sorted),
      correlation = cor(by_temp$x_sorted, by_temp$y_sorted)
    )
  ),
  digits = 4
)

weather |>
  arrange(yokohama_max_c, date) |>
  select(date, yokohama_max_c) |>
  slice_head(n = 3)
weather |>
  arrange(ebina_max_c, date) |>
  select(date, ebina_max_c) |>
  slice_head(n = 3)

yokohama <- weather |>
  select(date, yokohama_max_c)
ebina <- weather |>
  arrange(desc(date)) |>
  select(date, ebina_max_c)
by_date <- inner_join(yokohama, ebina, by = "date", relationship = "one-to-one")
by_date |>
  summarize(
    rows_after_join = n(), dates_after_join = n_distinct(date),
    original_correlation = cor(x, y),
    joined_correlation = cor(yokohama_max_c, ebina_max_c)
  )

# 日別の関係と月別の関係（発展） ----

weather <- weather |>
  mutate(month = format(date, "%m"))
month_days <- split(weather, weather$month)
weather |>
  group_by(month) |>
  summarize(
    days = n(), min_yokohama = min(yokohama_max_c),
    max_yokohama = max(yokohama_max_c), .groups = "drop"
  )

monthly_mean <- weather |>
  group_by(month) |>
  summarize(
    yokohama_max_c = mean(yokohama_max_c), ebina_max_c = mean(ebina_max_c),
    .groups = "drop"
  )
ggplot(weather, aes(x = yokohama_max_c, y = ebina_max_c, color = month)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "grey50") +
  geom_point(aes(shape = month)) +
  geom_point(
    data = monthly_mean, shape = 21, size = 4, fill = "white",
    stroke = 1.3, show.legend = FALSE
  ) +
  scale_shape_manual(values = c("06" = 1, "07" = 2, "08" = 3)) +
  scale_color_manual(values = c("06" = "#23536b", "07" = "#a64f2b", "08" = "#547444")) +
  coord_fixed(xlim = c(22, 39), ylim = c(22, 39)) +
  labs(x = "Yokohama (deg C)", y = "Ebina (deg C)", shape = "Month", color = "Month") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

monthly_fit <- lm(formula = ebina_max_c ~ yokohama_max_c, data = monthly_mean)
data.frame(
  unit = c("day", "month"),
  observations = c(nobs(fit), nobs(monthly_fit)),
  slope = c(unname(coef(fit)[2]), unname(coef(monthly_fit)[2]))
)

# 月内での比較 ----

weather <- weather |>
  group_by(month) |>
  mutate(
    x_in_month = yokohama_max_c - mean(yokohama_max_c),
    y_in_month = ebina_max_c - mean(ebina_max_c)
  ) |>
  ungroup()
weather |>
  select(yokohama_max_c, x_in_month, ebina_max_c, y_in_month) |>
  mutate(across(everything(), ~ round(.x, digits = 2)))

within_month_fit <- lm(formula = y_in_month ~ x_in_month, data = weather)
month_slopes <- sapply(month_days, function(d) {
  fit_month <- lm(formula = ebina_max_c ~ yokohama_max_c, data = d)
  unname(coef(fit_month)["yokohama_max_c"])
})
round(
  c(
    all_days = unname(coef(fit)[2]),
    within_months = unname(coef(within_month_fit)[2]),
    month_slopes
  ),
  digits = 3
)

# 遠い条件への外挿 ----

examples <- data.frame(yokohama_max_c = c(0, 24, 30, 36, 40))
examples$within_range <- examples$yokohama_max_c >= min(x) &
  examples$yokohama_max_c <= max(x)
examples$estimated_ebina <- predict(fit, newdata = examples)
examples$distance_to_observed <- sapply(
  examples$yokohama_max_c, function(value) min(abs(x - value))
)
examples

# 回帰式の記録 ----

# 演習 ----

# 15〜20 分を目安に，2 地点の気温の関係を説明する表を作ります。

# 1. 横浜の最高気温が 26 ℃ と 36 ℃ の場合について，海老名の気温の見積もりを回帰式から手計算し，`predict()` の結果と比べましょう。横浜が 36 ℃ のときの見積もりから 26 ℃ のときの見積もりを引くと，傾きの何倍になりますか。

# 問 1 のコード

# 回答
#

# 2. 全 92 日について，方法 A と回帰直線の二乗和を求めます。方法 A の見積もりは `weather$yokohama_max_c`，回帰直線の見積もりは `fitted(fit)` で取り出せます。二乗和が小さくなるのはどちらですか。また，この比較に別の夏の記録を使ったでしょうか。

# 問 2 のコード

# 回答
#

# 3. `filter(weather, ebina_quality == "normal")` で準正常値の 1 日を除き，回帰をやり直してください。横浜が 30 ℃ の場合の見積もりは，除く前後で小数第 1 位まで変わりますか。どの日をどのように扱ったかを含めて報告します。

# 問 3 のコード

# 回答
#

# 検算 ----

two_days <- tibble(yokohama_max_c = c(26, 36))
two_values <- predict(fit, newdata = two_days)
round(
  c(
    at_26 = unname(two_values[1]), at_36 = unname(two_values[2]),
    change = unname(diff(two_values)), ten_slopes = 10 * unname(coef(fit)[2])
  ),
  digits = 3
)
