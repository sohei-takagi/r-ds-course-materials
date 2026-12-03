# 第 27 章　ロジスティック回帰
# 第 2 部　統計的推測と予測

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# 画像を表にする ----

library(tidyverse)

digits <- read_csv(file = "data/digits-38.csv", show_col_types = FALSE)
development <- filter(digits, source_set == "train")

dim(development)
development |>
  select(source_row, digit, r1c1:r1c8)

one_image <- filter(development, source_row == 15)
ink <- as.numeric(unlist(select(one_image, r1c1:r8c8), use.names = FALSE))
matrix(ink, nrow = 8, byrow = TRUE)

image_table <- function(images) {
  images |>
    select(source_row, digit, matches("^r[1-8]c[1-8]$")) |>
    pivot_longer(
      cols = matches("^r[1-8]c[1-8]$"),
      names_to = c("row", "column"),
      names_pattern = "r([1-8])c([1-8])",
      names_transform = list(row = as.integer, column = as.integer),
      values_to = "ink"
    )
}

examples <- filter(development, source_row %in% c(10, 15))
pixels <- image_table(examples)
pixels
count(pixels, source_row)

draw_digits <- function(pixels) {
  ggplot(pixels, aes(x = column, y = row, fill = ink)) +
    geom_tile() +
    scale_fill_gradient(low = "white", high = "black", limits = c(0, 16)) +
    scale_x_continuous(breaks = c(1, 4, 8)) +
    scale_y_reverse(breaks = c(1, 4, 8)) +
    coord_equal() +
    facet_wrap(vars(source_row), nrow = 1) +
    labs(x = "Column", y = "Row", fill = "Ink") +
    theme_minimal()
}

draw_digits(pixels)

# 線の濃さを測る ----

draw_digits(pixels) +
  annotate(
    "rect", xmin = 1.5, xmax = 3.5, ymin = 2.5, ymax = 4.5,
    fill = NA, color = "#b2182b", linewidth = 1
  )

development <- development |>
  mutate(
    is_eight = as.integer(digit == 8),
    upper_left = r3c2 + r3c3 + r4c2 + r4c3,
    lower_left = r5c2 + r5c3 + r6c2 + r6c3
  )

development |>
  filter(source_row %in% c(10, 15)) |>
  select(source_row, digit, r3c2, r3c3, r4c2, r4c3, upper_left)

# 学習用と検証用 ----

set.seed(38)
training <- development |>
  group_by(digit) |>
  slice_sample(prop = 0.75) |>
  ungroup()

validation <- anti_join(development, training, by = "source_row")

count(training, digit)
count(validation, digit)

nrow(training) + nrow(validation)
nrow(development)
length(intersect(training$source_row, validation$source_row))

# 割合を調べる ----

training |>
  group_by(digit) |>
  summarize(
    images = n(),
    smallest = min(upper_left),
    middle = median(upper_left),
    largest = max(upper_left)
  )

by_ink <- training |>
  mutate(band = cut(
    upper_left,
    breaks = c(-1, 9, 19, 29, 39, 64),
    labels = c("0–9", "10–19", "20–29", "30–39", "40–64")
  )) |>
  group_by(band) |>
  summarize(
    images = n(),
    eights = sum(is_eight),
    share_eight = mean(is_eight)
  )
by_ink

nearby <- training |>
  filter(upper_left >= 15, upper_left < 20)

count(nearby, digit)
mean(nearby$is_eight)

# 確率を表す曲線 ----

line <- lm(formula = is_eight ~ upper_left, data = training)
new_ink <- tibble(upper_left = c(0, 10, 20, 30, 40, 50))

tibble(
  upper_left = new_ink$upper_left,
  straight_line = predict(line, newdata = new_ink)
)

left_fit <- glm(
  formula = is_eight ~ upper_left,
  data = training,
  family = binomial()
)
coef(left_fit)

new_ink$prob_left <- predict(
  left_fit,
  newdata = new_ink,
  type = "response"
)
new_ink

score <- predict(left_fit, newdata = new_ink, type = "link")
tibble(
  upper_left = new_ink$upper_left,
  score_rounded = round(score, digits = 2),
  prob_left = round(plogis(score), digits = 3)
)
all.equal(unname(plogis(score)), unname(new_ink$prob_left))

ink_range <- tibble(upper_left = 0:max(training$upper_left))
ink_range$prob_left <- predict(left_fit, newdata = ink_range, type = "response")

observed <- training |>
  group_by(upper_left) |>
  summarize(images = n(), share_eight = mean(is_eight))

ggplot(observed, aes(x = upper_left, y = share_eight)) +
  geom_vline(xintercept = 8, linetype = "dotted", color = "grey45") +
  geom_point(aes(size = images), alpha = 0.5) +
  geom_line(
    data = ink_range,
    mapping = aes(y = prob_left),
    color = "#116b72", linewidth = 1
  ) +
  scale_x_continuous(breaks = seq(0, 48, by = 8)) +
  labs(x = "Ink in upper-left cells", y = "Proportion of 8s", size = "Images")

filter(ink_range, upper_left == 8)
filter(observed, upper_left == 8)

# 二つの特徴量 ----

ggplot(training, aes(x = upper_left, y = lower_left)) +
  geom_point(aes(color = factor(digit), shape = factor(digit)), alpha = 0.55) +
  scale_shape_manual(values = c("3" = 0, "8" = 16)) +
  scale_color_manual(values = c("3" = "#15618a", "8" = "#bf5400")) +
  coord_equal(xlim = c(0, 64), ylim = c(0, 64)) +
  labs(x = "Upper-left ink", y = "Lower-left ink", color = "Digit", shape = "Digit") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

fit <- glm(
  formula = is_eight ~ upper_left + lower_left,
  data = training,
  family = binomial()
)
round(coef(fit), digits = 3)

three_cases <- tibble(
  upper_left = c(20, 20, 20),
  lower_left = c(0, 5, 10)
)
three_cases$prob_eight <- predict(fit, newdata = three_cases, type = "response")
three_cases

# 検証用の画像で比べる ----

results <- validation |>
  mutate(
    prob_left = predict(left_fit, newdata = validation, type = "response"),
    prob_eight = predict(fit, newdata = validation, type = "response")
  ) |>
  select(source_row, digit, upper_left, lower_left, prob_left, prob_eight)

results

results <- results |>
  mutate(
    read_left = if_else(prob_left >= 0.5, 8L, 3L),
    read_both = if_else(prob_eight >= 0.5, 8L, 3L)
  )

results |>
  summarize(
    images = n(),
    wrong_left = sum(read_left != digit),
    wrong_both = sum(read_both != digit)
  )

results |>
  count(left_correct = read_left == digit, both_correct = read_both == digit)

results |>
  filter(read_both != digit) |>
  select(source_row, digit, upper_left, lower_left, prob_eight, read_both)

# 読み方が変わった字 ----

changed_ids <- c(336, 2964)
changed_readings <- results |>
  filter(source_row %in% changed_ids) |>
  select(source_row, digit, upper_left, lower_left, prob_left, prob_eight, read_left, read_both)
changed_readings |>
  select(source_row, digit, upper_left, lower_left)
changed_readings |>
  select(source_row, prob_left, prob_eight, read_left, read_both)

changed_images <- validation |>
  filter(source_row %in% changed_ids)
draw_digits(image_table(changed_images)) +
  annotate(
    "rect", xmin = 1.5, xmax = 3.5, ymin = 4.5, ymax = 6.5,
    fill = NA, color = "#196a85", linewidth = 1
  )

# 演習 ----

# 15〜20 分を目安に，図とモデルの答えを同じ画像について確かめます。

# 1. `source_row` が 38 と 48 の画像を並べて描いてください。どちらも 3 です。左上が濃いのはどちらか，図を見てから `upper_left` の値で確かめましょう。

# 問 1 のコード

# 回答
#

# 2. 左上の濃さが 15，16，17 のとき，左上だけの式で 8 の確率を求めてください。しきい値を 0.5 とすると，どこで読み方が変わりますか。

# 問 2 のコード

# 回答
#

# 3. 両クラスとも，左下の濃さを加えると誤読から正解に変わった字を 1 枚描き，左下の形を確かめてください。逆に，正解から誤読に変わった字は何枚ありますか。アドバンストクラスでは，選んだ 1 枚について，二つの式が出した確率（`prob_left`，`prob_eight`）と判定（`read_left`，`read_both`）を並べ，しきい値 0.5 を使って判定が変わった理由を説明してください。

# 問 3 のコード

# 回答
#

# 確認例 ----

# 数字を平均した画像（補足） ----

training |>
  group_by(digit) |>
  summarize(
    images = n(), average_r3c2 = mean(r3c2),
    white_r3c2 = sum(r3c2 == 0), .groups = "drop"
  )

average_pixels <- image_table(training) |>
  group_by(digit, row, column) |>
  summarize(average_ink = mean(ink), images = n(), .groups = "drop")
average_pixels |>
  filter(row == 3, column == 2)
average_pixels |>
  count(digit, name = "cells")

ggplot(average_pixels, aes(x = column, y = row, fill = average_ink)) +
  geom_tile() +
  facet_wrap(vars(digit), nrow = 1) +
  scale_fill_gradient(low = "white", high = "black", limits = c(0, 16)) +
  scale_x_continuous(breaks = c(1, 4, 8)) +
  scale_y_reverse(breaks = c(1, 4, 8)) +
  coord_equal() +
  labs(x = "Column", y = "Row", fill = "Mean ink") +
  theme_minimal(base_size = 12)

# マスごとの違い ----

pixel_gaps <- average_pixels |>
  select(digit, row, column, average_ink) |>
  pivot_wider(names_from = digit, values_from = average_ink, names_prefix = "digit_") |>
  mutate(gap = digit_8 - digit_3)
pixel_gaps |>
  slice_max(abs(gap), n = 6, with_ties = FALSE) |>
  arrange(desc(abs(gap)))

# 同じ合計に含まれる形 ----

at_sixteen <- training |>
  filter(upper_left == 16)
at_sixteen |>
  count(digit)
at_sixteen |>
  select(source_row, digit, r3c2, r3c3, r4c2, r4c3, upper_left, lower_left) |>
  arrange(digit, source_row)

# 係数と確率（補足） ----

tibble(probability = c(0.2, 0.5, 0.8)) |>
  mutate(
    odds = probability / (1 - probability),
    log_odds = log(odds), back_to_probability = plogis(log_odds)
  )

pairs_ink <- tibble(upper_left = c(4, 5, 15, 16, 29, 30))
pairs_ink <- pairs_ink |>
  mutate(
    log_odds = as.numeric(predict(left_fit, newdata = pairs_ink, type = "link")),
    probability = plogis(log_odds),
    odds = exp(log_odds)
  )
pairs_ink
pairs_ink |>
  mutate(pair = rep(c("4 to 5", "15 to 16", "29 to 30"), each = 2)) |>
  group_by(pair) |>
  summarize(
    change_in_probability = last(probability) - first(probability),
    change_in_log_odds = last(log_odds) - first(log_odds),
    odds_ratio = last(odds) / first(odds),
    .groups = "drop"
  )

# 二つの特徴量の境目 ----

b <- coef(fit)
border_intercept <- unname(-b["(Intercept)"] / b["lower_left"])
border_slope <- unname(-b["upper_left"] / b["lower_left"])
c(intercept = border_intercept, slope = border_slope)

ggplot(results, aes(x = upper_left, y = lower_left)) +
  geom_abline(intercept = border_intercept, slope = border_slope, linetype = "dashed") +
  geom_point(aes(shape = factor(digit), color = factor(digit)), alpha = 0.65) +
  scale_shape_manual(values = c("3" = 0, "8" = 16)) +
  scale_color_manual(values = c("3" = "#15618a", "8" = "#bf5400")) +
  coord_equal(xlim = c(0, 64), ylim = c(0, 64)) +
  labs(x = "Upper-left ink", y = "Lower-left ink", shape = "Digit", color = "Digit") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

# 確率と実際の割合（補足） ----

high_group <- results |>
  filter(prob_eight > 0.8)
high_group |>
  summarize(
    images = n(),
    expected_eights = sum(prob_eight),
    observed_eights = sum(digit == 8),
    average_probability = mean(prob_eight),
    observed_share = mean(digit == 8)
  )

# 確率を区切った表 ----

calibration <- results |>
  mutate(group = cut(
    prob_eight, breaks = seq(0, 1, by = 0.2), include.lowest = TRUE
  )) |>
  group_by(group) |>
  summarize(
    images = n(), eights = sum(digit == 8),
    average_probability = mean(prob_eight),
    observed_share = mean(digit == 8), .groups = "drop"
  )
calibration
sum(calibration$images)

ggplot(calibration, aes(x = average_probability, y = observed_share)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "grey50") +
  geom_point(aes(size = images), color = "#116b72") +
  scale_size_area(max_size = 7) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(x = "Mean predicted probability", y = "Observed fraction of 8s", size = "Images") +
  theme_minimal(base_size = 12)

# 確率の二乗誤差 ----

small <- tibble(
  item = 1:3, is_eight = c(1, 0, 1),
  reader_a = c(0.9, 0.2, 0.7), reader_b = c(0.51, 0.49, 0.51)
)
small |>
  pivot_longer(c(reader_a, reader_b), names_to = "reader", values_to = "p") |>
  mutate(squared_error = (p - is_eight)^2, correct = (p >= 0.5) == is_eight) |>
  group_by(reader) |>
  summarize(
    correct_images = sum(correct), brier = mean(squared_error), .groups = "drop"
  )

baseline_probability <- mean(training$is_eight)
results |>
  transmute(
    source_row, actual = as.integer(digit == 8),
    no_image = baseline_probability, left = prob_left, both = prob_eight
  ) |>
  pivot_longer(c(no_image, left, both), names_to = "model", values_to = "p") |>
  group_by(model) |>
  summarize(
    images = n(), wrong = sum((p >= 0.5) != actual),
    brier = mean((p - actual)^2), .groups = "drop"
  )

# 説明変数を替えた比較（補足） ----

# 1. `lower_left` だけの式を作ります。学習用の枚数，評価した画像，判定のしきい値を本文とそろえ，三つの式による誤読の枚数を一つの表にしてください。

# 問 1 のコード

# 回答
#

# 2. 数字を書いた人の違いや，用紙の取り込み方の違いで成績が変わるかもしれません。今回の検証用画像で調べられたことと，別の資料を用意して調べたいことを，一つずつ挙げてください。

# 問 2 のコード

# 回答
#
