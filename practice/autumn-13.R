# 第 28 章　混同行列としきい値
# 第 2 部　統計的推測と予測

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# 読み取り結果 ----

library(tidyverse)

digits <- read_csv(file = "data/digits-38.csv", show_col_types = FALSE)
development <- digits |>
  filter(source_set == "train") |>
  mutate(
    is_eight = as.integer(digit == 8),
    upper_left = r3c2 + r3c3 + r4c2 + r4c3,
    lower_left = r5c2 + r5c3 + r6c2 + r6c3
  )

set.seed(38)
training <- development |>
  group_by(digit) |>
  slice_sample(prop = 0.75) |>
  ungroup()

validation <- anti_join(development, training, by = "source_row")

fit <- glm(
  formula = is_eight ~ upper_left + lower_left,
  data = training,
  family = binomial()
)

results <- validation |>
  mutate(
    prob_eight = predict(fit, newdata = validation, type = "response"),
    read_digit = if_else(prob_eight >= 0.5, 8L, 3L)
  )

results |>
  select(source_row, digit, upper_left, lower_left, prob_eight, read_digit)

false_eights <- results |>
  filter(digit == 3, read_digit == 8) |>
  select(source_row, digit, upper_left, lower_left, prob_eight, read_digit)

false_eights

# 混同行列 ----

counts <- results |>
  count(digit, read_digit, name = "images") |>
  complete(digit = c(3, 8), read_digit = c(3, 8), fill = list(images = 0L))
counts

reads <- counts |>
  pivot_wider(
    names_from = read_digit, values_from = images,
    names_prefix = "read_"
  )
reads

reads |>
  mutate(actual_total = read_3 + read_8)

counts |>
  filter(digit != read_digit)

counts |>
  summarize(
    correct = sum(images[digit == read_digit]),
    total = sum(images),
    accuracy = correct / total
  )

# 再現率と適合率 ----

by_actual <- counts |>
  group_by(digit) |>
  mutate(actual_total = sum(images), share = images / actual_total) |>
  ungroup()

by_read <- counts |>
  group_by(read_digit) |>
  mutate(read_total = sum(images), share = images / read_total) |>
  ungroup()

filter(by_actual, digit == 8, read_digit == 8)
filter(by_read, digit == 8, read_digit == 8)

correct_by_actual <- by_actual |>
  filter(digit == read_digit) |>
  select(digit, correct = images, actual = actual_total, recall = share)

correct_by_read <- by_read |>
  filter(digit == read_digit) |>
  select(digit, predicted = read_total, precision = share)

left_join(correct_by_actual, correct_by_read, by = "digit")

# 間違えた字 ----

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

two_images <- filter(results, source_row %in% c(965, 1263))
draw_digits(image_table(two_images))

two_images |>
  select(source_row, digit, upper_left, lower_left, prob_eight, read_digit)

# 画像番号と集計行 ----

truth_rows <- validation |>
  select(source_row, actual = digit) |>
  arrange(source_row)
predicted_rows <- results |>
  select(source_row, predicted = read_digit, prob_eight) |>
  arrange(desc(prob_eight))
matched <- inner_join(
  truth_rows, predicted_rows, by = "source_row", relationship = "one-to-one"
)
matched |>
  summarize(
    images = n(), different_ids = n_distinct(source_row),
    correct = sum(actual == predicted)
  )

# 行内と列内の割合 ----

share_table <- counts |>
  group_by(digit) |>
  mutate(share_within_actual = images / sum(images)) |>
  ungroup() |>
  group_by(read_digit) |>
  mutate(share_within_read = images / sum(images)) |>
  ungroup()
share_table |>
  mutate(across(starts_with("share"), ~ round(.x, digits = 3)))

counts |>
  mutate(
    actual = factor(digit, levels = c(8, 3)),
    predicted = factor(read_digit, levels = c(3, 8))
  ) |>
  ggplot(aes(x = predicted, y = actual)) +
  geom_tile(aes(fill = images), color = "white", linewidth = 1.2) +
  geom_text(aes(label = images, color = images > 50), size = 6) +
  scale_fill_gradient(low = "#eaf5f4", high = "#176565") +
  scale_color_manual(values = c("FALSE" = "#193546", "TRUE" = "white")) +
  coord_equal() +
  labs(x = "Predicted digit", y = "Actual digit") +
  guides(fill = "none", color = "none") +
  theme_minimal(base_size = 12)

# しきい値 ----

higher <- results |>
  mutate(read_high = if_else(prob_eight >= 0.8, 8L, 3L))

higher |>
  count(before = read_digit, after = read_high)

higher |>
  filter(read_digit != read_high) |>
  select(source_row, digit, prob_eight, read_digit, read_high) |>
  arrange(prob_eight)

score_cutoff <- function(cutoff, data) {
  says_eight <- data$prob_eight >= cutoff
  is_eight <- data$digit == 8

  tibble(
    cutoff = cutoff,
    true_positive = sum(says_eight & is_eight),
    false_positive = sum(says_eight & !is_eight),
    false_negative = sum(!says_eight & is_eight),
    true_negative = sum(!says_eight & !is_eight)
  )
}

score_cutoff(0.5, results)

cutoffs <- c(0.1, 0.2, 0.35, 0.5, 0.65, 0.8, 0.9)
scores <- cutoffs |>
  purrr::map(function(x) score_cutoff(x, results)) |>
  purrr::list_rbind() |>
  mutate(
    wrong = false_positive + false_negative,
    recall = true_positive / (true_positive + false_negative),
    precision = true_positive / (true_positive + false_positive)
  )
scores |>
  select(cutoff, false_positive, false_negative, wrong, recall, precision)

mistakes <- scores |>
  select(cutoff, false_positive, false_negative) |>
  pivot_longer(
    cols = c(false_positive, false_negative),
    names_to = "error",
    values_to = "images"
  ) |>
  mutate(error = if_else(error == "false_positive", "3 read as 8", "8 read as 3"))

ggplot(
  data = mistakes,
  mapping = aes(x = cutoff, y = images, color = error, shape = error)
) +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = cutoffs) +
  scale_y_continuous(limits = c(0, NA), n.breaks = 7) +
  scale_color_manual(values = c("#15618a", "#bf5400")) +
  labs(x = "Cutoff", y = "Misread images", color = NULL, shape = NULL) +
  theme(legend.position = "bottom")

# 人が読み直すとき ----

checked <- results |>
  mutate(
    decision = case_when(
      prob_eight < 0.2 ~ "read 3",
      prob_eight < 0.8 ~ "review",
      TRUE ~ "read 8"
    )
  )

checked |>
  count(digit, decision) |>
  pivot_wider(names_from = decision, values_from = n, values_fill = 0)

checked |>
  summarize(
    all_images = n(),
    to_review = sum(decision == "review"),
    automatic = sum(decision != "review"),
    wrong_automatic = sum(
      (decision == "read 8" & digit == 3) |
      (decision == "read 3" & digit == 8)
    )
  )

# 8 が少ない用紙 ----

forms <- tibble(
  forms = 10000,
  eights = c(5000, 1000)
) |>
  mutate(
    threes = forms - eights,
    found_eight = eights * 0.98,
    mistaken_eight = threes * 0.04,
    read_as_eight = found_eight + mistaken_eight,
    precision = found_eight / read_as_eight
  )
forms

# 演習 ----

# まず，3 の再現率と適合率を求めます。次に，判定のしきい値を変えて，読み違えた枚数と確認にかかる時間を比べます。

# 1. 混同行列を読み，3 の再現率と適合率を計算してください。それぞれ分母になる画像を，数字と日本語で示しましょう。

# 問 1 のコード

# 回答
#

# 2. しきい値を 0.35 に下げると，0.5 のときに正しかった画像のうち何枚が新たに誤読されますか。0.5 のときの誤りが直った画像も数え，差し引きが `scores` と合うか確かめてください。

# 問 2 のコード

# 回答
#

# 3. 「8 を見逃すと記録の確認が 5 分増え，3 を 8 と読むと 1 分増える」と仮定します。各しきい値について確認に要する時間を `scores` から求めてください。単に誤読の枚数を減らした場合と同じ値が選ばれますか。

# 問 3 のコード

# 回答
#

# 確認例 ----

# しきい値を選ぶ条件（補足） ----

cost_candidates <- scores |>
  transmute(
    cutoff, false_positive, false_negative,
    each_one_minute = false_positive + false_negative,
    false_eight_costly = 8 * false_positive + false_negative,
    missed_eight_costly = false_positive + 8 * false_negative
  )
cost_candidates |>
  select(cutoff, each_one_minute, false_eight_costly, missed_eight_costly)

cost_candidates |>
  pivot_longer(
    c(each_one_minute, false_eight_costly, missed_eight_costly),
    names_to = "assumption", values_to = "minutes"
  ) |>
  group_by(assumption) |>
  slice_min(minutes, n = 1, with_ties = TRUE) |>
  select(assumption, cutoff, false_positive, false_negative, minutes) |>
  ungroup()

# 確認できる枚数の上限 ----

review_rule <- function(data, lower, upper) {
  data |>
    mutate(
      review = prob_eight >= .env$lower & prob_eight < .env$upper,
      auto_read = if_else(prob_eight >= .env$upper, 8L, 3L)
    ) |>
    summarize(
      images_to_review = sum(review),
      automatic = sum(!review),
      automatic_errors = sum(!review & auto_read != digit),
      auto_error_rate = if_else(automatic > 0, automatic_errors / automatic, NA_real_)
    )
}
review_candidates <- tibble(
  lower = c(0.45, 0.4, 0.35, 0.3, 0.2),
  upper = 1 - lower
) |>
  mutate(report = purrr::map2(lower, upper, function(lo, hi) {
    review_rule(results, lo, hi)
  })) |>
  unnest(report)
review_candidates

review_candidates |>
  filter(images_to_review <= 10) |>
  arrange(automatic_errors, images_to_review) |>
  slice_head(n = 1)

# ROC 曲線と適合率・再現率（発展） ----

# 極端なしきい値 ----

extremes <- bind_rows(
  score_cutoff(Inf, results), score_cutoff(0.5, results), score_cutoff(-Inf, results)
)
extremes |>
  mutate(
    recall = true_positive / (true_positive + false_negative),
    false_positive_rate = false_positive / (false_positive + true_negative),
    predicted_eights = true_positive + false_positive,
    precision = true_positive / na_if(predicted_eights, 0L)
  ) |>
  select(cutoff, predicted_eights, recall, false_positive_rate, precision)

# 確率の同点 ----

unique_thresholds <- c(Inf, sort(unique(results$prob_eight), decreasing = TRUE))
threshold_points <- unique_thresholds |>
  map(function(threshold) score_cutoff(threshold, results)) |>
  list_rbind() |>
  mutate(
    fpr = false_positive / (false_positive + true_negative),
    recall = true_positive / (true_positive + false_negative),
    predicted_eights = true_positive + false_positive,
    precision = true_positive / na_if(predicted_eights, 0L)
  )
threshold_points |>
  select(cutoff, predicted_eights, fpr, recall, precision) |>
  slice(c(1, 2, 3, n())) |>
  mutate(cutoff = format(cutoff, digits = 9))

marked <- scores |>
  filter(cutoff == 0.5) |>
  mutate(fpr = false_positive / (false_positive + true_negative))

ggplot(threshold_points, aes(x = fpr, y = recall)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "grey55") +
  geom_path(linewidth = 0.8, color = "#176565") +
  geom_point(data = marked, size = 2.8, color = "#ac502d") +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(x = "False positive rate", y = "Recall") +
  theme_minimal(base_size = 12)

# 適合率・再現率の図 ----

threshold_points |>
  filter(!is.na(precision)) |>
  ggplot(aes(x = recall, y = precision)) +
  geom_hline(yintercept = mean(results$digit == 8), linetype = "dashed") +
  geom_point(size = 1.2, alpha = 0.6, color = "#176565") +
  geom_point(data = marked, shape = 17, size = 3, color = "#ac502d") +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(x = "Recall", y = "Precision") +
  theme_minimal(base_size = 12)

# 順位と確率の区別 ----

rescaled <- results |>
  transmute(
    source_row, digit,
    original = prob_eight, squared = prob_eight^2,
    read_original = if_else(original >= 0.5, 8L, 3L),
    read_same_number = if_else(squared >= 0.5, 8L, 3L),
    read_matching_number = if_else(squared >= 0.5^2, 8L, 3L)
  )
rescaled |>
  summarize(
    same_order = identical(order(original), order(squared)),
    changed_at_half = sum(read_same_number != read_original),
    changed_at_quarter = sum(read_matching_number != read_original)
  )

# 8 が少ない場合の分母 ----

prevalence <- tibble(
  total = 10000, share_eight = c(0.01, 0.05, 0.10, 0.50)
) |>
  mutate(
    eights = total * share_eight, threes = total - eights,
    true_positive = 0.98 * eights,
    false_positive = 0.04 * threes,
    predicted_eights = true_positive + false_positive,
    precision = true_positive / predicted_eights
  )
prevalence |>
  select(share_eight, eights, true_positive, false_positive, predicted_eights, precision)

# 予測確率の丸め方（補足） ----

display_check <- results |>
  transmute(
    source_row, digit, full = prob_eight, displayed = round(prob_eight, digits = 1),
    from_full = if_else(full >= 0.8, 8L, 3L),
    from_display = if_else(displayed >= 0.8, 8L, 3L)
  )
display_check |>
  count(changed = from_full != from_display)
display_check |>
  filter(from_full != from_display)

tibble(
  image = c("A", "B", "C"), score = c(0.79, 0.80, 0.81)
) |>
  mutate(
    if_including_boundary = if_else(score >= 0.8, 8L, 3L),
    if_excluding_boundary = if_else(score > 0.8, 8L, 3L)
  )

# 人に回す範囲と誤読（発展） ----

# 1. 確率が 0.35 以上 0.65 未満の字だけを人に回すとします。人が読む枚数と，自動で読んだ部分に残る誤読数を求め，本文の 0.2〜0.8 の場合と比べてください。

# 問 1 のコード

# 回答
#

# 2. 8 が全体の 1 % しかない用紙で，毎回 3 と答えると，正解率と 8 の再現率はそれぞれいくつですか。この場合に 8 の適合率を計算しようとすると，分母は何になりますか。

# 問 2 のコード

# 回答
#
