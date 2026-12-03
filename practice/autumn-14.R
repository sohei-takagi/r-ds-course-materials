# 第 29 章　決定木
# 第 2 部　統計的推測と予測

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# 画像の分け方 ----

library(tidyverse)
library(rpart)

digits <- read_csv(file = "data/digits-38.csv", show_col_types = FALSE)
development <- digits |>
  filter(source_set == "train") |>
  mutate(label = factor(digit, levels = c(3, 8)))

set.seed(38)
training <- development |>
  group_by(digit) |>
  slice_sample(prop = 0.75) |>
  ungroup()

validation <- anti_join(development, training, by = "source_row")

count(training, label)
count(validation, label)

pixel_names <- training |>
  select(matches("^r[1-8]c[1-8]$")) |>
  names()
length(pixel_names)
head(pixel_names, n = 8)
tail(pixel_names, n = 8)

stopifnot(length(pixel_names) == 64)
pixel_formula <- reformulate(pixel_names, response = "label")
pixel_formula

# マスを一つ選ぶ ----

one_cell <- training |>
  mutate(read_digit = if_else(r6c3 >= 4, 8L, 3L))

one_cell |>
  count(digit, read_digit) |>
  tidyr::pivot_wider(
    names_from = read_digit, values_from = n,
    names_prefix = "read_", values_fill = 0
  )

training |>
  mutate(
    cell_3 = if_else(r6c3 < 4, "0–3", "4–16"),
    cell_4 = if_else(r6c4 < 10, "0–9", "10–16")
  ) |>
  count(cell_3, cell_4, digit)

# 木を読む ----

tree_two <- rpart(
  formula = pixel_formula,
  data = training,
  method = "class",
  control = rpart.control(maxdepth = 2, minbucket = 10, cp = 0, xval = 0)
)
tree_two

layout <- tibble(
  node = 1:7,
  x = c(2.6, 1.6, 3.6, 0.8, 2.4, 3.0, 4.2),
  y = c(3, 2, 2, 1, 1, 1, 1)
)
is_leaf <- tree_two$frame$var == "<leaf>"
leaf_ids <- sort(as.integer(row.names(tree_two$frame)[is_leaf]))
nodes <- as_tibble(tree_two$frame, rownames = "node") |>
  transmute(
    node = as.integer(node),
    incoming = labels(tree_two),
    leaf = LETTERS[match(node, leaf_ids)],
    text = if_else(is.na(leaf), var, paste0(leaf, ": ", levels(training$label)[yval]))
  ) |>
  left_join(layout, by = "node")

branches <- nodes |>
  filter(node != 1) |>
  mutate(parent = node %/% 2L) |>
  left_join(
    select(layout, parent = node, parent_x = x, parent_y = y),
    by = "parent"
  )

ggplot(nodes, aes(x = x, y = y)) +
  geom_segment(
    data = branches,
    mapping = aes(xend = parent_x, yend = parent_y),
    color = "grey55"
  ) +
  geom_label(
    data = branches,
    mapping = aes(x = (x + parent_x) / 2, y = (y + parent_y) / 2, label = incoming),
    fill = "white", size = 3, linewidth = 0
  ) +
  geom_label(aes(label = text), fill = "#edf5f5", fontface = "bold") +
  scale_x_continuous(expand = expansion(add = 0.4)) +
  scale_y_continuous(expand = expansion(add = 0.3)) +
  theme_void()

leaves <- training |>
  mutate(leaf = case_when(
    r6c3 >= 3.5 ~ "A",
    r6c4 < 9.5 ~ "B",
    TRUE ~ "C"
  )) |>
  count(leaf, digit)
leaves

three_images <- validation |>
  filter(source_row %in% c(19, 74, 405)) |>
  select(source_row, digit, all_of(pixel_names))

three_images |>
  select(source_row, digit, r6c3, r6c4)

three_pixels <- select(three_images, all_of(pixel_names))
predicted_digit <- predict(tree_two, newdata = three_pixels, type = "class")
prob <- predict(tree_two, newdata = three_pixels, type = "prob")

three_images |>
  transmute(source_row, digit, read_digit = predicted_digit, prob_eight = prob[, "8"]) |>
  as.data.frame()

# 分岐に使ったマス ----

tree_pixels <- three_images |>
  pivot_longer(
    cols = all_of(pixel_names),
    names_to = c("row", "column"),
    names_pattern = "r([1-8])c([1-8])",
    names_transform = list(row = as.integer, column = as.integer),
    values_to = "ink"
  )

tree_pixels |>
  filter(row == 6, column %in% c(3, 4)) |>
  select(source_row, digit, row, column, ink)

branch_cells <- bind_rows(
  transmute(three_images, source_row, column = 3, step = "First"),
  three_images |>
    filter(r6c3 < 4) |>
    transmute(source_row, column = 4, step = "Second")
) |>
  mutate(row = 6)

ggplot(tree_pixels, aes(x = column, y = row)) +
  geom_tile(aes(fill = ink)) +
  geom_tile(
    data = branch_cells,
    mapping = aes(color = step),
    fill = NA,
    linewidth = 1
  ) +
  scale_fill_gradient(low = "white", high = "black", limits = c(0, 16)) +
  scale_color_manual(values = c(First = "#2676a5", Second = "#ce6300")) +
  scale_x_continuous(breaks = c(1, 4, 8)) +
  scale_y_reverse(breaks = c(1, 4, 8)) +
  coord_equal() +
  facet_wrap(vars(source_row), nrow = 1) +
  labs(x = "Column", y = "Row", color = "Check", fill = "Ink") +
  guides(fill = "none") +
  theme_minimal() +
  theme(legend.position = "bottom")

# 分け方の基準 ----

gini <- function(p) {
  2 * p * (1 - p)
}

tibble(
  share_eight = c(0, 0.1, 0.5, 0.9, 1),
  impurity = gini(c(0, 0.1, 0.5, 0.9, 1))
)

before <- gini(mean(training$digit == 8))

branches <- training |>
  group_by(high_ink = r6c3 >= 4) |>
  summarize(
    images = n(),
    share_eight = mean(digit == 8),
    impurity = gini(share_eight)
  )

branches
after <- weighted.mean(branches$impurity, branches$images)
c(before = before, after = after, decrease = before - after)

gini_gain <- function(ink, truth, cutoff) {
  right <- ink >= cutoff
  if (all(right) || !any(right)) {
    return(0)
  }
  share_right <- mean(right)
  after <- share_right * gini(mean(truth[right])) +
    (1 - share_right) * gini(mean(truth[!right]))
  gini(mean(truth)) - after
}

cutoffs <- 1:16
gains <- tibble(
  cutoff = cutoffs,
  gain = purrr::map_dbl(
    cutoffs,
    function(cutoff) gini_gain(training$r6c3, training$digit == 8, cutoff)
  )
)
gains |>
  arrange(desc(gain)) |>
  slice_head(n = 5)

# 深さを選ぶ ----

fit_tree <- function(data, depth) {
  rpart(
    formula = pixel_formula,
    data = data,
    method = "class",
    control = rpart.control(
      maxdepth = depth,
      minbucket = 10,
      cp = 0,
      xval = 0
    )
  )
}

check_depth <- function(depth) {
  model <- fit_tree(training, depth)
  read_train <- predict(model, newdata = training, type = "class")
  read_valid <- predict(model, newdata = validation, type = "class")

  tibble(
    depth = depth,
    leaves = sum(model$frame$var == "<leaf>"),
    wrong_train = sum(read_train != training$label),
    wrong_valid = sum(read_valid != validation$label)
  )
}

comparison <- 1:5 |>
  purrr::map(check_depth) |>
  purrr::list_rbind()
comparison

rates <- comparison |>
  transmute(
    depth,
    training = wrong_train / nrow(training),
    validation = wrong_valid / nrow(validation)
  ) |>
  tidyr::pivot_longer(
    cols = c(training, validation),
    names_to = "sample", values_to = "error_rate"
  )

ggplot(rates, aes(x = depth, y = error_rate, color = sample, shape = sample)) +
  geom_line() +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = 1:5) +
  expand_limits(y = 0) +
  scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
  labs(x = "Maximum depth", y = "Error rate", color = NULL, shape = NULL) +
  theme(legend.position = "bottom")

choice <- comparison |>
  arrange(wrong_valid, depth) |>
  slice_head(n = 1)
choice

# 別の人の筆跡 ----

final_tree <- fit_tree(development, choice$depth)
final_tree

test_images <- filter(digits, source_set == "test")
read_test <- predict(
  final_tree,
  newdata = select(test_images, all_of(pixel_names)),
  type = "class"
)
test_results <- test_images |>
  transmute(
    source_row,
    digit,
    read_digit = as.integer(as.character(read_test))
  )
test_results |>
  count(digit, read_digit) |>
  pivot_wider(
    names_from = read_digit, values_from = n,
    names_prefix = "read_", values_fill = 0
  )

common_digit <- development |>
  count(digit, sort = TRUE) |>
  slice_head(n = 1)

test_results |>
  summarize(
    images = n(),
    wrong_tree = sum(read_digit != digit),
    wrong_common = sum(common_digit$digit != digit),
    tree_error_pct = round(100 * wrong_tree / images, digits = 1)
  )

# 演習 ----

# 問 1〜3 では，15〜20 分を目安に，マスの値から読み方が決まるまでを追います。

# 1. `source_row` が 74，237，405 の検証用画像について，深さ 2 の木の条件を順番に書き，どの葉に入るかを求めてください。`predict()` の分類結果と，葉の中の 8 の割合も照合しましょう。

# 問 1 のコード

# 回答
#

# 2. `r6c4` について，1 から 16 までの各しきい値で `gini_gain()` の値を求めてください。最良の切り方での改善は，`r6c3` の場合を上回りますか。

# 問 2 のコード

# 回答
#

# 3. 検証用の 193 枚で選んだのは，木のどの条件でしたか。その条件で木を作り直したとき，学習に使ったのは何枚でしょうか。最後に，別の 13 人が書いた画像での誤読率を「何枚中何枚」と百分率の両方で示してください。

# 問 3 のコード

# 回答
#

# 4. 次回の準備として，第 30 章の題材の例に目を通してください。どの資料を使って何と何を比べたいか，自分の案を 1 文で書いておきましょう。

# 問 4 のコード

# 回答
#

# 確認例 ----

# 条件を二つに固定した木（補足） ----

# 葉を付ける ----

assign_leaf <- function(images) {
  images |>
    mutate(
      leaf = case_when(
        r6c3 >= 4 ~ "A",
        r6c4 < 10 ~ "B",
        TRUE ~ "C"
      ),
      read_one_cell = if_else(r6c3 >= 4, 8L, 3L),
      read_two_cells = if_else(leaf == "B", 3L, 8L)
    )
}

validation_leaves <- assign_leaf(validation)
validation_leaves |>
  filter(source_row %in% c(19, 74, 405)) |>
  select(source_row, digit, r6c3, r6c4, leaf, read_one_cell, read_two_cells)

validation_leaves |>
  count(
    one_correct = read_one_cell == digit,
    two_correct = read_two_cells == digit
  ) |>
  complete(one_correct, two_correct, fill = list(n = 0))

# 葉の割合と枚数 ----

training_leaves <- assign_leaf(training) |>
  group_by(leaf) |>
  summarize(
    training_images = n(),
    training_eights = sum(digit == 8),
    training_share = mean(digit == 8)
  )

validation_counts <- validation_leaves |>
  group_by(leaf) |>
  summarize(
    validation_images = n(),
    validation_eights = sum(digit == 8),
    validation_share = mean(digit == 8),
    wrong = sum(read_two_cells != digit)
  )

training_leaves
validation_counts

tree_readings <- predict(tree_two, newdata = validation, type = "class")

validation_leaves |>
  mutate(read_by_tree = as.integer(as.character(tree_readings))) |>
  count(same = read_two_cells == read_by_tree)

# ロジスティック回帰と比べる ----

add_features <- function(images) {
  images |>
    mutate(
      upper_left = r3c2 + r3c3 + r4c2 + r4c3,
      lower_left = r5c2 + r5c3 + r6c2 + r6c3,
      is_eight = as.integer(digit == 8)
    )
}

logistic_fit <- glm(
  formula = is_eight ~ upper_left + lower_left,
  data = add_features(training),
  family = binomial()
)

paired <- add_features(validation_leaves)
paired <- paired |>
  mutate(
    prob_eight = predict(logistic_fit, newdata = paired, type = "response"),
    read_logistic = if_else(prob_eight >= 0.5, 8L, 3L)
  )

paired |>
  count(logistic_ok = read_logistic == digit, tree_ok = read_two_cells == digit)

paired |>
  filter(source_row %in% c(965, 1263)) |>
  select(source_row, digit, prob_eight, read_logistic, r6c3, r6c4, leaf, read_two_cells)

paired |>
  select(digit, logistic = read_logistic, tree = read_two_cells) |>
  pivot_longer(c(logistic, tree), names_to = "method", values_to = "reading") |>
  group_by(method) |>
  summarize(
    three_read_as_eight = sum(digit == 3 & reading == 8),
    eight_read_as_three = sum(digit == 8 & reading == 3),
    .groups = "drop"
  )

# 小さい葉と過学習（補足） ----

# 葉に残す最小枚数 ----

fit_small_leaves <- function(depth, min_leaf = 1) {
  rpart(
    formula = pixel_formula,
    data = training,
    method = "class",
    control = rpart.control(
      maxdepth = depth,
      minsplit = 2 * min_leaf,
      minbucket = min_leaf,
      cp = 0,
      xval = 0
    )
  )
}

inspect_small_tree <- function(depth, min_leaf = 1) {
  model <- fit_small_leaves(depth, min_leaf)
  read_train <- predict(model, newdata = training, type = "class")
  read_valid <- predict(model, newdata = validation, type = "class")

  tibble(
    depth = depth,
    min_leaf = min_leaf,
    leaves = sum(model$frame$var == "<leaf>"),
    wrong_train = sum(read_train != training$label),
    wrong_valid = sum(read_valid != validation$label)
  )
}

inspect_small_tree(depth = 3)

small_trees <- c(1:5, 8) |>
  map(inspect_small_tree) |>
  list_rbind()

small_trees

small_rates <- small_trees |>
  transmute(
    depth,
    training = wrong_train / nrow(training),
    validation = wrong_valid / nrow(validation)
  ) |>
  pivot_longer(
    cols = c(training, validation),
    names_to = "sample",
    values_to = "error_rate"
  )

ggplot(
  small_rates,
  aes(x = depth, y = error_rate, color = sample, shape = sample)
) +
  geom_line() +
  geom_point(size = 2.5) +
  scale_x_continuous(breaks = c(1:5, 8)) +
  scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
  labs(x = "Maximum depth", y = "Misread fraction", color = NULL, shape = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")

# 1. 今度は `inspect_small_tree(depth = 3, min_leaf = 2)` を実行して，葉に少なくとも 2 枚を残したときの誤読枚数を確かめましょう。深さ 5 でも試し，それぞれ `min_leaf = 1` の場合と比べてください。

# 問 1 のコード

# 回答
#

# 1 枚だけの葉 ----

deep_tree <- fit_small_leaves(depth = 5)
leaf_sizes <- as_tibble(deep_tree$frame, rownames = "node") |>
  filter(var == "<leaf>") |>
  transmute(node, images = n, predicted_digit = levels(training$label)[yval])

leaf_sizes |>
  arrange(images, node)

leaf_sizes |>
  count(images, name = "leaves") |>
  mutate(training_images = images * leaves)

# 答えが変わった画像 ----

shallow_tree <- fit_small_leaves(depth = 3)

paired_readings <- validation |>
  transmute(
    source_row,
    digit,
    shallow = as.character(predict(shallow_tree, validation, type = "class")),
    deep = as.character(predict(deep_tree, validation, type = "class")),
    correct_shallow = shallow == as.character(digit),
    correct_deep = deep == as.character(digit)
  )

paired_readings |>
  count(correct_shallow, correct_deep) |>
  complete(correct_shallow, correct_deep, fill = list(n = 0))

paired_readings |>
  filter(shallow != deep)

# 検証用の組の違い（補足） ----

# 組の割り当て ----

set.seed(1405)
folded <- training |>
  group_by(digit) |>
  mutate(fold = sample(rep(1:5, length.out = n()))) |>
  ungroup()

folded |>
  count(fold, digit) |>
  pivot_wider(
    names_from = digit,
    names_prefix = "digit_",
    values_from = n
  )

check_fold <- function(holdout, depth) {
  build <- folded |>
    filter(fold != .env$holdout)
  assess <- folded |>
    filter(fold == .env$holdout)

  model <- fit_tree(build, depth)
  reading <- predict(model, newdata = assess, type = "class")

  tibble(
    images = nrow(assess),
    wrong = sum(reading != assess$label)
  )
}

check_fold(holdout = 1, depth = 2)
check_fold(holdout = 3, depth = 2)

# 組別の成績 ----

fold_scores <- expand_grid(holdout = 1:5, depth = 1:5) |>
  mutate(result = map2(holdout, depth, check_fold)) |>
  unnest(result)

fold_scores |>
  select(depth, holdout, wrong) |>
  pivot_wider(
    names_from = holdout,
    names_prefix = "fold_",
    values_from = wrong
  )

fold_totals <- fold_scores |>
  group_by(depth) |>
  summarize(
    tested_images = sum(images),
    wrong_images = sum(wrong),
    error_rate = wrong_images / tested_images
  )

fold_totals
fold_totals |>
  arrange(wrong_images, depth) |>
  slice_head(n = 1)

# スマートフォンで撮った数字（補足） ----

# 1. スマートフォンで撮った数字を，この章の決定木で読み取るとします。写真から `r1c1`〜`r8c8` の 64 個の値を作るには，画像の大きさや向きをどのようにそろえますか。撮影した写真でも同じ程度に読み取れるかを確かめるには，どんな画像を集めればよいでしょうか。

# 問 1 のコード

# 回答
#
