# 第 18 章　無作為化検定
# 第 2 部　統計的推測と予測

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# 平均の差 ----

library(tidyverse)

score <- c(7, 9, 10, 12, 4, 5, 6, 8)
new_ids <- 1:4
difference <- function(ids, values = score) {
  mean(values[ids]) - mean(values[-ids])
}
observed <- difference(new_ids)
observed

difference(c(5, 2, 3, 4))

# 誰をどちらに割り付けたか ----

participants <- tibble(id = seq_along(score), score = score) |>
  mutate(
    actual = id %in% new_ids,
    swapped = id %in% c(5, 2, 3, 4)
  )
participants

participants |>
  group_by(actual) |>
  summarize(people = n(), mean_score = mean(score), .groups = "drop")
participants |>
  group_by(swapped) |>
  summarize(people = n(), mean_score = mean(score), .groups = "drop")

# 無作為抽出と無作為割付 ----

set.seed(18)
eligible <- 101:180
sampled_people <- sample(eligible, size = 8)
sampled_people

volunteers <- 1:8
given_new_card <- sample(volunteers, size = 4)
tibble(
  id = volunteers,
  card = if_else(volunteers %in% given_new_card, "new", "usual")
)

# 帰無仮説と割付 ----

names_four <- c("A", "B", "C", "D")
combn(x = names_four, m = 2)

allocations <- combn(x = seq_along(score), m = 4)
dim(allocations)
allocations[, 1:3]
difference(allocations[, 1])
difference(allocations[, 2])

null_differences <- apply(allocations, 2, difference)
table(null_differences)

as_extreme <- abs(null_differences) >= abs(observed)
c(extreme = sum(as_extreme), possible = length(null_differences),
  p_value = mean(as_extreme))
sort(null_differences[as_extreme])

# 割付の数え上げ ----

new_totals <- apply(allocations, 2, function(ids) sum(score[ids]))
allocation_table <- tibble(
  new_ids = apply(allocations, 2, function(ids) paste(ids, collapse = ",")),
  new_total = new_totals,
  usual_total = sum(score) - new_total,
  difference = null_differences
)
allocation_table

freq <- allocation_table |>
  count(difference, name = "ways") |>
  mutate(probability = ways / sum(ways))

freq |>
  filter(difference %in% c(-4.25, -0.25, 0.25, 4.25))
sum(freq$probability)

# 帰無分布の図 ----

freq |>
  mutate(extreme = abs(difference) >= abs(observed)) |>
  ggplot(aes(x = difference, y = ways)) +
  geom_vline(xintercept = c(-abs(observed), abs(observed)), linetype = "dashed") +
  geom_segment(aes(xend = difference, y = 0, yend = ways), color = "grey50") +
  geom_point(aes(shape = extreme, color = extreme), size = 2.5) +
  scale_shape_manual(values = c("FALSE" = 16, "TRUE" = 17)) +
  scale_color_manual(values = c("FALSE" = "#244c61", "TRUE" = "#ad4f28")) +
  scale_x_continuous(breaks = c(-abs(observed), -2, 0, 2, abs(observed))) +
  scale_y_continuous(breaks = 0:7, minor_breaks = NULL) +
  labs(x = "Difference in mean scores (new - usual)", y = "Number of assignments") +
  guides(shape = "none", color = "none") +
  theme_minimal(base_size = 12)

tails <- c(
  higher = sum(null_differences >= observed),
  lower = sum(null_differences <= -observed),
  either = sum(abs(null_differences) >= abs(observed))
)
data.frame(tail = names(tails), assignments = as.vector(tails),
           probability = as.vector(tails) / length(null_differences))

# 参加者の表と割付の表（補足） ----

actual_scores <- participants |>
  transmute(
    person = id,
    card = if_else(actual, "new", "usual"),
    score
  )
actual_scores |>
  summarize(
    rows = n(), distinct_people = n_distinct(person),
    missing_scores = sum(is.na(score))
  )
actual_scores |>
  group_by(card) |>
  summarize(people = n(), sum_score = sum(score), average = mean(score), .groups = "drop")

actual_gap <- actual_scores |>
  group_by(card) |>
  summarize(average = mean(score), .groups = "drop") |>
  tidyr::pivot_wider(names_from = card, values_from = average) |>
  mutate(new_minus_usual = new - usual)
actual_gap

with_duplicate <- bind_rows(actual_scores, slice(actual_scores, 1))
with_duplicate |>
  count(person) |>
  filter(n != 1)
with_duplicate |>
  group_by(card) |>
  summarize(rows = n(), people = n_distinct(person), average = mean(score), .groups = "drop")

# 全割付の明細 ----

new_assignments <- tibble(
  draw = rep(seq_len(ncol(allocations)), each = nrow(allocations)),
  person = as.integer(allocations),
  new = TRUE
)
new_assignments
new_assignments |>
  count(draw, name = "given_new") |>
  count(given_new)

all_people <- tibble(person = seq_along(score), score = score)
assignment_details <- tidyr::expand_grid(
  draw = seq_len(ncol(allocations)), person = all_people$person
) |>
  left_join(new_assignments, by = c("draw", "person"), relationship = "one-to-one") |>
  mutate(card = if_else(coalesce(new, FALSE), "new", "usual")) |>
  left_join(all_people, by = "person", relationship = "many-to-one") |>
  select(draw, person, card, score)

assignment_details |>
  filter(draw == 1)
assignment_details |>
  summarize(rows = n(), draws = n_distinct(draw), people = n_distinct(person))

tidy_gaps <- assignment_details |>
  group_by(draw, card) |>
  summarize(average = mean(score), .groups = "drop") |>
  pivot_wider(names_from = card, values_from = average) |>
  mutate(difference = new - usual) |>
  arrange(draw)
tidy_gaps
all.equal(tidy_gaps$difference, as.numeric(null_differences))

# 得点に同点がある場合 ----

four_scores <- c(1, 1, 2, 2)
four_allocations <- combn(x = seq_along(four_scores), m = 2)
four_outcomes <- tibble(
  first = four_allocations[1, ],
  second = four_allocations[2, ],
  new_mean = apply(four_allocations, 2, function(ids) mean(four_scores[ids])),
  gap = apply(four_allocations, 2, function(ids) {
    mean(four_scores[ids]) - mean(four_scores[-ids])
  })
)
four_outcomes
four_outcomes |>
  count(gap, name = "assignments") |>
  mutate(chance = assignments / sum(assignments))

# 通り数と計算精度（補足） ----

data.frame(
  participants = c(8, 20, 40),
  assignments = choose(c(8, 20, 40), c(4, 10, 20))
)

set.seed(19)
b <- 199
simulated_differences <- replicate(b, {
  ids <- sample.int(length(score), size = 4, replace = FALSE)
  difference(ids)
})
hits <- sum(abs(simulated_differences) >= abs(observed))
c(hits = hits, random_draws = b,
  simulated_p = (hits + 1) / (b + 1), exact_p = mean(as_extreme))

set.seed(20)
b_values <- c(100, 500, 2000)
simulated <- replicate(max(b_values), difference(sample.int(8, 4)))
p_path <- sapply(b_values, function(b) {
  hits <- sum(abs(simulated[seq_len(b)]) >= abs(observed))
  (hits + 1) / (b + 1)
})
data.frame(b_values, estimated_p = round(p_path, digits = 3))

# 少人数で取り得る p 値 ----

people <- c(4, 6, 8, 10)
number_of_ways <- choose(people, people / 2)
data.frame(people, number_of_ways, minimum_two_sided = 2 / number_of_ways)

# 得点と検定統計量（発展） ----

# 合格者の割合 ----

pass <- as.integer(score >= 8)
data.frame(participant = seq_along(score), score, pass)
observed_pass <- difference(new_ids, values = pass)
null_pass <- apply(X = allocations, MARGIN = 2, FUN = difference, values = pass)
table(null_pass)
mean(abs(null_pass) >= abs(observed_pass))

actual_tests <- tibble(
  statistic = c("平均点の差", "合格率の差"),
  observed = c(observed, observed_pass),
  extreme = c(sum(as_extreme), sum(abs(null_pass) >= abs(observed_pass))),
  assignments = ncol(allocations)
) |>
  mutate(p_value = extreme / assignments)
actual_tests

# 点数の単位 ----

score_tens <- 10 * score
obs_tens <- difference(new_ids, values = score_tens)
null_tens <- apply(X = allocations, MARGIN = 2, FUN = difference, values = score_tens)
c(
  original_difference = observed,
  rescaled_difference = obs_tens,
  rescaled_p = mean(abs(null_tens) >= abs(obs_tens))
)

# 有意水準に達する確率 ----

p_for_each_allocation <- vapply(
  null_differences,
  function(observed_if_chosen) {
    mean(abs(null_differences) >= abs(observed_if_chosen))
  },
  numeric(1)
)
outcomes <- allocation_table |>
  transmute(
    ids = new_ids,
    observed_if_chosen = difference,
    p_if_chosen = p_for_each_allocation
  )
outcomes |>
  filter(p_if_chosen <= 0.05)
outcomes |>
  summarize(chance_under_null = mean(p_if_chosen <= 0.05))

levels_to_try <- c(0.01, 0.05, 0.10)
decision_table <- data.frame(
  level = levels_to_try,
  rejected = sapply(levels_to_try, function(a) sum(p_for_each_allocation <= a))
)
decision_table$chance_under_null <- decision_table$rejected / ncol(allocations)
decision_table

# ペアごとの割付（発展） ----

pairs_of_people <- cbind(c(1, 5), c(2, 6), c(3, 7), c(4, 8))
colnames(pairs_of_people) <- paste0("pair", 1:4)
pairs_of_people

choices <- expand.grid(rep(list(1:2), 4))
paired_differences <- apply(choices, 1, function(choice) {
  ids <- pairs_of_people[cbind(as.integer(choice), 1:4)]
  difference(ids)
})
table(paired_differences)
c(observed = observed, p = mean(abs(paired_differences) >= abs(observed)))

# 一定の効果を仮定した比較（発展） ----

shift <- 2
assumed_under_usual <- score - shift * (seq_along(score) %in% new_ids)
data.frame(
  id = seq_along(score), received_new = seq_along(score) %in% new_ids,
  observed_score = score, if_usual_under_assumption = assumed_under_usual
)

check_constant_shift <- function(shift) {
  adjusted <- score - shift * (seq_along(score) %in% new_ids)
  observed_adjusted <- difference(new_ids, values = adjusted)
  reference <- apply(X = allocations, MARGIN = 2, FUN = difference, values = adjusted)
  c(
    observed_minus_shift = observed_adjusted,
    p = mean(abs(reference) >= abs(observed_adjusted))
  )
}
candidate_shifts <- c(0, 1, 2, 3, 4, 5, 6)
checks <- t(sapply(candidate_shifts, check_constant_shift))
data.frame(all_receive = candidate_shifts, round(checks, digits = 3))

# 実験記録の点検 ----

# 片側と両側 ----

observed_cases <- c(high = observed, low = -observed)
sapply(observed_cases, function(x) {
  c(
    planned_higher = mean(null_differences >= x),
    either_direction = mean(abs(null_differences) >= abs(x))
  )
})

# 演習 ----

# 15〜20 分で，実験を担当した人に返す短いメモを書きます。

# 1. `table(null_differences)` には 18 種類の得点差と，それぞれの差になる割付の数が並びます。得点差が正になる割付と負になる割付は，それぞれ 70 通りのうち何通りですか。二つの組が受け取るカードをそっくり交換すると，得点差の符号がどうなるかを使って説明してください。

# 問 1 のコード

# 回答
#

# 2. もし得点が同じ 8 個で，実際のくじが `c(2, 3, 4, 8)` を選んでいたら，観測された差と両側 p 値はどう変わりますか。手がかりは `new_observed <- difference(c(2, 3, 4, 8))` です。帰無分布の 70 個を作り直す必要があるかも考えます。

# 問 2 のコード

# 回答
#

# 3. 実際の方法がくじ引きではなく，参加者が好きなカードを選ぶ方法だったとします。選んだ人にどんな違いがありそうですか。「どの 4 人も同じ確率」という計算のどの部分が使えなくなるかを説明してください。

# 問 3 のコード

# 回答
#

# 検算 ----

changed_ids <- c(2, 3, 4, 8)
changed_gap <- difference(changed_ids)
tibble(difference = null_differences) |>
  summarize(
    observed = changed_gap, as_extreme = sum(abs(difference) >= abs(changed_gap)),
    assignments = n(), p = as_extreme / assignments
  )
