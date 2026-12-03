# 第 19 章　交絡と因果効果
# 第 2 部　統計的推測と予測

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# 全体とグループ別の合格率 ----

library(tidyverse)

study <- tibble(
  level = c("basic", "basic", "advanced", "advanced"),
  video = c("yes", "no", "yes", "no"),
  passed = c(9, 72, 45, 4),
  total = c(10, 90, 90, 10)
) |>
  mutate(rate = passed / total)
study

pooled <- study |>
  group_by(video) |>
  summarize(passed = sum(passed), total = sum(total), .groups = "drop") |>
  mutate(rate = passed / total)
pooled

# 分母の選び方 ----

counts <- xtabs(total ~ level + video, data = study)
counts
rowSums(counts)
colSums(counts)

table(study$level, study$video)
sum(counts)
nrow(study)

composition <- prop.table(counts, margin = 2)
composition
colSums(composition)
prop.table(counts, margin = 1)

changed_counts <- counts
changed_counts["basic", "yes"] <- 20
round(prop.table(changed_counts, margin = 1), digits = 2)
round(prop.table(changed_counts, margin = 2), digits = 2)

# 割合の平均 ----

study |>
  filter(video == "yes") |>
  summarize(
    mean_of_two_rates = mean(rate),
    mean_for_100_students = weighted.mean(rate, w = total),
    pass_count_over_total = sum(passed) / sum(total)
  )

# 個人ごとの記録 ----

records <- study |>
  transmute(level, video, yes = passed, no = total - passed) |>
  tidyr::pivot_longer(cols = c(yes, no), names_to = "result", values_to = "people") |>
  tidyr::uncount(people) |>
  transmute(level, video, passed = as.integer(result == "yes"))
records

records |>
  group_by(level, video) |>
  summarize(
    rate = mean(passed), passed_count = sum(passed), students = n(),
    .groups = "drop"
  )

# 構成をそろえた比較 ----

rate_table <- study |>
  select(level, video, rate) |>
  tidyr::pivot_wider(names_from = video, values_from = rate) |>
  arrange(level)
rate_table

weights <- c(advanced = 0.5, basic = 0.5)
rate_table |>
  mutate(weight = weights[level]) |>
  summarize(
    watched = weighted.mean(yes, w = weight),
    not_watched = weighted.mean(no, w = weight)
  )

rates <- as.matrix(select(rate_table, no, yes))
rownames(rates) <- rate_table$level

# 重みを図で確かめる ----

standardized <- tibble(
  basic_share = seq(0, 1, by = 0.1),
  yes = basic_share * rates["basic", "yes"] +
    (1 - basic_share) * rates["advanced", "yes"],
  no = basic_share * rates["basic", "no"] +
    (1 - basic_share) * rates["advanced", "no"]
)
standardized |>
  slice(1, 6, 11)

observed_rates <- study |>
  group_by(video) |>
  summarize(
    basic_share = sum(total[level == "basic"]) / sum(total),
    rate = sum(passed) / sum(total)
  )
observed_rates

standardized_long <- standardized |>
  pivot_longer(cols = c(no, yes), names_to = "video", values_to = "rate")
ggplot(
  data = standardized_long,
  mapping = aes(x = 100 * basic_share, y = 100 * rate)
) +
  geom_line(mapping = aes(linetype = video, color = video), linewidth = 0.9) +
  geom_point(
    data = observed_rates,
    mapping = aes(shape = video, color = video),
    size = 3
  ) +
  scale_shape_manual(values = c(yes = 16, no = 17)) +
  scale_linetype_manual(values = c(yes = "solid", no = "dashed")) +
  scale_color_manual(values = c(yes = "#234d62", no = "#a64e2d")) +
  scale_x_continuous(breaks = seq(0, 100, by = 10), minor_breaks = NULL) +
  labs(x = "Students assigned the basic exercise (%)", y = "Pass rate (%)") +
  guides(linetype = "none", color = "none", shape = "none") +
  theme_minimal(base_size = 12)

other_rates <- rbind(
  advanced = c(no = 0.40, yes = 0.60),
  basic = c(no = 0.80, yes = 0.85)
)

compare_mix <- function(basic_share, rates) {
  weights <- c(advanced = 1 - basic_share, basic = basic_share)
  totals <- colSums(rates * weights[rownames(rates)])
  unname(totals["yes"] - totals["no"])
}
data.frame(
  basic_share = c(0.2, 0.5, 0.8),
  difference_points = 100 * sapply(
    c(0.2, 0.5, 0.8), compare_mix, rates = other_rates
  )
)

# 因果関係の図 ----

nodes <- tibble(
  x = c(5, 1.8, 8.4), y = c(5.1, 1.5, 1.5),
  label = c("Exercise difficulty", "Watched", "Passed")
)
edges <- tibble(
  x = c(4.3, 5.7, 2.9), y = c(4.5, 4.5, 1.5),
  xend = c(2.4, 7.6, 7.1), yend = c(2, 2, 1.5),
  line = c("dashed", "dashed", "solid")
)
ggplot() +
  geom_segment(
    data = edges,
    mapping = aes(x = x, y = y, xend = xend, yend = yend, linetype = line),
    arrow = grid::arrow(length = grid::unit(2.8, "mm"), type = "closed"),
    linewidth = 0.75, color = "#23536b"
  ) +
  geom_text(
    data = nodes,
    mapping = aes(x = x, y = y, label = label),
    size = 4
  ) +
  scale_linetype_identity() +
  coord_cartesian(xlim = c(0, 10), ylim = c(0.8, 5.6)) +
  theme_void()

# 割合の差と比 ----

rate_table |>
  transmute(
    exercise = level,
    watched_rate = yes,
    unexposed_rate = no,
    gap_in_points = 100 * (yes - no),
    ratio = yes / no
  ) |>
  as.data.frame()

# オッズと確率 ----

more <- study |>
  mutate(failed = total - passed, odds = passed / failed)
more |>
  select(level, video, passed, failed, rate, odds)
more |>
  select(level, video, odds) |>
  pivot_wider(names_from = video, values_from = odds) |>
  mutate(odds_ratio = yes / no)

# 無作為割付による比較 ----

# 割付の単位 ----

set.seed(2404)
assignment <- data.frame(
  student = 1:16,
  level = rep(c("basic", "advanced"), each = 8),
  access = "no"
)
for (level_name in c("basic", "advanced")) {
  candidates <- which(assignment$level == level_name)
  selected <- sample(candidates, size = 4)
  assignment$access[selected] <- "yes"
}
assignment
with(assignment, table(level, access))

# 観測できる結果 ----

possible <- data.frame(
  student = 1:4,
  if_no_access = c(0, 1, 0, 1),
  if_access = c(1, 1, 0, 1)
)
possible$difference <- possible$if_access - possible$if_no_access
possible
mean(possible$difference)

possible$access <- c("yes", "no", "no", "yes")
possible$observed <- ifelse(
  possible$access == "yes",
  possible$if_access,
  possible$if_no_access
)
possible[c("student", "access", "observed")]
tapply(possible$observed, possible$access, mean)

allocations <- combn(1:4, 2)
assigned_gap <- apply(allocations, 2, function(selected) {
  mean(possible$if_access[selected]) -
    mean(possible$if_no_access[-selected])
})
data.frame(
  access_1 = allocations[1, ],
  access_2 = allocations[2, ],
  observed_gap = assigned_gap
)
mean(assigned_gap)

# 比較相手のいない条件 ----

no_comparison <- study |>
  filter(!(level == "advanced" & video == "no"))
no_comparison |>
  select(level, video, total) |>
  tidyr::complete(level, video, fill = list(total = 0))
no_comparison |>
  select(level, video, rate) |>
  pivot_wider(names_from = video, values_from = rate)

# 動画に効果がないときの合格率（補足） ----

fixed <- data.frame(
  level = rep(c("basic", "advanced"), each = 100),
  passed = c(rep(1, 80), rep(0, 20), rep(1, 40), rep(0, 60))
)
with(fixed, table(level, passed))
mean(fixed$passed)

choose_watchers <- function(basic_n, advanced_n) {
  basic <- which(fixed$level == "basic")
  advanced <- which(fixed$level == "advanced")
  watched <- rep(FALSE, nrow(fixed))
  watched[sample(basic, basic_n)] <- TRUE
  watched[sample(advanced, advanced_n)] <- TRUE
  watched
}
set.seed(244)
watched <- choose_watchers(10, 90)
with(fixed, table(level, watched))
tapply(fixed$passed, watched, mean)

gap_from_selection <- function(basic_n, advanced_n) {
  watched <- choose_watchers(basic_n, advanced_n)
  rates <- with(fixed, tapply(passed, list(level, watched), mean))
  c(
    crude = mean(fixed$passed[watched]) - mean(fixed$passed[!watched]),
    same_mix = mean(rates[, "TRUE"] - rates[, "FALSE"])
  )
}
set.seed(245)
uneven <- replicate(1000, gap_from_selection(10, 90))
balanced <- replicate(1000, gap_from_selection(50, 50))
round(
  cbind(
    uneven_center = rowMeans(uneven), uneven_spread = apply(uneven, 1, sd),
    balanced_center = rowMeans(balanced), balanced_spread = apply(balanced, 1, sd)
  ),
  digits = 3
)

# 調査票と比較条件 ----

assigned <- 100
absent <- 10
passed_on_exam <- 54
c(
  among_exam_takers = passed_on_exam / (assigned - absent),
  took_and_passed = passed_on_exam / assigned,
  lower_if_all_took = passed_on_exam / assigned,
  upper_if_all_took = (passed_on_exam + absent) / assigned
)

# 動画の配布と実際の視聴（発展） ----

access_record <- tibble(
  access = c("available", "available", "unavailable"),
  watched = c("yes", "no", "no"),
  people = c(6, 4, 10),
  passed = c(5, 1, 4)
)
by_assignment <- access_record |>
  group_by(access) |>
  summarize(
    students = sum(people), passed = sum(passed),
    .groups = "drop"
  ) |>
  mutate(rate = passed / students)
by_assignment

by_watching <- access_record |>
  group_by(watched) |>
  summarize(
    students = sum(people), passed = sum(passed),
    .groups = "drop"
  ) |>
  mutate(rate = passed / students)
by_watching

tibble(
  comparison = c("Link available minus unavailable", "Watched minus did not watch"),
  difference_in_points = 100 * c(
    by_assignment$rate[by_assignment$access == "available"] -
      by_assignment$rate[by_assignment$access == "unavailable"],
    by_watching$rate[by_watching$watched == "yes"] -
      by_watching$rate[by_watching$watched == "no"]
  )
)

# 視聴した人だけの比較 ----

selected_groups <- access_record |>
  filter(access == "unavailable" | watched == "yes") |>
  group_by(access) |>
  summarize(people = sum(people), passed = sum(passed), .groups = "drop") |>
  mutate(rate = passed / people)
selected_groups

# 実験を計画する際の記録 ----

record_layout <- tibble(
  study_id = integer(),
  level_before = character(),
  assigned_access = character(),
  opened_video = logical(),
  took_test = logical(),
  passed = logical()
)
glimpse(record_layout)

# 調査の例への応用（発展） ----

# 1. 「以前からこの駐輪場をよく利用する」を図のどこに置きますか。案内を見ることと，正しく駐輪することの両方につながるかを考えます。

# 問 1 のコード

# 回答
#

# 2. 案内を置く場所をくじで決めるなら，くじの単位は利用者でしょうか，駐輪場でしょうか。一つの駐輪場に掲示すると，その駐輪場を使う人たちが同じ条件を共有します。

# 問 2 のコード

# 回答
#

# 3. 規模の違う二つの駐輪場を，同じ時間帯に調べます。違反台数の多い方が，違反の割合も高いと言えるでしょうか。割合を比べるには，違反台数のほかに何を数えればよいでしょうか。

# 問 3 のコード

# 回答
#

# 演習 ----

# 冒頭の 200 人分の記録を見て，担当者が「視聴者の合格率は 54 %，非視聴者は 76 % です。次回から動画の配布をやめた方がよいでしょうか」と相談してきました。15〜20 分で，次の問いに沿って返事を考えてください。

# 1. 「構成をそろえた比較」の `weights` を `c(advanced = 0.2, basic = 0.8)` に替え，視聴群と非視聴群の合格率を求めてください。片方の合格率は手でも確かめます。基礎と発展を半数ずつとしたときに比べて，両群の合格率はどう変わりましたか。合格率の差（視聴群 − 非視聴群）も変わりましたか。

# 問 1 のコード

# 回答
#

# 2. 難しさ以外に，視聴と合否の両方に影響しそうな要因を一つ選びます。動画を見る前に分かる特徴かどうかを考え，図に矢印を書き足してください。

# 問 2 のコード

# 回答
#

# 3. 担当者への返事を 3 文で書いてください。まず，記録から分かったことを伝えます。次に，見た人と見なかった人の比較だけでは，配布をやめたら合格率がどう変わるか分からない理由を説明します。最後に，次にできる調査か実験を提案してください。

# 問 3 のコード

# 回答
#

# 検算 ----

rate_table |>
  mutate(weight = if_else(level == "basic", 0.8, 0.2)) |>
  summarize(yes = sum(weight * yes), no = sum(weight * no)) |>
  mutate(gap_in_points = 100 * (yes - no))
