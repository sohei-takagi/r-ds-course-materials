# 第 23 章　カテゴリー変数と交互作用
# 第 2 部　統計的推測と予測

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

library(tidyverse)

periods <- c("before", "lunch", "after")
counters <- c("staff", "self")
queue <- tibble(
  period = factor(rep(periods, each = 10), levels = periods),
  counter = factor(rep(rep(counters, each = 5), times = 3), levels = counters),
  seconds = c(
    50, 70, 60, 90, 80,       50, 60, 40, 70, 55,
    155, 185, 165, 175, 170,  215, 195, 205, 185, 200,
    50, 60, 70, 60, 60,       60, 60, 70, 60, 65
  )
)
queue
queue |>
  count(period, counter, name = "people")

# 水準と記録の単位 ----

str(queue)
levels(queue$counter)
levels(queue$period)

# グループ別の平均 ----

group_summary <- queue |>
  group_by(period, counter) |>
  summarize(people = n(), average = mean(seconds), .groups = "drop")
group_summary

wide_means <- group_summary |>
  select(period, counter, average) |>
  tidyr::pivot_wider(names_from = counter, values_from = average)
wide_means |>
  mutate(self_minus_staff = self - staff)

group_means <- as.matrix(select(wide_means, staff, self))
rownames(group_means) <- as.character(wide_means$period)

ggplot(
  group_summary,
  aes(x = period, y = average, color = counter, group = counter)
) +
  geom_line(aes(linetype = counter), linewidth = 0.8) +
  geom_point(aes(shape = counter), size = 2.7) +
  scale_color_manual(values = c(staff = "#23536b", self = "#ac502d")) +
  scale_shape_manual(values = c(staff = 16, self = 17)) +
  scale_linetype_manual(values = c(staff = "solid", self = "dashed")) +
  labs(
    x = "Time period", y = "Mean wait (seconds)",
    color = "Counter", linetype = "Counter", shape = "Counter"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

# 平均の差と回帰係数 ----

before <- queue |>
  filter(period == "before") |>
  mutate(is_self = as.integer(counter == "self"))
before |>
  select(counter, is_self, seconds)
fit_before <- lm(formula = seconds ~ is_self, data = before)
coef(fit_before)

fit_before_factor <- lm(formula = seconds ~ counter, data = before)
coef(fit_before_factor)
identical(
  unname(fitted(fit_before)),
  unname(fitted(fit_before_factor))
)

before$self_first <- relevel(before$counter, ref = "self")
fit_self_first <- lm(formula = seconds ~ self_first, data = before)
rbind(
  staff_baseline = unname(coef(fit_before_factor)),
  self_baseline = unname(coef(fit_self_first))
)
all.equal(fitted(fit_before_factor), fitted(fit_self_first))

# 3 水準の回帰 ----

staff <- queue |>
  filter(counter == "staff")
staff_by_period <- lm(formula = seconds ~ period, data = staff)
coef(staff_by_period)
unique(model.matrix(staff_by_period))

staff_conditions <- data.frame(
  period = factor(periods, levels = periods)
)
staff_conditions$estimate <- predict(staff_by_period, newdata = staff_conditions)
staff_conditions

# 主効果と交互作用 ----

common <- lm(formula = seconds ~ counter + period, data = queue)
varying <- lm(formula = seconds ~ counter * period, data = queue)
conditions <- tidyr::expand_grid(
  period = factor(periods, levels = periods),
  counter = factor(counters, levels = counters)
)
conditions <- conditions |>
  mutate(
    common = as.numeric(predict(common, newdata = conditions)),
    varying = as.numeric(predict(varying, newdata = conditions))
  )
conditions |>
  mutate(across(c(common, varying), ~ round(.x, digits = 1)))

# 2 種類の式の図 ----

differences <- conditions |>
  tidyr::pivot_longer(c(common, varying), names_to = "model", values_to = "estimate") |>
  pivot_wider(names_from = counter, values_from = estimate) |>
  mutate(self_minus_staff = self - staff)
differences |>
  select(period, model, self_minus_staff) |>
  pivot_wider(names_from = model, values_from = self_minus_staff)

ggplot(differences, aes(x = period, y = self_minus_staff)) +
  geom_hline(yintercept = 0, color = "grey55") +
  geom_line(
    data = filter(differences, model == "common"),
    mapping = aes(group = 1),
    linetype = "dashed", linewidth = 0.9, color = "#a45130"
  ) +
  geom_point(data = filter(differences, model == "varying"), size = 2.7) +
  labs(x = "Time period", y = "Self minus staff (seconds)") +
  theme_minimal(base_size = 12)

# 交互作用の係数 ----

round(coef(varying), digits = 2)

# 式への代入 ----

design <- model.matrix(~ counter * period, data = queue)
rows_for_groups <- !duplicated(queue[c("counter", "period")])
cbind(
  queue[rows_for_groups, c("counter", "period")],
  as.data.frame(design[rows_for_groups, ])
)

one <- which(queue$period == "lunch" & queue$counter == "self")[1]
pieces <- data.frame(
  column = colnames(design),
  indicator = as.numeric(design[one, ]),
  coefficient = unname(coef(varying))
)
pieces$contribution <- pieces$indicator * pieces$coefficient
pieces
c(manual = sum(pieces$contribution), model = unname(fitted(varying)[one]))

# 基準の変更 ----

queue$lunch_first <- relevel(queue$period, ref = "lunch")
lunch_baseline <- lm(formula = seconds ~ counter * lunch_first, data = queue)
round(coef(lunch_baseline), digits = 1)
all.equal(fitted(lunch_baseline), fitted(varying))

# 群内のばらつき ----

queue <- queue |>
  mutate(
    fitted_additive = as.numeric(fitted(common)),
    fitted_interaction = as.numeric(fitted(varying)),
    residual_interaction = as.numeric(residuals(varying))
  )
first_group <- queue |>
  filter(period == "before", counter == "staff")
first_group |>
  select(seconds, fitted_additive, fitted_interaction, residual_interaction)

queue |>
  group_by(period, counter) |>
  summarize(
    people = n(), minimum = min(seconds),
    average = mean(seconds), maximum = max(seconds),
    .groups = "drop"
  )

fit_errors <- function(fit) {
  c(
    mean_absolute_sec = mean(abs(residuals(fit))),
    rmse_sec = sqrt(mean(residuals(fit)^2))
  )
}
round(
  rbind(
    additive = fit_errors(common),
    interaction = fit_errors(varying)
  ),
  digits = 2
)

# 各群の人数 ----

unequal <- queue |>
  select(period, counter, seconds) |>
  bind_rows(
    queue |>
      filter(period == "lunch") |>
      select(period, counter, seconds)
  )
unequal |>
  count(period, counter, name = "people")
unequal_fit <- lm(formula = seconds ~ counter + period, data = unequal)
c(
  equally_many = unname(coef(common)["counterself"]),
  twice_at_lunch = unname(coef(unequal_fit)["counterself"]),
  weighted_check = weighted.mean(c(-15, 30, 3), w = c(1, 2, 1))
)

without_after_self <- queue |>
  filter(!(period == "after" & counter == "self"))
without_after_self |>
  count(period, counter, .drop = FALSE)
without_after_self |>
  group_by(period, counter) |>
  summarize(average = mean(seconds), .groups = "drop") |>
  pivot_wider(names_from = counter, values_from = average)
coef(lm(formula = seconds ~ counter * period, data = without_after_self))

# 比較する人数の構成（補足） ----

queue |>
  group_by(counter) |>
  summarize(average = mean(seconds), .groups = "drop")
queue |>
  count(counter, period) |>
  group_by(counter) |>
  mutate(share_in_period = n / sum(n)) |>
  ungroup()

visit_mix <- c(before = 0.1, lunch = 0.8, after = 0.1)
mix_result <- colSums(group_means * visit_mix[rownames(group_means)])
mix_result
unname(mix_result["self"] - mix_result["staff"])

mixes <- rbind(
  equal = c(before = 1 / 3, lunch = 1 / 3, after = 1 / 3),
  mostly_lunch = visit_mix,
  mostly_before = c(before = 0.8, lunch = 0.1, after = 0.1)
)
average_for_mix <- mixes[, rownames(group_means)] %*% group_means
mix_table <- data.frame(
  average_for_mix,
  self_minus_staff = average_for_mix[, "self"] - average_for_mix[, "staff"]
)
round(mix_table, digits = 1)

# 待ち時間のしきい値 ----

threshold <- 120
queue |>
  group_by(period, counter) |>
  summarize(
    people = n(), over_120 = sum(seconds > threshold),
    share = mean(seconds > threshold), average_seconds = mean(seconds),
    .groups = "drop"
  )

at_lunch <- queue |>
  filter(period == "lunch")
at_lunch |>
  arrange(counter, seconds) |>
  select(counter, seconds)
at_lunch |>
  group_by(counter) |>
  summarize(
    people = n(), over_180 = sum(seconds > 180), share = mean(seconds > 180),
    .groups = "drop"
  )

# 観察を打ち切った場合 ----

last_five <- data.frame(
  elapsed = c(85, 130, 110, 160, 120),
  started_checkout = c(TRUE, TRUE, TRUE, FALSE, FALSE)
)
last_five
c(
  mean_of_elapsed = mean(last_five$elapsed),
  mean_of_completed = mean(last_five$elapsed[last_five$started_checkout])
)

# 平均の差を確かめる（補足） ----

# シェアサイクルの貸出件数 ----

bike_days <- read_csv(file = "data/bike-day.csv", show_col_types = FALSE)
summer_bikes <- bike_days |>
  filter(between(dteday, as.Date("2011-06-01"), as.Date("2011-08-31"))) |>
  mutate(
    month = factor(x = mnth, levels = 6:8),
    day_type = factor(x = workingday, levels = c(1, 0), labels = c("work", "off"))
  )

day_means <- summer_bikes |>
  group_by(month, day_type) |>
  summarize(days = n(), average = mean(cnt), .groups = "drop")
day_means

day_means |>
  select(month, day_type, average) |>
  pivot_wider(names_from = day_type, values_from = average) |>
  mutate(off_minus_work = off - work)

bike_fit <- lm(formula = cnt ~ month * day_type, data = summer_bikes)
day_means |>
  mutate(fitted = predict(object = bike_fit, newdata = day_means))
coef(bike_fit)

# データの並べ替え ----

set.seed(2808)
mixed_queue <- queue |>
  slice_sample(prop = 1)
mixed_queue |>
  select(period, counter, seconds) |>
  slice_head(n = 5)
mixed_summary <- mixed_queue |>
  group_by(period, counter) |>
  summarize(people = n(), average = mean(seconds), .groups = "drop")
all.equal(group_summary, mixed_summary)

mixed_queue |>
  group_by(period, counter) |>
  summarize(
    people = n(), average_seconds = mean(seconds),
    .groups = "drop"
  ) |>
  pivot_wider(
    names_from = counter,
    values_from = c(people, average_seconds)
  ) |>
  mutate(self_minus_staff = average_seconds_self - average_seconds_staff) |>
  print(width = Inf)

# 報告文の単位 ----

# 差の表の作り方 ----

practice_periods <- c("before", "after")
observed_practice <- queue |>
  filter(period %in% practice_periods) |>
  group_by(period, counter) |>
  summarize(average = mean(seconds), .groups = "drop") |>
  pivot_wider(names_from = counter, values_from = average) |>
  mutate(source = "observed mean", difference = self - staff)
observed_practice

common_practice <- conditions |>
  filter(period %in% practice_periods) |>
  select(period, counter, average = common) |>
  pivot_wider(names_from = counter, values_from = average) |>
  mutate(source = "additive model", difference = self - staff)
bind_rows(observed_practice, common_practice) |>
  select(source, period, staff, self, difference) |>
  arrange(source, period)

# 個々の人の見積もり ----

queue |>
  filter(period == "before", counter == "self") |>
  transmute(
    observed_seconds = seconds,
    estimated_seconds = fitted_interaction,
    difference = seconds - fitted_interaction
  ) |>
  arrange(observed_seconds)

# 演習 ----

# 秋の中間課題です。一般クラスは問 1〜3，アドバンストクラスは問 1〜4 に答えてください。売店の 30 人の記録を使います。モデルは昼休み前を含む 30 人全員に当てはめた `common` と `varying` を使い，表では昼休み中と昼休み後を比べてください。

# 初めてこの表を見る学生に伝わるように，待ち時間の単位と，どちらのレジの値からどちらを引いたかを書いてください。Positron または RStudio では，表を作るコードと，回答をコメントに書いた `.R` ファイルを提出します。ノートブックで取り組んだ方は，表・コード・回答を保存した `.ipynb` ファイルを提出してください。生成 AI を使った場合は，どこで使い，コードや説明の正しさをどう確かめたかも書き添えてください。

# 1. 昼休み中と昼休み後について，レジ別の人数と平均待ち時間を表にまとめてください。各時間帯で「セルフ − 有人」を求め，その差が昼休み中から後にかけて何秒増えたか，または何秒減ったかを答えましょう。

# 問 1 のコード

# 回答
#

# 2. 二つのモデルについて，同じ二つの時間帯の当てはめ値とレジ間の差を並べます。どちらのモデルで，観測したどの違いが表現できるでしょうか。実測平均とモデルの値を区別し，数値を添えて答えてください。

# 問 2 のコード

# 回答
#

# 3. 昼休み中にセルフレジに並んだ 5 人の実測値を取り出し，最小値，最大値，交互作用を含むモデルで求めたこの群の当てはめ値を並べます。平均に合うことと 1 人ずつに合うことの違いを説明します。最後に，ある人の待ち時間を知るために，時間帯とレジの種類のほかに知りたいことを一つ挙げます。

# 問 3 のコード

# 回答
#

# 4. アドバンストクラス　交互作用を含む式で，時間帯の基準を昼休み後に替えます。新しい `counterself` の係数を昼休み後の二つの実測平均から求め，`coef()` の出力と照合してください。次に，基準を替える前後の `fitted()` を比べ，係数の意味と各人の当てはめ値がそれぞれどうなったか説明します。「基準の変更」の例が使えます。

# 問 4 のコード

# 回答
#

# 提出前の検算 ----

group_summary |>
  filter(period == "before") |>
  select(counter, average) |>
  pivot_wider(names_from = counter, values_from = average) |>
  mutate(self_minus_staff = self - staff)
