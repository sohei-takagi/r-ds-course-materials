# 第 22 章　重回帰分析
# 第 2 部　統計的推測と予測

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# 測定値と単位 ----

library(tidyverse)

trees <- as_tibble(datasets::trees)
wood <- trees |>
  transmute(
    tree_id = row_number(),
    diameter_cm = Girth * 2.54,
    height_m = Height * 0.3048,
    volume_m3 = Volume * 0.3048^3
  )
wood

sapply(wood[c("diameter_cm", "height_m", "volume_m3")], range)
nrow(wood)
n_distinct(wood$diameter_cm)

# 直径をそろえた比較 ----

trees |>
  filter(Girth == 11)

pair <- trees |>
  filter(Girth == 11)
ggplot(trees, aes(x = Girth, y = Height)) +
  geom_point(color = "#23536b") +
  geom_point(data = pair, shape = 1, size = 4.2, stroke = 1.2, color = "#ad4d29") +
  labs(x = "Diameter (in)", y = "Height (ft)") +
  theme_minimal(base_size = 12)

# 単回帰と重回帰 ----

height_only <- lm(formula = Volume ~ Height, data = trees)
with_diameter <- lm(formula = Volume ~ Girth + Height, data = trees)
round(coef(height_only), digits = 3)
round(coef(with_diameter), digits = 3)

comparison <- tibble(Girth = c(11, 11), Height = c(66, 75))
comparison <- comparison |>
  mutate(estimated_volume = as.numeric(predict(with_diameter, newdata = comparison)))
comparison |>
  mutate(estimated_volume = round(estimated_volume, digits = 2)) |>
  as.data.frame()
diff(comparison$estimated_volume)

# 切片と基準の高さ ----

centered <- trees |>
  mutate(diameter_from_12 = Girth - 12, height_from_75 = Height - 75)
fit_centered <- lm(
  formula = Volume ~ diameter_from_12 + height_from_75,
  data = centered
)
round(coef(fit_centered), digits = 3)
max(abs(fitted(fit_centered) - fitted(with_diameter)))

# 単位を変えた式 ----

fit_metric <- lm(formula = volume_m3 ~ diameter_cm + height_m, data = wood)
round(coef(fit_metric), digits = 5)

unit_check <- c(
  diameter_cm = unname(coef(with_diameter)["Girth"]) * 0.3048^3 / 2.54,
  height_m = unname(coef(with_diameter)["Height"]) * 0.3048^3 / 0.3048
)
round(unit_check, digits = 5)
max(abs(fitted(with_diameter) * 0.3048^3 - fitted(fit_metric)))

# 高さを加える前後の当てはまり ----

diameter_only <- lm(formula = Volume ~ Girth, data = trees)
comparison_table <- trees |>
  transmute(
    tree_id = row_number(), diameter_in = Girth, height_ft = Height,
    observed = Volume, diameter_only = as.numeric(fitted(diameter_only)),
    diameter_and_height = as.numeric(fitted(with_diameter))
  )
comparison_table |>
  filter(diameter_in == 11) |>
  mutate(across(c(diameter_only, diameter_and_height), ~ round(.x, digits = 2)))

fits <- list(
  diameter = diameter_only,
  height = height_only,
  both = with_diameter
)
fit_summary <- data.frame(
  model = names(fits),
  residual_sum_of_squares = sapply(fits, function(fit) sum(residuals(fit)^2)),
  mean_absolute_error = sapply(fits, function(fit) mean(abs(residuals(fit))))
)
fit_summary

# 直径で説明できる部分 ----

height_by_diameter <- lm(formula = Height ~ Girth, data = trees)
volume_by_diameter <- lm(formula = Volume ~ Girth, data = trees)
remaining <- trees |>
  transmute(
    tree_id = row_number(),
    height_left = as.numeric(residuals(height_by_diameter)),
    volume_left = as.numeric(residuals(volume_by_diameter))
  )
remaining

partial_fit <- lm(formula = volume_left ~ height_left, data = remaining)
ggplot(remaining, aes(x = height_left, y = volume_left)) +
  geom_hline(yintercept = 0, linetype = "dotted", color = "grey50") +
  geom_vline(xintercept = 0, linetype = "dotted", color = "grey50") +
  geom_point(color = "#23536b") +
  geom_smooth(
    method = "lm", formula = y ~ x, se = FALSE,
    color = "#a64e2d", linewidth = 0.9
  ) +
  labs(x = "Height residual (ft)", y = "Volume residual (cubic ft)") +
  theme_minimal(base_size = 12)

round(
  c(
    height_after_diameter = unname(coef(partial_fit)["height_left"]),
    height_in_full_model = unname(coef(with_diameter)["Height"]),
    height_alone = unname(coef(height_only)["Height"])
  ),
  digits = 3
)

# 高さごとの回帰直線（補足） ----

slices <- tidyr::expand_grid(Girth = c(10, 12, 14, 16), Height = c(70, 80))
slices <- slices |>
  mutate(estimate = as.numeric(predict(with_diameter, newdata = slices)))
slices |>
  arrange(Height, Girth) |>
  mutate(estimate = round(estimate, digits = 2))

ggplot(trees, aes(x = Girth, y = Volume)) +
  geom_point(color = "#606f73") +
  geom_line(
    data = slices,
    mapping = aes(
      y = estimate,
      color = factor(Height), linetype = factor(Height)
    ),
    linewidth = 0.95
  ) +
  scale_color_manual(values = c("70" = "#23536b", "80" = "#aa4c26")) +
  labs(
    x = "Diameter (in)", y = "Volume (cubic ft)",
    color = "Height (ft)", linetype = "Height (ft)"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")

# 見積もりに使った高さ ----

one_tree <- trees[15, , drop = FALSE]
height_70 <- one_tree
height_70$Height <- 70
round(
  c(
    actual_height = one_tree$Height,
    actual_volume = one_tree$Volume,
    fitted_at_actual_height = unname(predict(with_diameter, newdata = one_tree)),
    fitted_at_70 = unname(predict(with_diameter, newdata = height_70))
  ),
  digits = 2
)

# 材積の単位換算 ----

slices_metric <- data.frame(
  diameter_cm = slices$Girth * 2.54,
  height_m = slices$Height * 0.3048
)
slices_metric$model_m3 <- predict(fit_metric, newdata = slices_metric)
slices_metric$converted_fit <- slices$estimate * 0.3048^3
round(head(slices_metric, 2), digits = 3)

# 係数とその不確かさ（補足） ----

coefficient_table <- coef(summary(with_diameter))
round(coefficient_table[c("Girth", "Height"), c("Estimate", "Std. Error")], digits = 3)
round(confint(with_diameter, parm = c("Girth", "Height"), level = 0.95), digits = 3)

# 同じ情報を二度入れた場合 ----

duplicated_units <- transform(trees, diameter_cm = Girth * 2.54)
redundant <- lm(formula = Volume ~ Girth + diameter_cm + Height, data = duplicated_units)
coef(redundant)
max(abs(fitted(redundant) - fitted(with_diameter)))

# 観測範囲と外挿 ----

# 近い木の選び方 ----

nearby_count <- function(diameter_in, height_ft) {
  near_diameter <- abs(trees$Girth - diameter_in) <= 1.5
  near_height <- abs(trees$Height - height_ft) <= 5
  c(
    diameter_in_range = sum(near_diameter),
    height_in_range = sum(near_height),
    both_in_range = sum(near_diameter & near_height)
  )
}
nearby_count(9, 86)
nearby_count(12, 75)

# 測定点の影響 ----

largest <- which.max(trees$Girth)
trees[largest, ]
wood[largest, ]
fit_without_largest <- lm(
  formula = Volume ~ Girth + Height,
  data = trees[-largest, ]
)
round(
  rbind(
    all_31 = coef(with_diameter),
    without_one = coef(fit_without_largest)
  ),
  digits = 3
)

candidates <- data.frame(
  Girth = c(11, 14, 20),
  Height = c(70, 76, 85)
)
candidates$fit_all <- predict(with_diameter, newdata = candidates)
candidates$fit_without_one <- predict(
  fit_without_largest, newdata = candidates
)
candidates$change <- candidates$fit_without_one - candidates$fit_all
round(candidates, digits = 2)

# 材積と幹の形（補足） ----

wood <- wood |>
  mutate(
    diameter_m = diameter_cm / 100,
    cylinder_m3 = pi * (diameter_m / 2)^2 * height_m,
    fraction = volume_m3 / cylinder_m3
  )
wood |>
  select(tree_id, cylinder_m3, volume_m3, fraction)
range(wood$fraction)

shape_fit <- lm(formula = volume_m3 ~ 0 + cylinder_m3, data = wood)
round(coef(shape_fit), digits = 3)
round(
  c(
    linear_diameter_height = sqrt(mean(residuals(fit_metric)^2)),
    proportional_cylinder = sqrt(mean(residuals(shape_fit)^2))
  ),
  digits = 3
)

# 材積の差と予測値 ----

3 * coef(fit_metric)["height_m"]
tree_30cm <- data.frame(diameter_cm = 30, height_m = 23)
predict(fit_metric, newdata = tree_30cm)

# 駅からの徒歩時間と家賃（補足） ----

rooms <- tibble(
  room = 1:12,
  area_m2 = rep(seq(20, 40, by = 4), each = 2),
  walk_min = c(3, 8, 4, 9, 5, 12, 7, 14, 9, 17, 10, 20),
  rent_thousand_yen = c(59, 57, 70, 66, 81, 70, 87, 79, 91, 85, 99, 88)
)
rooms

room_pairs <- rooms |>
  arrange(area_m2, walk_min) |>
  group_by(area_m2) |>
  summarize(
    properties = n(),
    farther_by_minutes = last(walk_min) - first(walk_min),
    rent_difference = last(rent_thousand_yen) - first(rent_thousand_yen),
    .groups = "drop"
  ) |>
  mutate(difference_per_minute = rent_difference / farther_by_minutes)
room_pairs

walk_only <- lm(formula = rent_thousand_yen ~ walk_min, data = rooms)
ggplot(rooms, aes(x = walk_min, y = rent_thousand_yen)) +
  geom_line(aes(group = area_m2), color = "#6f8790", linewidth = 0.65) +
  geom_point(size = 2.2, color = "#23536b") +
  geom_smooth(
    method = "lm", formula = y ~ x, se = FALSE,
    linetype = "dashed", linewidth = 0.95, color = "#aa4c26"
  ) +
  labs(x = "Walk from station (minutes)", y = "Monthly rent (thousand yen)") +
  theme_minimal(base_size = 12)

room_fit <- lm(formula = rent_thousand_yen ~ area_m2 + walk_min, data = rooms)
round(
  c(
    walk_alone = unname(coef(walk_only)["walk_min"]),
    walk_with_area_fixed = unname(coef(room_fit)["walk_min"]),
    area_with_walk_fixed = unname(coef(room_fit)["area_m2"])
  ),
  digits = 3
)

# 一つずつ条件を変える ----

candidate_rooms <- tibble(
  condition = c("reference", "farther", "larger"),
  area_m2 = c(28, 28, 32),
  walk_min = c(5, 12, 5)
)
candidate_rooms <- candidate_rooms |>
  mutate(
    estimate = as.numeric(predict(room_fit, newdata = candidate_rooms)),
    difference_from_reference = estimate - first(estimate)
  )
candidate_rooms |>
  mutate(across(c(estimate, difference_from_reference), function(x) round(x, digits = 2))) |>
  as.data.frame()

both_change <- tibble(area_m2 = c(28, 32), walk_min = c(5, 12))
both_estimates <- predict(room_fit, newdata = both_change)
terms <- coef(room_fit)
c(
  direct_difference = unname(diff(both_estimates)),
  area_contribution = unname(4 * terms["area_m2"]),
  walk_contribution = unname(7 * terms["walk_min"]),
  sum_of_both = unname(4 * terms["area_m2"] + 7 * terms["walk_min"])
)

# 条件別平均と当てはめ値 ----

room_values <- rooms |>
  mutate(model_value = as.numeric(fitted(room_fit))) |>
  group_by(area_m2) |>
  mutate(mean_for_area = mean(rent_thousand_yen)) |>
  ungroup()
room_values |>
  filter(area_m2 == 28) |>
  select(room, area_m2, walk_min, observed = rent_thousand_yen, mean_for_area, model_value)

# 説明できる範囲 ----

near_rooms <- function(area, walk) {
  rooms |>
    filter(abs(area_m2 - area) <= 4, abs(walk_min - walk) <= 3) |>
    select(room, area_m2, walk_min, rent_thousand_yen)
}
near_rooms(28, 5)
near_rooms(80, 0)

# 演習 ----

# 15〜20 分を目安に，調査担当者に渡す短い記録を作ります。

# 1. 直径が 12.9 インチの 2 本について，樹高，実測の材積，重回帰 `with_diameter` で見積もった材積を表にしてください。樹高の高い木から低い木の値を引き，実測の材積差と回帰式による材積差を比べましょう。回帰式による差は，樹高差に `Height` の係数を掛けた値と一致しますか。

# 問 1 のコード

# 回答
#

# 2. 「樹高が 1 フィート違えば材積は 1.54 立方フィート違う」とだけ書いてある説明に，どのモデルで，比較の際にどういう条件をそろえたかを書き足します。重回帰の結果についても同じ形式の一文を作りましょう。

# 問 2 のコード

# 回答
#

# 3. 樹高 76 フィートの木を 2 本考え，直径を 11 インチと 17 インチにしてモデルの材積差を求めます。この差はどの係数を何倍した値でしょうか。さらに，直径 9 インチ，樹高 86 フィートの場合と比べて，どの条件に近い観測があるかを散布図で確かめてください。

# 問 3 のコード

# 回答
#

# 検算 ----

pair_check <- trees |>
  filter(Girth == 12.9) |>
  arrange(Height)
pair_check |>
  mutate(estimated = as.numeric(predict(with_diameter, newdata = pair_check))) |>
  summarize(
    height_difference = diff(Height),
    observed_difference = diff(Volume),
    estimated_difference = diff(estimated)
  )
