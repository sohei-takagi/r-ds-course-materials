# 第 11 章　散布図と相関係数
# 第 1 部　データの整理と可視化

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# 散布図の軸と単位 ----

library(tidyverse)
head(trees)

volume_plot <- ggplot(trees, aes(x = Girth, y = Volume)) +
  labs(x = "Trunk diameter (in)", y = "Timber volume (ft³)")
volume_plot

volume_plot +
  geom_point(size = 2.5)

# 同じ直径の木 ----

same_diameter <- trees |>
  filter(Girth == 12.9)
same_diameter

volume_plot +
  geom_point(size = 2.5) +
  geom_point(
    data = same_diameter,
    shape = 1,
    size = 5,
    stroke = 1.1,
    color = "#AC4E16"
  )

# 見積もりと残差 ----

estimate <- mean(same_diameter$Volume)
estimate

same_diameter |>
  mutate(estimated = estimate, residual = Volume - estimated)

# ピアソンの相関係数 ----

cor(trees$Girth, trees$Volume)
cor(trees$Height, trees$Volume)

trees_metric <- trees |>
  mutate(
    diameter_cm = Girth * 2.54,
    volume_l = Volume * 28.31685
  )
head(trees_metric, 2)

c(inches_and_feet = cor(trees$Girth, trees$Volume),
  cm_and_litres = cor(trees_metric$diameter_cm, trees_metric$volume_l))

# アンスコムの四重奏 ----

head(anscombe, 3)

pairs_long <- bind_rows(
  tibble(group = "I",   x = anscombe$x1, y = anscombe$y1),
  tibble(group = "II",  x = anscombe$x2, y = anscombe$y2),
  tibble(group = "III", x = anscombe$x3, y = anscombe$y3),
  tibble(group = "IV",  x = anscombe$x4, y = anscombe$y4)
)
pairs_long |>
  group_by(group) |>
  summarize(points = n(), x_mean = mean(x), correlation = round(cor(x, y), 3))

ggplot(pairs_long, aes(x = x, y = y)) +
  geom_point(size = 2.3, color = "#286374") +
  facet_wrap(vars(group), ncol = 2)

pairs_long |>
  filter(group == "IV") |>
  count(x)

# 演習 ----

# 1. 直径 11.0 インチの 2 本を抽出し，材積の平均とそれぞれの残差を計算してください。小さく見積もったのはどちらの木でしょうか。

# 問 1 のコード

# 回答
#

# 2. 木の散布図の横軸を樹高 `Height`（フィート）に替え，縦軸は材積（立方フィート）のままにします。横軸のラベルも書き換えてください。樹高 80 フィートのところで，材積はどこからどこまで広がっていますか。直径 12.9 インチの 2 本を調べたときと同じように，図で読み取った範囲を表でも確かめましょう。

# 問 2 のコード

# 回答
#

# 3. 四重奏の III では，10 点がほぼ一直線に並んでいます。その並びから外れた点はどこにありますか。散布図でおよその座標を読んでから，`pairs_long` で正確な値を確かめてください。IV の右端の点についても同じように調べ，残りの 10 点と比べて何が違うかを説明しましょう。

# 問 3 のコード

# 回答
#

# 4. `range(trees$Girth)` で調べられる範囲を求めます。直径 40 インチの木の材積を尋ねられたら，何を追加で測りたいですか。

# 問 4 のコード

# 回答
#

trees |>
  filter(Height == 80) |>
  arrange(Volume)

iii_point <- filter(pairs_long, group == "III", y > 10)
c(x = iii_point$x, y = iii_point$y)

# 幹を円柱とみなす（補足） ----

# 直径から底面積へ ----

diameter_ft <- trees$Girth[1] / 12
radius_ft <- diameter_ft / 2
c(diameter_ft = diameter_ft, radius_ft = radius_ft,
  cross_section_ft2 = pi * radius_ft^2)

c(cylinder_ft3 = pi * radius_ft^2 * trees$Height[1],
  timber_ft3 = trees$Volume[1])

stem <- trees |>
  mutate(
    tree = row_number(),
    radius_ft = Girth / 24,
    cylinder_ft3 = pi * radius_ft^2 * Height,
    fraction = Volume / cylinder_ft3
  )
stem |>
  select(tree, Girth, Height, cylinder_ft3, Volume, fraction) |>
  slice_head(n = 5)

summary(stem$fraction)
cor(stem$cylinder_ft3, stem$Volume)

# 一致と相関 ----

common_limits <- c(0, max(stem$cylinder_ft3))
ggplot(stem, aes(x = cylinder_ft3, y = Volume)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey45") +
  geom_point(size = 2.3, color = "#276778") +
  coord_fixed(xlim = common_limits, ylim = common_limits) +
  labs(x = "Cylinder volume (ft³)", y = "Timber volume (ft³)")

middle_fraction <- median(stem$fraction)
scaled <- stem |>
  mutate(
    estimate = cylinder_ft3 * middle_fraction,
    residual = Volume - estimate
  )
scaled |>
  select(tree, Girth, Volume, estimate, residual) |>
  arrange(desc(abs(residual))) |>
  slice_head(n = 4)

scaled |>
  summarize(
    mean_residual = mean(residual),
    mean_abs_residual = mean(abs(residual)),
    most_underestimated = max(residual),
    most_overestimated = min(residual)
  )

# 体積の計算と相関 ----

# 1. 木の直径から底面積を求める式で，直径を半径と取り違えると底面積と円柱の体積は何倍になるでしょうか。最初の木で確かめます。相関係数だけを見ていると，この間違いを発見できますか。

# 問 1 のコード

# 回答
#

# 2. `middle_fraction` に標本の中央値を使う場合と，`sum(Volume) / sum(cylinder_ft3)` を使う場合で，材積の見積もりを比較します。全木での合計を元の合計に一致させるのはどちらでしょうか。

# 問 2 のコード

# 回答
#

# 噴出時間と次回までの待ち時間（補足） ----

head(faithful, 4)
dim(faithful)

geyser_plot <- ggplot(faithful, aes(x = eruptions, y = waiting)) +
  labs(x = "Eruption duration (minutes)", y = "Waiting for next eruption (minutes)")
geyser_plot +
  geom_point(alpha = 0.62, size = 1.9, color = "#286374")

classified <- faithful |>
  mutate(duration_group = if_else(eruptions < 3, "Under 3 min", "3 min or more"))
classified |>
  group_by(duration_group) |>
  summarize(
    n = n(),
    median_wait = median(waiting),
    min_wait = min(waiting),
    max_wait = max(waiting),
    correlation = cor(eruptions, waiting)
  )
cor(faithful$eruptions, faithful$waiting)

# 条件を絞った見積もり ----

near_two <- faithful |>
  filter(between(eruptions, 1.9, 2.1))
near_two |>
  summarize(
    n = n(),
    shortest = min(waiting),
    median = median(waiting),
    longest = max(waiting)
  )

classified |>
  mutate(
    near = between(eruptions, 1.9, 2.1),
    wider = between(eruptions, 1.7, 2.3)
  ) |>
  summarize(
    narrow_n = sum(near),
    wide_n = sum(wider),
    narrow_median = median(waiting[near]),
    wide_median = median(waiting[wider])
  )

# 丸めと重なる点 ----

positions <- faithful |>
  count(eruptions, waiting, name = "records")
positions |>
  count(records, name = "locations")

geyser_plot +
  geom_count(color = "#286374", alpha = 0.65) +
  scale_size_area(max_size = 4.3, breaks = c(1, 2), name = "Records")

# 散布図の範囲と区分 ----

# 1. 間欠泉の散布図で，`waiting` が 65〜70 分の点を目立たせます。この範囲から現在の噴出時間を言い当てようとする場合と，噴出時間から次回を見積もる場合で，図のどの方向に幅を読み取るかを書いてください。

# 問 1 のコード

# 回答
#

# 2. 3 分の境界を 2.8 分，3.2 分に変えた場合も区分ごとの件数と相関を求めます。数値が少し変わっても，散布図から読み取った点の集まりの特徴がどこまで残るかを述べてください。

# 問 2 のコード

# 回答
#

# 3. 四重奏に戻り，4 組で同じ横軸範囲を使う図と，組ごとに横軸範囲を自動調整した図を作ります。IV の点の位置を比べるとき，軸範囲をそろえる利点は何でしょうか。図を 1 組選んで，縦軸を 10 倍しても変わらない数値と変わる数値を一つずつ確かめます。

# 問 3 のコード

# 回答
#

# 排気量と燃費（補足） ----

# 同じ車種名の複数の行 ----

cars <- ggplot2::mpg |>
  select(manufacturer, model, year, displ, trans, drv, cty, hwy, class)
cars

cars |>
  summarize(
    records = n(),
    manufacturer_model_pairs = n_distinct(manufacturer, model),
    years = n_distinct(year),
    min_year = min(year),
    max_year = max(year)
  )
cars |>
  count(year)

mileage_plot <- ggplot(cars, aes(x = displ, y = hwy)) +
  labs(x = "Engine displacement (L)", y = "Highway miles per US gallon")
mileage_plot +
  geom_point(alpha = 0.55, size = 2.1, color = "#286374")

# 燃料消費量への換算 ----

miles_in_100_km <- 100 / 1.609344
litres_per_gallon <- 3.785411784
c(fuel_at_20_mpg = miles_in_100_km / 20 * litres_per_gallon,
  fuel_at_40_mpg = miles_in_100_km / 40 * litres_per_gallon)

consumption <- cars |>
  mutate(litres_per_100_km = miles_in_100_km * litres_per_gallon / hwy)
consumption |>
  select(model, year, hwy, litres_per_100_km)

ggplot(consumption, aes(x = displ, y = litres_per_100_km)) +
  geom_point(alpha = 0.55, size = 2.1, color = "#286374") +
  labs(x = "Engine displacement (L)", y = "Highway fuel (L per 100 km)")

consumption |>
  summarize(
    mpg_correlation = cor(displ, hwy),
    consumption_correlation = cor(displ, litres_per_100_km)
  )

# 駆動方式別の散布図 ----

cars |>
  count(drv, name = "records") |>
  arrange(desc(records))

cars |>
  mutate(drive = factor(drv, levels = c("4", "f", "r"),
                        labels = c("4-wheel", "Front-wheel", "Rear-wheel"))) |>
  ggplot(aes(x = displ, y = hwy)) +
  geom_point(alpha = 0.6, size = 1.8) +
  facet_wrap(vars(drive), nrow = 1) +
  labs(x = "Engine displacement (L)", y = "Highway mpg")

cars |>
  group_by(drv) |>
  summarize(
    records = n(),
    low_litres = min(displ),
    high_litres = max(displ),
    average_mpg = mean(hwy),
    correlation = cor(displ, hwy)
  )

# 同じ排気量の記録 ----

cars |>
  count(displ, sort = TRUE)

most_common <- cars |>
  count(displ, sort = TRUE) |>
  slice_head(n = 1) |>
  pull(displ)
same_engine_size <- cars |>
  filter(displ == most_common) |>
  arrange(hwy) |>
  select(manufacturer, model, year, trans, drv, displ, hwy)
same_engine_size
same_engine_size |>
  summarize(records = n(), lowest_mpg = min(hwy), highest_mpg = max(hwy))

# 燃費の単位と比較対象 ----

# 1. `cty` を横軸，`hwy` を縦軸にした図を描き，両値が等しい線を加えます。点が線より上にあるとき，高速道路と市街地のどちらで 1 ガロン当たり長く走れるでしょうか。

# 問 1 のコード

# 回答
#

# 2. ある車の `hwy` が 20 mpg から 25 mpg になる場合と，35 mpg から 40 mpg になる場合で，100 km あたりの消費量が何 L 減るかを計算します。同じ 5 mpg の差でも，燃料の節約量が同じかを説明します。

# 問 2 のコード

# 回答
#

# 3. `displ` と `hwy` の関連を 1999 年と 2008 年に分けて描いてください。二つのパネルの各点には，同じ車を時系列に追跡したという意味まであるでしょうか。`model` と `trans` の欄に戻って確かめましょう。

# 問 3 のコード

# 回答
#

# 4. 車，木，間欠泉のうち一つを選び，散布図に入っていない事情で，特定の 1 件の値を見積もりにくくしそうなものを挙げます。図だけで確かめられる事実と，追加の記録が欲しい問いを分けて 2 文で示します。

# 問 4 のコード

# 回答
#

# 相関係数の計算（補足） ----

four_points <- tibble(
  label = c("A", "B", "C", "D"),
  x = c(1, 2, 4, 5),
  y = c(1, 3, 2, 6)
)
four_points |>
  summarize(mean_x = mean(x), mean_y = mean(y))

ggplot(four_points, aes(x = x, y = y)) +
  geom_vline(xintercept = 3, linetype = "dashed", color = "grey50") +
  geom_hline(yintercept = 3, linetype = "dashed", color = "grey50") +
  geom_point(size = 3, color = "#236778") +
  geom_text(aes(label = label), nudge_x = 0.22, hjust = 0) +
  scale_x_continuous(breaks = 1:6, limits = c(0.7, 6)) +
  scale_y_continuous(breaks = 1:6, limits = c(0.7, 6.3)) +
  coord_fixed() +
  labs(x = "x", y = "y")

centred <- four_points |>
  mutate(dx = x - mean(x), dy = y - mean(y), product = dx * dy)
centred

# 散らばりによる調整 ----

parts <- centred |>
  summarize(
    product_sum = sum(product),
    x_squares = sum(dx^2),
    y_squares = sum(dy^2)
  )
parts |>
  mutate(
    denominator = sqrt(x_squares * y_squares),
    correlation = product_sum / denominator
  )

four_points |>
  summarize(
    original = cor(x, y),
    hundredfold = cor(100 * x, y),
    reflected = cor(-x, y),
    shifted = cor(x + 300, y - 50)
  )

# 定数と曲線 ----

same_x <- four_points |>
  mutate(x = 3)
same_x |>
  summarize(
    x_squares = sum((x - mean(x))^2),
    y_squares = sum((y - mean(y))^2)
  )

curve <- tibble(x = -3:3) |>
  mutate(
    y = x^2,
    dx = x - mean(x),
    dy = y - mean(y),
    product = dx * dy
  )
curve

curve |>
  summarize(product_sum = sum(product), correlation = cor(x, y))

ggplot(curve, aes(x = x, y = y)) +
  geom_line(color = "#87A5AA") +
  geom_point(size = 2.6, color = "#236778") +
  scale_x_continuous(breaks = -3:3) +
  labs(x = "x", y = "x squared")

# 点の並びと相関 ----

# 1. 4 点の例で D の `y` を 6 から 3 に変えてください。平均との差の表を作り直す前に，D 自身の差だけを書き換えればよいか考えます。新旧の平均と相関係数を示してください。

# 問 1 のコード

# 回答
#

# 2. `curve` から `x >= 0` の行だけを取り，元の 7 点の相関と比べます。散布図のどの部分が残り，比較対象の選び方で係数がどちらに動いたかを説明しましょう。

# 問 2 のコード

# 回答
#

# 欠損値を含む散布図（補足） ----

air <- as_tibble(airquality) |>
  transmute(
    date = as.Date(sprintf("1973-%02d-%02d", Month, Day)),
    month = Month, ozone = Ozone, radiation = Solar.R, wind = Wind, temp = Temp
  )
air |>
  summarize(
    records = n(),
    ozone_days = sum(!is.na(ozone)),
    radiation_days = sum(!is.na(radiation)),
    paired_days = sum(!is.na(ozone) & !is.na(radiation))
  )

# 二つの変数がそろう日 ----

radiation_pairs <- air |>
  drop_na(ozone, radiation)
air |>
  mutate(pair = !is.na(ozone) & !is.na(radiation)) |>
  group_by(month) |>
  summarize(calendar_days = n(), paired_days = sum(pair))

radiation_pairs |>
  mutate(month_label = factor(month, levels = 5:9, labels = month.abb[5:9])) |>
  ggplot(aes(x = radiation, y = ozone)) +
  geom_point(alpha = 0.72, size = 1.8, color = "#286575") +
  facet_wrap(vars(month_label), ncol = 3) +
  labs(x = "Solar radiation (Langleys)", y = "Ozone (ppb)")

radiation_pairs |>
  summarize(days = n(), correlation = cor(radiation, ozone))

# 使う日をそろえる ----

pairs <- air |>
  pivot_longer(
    cols = c(radiation, wind, temp),
    names_to = "variable",
    values_to = "measurement"
  ) |>
  drop_na(ozone, measurement) |>
  group_by(variable) |>
  summarize(pair_days = n(), pair_correlation = cor(ozone, measurement))
pairs

common_dates <- air |>
  drop_na(ozone, radiation, wind, temp)
on_common_days <- common_dates |>
  pivot_longer(
    cols = c(radiation, wind, temp),
    names_to = "variable",
    values_to = "measurement"
  ) |>
  group_by(variable) |>
  summarize(common_days = n(), common_correlation = cor(ozone, measurement))
left_join(pairs, on_common_days, by = "variable")

air |>
  drop_na(ozone, wind) |>
  anti_join(common_dates, by = "date") |>
  select(date, ozone, wind, radiation)

# 同じ日に観察した値 ----

# 1. 日射量とオゾン濃度がそろった日について，月別に日数と相関係数を並べてください。6 月の 9 点を扱うときに，全月の 111 点を使う場合と同じ確かさでいえるか，図を参照して考えます。

# 問 1 のコード

# 回答
#

# 2. 同じ 111 日の風速・オゾン濃度を，横軸と縦軸を入れ替えて 2 枚描きます。相関係数は同じですが，「風速からオゾン濃度を予測したときの誤差」と「オゾン濃度から風速を予測したときの誤差」の単位も同じでしょうか。

# 問 2 のコード

# 回答
#

# 同じ木を繰り返し測る（補足） ----

# 木の本数と測定回数 ----

orange_growth <- as_tibble(Orange) |>
  transmute(
    tree = as.character(Tree),
    age_days = age,
    circumference_mm = circumference
  )
orange_growth |>
  summarize(rows = n(), trees = n_distinct(tree), occasions = n_distinct(age_days))

orange_growth |>
  count(tree, age_days, name = "readings") |>
  count(readings, name = "tree_day_pairs")

orange_growth |>
  pivot_wider(
    names_from = age_days,
    names_prefix = "day_",
    values_from = circumference_mm
  )

# 同じ木の点をつなぐ ----

orange_plot <- ggplot(orange_growth, aes(x = age_days, y = circumference_mm)) +
  labs(x = "Days since 1968-12-31", y = "Trunk circumference (mm)")
orange_plot +
  geom_point(size = 2.5, alpha = 0.7, color = "#236778")

endpoints <- orange_growth |>
  filter(age_days == max(age_days)) |>
  mutate(label_mm = circumference_mm + case_when(tree == "1" ~ 2.5,
                                                tree == "3" ~ -2.5,
                                                .default = 0))
orange_plot +
  geom_line(aes(group = tree), color = "#647F86", linewidth = 0.65) +
  geom_point(size = 1.8, color = "#236778") +
  geom_text(
    data = endpoints,
    aes(y = label_mm, label = tree),
    nudge_x = 55,
    size = 3.3
  ) +
  scale_x_continuous(expand = expansion(mult = c(0.03, 0.09)))

# 間隔が違うときの伸び ----

tree_steps <- orange_growth |>
  group_by(tree) |>
  arrange(age_days, .by_group = TRUE) |>
  mutate(
    days_elapsed = age_days - lag(age_days),
    change_mm = circumference_mm - lag(circumference_mm),
    mm_per_day = change_mm / days_elapsed
  ) |>
  ungroup()
tree_steps |>
  filter(tree == "1")

tree_steps |>
  filter(!is.na(days_elapsed)) |>
  group_by(tree) |>
  summarize(
    intervals = n(), total_days = sum(days_elapsed), total_growth = sum(change_mm),
    per_day = total_growth / total_days,
    mean_of_intervals = mean(mm_per_day)
  )

# 一本ずつの相関と全体の相関 ----

orange_growth |>
  summarize(
    trees = n_distinct(tree),
    readings = n(),
    correlation = cor(age_days, circumference_mm)
  )

orange_growth |>
  group_by(tree) |>
  summarize(
    readings = n(),
    first_days = min(age_days),
    last_days = max(age_days),
    correlation = cor(age_days, circumference_mm)
  )

endpoints |>
  summarize(
    trees = n(),
    distinct_days = n_distinct(age_days),
    min_mm = min(circumference_mm),
    max_mm = max(circumference_mm)
  )

# 最初と最後の比較 ----

first_last <- orange_growth |>
  filter(age_days %in% c(118, 1582)) |>
  pivot_wider(
    names_from = age_days,
    names_prefix = "day_",
    values_from = circumference_mm
  ) |>
  mutate(change_mm = day_1582 - day_118)
first_last |>
  arrange(desc(change_mm))

ggplot(first_last, aes(x = day_118, y = day_1582)) +
  geom_point(size = 2.7, color = "#236778") +
  geom_text(aes(label = tree), nudge_x = 0.12, hjust = 0, size = 3.3) +
  scale_x_continuous(breaks = 30:33, limits = c(29.7, 33.5)) +
  labs(x = "Circumference on day 118 (mm)", y = "Circumference on day 1582 (mm)")

# 測定日と木の本数 ----

# 1. `tree_steps` から，木 2 で `change_mm` が 0 の区間を探し，前後の日の値を確かめます。「増加を記録しなかった」と「この間，一度も太くも細くもならなかった」の違いを説明してください。

# 問 1 のコード

# 回答
#

# 2. 5 本の幹の周囲を，まず各日で平均し，7 個の平均を折れ線で結びます。その折れ線はどの 1 本を追った記録でもありません。図注には点の単位をどう書けばよいでしょうか。

# 問 2 のコード

# 回答
#

# 3. 仮に 3 番の木で最後の測定値だけが得られなかった場合，最初と最後の平均の差と，各木の最初から最後への差の平均は同じ 5 本を比べていますか。表をコピーし，その 1 行を取り除いて確かめます。

# 問 3 のコード

# 回答
#

# 4. 木の番号 `"1"` と `"5"` の間隔を，測定結果の大小を表す数値として相関係数に入れてよいでしょうか。番号の付け方を入れ替えたときにも答えの意味が保たれるか考えてください。

# 問 4 のコード

# 回答
#
