# 第 30 章　分析レポート
# 第 2 部　統計的推測と予測

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# レポートの見本は，実習ファイル一式の examples フォルダーにあります。
# https://raw.githubusercontent.com/sohei-takagi/r-ds-course-materials/main/practice/r-course.zip

# 資料を読む ----

library(tidyverse)

loans <- readr::read_csv(file = "data/library-loans.csv", show_col_types = FALSE)
loans

loans |>
  summarize(
    rows = n(),
    libraries = n_distinct(library),
    missing = sum(is.na(total_2024)),
    wrong_total = sum(general_2024 + children_2024 != total_2024)
  )

filter(loans, library == "保土ケ谷")

# 問いを決める ----

# 1 館で検算する ----

previous <- 440457
two_years_ago <- 457887
observed <- 447296

same_as_before <- previous
continue_change <- previous + (previous - two_years_ago)

c(previous = same_as_before, trend = continue_change)
c(previous = same_as_before - observed, trend = continue_change - observed)

history <- select(loans, library, total_2022, total_2023)
estimates <- history |>
  mutate(
    previous_change = total_2023 - total_2022,
    same_as_before = total_2023,
    continue_change = total_2023 + previous_change
  )
estimates

actual <- select(loans, library, total_2024)
scores <- estimates |>
  left_join(actual, by = "library", relationship = "one-to-one") |>
  mutate(
    error_same = same_as_before - total_2024,
    error_change = continue_change - total_2024
  )

scores |>
  filter(library == "保土ケ谷") |>
  select(library, same_as_before, continue_change, total_2024, error_same, error_change)

stopifnot(
  nrow(scores) == 17,
  anyDuplicated(scores$library) == 0,
  !anyNA(scores$error_same),
  !anyNA(scores$error_change)
)

# 結果を比べる ----

errors <- scores |>
  select(library, error_same, error_change) |>
  pivot_longer(
    cols = c(error_same, error_change),
    names_to = "method",
    values_to = "error"
  )

errors |>
  group_by(method) |>
  summarize(
    libraries = n(),
    mean_error = mean(error),
    mae = mean(abs(error)),
    median_absolute = median(abs(error))
  )

scores |>
  summarize(
    error_for_total = abs(sum(error_same)),
    sum_absolute_errors = sum(abs(error_same)),
    mean_per_library = mean(abs(error_same))
  )

# 図を選ぶ ----

ggplot(scores, aes(x = total_2023 / 10000, y = total_2024 / 10000)) +
  geom_abline(intercept = 0, slope = 1, color = "grey55") +
  geom_point(size = 2.5, color = "#126775") +
  coord_equal(xlim = c(20, 105), ylim = c(20, 105)) +
  labs(x = "FY2023 (10,000 books)", y = "FY2024 (10,000 books)")

error_order <- scores |>
  arrange(abs(error_same)) |>
  pull(library)

plot_data <- errors |>
  mutate(
    library = factor(library, levels = error_order),
    method = recode(
      method,
      error_same = "A",
      error_change = "B"
    )
  )

ggplot(
  plot_data,
  aes(x = error / 1000, y = library, color = method, shape = method)
) +
  geom_vline(xintercept = 0, color = "grey55") +
  geom_line(aes(group = library), orientation = "y", color = "grey75") +
  geom_point(size = 2.3) +
  scale_color_manual(values = c(A = "#15618a", B = "#bf5400")) +
  scale_shape_manual(values = c(A = 17, B = 16)) +
  labs(x = "Estimate minus actual (1,000 books)", y = NULL, color = NULL, shape = NULL) +
  theme(
    axis.text = element_text(color = "grey20", size = 10),
    axis.text.y = element_text(size = 12),
    legend.text = element_text(size = 11),
    legend.position = "bottom"
  )

scores |>
  summarize(
    closer_same = sum(abs(error_same) < abs(error_change)),
    closer_change = sum(abs(error_same) > abs(error_change)),
    ties = sum(abs(error_same) == abs(error_change)),
    fell_in_2023 = sum(total_2023 < total_2022),
    grew_in_2024 = sum(total_2024 > total_2023)
  )

# 報告を書く ----

# 結論を点検する ----

scores |>
  summarize(
    all_2023 = sum(total_2023),
    all_2024 = sum(total_2024),
    change = all_2024 - all_2023
  )

scores |>
  filter(total_2024 < total_2023) |>
  select(library, total_2023, total_2024)

# 年間冊数と開館日数 ----

tsurumi_days <- tibble(
  fiscal_year = 2022:2024,
  open_days = c(342, 331, 344)
)

tsurumi <- loans |>
  filter(library == "鶴見") |>
  select(total_2022, total_2023, total_2024) |>
  pivot_longer(
    cols = everything(),
    names_to = "fiscal_year",
    names_prefix = "total_",
    names_transform = list(fiscal_year = as.integer),
    values_to = "annual_books"
  ) |>
  left_join(tsurumi_days, by = "fiscal_year", relationship = "one-to-one") |>
  mutate(books_per_day = round(annual_books / open_days, digits = 1))

as.data.frame(tsurumi)

# 単位を変えた比較 ----

relative <- scores |>
  mutate(
    absolute_error = abs(error_same),
    relative_error = abs(error_same) / total_2024
  )

relative |>
  arrange(desc(absolute_error)) |>
  select(library, absolute_error, total_2024, relative_error) |>
  slice_head(n = 4)

relative |>
  arrange(desc(relative_error)) |>
  select(library, absolute_error, total_2024, relative_error) |>
  slice_head(n = 4)

# 自分のレポート ----

children <- loans |>
  mutate(share = children_2024 / total_2024)

children |>
  summarize(
    pooled = sum(children_2024) / sum(total_2024),
    mean_of_libraries = mean(share)
  )

# 下書きと読み合わせ ----

# 演習 ----

# 問 1・2 は授業中に行う図書館の練習です。一般クラスもアドバンストクラスも，期末レポートには自分の題材で取り組んだ問 3〜5 をまとめます。アドバンストクラスでは，問 3 で比較の条件を一つ変えて計算し，問 5 で結論が変わったかも説明してください。

# - Positron または RStudio では，配布の `.R` で試したコードのうち，自分の分析に使う部分を `.qmd` に移し，問い，図の読み方，結論を書きます。提出するのは，自分の `.qmd` と図表を埋め込んだ `.html` です。手元のデータファイルを読み込んだ場合は，コードに書いた位置にそのファイルを置き，原稿・HTML・データをまとめて ZIP にします。

# - ノートブックでは，コード・図表・本文を保存した実行済みの `.ipynb` を提出します。図書館のデータなら，この章の問 3〜5 の欄を使えます。ほかの章のデータなら，その章のノートをコピーし，先頭の「実習の準備」は残してください。コピーに問 3〜5 のコードセルとテキストセルを加え，そこに自分の分析と説明をまとめます。

# 図と説明を原稿にどう並べるかは，実習ファイル一式の `examples/library-report.qmd` で確かめられます。原稿と CSV を個別に用意する方は，図書館レポートの ZIPを展開して `library-report.qmd` を開いてください。第 14 章「CSV を使うレポート」

# 1. 保土ケ谷以外の 1 館を選び，A と B の予測を年報の 3 年度分の冊数から手で計算してください。`scores` の対応する行と照合し，誤差の符号を言葉で説明しましょう。

# 問 1 のコード

# 回答
#

# 2. 「B のほうが外れたのは，都筑の冊数が多かったからだけだ」という説明を検討してください。都筑を除いた集計と，各館でどちらが近かったかの表の両方を使って答えてください。

# 問 2 のコード

# 回答
#

# 3. 自分の問いが記述・予測・因果のどれに当たるかを書きます。データの 1 行は何を表し，どの列を使えば比較できるでしょうか。使う図と比べ方を決め，選んだ理由を一言添えてください。予測なら，比較の基準と，予測誤差を調べるためのデータも示します。コードを実行し，その図と，問いに答える根拠となる数値を原稿に載せてください。

# 問 3 のコード

# 回答
#

# 4. レポートを別の学生に渡し，図から数値を一つ選んで，何を表す値か説明してもらいましょう。どう読んでもらえたかを記し，自分の意図と比べてください。図や本文を直した場合は，その箇所も示します。

# 問 4 のコード

# 回答
#

# 5. 提出用の原稿とデータを別のフォルダーにコピーし，そこでレンダーして同じ図と数値が得られるか確かめます。ノートブックの場合は，新しいセッションで先頭から実行してください。結論には，データから分かったことと，その結果が当てはまる範囲を書きます。出典とコードを添え，生成 AI を使った方は，使った箇所と自分で確かめたことも記してください。

# 問 5 のコード

# 回答
#

# アドバンストクラスで比較の条件を変える例を挙げます。第 19 章の動画の配布と実際の視聴を選んだ場合は，「リンクを配ったか」で分けた場合と「動画を見たか」で分けた場合の合格率を求めます。くじで決まったのはどちらでしょうか。リンクを配った効果を調べるのにどちらの差を使えるか，くじの役割に触れて説明しましょう。

# 過去の年度での比較（補足） ----

# 3 冊の年報 ----

read_library_report <- function(path, encoding) {
  read_csv(
    path,
    skip = 1,
    col_names = c("library", "general", "children", "current", "previous", "two_back"),
    col_types = cols(.default = col_character()),
    locale = locale(encoding = encoding),
    trim_ws = FALSE
  )
}

report_2023 <- read_library_report("data/library-report-2023.csv", "CP932")
report_2024 <- read_library_report("data/library-report-2024.csv", "UTF-8")

report_2024 |>
  filter(str_starts(library, "保土ケ谷")) |>
  transmute(
    name_in_file = str_c("「", library, "」"),
    characters = str_length(library),
    current
  )

branch_counts <- function(report) {
  report |>
    mutate(library = str_trim(library)) |>
    semi_join(loans, by = "library") |>
    transmute(
      library,
      current = parse_number(current),
      previous = parse_number(previous),
      two_back = parse_number(two_back)
    )
}

oldest <- branch_counts(report_2023)
middle <- branch_counts(report_2024)
latest <- loans |>
  transmute(library, current = total_2024, previous = total_2023, two_back = total_2022)

filter(oldest, library == "保土ケ谷")
filter(middle, library == "保土ケ谷")

# 重なった年度の照合 ----

report_years <- function(counts, last_fy) {
  counts |>
    pivot_longer(
      cols = c(current, previous, two_back),
      names_to = "period",
      values_to = "books"
    ) |>
    mutate(
      fiscal_year = case_when(
        period == "current" ~ last_fy,
        period == "previous" ~ last_fy - 1L,
        period == "two_back" ~ last_fy - 2L
      )
    ) |>
    select(library, fiscal_year, books)
}

published <- bind_rows(
  "2023" = report_years(oldest, 2022L),
  "2024" = report_years(middle, 2023L),
  "2025" = report_years(latest, 2024L),
  .id = "edition"
)

published |>
  filter(library == "保土ケ谷", fiscal_year == 2022)

agreement <- published |>
  summarize(
    editions = n_distinct(edition),
    different_counts = n_distinct(books),
    .by = c(library, fiscal_year)
  )

agreement |>
  count(fiscal_year, editions, different_counts, name = "libraries")

stopifnot(
  nrow(published) == 3 * 17 * 3,
  nrow(agreement) == 17 * 5,
  !anyNA(published$books),
  all(agreement$different_counts == 1)
)

yearly <- published |>
  distinct(library, fiscal_year, books)

# 見込みを立てる年度 ----

backtest <- yearly |>
  group_by(library) |>
  arrange(fiscal_year, .by_group = TRUE) |>
  mutate(
    last_year = lag(books),
    two_years_ago = lag(books, 2),
    method_a = last_year,
    method_b = last_year + (last_year - two_years_ago)
  ) |>
  ungroup()

backtest |>
  filter(library == "保土ケ谷") |>
  select(fiscal_year, books, last_year, two_years_ago, method_a, method_b)

evaluated <- backtest |>
  filter(!is.na(method_a), !is.na(method_b)) |>
  mutate(
    error_a = method_a - books,
    error_b = method_b - books
  )

by_year <- evaluated |>
  summarize(
    libraries = n(),
    mae_a = mean(abs(error_a)),
    mae_b = mean(abs(error_b)),
    closer_a = sum(abs(error_a) < abs(error_b)),
    closer_b = sum(abs(error_b) < abs(error_a)),
    ties = sum(abs(error_a) == abs(error_b)),
    .by = fiscal_year
  ) |>
  arrange(fiscal_year)

by_year |>
  mutate(across(c(mae_a, mae_b), round))

stopifnot(nrow(by_year) == 3, all(by_year$libraries == 17))

evaluated |>
  filter(fiscal_year == 2023, abs(error_b) < abs(error_a)) |>
  select(library, two_years_ago, last_year, books, method_a, method_b, error_a, error_b)

# 比較した期間 ----
