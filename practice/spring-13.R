# 第 13 章　公的統計と調査対象
# 第 1 部　データの整理と可視化

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV と Excel ファイル をそこに置いてください。

# 表題と調査対象 ----

# 時間と分の換算 ----

library(tidyverse)
c(as_hours = 7.54 * 60, as_hours_and_minutes = 7 * 60 + 54)

raw_time <- tibble(
  activity = c("睡眠", "通勤・通学", "学業"),
  year_2016 = c("7.40", "0.34", "0.42"),
  year_2021 = c("7.54", "0.31", "0.38")
)
str_split(raw_time$year_2021[1], fixed("."))

as_minutes <- function(x) {
  if (!is.character(x)) {
    stop('時間は "1.40" のように引用符で囲んでください。')
  }
  valid <- str_detect(x, "^[0-9]+[.][0-5][0-9]$")
  if (any(!valid, na.rm = TRUE)) {
    stop('時間は "1.40" のように書いてください。分は 00 から 59 までの 2 桁です。')
  }
  hours <- as.integer(str_split_i(x, fixed("."), 1))
  minutes <- as.integer(str_split_i(x, fixed("."), 2))
  hours * 60 + minutes
}
as_minutes(c("7.54", "1.40", "0.38"))

raw_time |>
  mutate(
    min_2016 = as_minutes(year_2016),
    min_2021 = as_minutes(year_2021),
    change_min = min_2021 - min_2016
  ) |>
  select(activity, min_2016, min_2021, change_min)

# 総平均と行動者平均 ----

study_min <- c(0, 0, 60, 120)
c(people = length(study_min),
  participants = sum(study_min > 0),
  total_minutes = sum(study_min))

mean(study_min)
mean(study_min[study_min > 0])

participant_share <- mean(study_min > 0)
participant_share
participant_share * mean(study_min[study_min > 0])

# 0 分と未回答 ----

incomplete <- c(NA, 0, 60, 120)
mean(incomplete, na.rm = TRUE)
mean(coalesce(incomplete, 0))

# 比較の条件 ----

commuting <- tibble(
  area = c("全国", "神奈川県", "千葉県", "東京都"),
  reported_time = c("1.19", "1.40", "1.35", "1.35")
)
commuting |>
  mutate(minutes = as_minutes(reported_time))

# 曜日別平均 ----

mean(c(60, 30, 15))
mean(c(rep(60, 5), 30, 15))

# 調査日の範囲 ----

# 大学生の学業時間 ----

readxl::read_excel(
  path = "data/time-use-education.xlsx",
  sheet = "A00600", range = "I23:R25",
  col_names = c("education", "study_min"),
  col_types = c("text", rep("skip", 8), "numeric")
)

# 演習 ----

# 1. 「神奈川県の人は片道の通勤に 100 分かけている」という見出しを直してください。表 6−1 の表題と，この章の比較表から必要な言葉を選びます。

# 問 1 のコード

# 回答
#

# 2. 表 1−1 で「家事」か「スポーツ」の行を選び，「総数」の 2016 年と 2021 年の値を読み取ってください。`as_minutes()` で分に直し，差が「増減」欄と合うかを確かめます。10 歳以上の人がその行動に使った時間は，週全体で 1 日平均何分から何分に変わりましたか。両年の値とその差を 1 文にまとめ，調査名と表番号を添えてください。総務省統計局「令和 3 年社会生活基本調査」結果の概要，冊子 2 ページ
# https://www.stat.go.jp/data/shakai/2021/pdf/gaiyoua.pdf#page=3

# 問 2 のコード

# 回答
#

# 3. 4 人の例を `c(0, 0, 0, 120)` に替え，総平均，行動者平均，行動者率を計算します。90 分から変化した行動者平均だけを取り上げると，どんな情報が抜けるでしょうか。

# 問 3 のコード

# 回答
#

# 4. 「大学 1 年生は，授業のある日に何分くらい予習・復習をしていますか」と聞かれました。第 6 表の 204 分をそのまま答えに使えるでしょうか。学年，曜日と授業の有無，「学業」に含まれる活動の三つに着目して，追加で何を尋ねればよいか考えてください。e-Stat 第 6 表
# https://www.e-stat.go.jp/stat-search/files?stat_infid=000032262871

# 問 4 のコード

# 回答
#

# 転記の点検（補足） ----

transcription <- tibble(reported_time = c("7.54", "1.40", "0.38", "1.75", "7.4"))
time_pattern <- "^[0-9]+[.][0-5][0-9]$"
transcription |>
  mutate(matches_format = str_detect(reported_time, time_pattern))

raw_time |>
  pivot_longer(
    cols = starts_with("year_"),
    names_to = "year",
    values_to = "reported"
  ) |>
  filter(!str_detect(reported, time_pattern))

tibble(reported = c("7.54", "7.45")) |>
  mutate(
    matches_format = str_detect(reported, time_pattern),
    minutes = as_minutes(reported)
  )

# 1. 平日に通勤・通学をした人の平均時間は，千葉県が 95 分，神奈川県が 100 分です。第 68-3 表で各県の行動者率（千葉県は `I550`，神奈川県は `I568`）を調べ，割合に直して平均時間に掛けましょう。1 分単位に丸めると，どちらも総平均の 45 分になるでしょうか。第 68-3 表（行動者率）
# https://www.e-stat.go.jp/stat-search/files?stat_infid=000032224180

# 問 1 のコード

# 回答
#

# 2. 全国の週全体でも，行動者平均に行動者率を掛けると，総平均の 31 分になるでしょうか。第 68-2 表と第 68-3 表の `I10` を使います。今度は第 68-1 表で，平日（`I442`），土曜（`I874`），日曜（`I1306`）の総平均を読み，平日を 5 日，土日を各 1 日として平均しましょう。1 分単位に丸めて公表値と比べてください。総務省統計局「標本設計及び結果の推定方法」
# https://www.stat.go.jp/data/shakai/2021/pdf/suikei.pdf#page=3

# 問 2 のコード

# 回答
#

# 1 日の時間配分（発展） ----

# 大分類と小分類 ----

budget <- tibble(
  category = c("1 次活動", "2 次活動", "3 次活動"),
  year_2016 = c("10.41", "6.57", "6.22"),
  year_2021 = c("10.57", "6.47", "6.16")
) |>
  mutate(
    minutes_2016 = as_minutes(year_2016),
    minutes_2021 = as_minutes(year_2021)
  )
budget

c(total_2016 = sum(budget$minutes_2016),
  total_2021 = sum(budget$minutes_2021),
  minutes_in_day = 24 * 60)

primary <- tibble(
  activity = c("1 次活動", "睡眠", "身の回りの用事", "食事"),
  type = c("合計", "内訳", "内訳", "内訳"),
  reported_time = c("10.57", "7.54", "1.24", "1.39")
) |>
  mutate(minutes = as_minutes(reported_time))
primary

primary |>
  group_by(type) |>
  summarize(minutes = sum(minutes))

# 活動時間の変化 ----

budget |>
  transmute(
    category,
    change_minutes = minutes_2021 - minutes_2016,
    share_pct_2021 = 100 * minutes_2021 / (24 * 60)
  )

budget_long <- budget |>
  select(category, minutes_2016, minutes_2021) |>
  pivot_longer(
    starts_with("minutes_"),
    names_to = "year",
    names_prefix = "minutes_",
    values_to = "minutes"
  )
budget_long

budget_long |>
  mutate(group = factor(category, levels = budget$category,
                        labels = c("Primary", "Secondary", "Tertiary"))) |>
  ggplot(aes(x = year, y = minutes / 60, fill = group)) +
  geom_col(width = 0.55) +
  scale_y_continuous(breaks = seq(0, 24, 4)) +
  scale_fill_manual(values = c("#377381", "#AB612F", "#D4D9C4")) +
  labs(x = NULL, y = "Hours per person per day", fill = "Activity")

# 生活時間の集計と図表 ----

# 1. 表 1−1 の「総数」の列から「食事」と「仕事」を取り出し，2016 年と 2021 年を比べる図を描いてください。図注に対象者の年齢，週全体の総平均であること，時間の単位を入れましょう。結果の概要，表 1−1（冊子 2 ページ）
# https://www.stat.go.jp/data/shakai/2021/pdf/gaiyoua.pdf#page=3

# 問 1 のコード

# 回答
#

# 2. `primary` の 4 行をすべて別々の扇形にして，1 次活動の内訳を示す円グラフを描くことはできるでしょうか。4 行の合計のうち，何分を二重に数えるか確かめてください。

# 問 2 のコード

# 回答
#

# 記入方法と平均（補足） ----

diary <- tibble(
  respondent = c("A", "B", "C", "D", "E"),
  slots = c(0, 0, 1, 3, 5)
) |>
  mutate(minutes = 15 * slots)
diary

diary |>
  summarize(
    people = n(),
    participants = sum(slots > 0),
    overall_minutes = mean(minutes),
    participant_minutes = mean(minutes[slots > 0])
  )

# 標本の重み ----

toy_sample <- tibble(
  respondent = c("A", "B", "C"),
  minutes = c(0, 30, 90),
  weight = c(4, 1, 1)
)
toy_sample |>
  mutate(weighted_minutes = weight * minutes)

toy_sample |>
  summarize(
    unweighted_mean = mean(minutes),
    weighted_mean = weighted.mean(minutes, weight),
    written_out = sum(weight * minutes) / sum(weight)
  )

# 1. `toy_sample` で，C だけが未回答だったとします。C の `minutes` を `NA` に替えてください。回答した人の重みの合計で割ると，平均は何分ですか。分子はそのままで，3 人全員の重みの合計で割ると何分ですか。後者の計算では C の時間を何分として扱ったことになりますか。

# 問 1 のコード

# 回答
#

# 調査対象を限定した質問 ----

# 配布用の集計表（発展） ----

study_days <- tribble(
  ~day,   ~people, ~mean_minutes,
  "月曜",       4,            45,
  "水曜",       5,            60,
  "金曜",       1,            90
)
study_days

# 1. 回答した 10 人の平均は何分でしょうか。曜日ごとに `people * mean_minutes` で合計時間を求めておくと計算できます。

# 問 1 のコード

# 回答
#

# 2. 金曜に答えた人を知っている同級生がこの表を見ると，何が分かるでしょうか。金曜の平均だけを空欄にし，末尾に 10 人全体の平均を書き足した場合も考えてください。伝えたいのは，回答者全体の予習・復習時間の平均です。その目的に合わせて配布用の表を作り直し，どの内訳を載せることにしたか，理由を 1 文添えましょう。

# 問 2 のコード

# 回答
#

# 年報の「総数」（発展） ----

loans <- read_csv(file = "data/library-loans.csv", show_col_types = FALSE)
loans |>
  summarize(
    libraries = n(),
    rows_with_mismatch = sum(general_2024 + children_2024 != total_2024),
    general = sum(general_2024),
    children = sum(children_2024),
    total = sum(total_2024)
  )

loans |>
  summarize(
    fy2022 = sum(total_2022),
    fy2023 = sum(total_2023),
    fy2024 = sum(total_2024)
  ) |>
  mutate(change_2023_to_2024 = fy2024 - fy2023)

# 1. 年報の 13 ページで鶴見図書館の年間貸出冊数と 1 日平均の貸出冊数を調べましょう。二つの数値を，年度・館名・単位・集計期間と一緒にメモしてください。どちらも本を数えているのに，1 日平均が 1,099.6 冊と小数になるのはなぜでしょうか。横浜市立図書館年報 2025，個人貸出
# https://www.city.yokohama.lg.jp/kurashi/kyodo-manabi/library/unei/Annual-report/nenpou2025.html

# 問 1 のコード

# 回答
#

# 公表人口の単位（発展） ----

# 表頭の単位 ----

telework <- tribble(
  ~age,   ~population_thousands, ~remote_thousands, ~published_pct,
  "15–24",                 3570,               109,            3.1,
  "25–34",                 8587,               847,            9.9,
  "35–44",                10969,               965,            8.8,
  "45–54",                13533,               837,            6.2,
  "55–64",                 9467,               564,            6.0,
  "65+",                   6742,               219,            3.2
)
all_ages <- tibble(
  age = "総数（15 歳以上）",
  population_thousands = 52867,
  remote_thousands = 3542,
  published_pct = 6.7
)
all_ages

all_ages |>
  transmute(
    remote_people = remote_thousands * 1000,
    people_in_scope = population_thousands * 1000,
    rate_pct = 100 * remote_thousands / population_thousands
  )

# 割合と人数の順位 ----

telework |>
  arrange(desc(remote_thousands)) |>
  select(age, remote_thousands, population_thousands, published_pct)
telework |>
  arrange(desc(published_pct)) |>
  select(age, published_pct, remote_thousands, population_thousands)

telework |>
  mutate(
    recomputed = 100 * remote_thousands / population_thousands,
    shown_to_one_decimal = round(recomputed, digits = 1)
  ) |>
  select(age, published_pct, recomputed, shown_to_one_decimal)

# 丸めと合計 ----

from_groups <- telework |>
  summarize(
    population_thousands = sum(population_thousands),
    remote_thousands = sum(remote_thousands)
  )
bind_rows(
  mutate(from_groups, source = "Sum of six age groups"),
  select(all_ages, population_thousands, remote_thousands) |>
    mutate(source = "Published total")
) |>
  select(source, everything())

telework |>
  summarize(
    mean_of_six_rates = mean(published_pct),
    from_group_counts = 100 * sum(remote_thousands) / sum(population_thousands)
  )

# 図注で対象を伝える ----

ggplot(telework, aes(x = age, y = published_pct)) +
  geom_col(fill = "#276778", width = 0.68) +
  scale_y_continuous(breaks = seq(0, 10, 2)) +
  labs(x = "Age group (years)", y = "Worked from home (%)")

# 表をまたぐときの照合 ----

# 統計表の注 ----

# 1. 統計局の研究会資料の表 1 で，15〜24 歳の「テレワーク（在宅勤務）」の欄を見てください。109 と 48 はそれぞれ何を表していますか。109 については，調査の年月，対象，単位も添えて説明しましょう。総務省統計局，研究会資料 5−2，表 1
# https://www.stat.go.jp/info/kenkyu/roudou/r5/pdf/21siryou5-2.pdf#page=1

# 問 1 のコード

# 回答
#

# 2. 人口が千人表記であることを忘れて分子だけを 1,000 倍し，実施割合を計算したとします。結果にどのような不自然さが出るか，割合の範囲から気づける点を説明してください。

# 問 2 のコード

# 回答
#

# 3. `remote_thousands` を縦軸にした棒グラフを作りましょう。「在宅勤務をした人数が最も多いのはどの年代か」「在宅勤務をした割合が最も高いのはどの年代か」。それぞれについて，人数の図と割合の図のどちらを見ればよいかを選び，数値を添えて答えてください。

# 問 3 のコード

# 回答
#

# 4. 「若いほど在宅勤務の割合が高い」と言えるでしょうか。六つの年齢階級のうち，この見方に合わない二つを取り上げ，割合を比べて説明しましょう。

# 問 4 のコード

# 回答
#

# 統計表の記号（補足） ----

# 表示を文字のまま残す ----

table_text <- "area,reported
01,12
02,0
03,-
04,…
05,x
06,7"
areas <- read_csv(
  I(table_text),
  col_types = readr::cols(.default = readr::col_character())
)
areas

labelled <- areas |>
  mutate(
    status = case_when(
      reported %in% c("0", "0.0", "0.00") ~ "below unit",
      reported == "-" ~ "none or not applicable",
      reported == "…" ~ "not available",
      reported == "x" ~ "withheld",
      str_detect(reported, "^[0-9]+$") ~ "published",
      .default = "check symbol"
    )
  )
labelled

labelled |>
  count(status, name = "areas")

# 計算対象と表示の範囲 ----

published_values <- labelled |>
  filter(status == "published") |>
  mutate(thousand_people = as.integer(reported))
published_values |>
  summarize(
    areas_with_numeric_values = n(),
    subtotal_thousands = sum(thousand_people)
  )

naive <- labelled |>
  mutate(
    numeric_value = if_else(status == "published", reported, "0"),
    numeric_value = as.integer(numeric_value)
  )
naive |>
  summarize(
    areas = n(),
    apparent_total = sum(numeric_value),
    apparent_mean = mean(numeric_value)
  )

# 桁を一つ替えた表 ----

small_counts <- tibble(people = c(300L, 1200L, 12100L)) |>
  mutate(
    thousands = people / 1000,
    shown_integer = sprintf("%.0f", thousands),
    shown_one_place = sprintf("%.1f", thousands)
  )
small_counts

small_counts |>
  summarize(
    displayed_after_adding = round(sum(thousands)),
    adding_the_display = sum(as.integer(shown_integer))
  )

# 利用上の注意を書く ----

# 表示単位と欠損値 ----

# 1. `areas` に `"07"` と `"*"` の行を一つ加えて，同じ判定をやり直してください。記号の意味が分からない段階で，確かめるべき資料と，保留しておく値を示します。

# 問 1 のコード

# 回答
#

# 2. 千人単位で `8` と表示された 2 地域の人数が等しい，といえるでしょうか。千人に換算して整数に丸めるとどちらも 8 になる異なる人口を，手元で二つ作ってください。

# 問 2 のコード

# 回答
#

# 3. 公表値の小計を棒にし，ほかの地域を別の欄に添える図を考えます。秘匿の地域の棒を長さ 0 で表示したとき，読者が何と読み違えるかを図注に書いてください。

# 問 3 のコード

# 回答
#

# 4. 総務省統計局『日本の統計 2026』の利用上の注意で `#` と `P` を調べます。`#` の付いた内数をもとの総数に足すと何を二重に数えるか，速報値・暫定値を別の年の確定値と比較するときには何を書き添えるかを説明しましょう。

# 問 4 のコード

# 回答
#
