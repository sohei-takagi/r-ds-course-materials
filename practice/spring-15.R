# 第 15 章　探索的データ分析
# 第 1 部　データの整理と可視化

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# レポートの見本は，実習ファイル一式の examples フォルダーにあります。
# https://raw.githubusercontent.com/sohei-takagi/r-ds-course-materials/main/practice/r-course.zip

# 分析対象 ----

library(tidyverse)
bike <- read_csv(file = "data/bike-day.csv", show_col_types = FALSE)
bike |>
  select(dteday, workingday, casual, registered, cnt)

july <- bike |>
  filter(dteday >= as.Date("2011-07-01"), dteday <= as.Date("2011-07-31")) |>
  mutate(day_type = if_else(workingday == 1, "Workday", "Weekend/holiday"))
july |>
  select(dteday, day_type, casual, registered, cnt)

july |>
  summarize(
    rows = n(),
    dates = n_distinct(dteday),
    missing_total = sum(is.na(cnt)),
    inconsistent = sum(casual + registered != cnt)
  )

# 総数と代表値 ----

july |>
  group_by(day_type) |>
  summarize(days = n(), total_rentals = sum(cnt))

july |>
  group_by(day_type) |>
  summarize(
    days = n(),
    median_rentals = median(cnt),
    min_rentals = min(cnt),
    max_rentals = max(cnt)
  )

# 中央値の検算 ----

workday_counts <- july |>
  filter(workingday == 1) |>
  arrange(cnt) |>
  select(dteday, cnt)
workday_counts |>
  slice(10:11)

# 日別のばらつき ----

ggplot(july, aes(x = day_type, y = cnt)) +
  geom_point(
    position = position_jitter(width = 0.1, height = 0, seed = 1),
    color = "#276778",
    alpha = 0.75,
    size = 2.5
  ) +
  stat_summary(fun = median, fun.min = median, fun.max = median,
               geom = "crossbar", width = 0.5, color = "#803E23") +
  labs(x = NULL, y = "Rentals per day")

july |>
  group_by(day_type) |>
  slice_min(cnt, n = 1, with_ties = TRUE) |>
  select(day_type, dteday, cnt)

# 日付を一つずつ選ぶ比較 ----

weekend_days <- july |>
  filter(workingday == 0) |>
  transmute(weekend_date = dteday, weekend_count = cnt)
work_days <- july |>
  filter(workingday == 1) |>
  transmute(work_date = dteday, work_count = cnt)
day_pairs <- cross_join(weekend_days, work_days) |>
  mutate(difference = weekend_count - work_count)
day_pairs |>
  select(weekend_date, work_date, difference)

day_pairs |>
  summarize(
    pairs = n(),
    weekend_higher = sum(difference > 0),
    equal = sum(difference == 0),
    workday_higher = sum(difference < 0),
    pct_weekend_higher = round(100 * mean(difference > 0), digits = 1)
  )

# 利用区分別の比較 ----

july |>
  group_by(day_type) |>
  summarize(
    days = n(),
    casual_median = median(casual),
    registered_median = median(registered),
    total_median = median(cnt)
  )

july |>
  filter(workingday == 1) |>
  summarize(
    sum_of_medians = median(casual) + median(registered),
    median_of_total = median(casual + registered)
  )

# 実習テーマ ----

# 自転車の貸出 ----

october <- bike |>
  filter(dteday >= as.Date("2011-10-01"), dteday <= as.Date("2011-10-31"))
october |>
  count(workingday)

# 横浜と海老名の最高気温 ----

weather <- read_csv(file = "data/kanagawa-temperature.csv", show_col_types = FALSE)
weather |>
  count(ebina_quality)

# 横浜市の図書館 ----

library_loans <- read_csv(file = "data/library-loans.csv", show_col_types = FALSE)
library_loans |>
  select(library, general_2024, children_2024, total_2024)

library_daily <- read_csv(file = "data/library-daily.csv", show_col_types = FALSE)
library_daily |>
  filter(library == "鶴見") |>
  select(library, books, books_per_borrower)

# 山岳レースのコース記録 ----

races <- tibble(race = rownames(MASS::hills), MASS::hills)
races |>
  filter(dist == 3) |>
  arrange(time)

# 演習 ----

# 春の期末レポートは，次の問 1〜4 を一つにまとめます。

# - Positron または RStudio で見本から書き始める方は，実習ファイル一式の `examples/ozone-report.qmd` を `data` フォルダーと並ぶ場所にコピーし，例えば `spring-report.qmd` と名前を付けます。`embed-resources: true` を残し，表題，本文，R コードを自分の問 1〜4 に合わせて書き換えましょう。提出するのは原稿の `.qmd` と，そこから作った `.html` です。手元のデータファイルを読み込んだ場合は，原稿から見たファイルの位置を保って一緒に ZIP にまとめます。

# - 配布ノートを使う場合は，選んだ題材のノートをコピーします。提出用のコピーには「実習の準備」と分析に使うセルを実行する順に残し，問 1〜4 の回答を書き加えてください。コード，図表，説明を保存した `.ipynb` を提出します。

# 採点の観点は「問いに合ったデータ」「計算の再現性」「図表を選んだ理由」「結果から言えること」の四つです。それぞれ 10 点，合わせて 40 点を予定しています。年間の授業案内

# アドバンストクラスでは，問 2 で対象期間や集計の条件を一つ替えて計算し直し，最初の値と変更後の値を並べます。問 3 で，条件を替えると結論も変わったかを説明してください。

# 1. データの出所と，「いつ・どこで・何を比べるか」を書いてください。元の表から 1 行を選んで読み，今回の集計に含める理由を説明します。

# 問 1 のコード

# 回答
#

# 2. 読み込みから図表を作るまでのコードを残します。図表には値の単位と対象の件数を示し，割合や 1 日あたりの値には分母も添えてください。何を比べるためにその図表を選んだか，1 行で説明しましょう。平均や中央値を使った場合は，その値を選んだ理由も書きます。

# 問 2 のコード

# 回答
#

# 3. 図表から分かったことを 2，3 文で書きます。対象や期間から考えて，この結果をどこまで当てはめられるでしょうか。読み手に，結論の根拠が図表のどこにあるか尋ねてください。指摘を受けて説明を直した場合は，どこを直したかも書き添えます。

# 問 3 のコード

# 回答
#

# 4. 提出するファイルだけを別のフォルダーにコピーし，そこにある `.qmd` をレンダリングします。ノートブックの場合は，ランタイムを再起動し，提出用のコピーを先頭から最後まで実行します。問 2 と同じ図表が出たかを確かめ，照合した数値を一つ挙げてください。生成 AI を使った方は，使った箇所と自分で確かめたこともここに書き添えます。

# 問 4 のコード

# 回答
#

# 同じ日を組にした比較（補足） ----

# 差の向き ----

station_days <- weather |>
  mutate(
    month = format(date, "%m"),
    gap_c = ebina_max_c - yokohama_max_c
  )
station_days |>
  select(date, yokohama_max_c, ebina_max_c, gap_c, ebina_quality)

station_days |>
  group_by(month) |>
  summarize(
    days = n(),
    positive = sum(gap_c > 0),
    tied = sum(gap_c == 0),
    negative = sum(gap_c < 0),
    median_gap = median(gap_c)
  )

# 平均の差と差の平均 ----

station_days |>
  group_by(month) |>
  summarize(
    both_observed = sum(complete.cases(yokohama_max_c, ebina_max_c)),
    difference_of_means = mean(ebina_max_c) - mean(yokohama_max_c),
    mean_difference = mean(gap_c)
  )

station_days |>
  group_by(month) |>
  summarize(
    difference_of_medians = median(ebina_max_c) - median(yokohama_max_c),
    median_difference = median(gap_c)
  )

# 品質区分の変更 ----

station_days |>
  filter(ebina_quality != "normal") |>
  select(date, yokohama_max_c, ebina_max_c, gap_c, ebina_quality)

june_days <- station_days |>
  filter(month == "06")
june_normal <- june_days |>
  filter(ebina_quality == "normal")
bind_rows(
  summarize(
    june_days,
    coverage = "All reported",
    days = n(),
    average = mean(gap_c),
    median = median(gap_c)
  ),
  summarize(
    june_normal,
    coverage = "Normal only",
    days = n(),
    average = mean(gap_c),
    median = median(gap_c)
  )
)

# 日ごとの図 ----

ggplot(station_days, aes(x = date, y = gap_c)) +
  geom_hline(yintercept = 0, color = "grey45") +
  geom_point(aes(shape = ebina_quality), color = "#245F70", size = 1.8) +
  scale_shape_manual(values = c(normal = 16, "quasi-normal" = 1),
                     labels = c("Normal", "Quasi-normal"), name = NULL) +
  scale_x_date(
    breaks = seq(as.Date("2024-06-01"), as.Date("2024-08-31"), by = "2 weeks"),
    date_labels = "%m/%d"
  ) +
  labs(x = "Date in 2024", y = "Ebina minus Yokohama (°C)") +
  theme(legend.position = "bottom")

# 館ごとの冊数と構成比（補足） ----

branch_use <- library_loans |>
  left_join(library_daily, by = "library", relationship = "one-to-one") |>
  mutate(children_pct = 100 * children_2024 / total_2024)
branch_use |>
  summarize(
    rows = n(),
    different_libraries = n_distinct(library),
    valid_totals = all(general_2024 + children_2024 == total_2024)
  )

by_count <- branch_use |>
  arrange(desc(children_2024)) |>
  select(library, children_2024, total_2024, children_pct)
by_share <- branch_use |>
  arrange(desc(children_pct)) |>
  select(library, children_2024, total_2024, children_pct)
head(by_count, 3)
head(by_share, 3)

focus <- branch_use |>
  filter(library %in% c("中", "都筑", "神奈川")) |>
  transmute(
    library,
    books_daily = books,
    children_annual = children_2024,
    total_annual = total_2024,
    children_pct = round(children_pct, digits = 1)
  )
focus

ggplot(branch_use, aes(x = books, y = children_pct)) +
  geom_point(size = 2.7, color = "#276778") +
  labs(x = "Books loaned per day", y = "Children's books (%)")

# コースの記録と外れた点（補足） ----

races |>
  filter(dist == 3) |>
  transmute(race, ascent_m = round(climb * 0.3048), time_min = time) |>
  arrange(ascent_m)

race_plot <- ggplot(races, aes(x = dist, y = time)) +
  geom_point(size = 2.2) +
  labs(x = "Distance on map (miles)", y = "Course record (minutes)")
race_plot +
  geom_point(
    data = filter(races, race == "Knock Hill"),
    shape = 1,
    size = 5,
    color = "#A24F20",
    stroke = 1.2
  )

c(all_records = cor(races$dist, races$time),
  without_knock_hill = races |>
    filter(race != "Knock Hill") |>
    summarize(r = cor(dist, time)) |>
    pull(r))

races |>
  filter(dist == 3) |>
  mutate(min_per_mile = time / dist, climb_ft_per_mile = climb / dist) |>
  select(race, time, min_per_mile, climb_ft_per_mile)

# 比較条件の選択（補足） ----

# 1. 自転車の 7 月の例で，登録利用者の件数を縦軸に替えた図を作ります。「休日の方が多い」という文をどのように直せば，各日の記録と各群の中央値の両方に合うでしょうか。

# 問 1 のコード

# 回答
#

# 2. 同じ日の 2 地点から作った気温差について，差が 0 ℃ だった日を正のグループに含める集計と，独立したグループにする集計を比較します。「海老名の方が高かった」という文に合う条件はどちらでしょうか。

# 問 2 のコード

# 回答
#

# 3. 図書館の例で `general_2024` を使い，一般書の割合と児童書の割合を同じ表に並べます。館内で合計 100 % に戻ることを検算したうえで，2 列を別々に順位付けする必要があるかを説明してください。

# 問 3 のコード

# 回答
#

# 4. 3 マイルのレースに限った記録の最大値を全 3 件と，注のある 1 件を除いた 2 件で示してください。除く根拠，残った件数，結論への影響を，報告の注に書きます。

# 問 4 のコード

# 回答
#

# 5. 二人一組で，出典を見ずに読み手が推測してしまいそうな箇所を 1 か所選びます。図注・表の列名・結論のどれを直せば曖昧さが減るかを決め，直す前と直した後の 2 文を添えてください。

# 問 5 のコード

# 回答
#

# 比較期間を動かす（補足） ----

# 月別の集計 ----

six_months <- bike |>
  filter(dteday >= as.Date("2011-05-01"), dteday < as.Date("2011-11-01")) |>
  mutate(
    month = format(dteday, "%Y-%m"),
    day_type = if_else(workingday == 1, "Workday", "Weekend/holiday")
  )
six_months |>
  group_by(month) |>
  summarize(
    first = min(dteday),
    last = max(dteday),
    days = n(),
    unique_dates = n_distinct(dteday)
  )

monthly_groups <- six_months |>
  group_by(month, day_type) |>
  summarize(
    days = n(),
    median_daily = median(cnt),
    lower = quantile(cnt, 0.25),
    upper = quantile(cnt, 0.75),
    .groups = "drop"
  )
monthly_groups

ggplot(monthly_groups, aes(x = month, y = median_daily, color = day_type)) +
  geom_linerange(aes(ymin = lower, ymax = upper),
                 position = position_dodge(width = 0.4), linewidth = 0.8) +
  geom_point(
    aes(shape = day_type),
    position = position_dodge(width = 0.4),
    size = 2.7
  ) +
  scale_color_manual(values = c("Workday" = "#266577", "Weekend/holiday" = "#A05524")) +
  labs(x = "Month in 2011", y = "Daily rentals", color = NULL, shape = NULL) +
  theme(legend.position = "bottom")

# 差が大きい月 ----

differences <- monthly_groups |>
  select(month, day_type, median_daily) |>
  mutate(day_type = if_else(day_type == "Workday", "workday", "offday")) |>
  pivot_wider(names_from = day_type, values_from = median_daily) |>
  mutate(offday_minus_workday = offday - workday)
differences

differences |>
  summarize(
    months = n(),
    offday_higher = sum(offday_minus_workday > 0),
    same = sum(offday_minus_workday == 0),
    workday_higher = sum(offday_minus_workday < 0)
  )

# 平均と中央値を替える ----

october |>
  arrange(cnt) |>
  select(dteday, workingday, weathersit, casual, registered, cnt)

october_off <- october |>
  filter(workingday == 0)
october_off |>
  summarize(days = n(), total = sum(cnt), average = mean(cnt), middle = median(cnt))

with_and_without <- bind_rows(
  mutate(october_off, selection = "All weekend/holiday dates"),
  october_off |>
    filter(dteday != as.Date("2011-10-29")) |>
    mutate(selection = "Without October 29")
)
with_and_without |>
  group_by(selection) |>
  summarize(days = n(), total = sum(cnt), average = mean(cnt), middle = median(cnt))

# 説明の推敲 ----

# レポートを他の人が検算する（補足） ----

# 数値を再現する例 ----

recheck <- bike |>
  filter(dteday >= as.Date("2011-07-01"),
         dteday <= as.Date("2011-07-31"),
         workingday == 0) |>
  select(dteday, cnt) |>
  arrange(cnt)
recheck

recheck |>
  slice(6)
recheck |>
  summarize(median_from_function = median(cnt))

# 読み手の問い ----

# 提出前の短い実験 ----

library_loans |>
  filter(library %in% c("都筑", "港北")) |>
  left_join(library_daily, by = "library", relationship = "one-to-one") |>
  transmute(
    library,
    annual_books = total_2024,
    books_per_day = books,
    books_per_borrower
  )

# 期間と検算（補足） ----

# 1. `bike` から 2011 年 5〜10 月の記録を選び，月ごとに「週末・祝日の貸出件数の中央値 − 平日の貸出件数の中央値」を求めます。6 か月分の差を一つの棒グラフに描き，0 を示す線を入れて，どの月に差の向きが変わるかを調べてください。

# 問 1 のコード

# 回答
#

# 2. 2011 年 10 月の週末・祝日に絞り，1 日あたりの貸出件数の平均と中央値を求めましょう。そこから 10 月 29 日を除くと，平均と中央値はそれぞれ何件変わりますか。中央値については，件数を小さい順に並べ，除く前と後で何番目の値を使ったかも示してください。

# 問 2 のコード

# 回答
#

# 3. 読み手に渡すレポートから，自分の意図を知らなくても再現できる数値を一つ選びます。元の CSV のどの列を使い，どう絞り，何を計算したかの 3 段階を示してください。

# 問 3 のコード

# 回答
#

# 4. 7 月の例の結論が「週末は利用者が 457 人増えた」と書かれていたら，少なくとも二つの点を訂正してください。元データで観察できる単位と，異なる日をまとめた比較であることに注目します。

# 問 4 のコード

# 回答
#

# 地域館の年度比較（補足） ----

# 基準年度と単位 ----

branch_changes <- library_loans |>
  transmute(
    library,
    previous = total_2023,
    current = total_2024,
    change_books = current - previous,
    growth_pct = 100 * change_books / previous
  )
branch_changes |>
  arrange(desc(change_books)) |>
  slice_head(n = 3)

branch_changes |>
  arrange(desc(growth_pct)) |>
  slice_head(n = 3)

# 順位の照合 ----

ranked_changes <- branch_changes |>
  mutate(
    by_books = min_rank(desc(change_books)),
    by_growth = min_rank(desc(growth_pct))
  )
ranked_changes |>
  filter(by_books <= 3 | by_growth <= 3) |>
  arrange(by_books) |>
  select(library, change_books, growth_pct, by_books, by_growth)

labelled_branches <- ranked_changes |>
  filter(library %in% c("都筑", "緑")) |>
  mutate(short_name = if_else(library == "都筑", "Tsuzuki", "Midori"))
ggplot(ranked_changes, aes(x = previous / 1000, y = change_books / 1000)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey55") +
  geom_point(size = 2.4, color = "#236778") +
  geom_text(
    data = labelled_branches,
    mapping = aes(label = short_name),
    nudge_y = 1.5,
    size = 3.3
  ) +
  scale_y_continuous(expand = expansion(mult = c(0.07, 0.13))) +
  labs(x = "FY2023 loans (thousands)", y = "Change to FY2024 (thousands)")

# 17 館を合わせた増加率 ----

change_summary <- branch_changes |>
  summarize(
    branches = n(), increasing = sum(change_books > 0),
    before = sum(previous), after = sum(current),
    mean_branch_pct = mean(growth_pct),
    combined_pct = 100 * (after - before) / before,
    weighted_pct = weighted.mean(growth_pct, previous)
  )
change_summary |>
  mutate(across(ends_with("_pct"), function(x) sprintf("%.2f", x)))

# 比較年の変更 ----

year_pairs <- library_loans |>
  transmute(
    library,
    change_from_2023 = total_2024 - total_2023,
    change_from_2022 = total_2024 - total_2022
  )
year_pairs |>
  summarize(
    higher_than_2023 = sum(change_from_2023 > 0),
    higher_than_2022 = sum(change_from_2022 > 0),
    change_from_2023 = sum(change_from_2023),
    change_from_2022 = sum(change_from_2022)
  )

library_loans |>
  filter(total_2024 > total_2022) |>
  select(library, total_2022, total_2023, total_2024)

# 比べ方を文にする ----

# 年度と順位（補足） ----

# 1. 2023 年度から冊数が減った 4 館を取り出し，減少冊数と減少率の大きい順に並べます。どちらを比較したかを書かず，「減った順」とだけ見出しを付けると何が伝わらないでしょうか。

# 問 1 のコード

# 回答
#

# 2. 2024 年度の冊数を 2023 年度，2022 年度とそれぞれ比べ，2023 年度比では増え，2022 年度比では減った館を取り出してください。そのうち一つを選び，3 年度の元の値で確かめましょう。

# 問 2 のコード

# 回答
#

# 3. 各館の増加率を単純に平均した値と，2023 年度の冊数で重みを付けて平均した値を求めます。17 館を合計して求めた増加率に一致するのは，どちらでしょうか。各館に付けた重みに注目して説明してください。

# 問 3 のコード

# 回答
#

# 4. 開館日が増えた館の年間冊数が増えていたとします。「開館 1 日あたりの貸出も増えたか」を調べるには，どの年度について，どんな表が追加で必要ですか。すでにある 2024 年度の `library_daily` だけで分かる範囲も書きましょう。

# 問 4 のコード

# 回答
#
