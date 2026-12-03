# 第 12 章　関数と反復
# 第 1 部　データの整理と可視化

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# 関数の定義 ----

library(tidyverse)
first_five <- airquality$Ozone[1:5]
first_five

values <- first_five[!is.na(first_five)]
c(total = sum(values), days = length(values))

observed_mean <- function(x) {
  values <- x[!is.na(x)]
  mean(values)
}
observed_mean(first_five)

observed_mean(c(10, 20))
observed_mean(c(10, NA, 20))
observed_mean(c(NA_real_, NA_real_))

# 欠損値と条件分岐 ----

observed_mean <- function(x) {
  values <- x[!is.na(x)]
  if (length(values) == 0) {
    return(NA_real_)
  }
  mean(values)
}

observed_mean(c(0, NA, 0))
observed_mean(c(NA_real_, NA_real_))
observed_mean(numeric(0))

values

# for 文 ----

may <- airquality$Ozone[airquality$Month == 5]
c(days = length(may), measured = sum(!is.na(may)),
  mean_ppb = observed_mean(may))

months <- c(5, 6, 7, 8, 9)
for (month in months) {
  print(month)
}

monthly_means <- rep(NA_real_, length(months))
monthly_means

for (i in seq_along(months)) {
  month <- months[i]
  readings <- airquality$Ozone[airquality$Month == month]
  monthly_means[i] <- observed_mean(readings)
}
tibble(month = months, mean_ppb = monthly_means)

# インデックスの間違い ----

trial <- rep(NA_real_, 2)
month_pair <- c(5, 6)
for (month in month_pair) {
  trial[month] <- observed_mean(airquality$Ozone[airquality$Month == month])
}
trial

seq_along(numeric(0))
1:length(numeric(0))

# グループ別の集計 ----

month_table <- airquality |>
  group_by(Month) |>
  summarize(
    days = n(),
    measured = sum(!is.na(Ozone)),
    mean_ppb = observed_mean(Ozone)
  )
month_table

all.equal(monthly_means, month_table$mean_ppb)

# 関数を引数に渡す ----

airquality |>
  group_by(Month) |>
  summarize(across(c(Ozone, Wind), observed_mean))

# 演習 ----

# 1. `observed_mean(c(0, NA, 0))`，`observed_mean(c(0, 10, NA))`，`observed_mean(c(NA_real_, NA_real_))` の答えを先に書き，実行して確かめます。0 と欠損値を分ける必要があるのはなぜでしょうか。

# 問 1 のコード

# 回答
#

# 2. 欠損値を除いた中央値を返す `observed_median()` を作りましょう。`c(10, NA, 10, 40)` の平均は 20，中央値は 10 です。次に，`c(NA_real_, NA_real_)` と `numeric(0)` を渡してください。入力の長さはそれぞれ 2 と 0 ですが，どちらの中央値も `NA` になることを確かめます。

# 問 2 のコード

# 回答
#

# 3. 7 月と 8 月について，日数，測定日数，オゾン濃度の平均，中央値の表を作ります。平均で並べたときと中央値で並べたときで，どちらの月が高いでしょうか。

# 問 3 のコード

# 回答
#

# 4. `months <- c(9, 5)` の順に変えて `for` の例をやり直し，最初の答えに何月の値が入ったかを確かめてください。結果の入れ物を初めに用意する行も実行し直します。

# 問 4 のコード

# 回答
#

# しきい値を引数にする（補足） ----

# 数え方の確認 ----

sample_ppb <- c(40, 60, 70, NA)
sample_ppb > 60
sample_ppb >= 60

count_over <- function(x, cutoff) {
  sum(x > cutoff, na.rm = TRUE)
}
count_over(sample_ppb, cutoff = 60)
count_over(sample_ppb, cutoff = 50)

count_over(c(20, 30), cutoff = 60)
count_over(c(NA_real_, NA_real_), cutoff = 60)

# 複数の値を返す関数 ----

over_summary <- function(x, cutoff) {
  observed <- sum(!is.na(x))
  over <- sum(x > cutoff, na.rm = TRUE)
  share <- if (observed == 0) NA_real_ else over / observed
  tibble(days = length(x), observed = observed, over = over, share = share)
}
over_summary(c(20, 30), cutoff = 60)
over_summary(c(NA_real_, NA_real_), cutoff = 60)

airquality |>
  group_by(Month) |>
  summarize(over_summary(Ozone, cutoff = 60))

# 使える引数の範囲 ----

sample_ppb > c(40, 80)
sample_ppb > c(40, 80, 40, 80)

count_over_one <- function(x, cutoff) {
  if (!is.numeric(cutoff) || length(cutoff) != 1 || !is.finite(cutoff)) {
    stop("cutoff には有限な数値を一つ指定してください。")
  }
  sum(x > cutoff, na.rm = TRUE)
}
count_over_one(sample_ppb, cutoff = 60)

tryCatch(count_over_one(sample_ppb, c(40, 80)),
         error = function(e) conditionMessage(e))
tryCatch(count_over_one(sample_ppb, NA_real_),
         error = function(e) conditionMessage(e))

# 境界の値で検算する ----

boundary <- c(59, 60, 61, NA)
tibble(
  reading = boundary,
  strictly_over = reading > 60,
  at_least = reading >= 60
)

count_checks <- tibble(
  case = c("境界をまたぐ", "すべて基準値", "すべて基準超え", "すべて欠損値"),
  expected = c(1L, 0L, 2L, 0L),
  actual = c(
    count_over_one(boundary, cutoff = 60),
    count_over_one(c(60, 60), cutoff = 60),
    count_over_one(c(61, 61), cutoff = 60),
    count_over_one(NA_real_, cutoff = 60)
  )
) |>
  mutate(matches = actual == expected)
count_checks

# 1. `count_over_one(sample_ppb, cutoff = 60)` の `60` を `"60"` に替えてください。数値と文字列では，結果がどう違いますか。エラーになった理由を，関数が `cutoff` に求める条件から説明しましょう。

# 問 1 のコード

# 回答
#

# 2. `over_summary()` をもとに，しきい値以上の日数と割合を返す別の関数を作ってください。`boundary` を渡し，しきい値を 60 としたとき，新旧の関数が数えた日数がちょうど 1 日違うことを確かめましょう。

# 問 2 のコード

# 回答
#

# 続いた日数（補足） ----

hot_week <- c(FALSE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE)
sum(hot_week)

current <- 0L
longest <- 0L
for (hot in hot_week) {
  if (hot) {
    current <- current + 1L
  } else {
    current <- 0L
  }
  longest <- max(longest, current)
  print(c(hot = hot, current = current, longest = longest))
}

# 関数にまとめる ----

longest_hot_run <- function(temperature, cutoff = 30) {
  current <- 0L
  longest <- 0L
  for (value in temperature) {
    if (!is.na(value) && value >= cutoff) {
      current <- current + 1L
    } else {
      current <- 0L
    }
    longest <- max(longest, current)
  }
  longest
}
longest_hot_run(c(29, 30, 31, 28, 32, 33, 34))

c(at_boundary = longest_hot_run(c(29.9, 30, 30)),
  interrupted = longest_hot_run(c(31, NA, 32)),
  no_hot_day = longest_hot_run(c(27, 29)),
  no_values = longest_hot_run(numeric(0)))

# 実際の夏の記録 ----

weather <- read_csv(file = "data/kanagawa-temperature.csv", show_col_types = FALSE) |>
  arrange(date)
identical(weather$date, seq(min(weather$date), max(weather$date), by = "day"))

c(all_days = nrow(weather), measured = sum(!is.na(weather$yokohama_max_c)),
  hot_days = sum(weather$yokohama_max_c >= 30, na.rm = TRUE),
  longest_run = longest_hot_run(weather$yokohama_max_c))

sorted_temperatures <- sort(weather$yokohama_max_c)
c(correct_order = longest_hot_run(weather$yokohama_max_c),
  sorted_by_temperature = longest_hot_run(sorted_temperatures))

# 月の境界 ----

weather |>
  mutate(month = format(date, "%m")) |>
  group_by(month) |>
  summarize(
    days = n(),
    hot_days = sum(yokohama_max_c >= 30),
    longest_run = longest_hot_run(yokohama_max_c)
  )

weather |>
  filter(date >= as.Date("2024-07-28"), date <= as.Date("2024-08-04")) |>
  select(date, yokohama_max_c) |>
  mutate(hot = yokohama_max_c >= 30)

# しきい値と欠損値の扱い ----

# 1. `c(28, 31, NA, 31, 31)` は 5 日間の最高気温です。欠損値を除いてから `longest_hot_run()` に渡した場合と，5 日分をそのまま渡した場合を比べてください。30 ℃ 以上の日が何日続いたか，日付を付けた表で確かめましょう。

# 問 1 のコード

# 回答
#

# 2. `weather$yokohama_max_c` を使い，しきい値を 28，30，32，35 ℃ としたときの最長日数を `for` 文で求めてください。しきい値を高くすると，最長日数はどう変わるでしょうか。条件を満たす日の範囲からも説明しましょう。

# 問 2 のコード

# 回答
#

# 3. `longest_hot_run()` を，最長の期間の初日と最終日が何番目に当たるかも返す関数に書き換えましょう。日番号を `i` として順に調べると，連続日数が最長になった日を記録できます。最長の期間が複数あるときは，最初と最後のどちらを返すか決めて，`c(31, 32, 29, 30, 33)` で検算してください。

# 問 3 のコード

# 回答
#

# 月ごとの図を作る関数（補足） ----

# 入力となる表 ----

june_rows <- airquality |>
  filter(Month == 6)
june_rows |>
  transmute(Day, Ozone, measured = !is.na(Ozone)) |>
  slice_head(n = 8)

plot_ozone_days <- function(month_rows, title) {
  ggplot(month_rows, aes(x = Day, y = Ozone)) +
    geom_point(na.rm = TRUE, color = "#266375", size = 2.4) +
    scale_x_continuous(
      limits = range(month_rows$Day),
      breaks = unique(c(1, 10, 20, max(month_rows$Day)))
    ) +
    labs(title = title, x = "Day of month", y = "Ozone (ppb)")
}

plot_ozone_days(june_rows, "June 1973")

# 表題をデータから作る ----

prepare_month <- function(month_id) {
  month_rows <- airquality |>
    filter(Month == month_id)
  if (nrow(month_rows) == 0) {
    stop("この表に記録された 5〜9 月のいずれかを選んでください。")
  }
  month_rows
}
july_rows <- prepare_month(7)
c(month = unique(july_rows$Month), days = nrow(july_rows))

month.name[c(5, 6, 7)]
paste(month.name[unique(july_rows$Month)], 1973)

plot_ozone_days(july_rows, paste(month.name[unique(july_rows$Month)], 1973))

# 返った図に層を足す ----

y_scale <- scale_y_continuous(limits = c(0, 170), breaks = seq(0, 160, 40))
june_figure <- plot_ozone_days(june_rows, "June 1973") + y_scale
july_figure <- plot_ozone_days(july_rows, "July 1973") + y_scale

airquality |>
  summarize(
    low_ppb = min(Ozone, na.rm = TRUE),
    high_ppb = max(Ozone, na.rm = TRUE)
  )

airquality |>
  filter(Month %in% c(6, 7)) |>
  mutate(month_name = factor(Month, levels = c(6, 7), labels = c("June", "July"))) |>
  ggplot(aes(x = Day, y = Ozone)) +
  geom_point(na.rm = TRUE, color = "#266375") +
  facet_wrap(vars(month_name), nrow = 1) +
  y_scale +
  scale_x_continuous(limits = c(1, 31), breaks = c(1, 10, 20, 31)) +
  labs(x = "Day of month", y = "Ozone (ppb)")

# 数値，表，図の反復 ----

months_to_check <- c(5, 6, 7)
month_tables <- purrr::map(months_to_check, prepare_month)
length(month_tables)
class(month_tables[2])
month_tables[[2]] |>
  count(Month, name = "days")

days_each_month <- purrr::map_int(month_tables, nrow)
tibble(month = months_to_check, rows = days_each_month)

ozone_summary <- function(month_rows) {
  month_rows |>
    summarize(
      month = first(Month),
      days = n(),
      count = sum(!is.na(Ozone)),
      mean_ppb = observed_mean(Ozone)
    )
}
purrr::map(month_tables, ozone_summary) |>
  bind_rows()

# 図を返す関数 ----

# 1. `plot_ozone_days(prepare_month(8), "August 1973")` で 8 月の図を描きます。最も高い点は何日の何 ppb でしょうか。元の表を `slice_max()` で調べてください。7 月の図と濃度を比べるときは，縦軸の範囲をどうしますか。

# 問 1 のコード

# 回答
#

# 2. `tryCatch(prepare_month(4), error = conditionMessage)` で，4 月を指定したときのメッセージを読んでください。次に，`prepare_month(6) |> filter(Day <= 6)` で 6 月の最初の 6 日分を取り出し，`plot_ozone_days()` で描いた図に `y_scale` を足しましょう。点が一つもないのはなぜでしょうか。4 月との違いと，6 月全体に期間を広げたときに点がいくつ現れるかを，元の表から説明してください。

# 問 2 のコード

# 回答
#

# 3. `purrr::map_dbl()` を使い，5〜9 月の各月について `observed_mean(Ozone)` を一つずつ返します。`map_int()` では都合が悪い理由を，6 月の平均の小数部分から説明してください。

# 問 3 のコード

# 回答
#

# 4. 各月のグラフに，測定日の平均を示す水平線を加えましょう。図を作る関数の戻り値に `geom_hline(yintercept = observed_mean(june_rows$Ozone))` を足して試します。7 月の図に替えるとき，点だけが 7 月になり線が 6 月に残ることを防ぐには，関数の中でどの表を使うのがよいでしょうか。

# 問 4 のコード

# 回答
#

# 複数のファイルの読み込み（補足） ----

# 三つの入力ファイル ----

log_dir <- tempfile("reading-room-")
dir.create(log_dir)
paths <- file.path(log_dir, c("room-04.csv", "room-05.csv", "room-06.csv"))
readr::write_lines(c("date,visits", "2024-04-01,5", "2024-04-02,0"), paths[1])
readr::write_lines(c("date,visits", "2024-05-01,7", "2024-05-02,NA"), paths[2])
readr::write_lines(c("date,visits", "2024-06-01,4", "2024-06-02,8"), paths[3])
basename(paths)

readr::read_lines(paths[2])

# 入力の型と出所 ----

read_log_values <- function(path) {
  read_csv(
    file = path,
    col_types = readr::cols(date = readr::col_date(), visits = readr::col_integer()),
    na = c("", "NA")
  )
}
read_log <- function(path) {
  read_log_values(path) |>
    mutate(source_file = basename(path), .before = date)
}
read_log(paths[1])

room_logs <- purrr::map(paths, read_log)
length(room_logs)
room_logs[[2]]

all_logs <- purrr::list_rbind(room_logs)
all_logs |>
  arrange(date)

all_logs |>
  summarize(
    files = n_distinct(source_file),
    rows = n(),
    dates = n_distinct(date),
    measured = sum(!is.na(visits)),
    total_visits = sum(visits, na.rm = TRUE)
  )

# ファイル単位の点検 ----

audit_log <- function(rows) {
  rows |>
    summarize(
      source_file = first(source_file),
      records = n(),
      first_date = min(date),
      last_date = max(date),
      measured = sum(!is.na(visits)),
      mean_visits = observed_mean(visits)
    )
}
purrr::map(room_logs, audit_log) |>
  purrr::list_rbind()

# 入力が空のとき ----

empty_path <- file.path(log_dir, "room-07.csv")
readr::write_lines("date,visits", empty_path)
empty_log <- read_log(empty_path)
nrow(empty_log)
names(empty_log)

check_log <- function(path) {
  rows <- read_log(path)
  tibble(
    file = basename(path),
    records = nrow(rows),
    measured = sum(!is.na(rows$visits)),
    state = if (nrow(rows) == 0) "no rows" else "has rows"
  )
}
purrr::map(c(paths, empty_path), check_log) |>
  purrr::list_rbind()

input_paths <- c(paths, empty_path)
combined_logs <- read_csv(
  input_paths,
  id = "source_file",
  col_types = readr::cols(date = readr::col_date(), visits = readr::col_integer())
) |>
  mutate(source_file = basename(source_file))
combined_logs

setdiff(basename(input_paths), combined_logs$source_file)

# 読み込みに失敗した値 ----

damaged_path <- file.path(log_dir, "room-08.csv")
readr::write_lines(c("date,visits", "2024-08-01,3", "2024-08-02,?"), damaged_path)
damaged <- suppressWarnings(read_log_values(damaged_path))
damaged

readr::problems(damaged) |>
  select(row, col, expected, actual)

# 重複とファイルの改訂 ----

revision_path <- file.path(log_dir, "room-05-revised.csv")
readr::write_lines(c("date,visits", "2024-05-01,7", "2024-05-02,6"),
                   revision_path)
both_versions <- purrr::map(c(paths, revision_path), read_log) |>
  purrr::list_rbind()
both_versions |>
  add_count(date, name = "copies") |>
  filter(copies > 1) |>
  arrange(date, source_file)

approved_paths <- c(paths[1], revision_path, paths[3])
approved_logs <- purrr::map(approved_paths, read_log) |>
  purrr::list_rbind()
approved_logs |>
  summarize(
    days = n(),
    unique_dates = n_distinct(date),
    measured = sum(!is.na(visits)),
    visits = sum(visits)
  )

# 入力ファイルの点検 ----

# 1. ファイルを `rev(paths)` の順に読んでみます。行の順は変わりますが，日付順に並べた表と合計も変わるでしょうか。`arrange(date)` を使って確かめてください。

# 問 1 のコード

# 回答
#

# 2. 新しい練習用 CSV に `0` と `NA` の 2 行を作り，`observed_mean()` を使う場合と，先にすべての `NA` を 0 に変える場合を比べてください。この 2 行では平均が同じに見えても，何日を測ったかは同じでしょうか。

# 問 2 のコード

# 回答
#

# 3. `check_log()` に，`visits` が負の行数を返す欄を追加します。`-1` が入った日を試しに作り，その月の来室者数にそのまま加える前に分かるようにしてください。

# 問 3 のコード

# 回答
#

# 4. 5 月 2 日だけが入った差分ファイルが届いた場合も，改訂版だけを採る方法でよいでしょうか。月全体を置き換えるファイルと，指定した日だけを直すファイルに，それぞれ必要な情報を挙げてください。

# 問 4 のコード

# 回答
#
