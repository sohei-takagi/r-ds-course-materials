# 第 6 章　CSV の読み込み
# 第 1 部　データの整理と可視化

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# ファイルと列名 ----

# ファイルの場所 ----

path <- "data/bike-day.csv"
file.exists(path)

basename(path)
dirname(path)

# ファイルの先頭 ----

header <- readLines(path, n = 2, encoding = "UTF-8")
header

cat(header, sep = "\n")

# 列の型 ----

# 自動で読み込む ----

library(tidyverse)
bike_auto <- read_csv(file = path, show_col_types = FALSE)
bike_auto |>
  select(instant, dteday, casual, registered, cnt)

class(bike_auto$dteday)
typeof(bike_auto$cnt)
names(bike_auto)

# 使う列を指定する ----

bike_types <- cols_only(
  instant = col_character(),
  dteday = col_date(format = "%Y-%m-%d"),
  casual = col_integer(),
  registered = col_integer(),
  cnt = col_integer()
)
bike <- read_csv(file = path, col_types = bike_types)
bike

dim(bike_auto)
dim(bike)
class(bike$dteday)
typeof(bike$instant)
typeof(bike$registered)

# 識別番号の先頭のゼロ ----

codes <- c("001", "01", "010")
codes
as.integer(codes)

window_csv <- I("window,count
001,12
01,7
010,0")
window_table <- read_csv(
  window_csv,
  col_types = cols(window = col_character(), count = col_integer())
)
window_table

window_table |>
  mutate(window = as.integer(window)) |>
  group_by(window) |>
  summarize(total = sum(count))

# フィールド内のコンマ ----

title_csv <- I('id,title,copies
001,"Reading, Writing and Data",2
002,Introduction to R,3')
catalogue <- read_csv(
  title_csv,
  col_types = cols(id = col_character(), title = col_character(), copies = col_integer())
)
catalogue

# 読み込みの検算 ----

# 内訳と合計 ----

first_day <- slice_head(bike, n = 1)
first_day$casual + first_day$registered
first_day$cnt

counts_checked <- bike |>
  mutate(difference = casual + registered - cnt)
counts_checked |>
  summarize(
    min_gap = min(difference), max_gap = max(difference),
    unequal_days = sum(difference != 0),
    missing_days = sum(is.na(casual) | is.na(registered) | is.na(cnt))
  )

bike |>
  summarize(casual = sum(casual), registered = sum(registered), total = sum(cnt))

# 日付の範囲 ----

range(bike$dteday)
head(bike$dteday + 1, 3)
bike$dteday[2] - bike$dteday[1]

as.Date("2012-02-28") + 0:2
as.Date("2011-02-28") + 0:2

leap_day <- filter(bike, dteday == as.Date("2012-02-29"))
leap_day

# 重複と抜け ----

expected_four <- as.Date("2024-04-01") + 0:3
received_four <- as.Date(c("2024-04-01", "2024-04-02", "2024-04-02", "2024-04-04"))
length(received_four)
received_four[duplicated(received_four)]
expected_four[!expected_four %in% received_four]

expected_dates <- seq(as.Date("2011-01-01"), as.Date("2012-12-31"), by = "day")
repeated <- bike$dteday[duplicated(bike$dteday)]
absent <- expected_dates[!expected_dates %in% bike$dteday]
c(expected = length(expected_dates), rows = nrow(bike),
  repeated = length(repeated), absent = length(absent))

# 欠損値を表す記号と変換の失敗 ----

# 元の文字列 ----

desk_csv <- I("window,date,count
001,2024-04-01,12
010,2024-04-02,-
021,2024-04-03,未記入")
desk_types <- cols(
  window = col_character(),
  date = col_date(format = "%Y-%m-%d"),
  count = col_integer()
)

desk <- read_csv(file = desk_csv, col_types = desk_types, na = c("", "-"))
desk

issues <- problems(desk)
select(issues, row, col, expected, actual)

# 読み方の修正 ----

desk_fixed <- read_csv(
  file = desk_csv,
  col_types = desk_types,
  na = c("", "-", "未記入")
)
desk_fixed
nrow(problems(desk_fixed))

c(parsing_problems = nrow(problems(bike)), missing_dates = sum(is.na(bike$dteday)))

# 読み間違いの発見 ----

# 合計が合う場合 ----

check_sample <- bike |>
  slice_head(n = 3) |>
  mutate(cnt = cnt + c(10L, -10L, 0L))
check_sample

sum(check_sample$casual + check_sample$registered)
sum(check_sample$cnt)

check_sample |>
  mutate(calculated = casual + registered, gap = cnt - calculated) |>
  filter(gap != 0) |>
  select(dteday, cnt, calculated, gap)

# 区切り文字 ----

tab_text <- I("desk\tcount\nNorth\t12\nSouth\t7")
from_comma <- read_csv(file = tab_text, show_col_types = FALSE)
dim(from_comma)
names(from_comma)

from_tab <- read_tsv(
  tab_text,
  col_types = cols(desk = col_character(), count = col_integer())
)
from_tab

# 日本語と文字コード ----

library_name <- enc2utf8("鶴見")
utf8_name <- charToRaw(library_name)
cp932_name <- charToRaw(iconv(library_name, from = "UTF-8", to = "CP932"))
utf8_name
cp932_name

example_text <- "library,count\n鶴見,12\n中,7\n"
encoded_csv <- charToRaw(iconv(enc2utf8(example_text), from = "UTF-8", to = "CP932"))
read_csv(
  rawConnection(encoded_csv),
  locale = locale(encoding = "CP932"),
  col_types = cols(library = col_character(), count = col_integer())
)

# 日付書式の読み違い ----

ambiguous_csv <- I("ticket,day
A,04/05/2024
B,05/06/2024")
as_month_day <- read_csv(
  ambiguous_csv,
  col_types = cols(ticket = col_character(), day = col_date("%m/%d/%Y"))
)
as_day_month <- read_csv(
  ambiguous_csv,
  col_types = cols(ticket = col_character(), day = col_date("%d/%m/%Y"))
)
tibble(
  ticket = as_month_day$ticket,
  month_first = as_month_day$day,
  day_first = as_day_month$day
)

c(month_first = nrow(problems(as_month_day)), day_first = nrow(problems(as_day_month)))

# 件数の範囲 ----

umbrella_csv <- I("day,morning,afternoon,total
2024-06-01,3,4,7
2024-06-02,0,2,2
2024-06-03,-1,5,4
2024-06-04,2,4,8
2024-06-05,1,-,3")
umbrella <- read_csv(
  umbrella_csv,
  col_types = cols(
    day = col_date(), morning = col_integer(),
    afternoon = col_integer(), total = col_integer()
  ),
  na = c("", "-")
)
umbrella
nrow(problems(umbrella))

umbrella |>
  filter(morning < 0 | afternoon < 0 | total < 0)
umbrella |>
  filter(!is.na(morning), !is.na(afternoon), morning + afternoon != total)

umbrella |>
  mutate(
    all_parts_known = !is.na(morning) & !is.na(afternoon),
    sum_matches = morning + afternoon == total
  ) |>
  select(day, all_parts_known, sum_matches)

# 演習 ----

# 原表との照合 ----

# 1. 元のファイルの先頭 4 行を `readLines()` で取り出します。2 日目の日付と，末尾の 3 種類の件数を書き，`slice(bike, 2)` と照合してください。ファイルの 2 行目を見ればよいでしょうか。

# 問 1 のコード

# 回答
#

# 2. 2 月 29 日の合計に占める登録分の割合を計算してください。「誰のうちの何 %」ではなく，件数を分母とする文にするとどう書けますか。

# 問 2 のコード

# 回答
#

# 3. 3,292,679 という数の単位と観測期間を添えて 1 文にしましょう。「2 年間で何人が利用したか」と尋ねられたら，表にどの情報がないと答えますか。

# 問 3 のコード

# 回答
#

# 読み込みの修理 ----

practice_csv <- I("id,day,count
01,2024/04/01,0
02,2024/04/02,欠
03,2024/04/03,18")
as_text <- read_csv(
  file = practice_csv,
  col_types = cols(.default = col_character())
)
as_text

# 1. `id` のゼロを保って読みます。`day` の書式にハイフンとスラッシュのどちらを指定しますか。

# 問 1 のコード

# 回答
#

# 2. 件数の列 `count` を整数として読み込み，`欠` と書かれた欄だけを `NA` にしてください。その日の `id` と `day` はどうなりましたか。

# 問 2 のコード

# 回答
#

# 3. `problems()` の結果が 0 行であることと，`count` に `NA` が一つあることを別々に確認します。読み込みが正しくても二つの数が違う理由を説明してください。

# 問 3 のコード

# 回答
#

# CSV の書き出し（補足） ----

first_two <- slice_head(bike, n = 2)
out_path <- tempfile(fileext = ".csv")
readr::write_csv(first_two, file = out_path)
read_lines(out_path)

guessed <- read_csv(file = out_path, show_col_types = FALSE)
select(guessed, instant, cnt)
c(instant = typeof(guessed$instant), cnt = typeof(guessed$cnt))

typed <- read_csv(file = out_path, col_types = bike_types)
c(instant = typeof(typed$instant), cnt = typeof(typed$cnt))
identical(first_two$instant, typed$instant)
identical(first_two$cnt, typed$cnt)

# 欠損値と日付の抜け（補足） ----

report_dates <- as.Date("2024-05-01") + 0:4
report <- tibble(
  day = as.Date(c("2024-05-01", "2024-05-02", "2024-05-03", "2024-05-05")),
  count = c(12L, NA_integer_, 0L, 15L)
)
report

filter(report, is.na(count))
filter(report, count == 0)
report_dates[!report_dates %in% report$day]

# 図書館の 1 日平均（補足） ----

daily_path <- "data/library-daily.csv"
read_lines(daily_path, n_max = 3)

daily_types <- cols_only(
  library = col_character(),
  borrowers = col_double(),
  books = col_double(),
  books_per_borrower = col_double()
)
library_daily <- read_csv(file = daily_path, col_types = daily_types)
library_daily

library_daily |>
  filter(library == "鶴見") |>
  mutate(
    quotient = books / borrowers,
    rounded = round(quotient, digits = 2)
  )

ratio_check <- library_daily |>
  mutate(
    from_daily = books / borrowers,
    gap = from_daily - books_per_borrower
  )
ratio_check |>
  arrange(desc(abs(gap))) |>
  select(library, books_per_borrower, from_daily, gap)

# 1. `library_daily` の `nrow()` が 17 であることと，`library` に空欄や重複がないことを別々に確かめましょう。もし館名が 1 行だけ化けていたら，「重複なし」の確認で発見できるでしょうか。

# 問 1 のコード

# 回答
#

# 2. `as.integer(1099.6)` と `round(1099.6)` の結果を比べます。「冊数だから必ず整数にしてよい」と言えない理由を，元表の集計期間と結び付けて説明してください。

# 問 2 のコード

# 回答
#

# 3. 自転車の `cnt` と図書館の `books` は，どちらも貸出の記録です。1 行の意味，単位，整数として扱えるか，の三点を 2 行の表にまとめてください。

# 問 3 のコード

# 回答
#
