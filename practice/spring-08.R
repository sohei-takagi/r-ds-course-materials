# 第 8 章　表の結合
# 第 1 部　データの整理と可視化

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# 結合キー ----

library(tidyverse)
loans <- tibble(
  loan_id = 1:3,
  book_id = c("B02", "B01", "B02")
)
catalogue <- tibble(
  book_id = c("B01", "B02"),
  genre = c("history", "science")
)
loans
catalogue

joined <- loans |>
  left_join(
    catalogue,
    by = "book_id",
    relationship = "many-to-one"
  )
joined

joined |>
  count(genre, name = "loan_count")

# 行の順序 ----

position <- match(loans$book_id, catalogue$book_id)
position
catalogue$genre[position]

reversed <- catalogue |>
  arrange(desc(book_id))
again <- left_join(
  loans,
  reversed,
  by = "book_id",
  relationship = "many-to-one"
)
identical(again, joined)

# キーの重複 ----

two_versions <- bind_rows(catalogue, tibble(book_id = "B02", genre = "nature"))
two_versions |>
  count(book_id, name = "matches") |>
  filter(matches > 1)

expanded <- left_join(
  loans,
  two_versions,
  by = "book_id",
  relationship = "many-to-many"
)
expanded

count(expanded, loan_id, name = "copies")

tryCatch(
  left_join(loans, two_versions, by = "book_id", relationship = "many-to-one"),
  error = function(e) conditionMessage(e)
)

two_versions |>
  filter(book_id == "B02") |>
  distinct()

# 対応のない行 ----

new_loans <- bind_rows(loans, tibble(loan_id = 4L, book_id = "B03"))
anti_join(new_loans, catalogue, by = "book_id")

checked <- left_join(
  new_loans,
  catalogue,
  by = "book_id",
  relationship = "many-to-one"
)
checked

matched_loans <- inner_join(
  new_loans,
  catalogue,
  by = "book_id",
  relationship = "many-to-one"
)
matched_loans
count(matched_loans, genre, name = "loan_count")
count(checked, genre, name = "loan_count")

# 片方の表にしかないキー ----

new_catalogue <- bind_rows(catalogue, tibble(book_id = "B04", genre = "art"))
all_ids <- new_loans |>
  full_join(new_catalogue, by = "book_id", relationship = "many-to-one")
all_ids

all_ids |>
  summarize(
    rows_in_join = n(),
    recorded_loans = sum(!is.na(loan_id)),
    loans_without_genre = sum(!is.na(loan_id) & is.na(genre)),
    catalogue_only = sum(is.na(loan_id) & !is.na(genre))
  )

# 結合キーの欠損値 ----

missing_id <- tibble(loan_id = 5L, book_id = NA_character_)
incomplete_card <- tibble(book_id = NA_character_, genre = "art")
left_join(missing_id, incomplete_card, by = "book_id")
left_join(missing_id, incomplete_card, by = "book_id", na_matches = "never")

# 複数列のキー ----

six_days <- airquality |>
  filter(Month %in% c(5, 6), Day <= 3)
ozone_log <- select(six_days, Month, Day, Ozone)
wind_log <- select(six_days, Month, Day, Wind)
wind_log

mixed_dates <- inner_join(
  ozone_log,
  wind_log,
  by = "Day",
  relationship = "many-to-many",
  suffix = c("_ozone", "_wind")
)
mixed_dates |>
  filter(Day == 1)

same_dates <- left_join(
  ozone_log,
  wind_log,
  by = c("Month", "Day"),
  relationship = "one-to-one"
)
same_dates

# 地域館の年次統計 ----

annual_loans <- read_csv(file = "data/library-loans.csv", show_col_types = FALSE)
daily_use <- read_csv(file = "data/library-daily.csv", show_col_types = FALSE)
annual_loans |>
  select(library, children_2024, total_2024)
daily_use |>
  filter(library == "鶴見") |>
  select(library, borrowers, books) |>
  as.data.frame()

c(rows_annual = nrow(annual_loans), libraries_annual = n_distinct(annual_loans$library),
  rows_daily = nrow(daily_use), libraries_daily = n_distinct(daily_use$library))
anti_join(annual_loans, daily_use, by = "library")
anti_join(daily_use, annual_loans, by = "library")

libraries <- left_join(
  annual_loans,
  daily_use,
  by = "library",
  relationship = "one-to-one"
) |>
  mutate(children_pct = 100 * children_2024 / total_2024)
libraries |>
  select(library, children_pct, books) |>
  arrange(desc(children_pct)) |>
  slice_head(n = 4) |>
  mutate(children_pct = round(children_pct, digits = 1)) |>
  as.data.frame()

# 演習 ----

# 春の中間課題です。「貸出記録」と「地域館の比較」から一つを選び，問 1〜3 に答えてください。問 1 には，結合に使う列名と，相手の表に見つからなかった本の番号や館名を書きます。すべて対応していれば 0 件と書いてください。

# アドバンストクラスでは，左右の表で結合キーの重複を調べた結果も問 1 に添えます。重複があれば，何が 1 行に当たるかをもとに，その行を残すか，まとめるかを説明してください。

# Positron または RStudio で作業した方は，表を作るコードと，コメントに書いた回答を `.R` ファイルで提出します。ノートブックを使った方は，コード，実行結果，回答を保存した `.ipynb` を提出してください。生成 AI を使った場合は，使った箇所と自分で確かめたことも書き添えます。

# 貸出記録 ----

requests <- tibble(
  loan_id = 11:15,
  book_id = c("B01", "B02", "B03", "B02", "B03")
)
labels <- tibble(
  book_id = c("B01", "B02", "B02"),
  genre = c("history", "science", "science")
)
requests
labels

# 1. 貸出台帳と目録では，それぞれ何が 1 行に当たりますか。目録で重複している本の番号と，台帳にあって目録にない本の番号を調べてください。

# 問 1 のコード

# 回答
#

# 2. 今回は B02 の分類がまったく同じです。`distinct(labels)` で目録の同じ行をまとめ，台帳の貸出をすべて残して結合してください。結合の前後で，行数と貸出番号の種類数はどうなりましたか。結合後も分類が分からない貸出は何件ありますか。

# 問 2 のコード

# 回答
#

# 3. 台帳にあるすべての貸出のうち，科学の本（`science`）と確認できた貸出は何 % ですか。分子に数えた貸出番号と分母の件数を示し，窓口に追加で尋ねたいことを一つ添えてください。

# 問 3 のコード

# 回答
#

# 地域館の比較 ----

# 1. 年間表 `annual_loans` と 1 日平均表 `daily_use` について，館名の種類数，館名が欠けた行の数，相手の表にない館名を調べてください。

# 問 1 のコード

# 回答
#

# 2. 年間表に 1 日平均表を結合します。行数と `total_2024` の合計を結合前後で比べてから，好きな 1 館の年間貸出冊数，児童書の割合，1 日平均の貸出冊数を，単位を付けて紹介します。

# 問 2 のコード

# 回答
#

# 3. 選んだ館の年間貸出冊数を「ウ 貸出冊数」で，1 日平均を「エ 一日平均利用状況」で確かめてください。児童書の割合は，「ウ」の児童書と合計の冊数から計算し直します。「ウ」の先頭にある「総数」を 18 館目として年間表に加えて合計すると，どの貸出を二度数えるでしょうか。原表は『横浜市の図書館 2025』13 ページにあります。配布用プロジェクトでは，`data/README.md` にも原表へのリンクがあります。
# https://www.city.yokohama.lg.jp/kurashi/kyodo-manabi/library/unei/Annual-report/nenpou2025.files/0195_20250707.pdf#page=2

# 問 3 のコード

# 回答
#

# 館別・年度別の表（発展） ----

# 館と年度の整然データ ----

library_years <- annual_loans |>
  select(library, total_2022, total_2023, total_2024) |>
  pivot_longer(
    starts_with("total_"),
    names_to = "year",
    names_prefix = "total_",
    values_to = "books_year"
  ) |>
  mutate(year = as.integer(year))
library_years |>
  filter(library == "鶴見")

library_years |>
  count(library, year) |>
  filter(n != 1)

daily_2024 <- daily_use |>
  transmute(library, year = 2024L, books_day = books)
three_years <- left_join(
  library_years,
  daily_2024,
  by = c("library", "year"),
  relationship = "one-to-one"
)
three_years |>
  filter(library == "鶴見")

three_years |>
  group_by(year) |>
  summarize(libraries = n(), with_daily = sum(!is.na(books_day)))

# 年間冊数と 1 日平均 ----

loans_2024 <- three_years |>
  filter(year == 2024) |>
  mutate(implied_days = books_year / books_day)
loans_2024 |>
  filter(library %in% c("鶴見", "南")) |>
  transmute(
    library, books_year, books_day,
    implied_days = round(implied_days, digits = 3)
  ) |>
  as.data.frame()

calendar_days <- as.integer(as.Date("2025-04-01") - as.Date("2024-04-01"))
opening_calendar <- tibble(
  library = c("鶴見", "南"),
  days = c(calendar_days - 12 - 6 - 3, calendar_days - 12 - 6 - 3 - 1)
)
opening_calendar |>
  left_join(loans_2024, by = "library", relationship = "one-to-one") |>
  transmute(
    library, days, books_year,
    calculated = round(books_year / days, digits = 1),
    published = books_day
  ) |>
  as.data.frame()

# 名前の表記 ----

counter <- tibble(
  reported_name = c("鶴見図書館", "神奈川図書館", "中図書館", "特設窓口"),
  requests = c(4, 3, 1, 2)
)
anti_join(counter, annual_loans, by = c("reported_name" = "library")) |>
  select(reported_name)

name_key <- tibble(
  reported_name = c("鶴見図書館", "神奈川図書館", "中図書館"),
  library = c("鶴見", "神奈川", "中")
)
counter_with_id <- left_join(
  counter,
  name_key,
  by = "reported_name",
  relationship = "many-to-one"
)
counter_with_id

counter_with_id |>
  left_join(
    select(annual_loans, library, total_2024),
    by = "library",
    na_matches = "never",
    relationship = "many-to-one"
  ) |>
  select(reported_name, library, requests, total_2024)

counter_with_id |>
  summarize(
    matched_rows = sum(!is.na(library)),
    all_rows = n(),
    matched_requests = sum(requests[!is.na(library)]),
    all_requests = sum(requests)
  )

# 結合の向きと行数 ----

# 1. `annual_loans` と `daily_use` の左右を入れ替え，`"one-to-one"` で結合してください。列の順序は変わります。鶴見の一般書，児童書，年間総数，1 日平均冊数を選ぶと，同じ値を取り出せますか。

# 問 1 のコード

# 回答
#

# 2. 年間表から練習用に任意の 1 館を除き，左右を入れ替えた二つの `left_join()` を試します。行数はどう変わるでしょうか。中央図書館を省いたという元データの条件と，今回自分で 1 館を外した操作を区別して書きます。

# 問 2 のコード

# 回答
#

# 3. 受付表 `counter` から，対応表 `name_key` に館名が見つからなかった行を取り出してください。担当者に館名を確認するとき，受付時の名前，依頼件数，照合に使った名簿のうち，どの情報を一緒に渡すとよいでしょうか。

# 問 3 のコード

# 回答
#

# 改訂日のある対応表（発展） ----

dated_loans <- tibble(
  loan_id = 21:24,
  book_id = c("B02", "B02", "B02", "B04"),
  day = as.Date(c("2024-03-31", "2024-04-01", "2024-04-02", "2024-04-02"))
)
editions <- tibble(
  book_id = c("B02", "B02"),
  start_day = as.Date(c("2024-01-01", "2024-04-01")),
  genre = c("science", "nature")
)
editions

candidates <- dated_loans |>
  filter(loan_id == 21) |>
  inner_join(editions, by = "book_id", relationship = "one-to-many")
candidates |>
  mutate(available_on_loan_day = start_day <= day)

dated_loans |>
  left_join(
    editions,
    by = join_by(book_id, closest(day >= start_day)),
    relationship = "many-to-one"
  )

# 結合結果の検算 ----

as_of <- left_join(
  dated_loans,
  editions,
  by = join_by(book_id, closest(day >= start_day)),
  relationship = "many-to-one"
)
as_of |>
  count(genre, name = "loans")

as_of |>
  summarize(
    rows = n(),
    distinct_loans = n_distinct(loan_id),
    future_editions = sum(start_day > day, na.rm = TRUE),
    no_catalogue = sum(is.na(genre))
  )

# 日付と版の照合 ----

# 1. `dated_loans` に `2023-12-31` の B02 の貸出を 1 行加えてやり直します。番号自体が目録にない B04 と，どの版もまだ開始されていない B02 とで，右側の `NA` の理由を説明し分けてください。

# 問 1 のコード

# 回答
#

# 2. 同じ本の同じ `start_day` に矛盾する分類を 2 件入れたとき，`relationship = "many-to-one"` は実行を止めますか。エラーを出す前に問題箇所を見つける集計として，`count(book_id, start_day)` の結果にどの条件を掛ければよいでしょうか。

# 問 2 のコード

# 回答
#

# 出発地と目的地の照合（発展） ----

# 左右で異なる列名 ----

new_year <- nycflights13::flights |>
  filter(year == 2013, month == 1, day == 1) |>
  select(carrier, flight, origin, dest, dep_time, dep_delay, arr_delay)
new_year

airport_names <- nycflights13::airports |>
  select(faa, name)
airport_names |>
  filter(faa %in% c("EWR", "IAH"))

with_origin <- new_year |>
  left_join(airport_names, by = c("origin" = "faa"), relationship = "many-to-one") |>
  rename(origin_name = name)
with_origin |>
  select(origin, origin_name, dest)

named_flights <- with_origin |>
  left_join(airport_names, by = c("dest" = "faa"), relationship = "many-to-one") |>
  rename(destination_name = name)
named_flights |>
  select(origin, origin_name, dest, destination_name)

# 欠損値が生じる場所 ----

named_flights |>
  summarize(
    rows = n(),
    origins = n_distinct(origin),
    destinations = n_distinct(dest)
  )
named_flights |>
  summarize(
    origin_code_na = sum(is.na(origin)), origin_name_na = sum(is.na(origin_name)),
    dest_code_na = sum(is.na(dest)), dest_name_na = sum(is.na(destination_name))
  )

unlisted <- new_year |>
  anti_join(airport_names, by = c("dest" = "faa")) |>
  count(dest, name = "flights", sort = TRUE)
unlisted

ggplot(unlisted, aes(y = reorder(dest, flights), x = flights)) +
  geom_col(fill = "#276778", width = 0.65) +
  scale_x_continuous(breaks = seq(0, 20, 5)) +
  labs(y = "Unmatched destination code", x = "Flight records")

# 行数と運航状況 ----

departure_summary <- named_flights |>
  group_by(origin, origin_name) |>
  summarize(
    records = n(),
    recorded_delay = sum(!is.na(dep_delay)),
    late_15 = sum(dep_delay >= 15, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(late_pct = 100 * late_15 / recorded_delay)
departure_summary

named_flights |>
  filter(is.na(dep_time) | is.na(arr_delay)) |>
  summarize(
    missing_departure_time = sum(is.na(dep_time)),
    missing_arrival_delay = sum(is.na(arr_delay))
  )

# 結合の前後で結果を比べる ----

listed_only <- new_year |>
  inner_join(airport_names, by = c("dest" = "faa"), relationship = "many-to-one")
all_counts <- new_year |>
  count(origin, name = "all_flight_records")
listed_counts <- listed_only |>
  count(origin, name = "after_inner")
left_join(all_counts, listed_counts, by = "origin", relationship = "one-to-one") |>
  mutate(dropped = all_flight_records - after_inner)

# 同じ表を縦に積む ----

at_jfk <- new_year |>
  filter(origin == "JFK")
at_lga <- new_year |>
  filter(origin == "LGA")
two_origins <- bind_rows(at_jfk, at_lga)
two_origins |>
  count(origin)

two_origins |>
  summarize(combined = n(), expected = nrow(at_jfk) + nrow(at_lga))

# 空港名簿と運航記録 ----

# 1. 1 月 1 日の `origin` の種類数と，出発名簿で使った `faa` の種類数が違うのはなぜでしょうか。名簿を左にして `semi_join()` で行を選び，この日の記録に出発地として現れた空港だけを取り出してください。

# 問 1 のコード

# 回答
#

# 2. `nycflights13::airlines` を使い，`carrier` のコードに会社名を付けてください。目的地に対応のない 26 行にも会社名を付けられるか，どの列とどの列を結べばよいかを考えます。

# 問 2 のコード

# 回答
#

# 3. `departure_summary` の `late_pct` を名簿に載る目的地の便だけで計算し直します。空港名の表示は完全になっても，出発空港別の遅れの問いには元の全行を使いたい理由があるでしょうか。

# 問 3 のコード

# 回答
#

# 4. 2013 年 1 月 2 日に替え，名簿で一致しない目的地コードの種類数・便の行数を報告してください。元日の値をそのまま本文に残さず，調べた日付・欠けた列・使った名簿の三つを記します。

# 問 4 のコード

# 回答
#

# 複数の主題を持つ本（発展） ----

# 本とタグの対応表 ----

book_info <- tribble(
  ~book_id, ~title,
  "B01",    "宇宙観測の歴史",
  "B02",    "地図を描く",
  "B03",    "地図で見る星空"
)
book_tags <- tribble(
  ~book_id, ~tag,
  "B01",    "astronomy",
  "B01",    "history",
  "B02",    "maps",
  "B03",    "astronomy",
  "B03",    "maps"
)
book_tags |>
  left_join(book_info, by = "book_id", relationship = "many-to-one") |>
  select(title, tag)

book_tags |>
  count(book_id, tag, name = "entries") |>
  filter(entries != 1)

# 貸出をタグに対応させる ----

transactions <- tibble(
  loan_id = 101:105,
  book_id = c("B01", "B02", "B01", "B03", "B02")
)
transactions

tagged_loans <- transactions |>
  left_join(book_tags, by = "book_id", relationship = "many-to-many")
tagged_loans

tagged_loans |>
  summarize(
    loan_tag_pairs = n(),
    loans = n_distinct(loan_id),
    books = n_distinct(book_id),
    tags = n_distinct(tag)
  )

# タグを検索条件に使う ----

astronomy_books <- book_tags |>
  filter(tag == "astronomy")
transactions |>
  semi_join(astronomy_books, by = "book_id")

topics <- book_tags |>
  filter(tag %in% c("astronomy", "maps"))
selected <- transactions |>
  semi_join(topics, by = "book_id")
selected |>
  summarize(rows = n(), distinct_loans = n_distinct(loan_id))

transactions |>
  inner_join(topics, by = "book_id", relationship = "many-to-many") |>
  count(loan_id, name = "matching_tags")

# タグ別の二つの集計 ----

topic_totals <- tagged_loans |>
  count(tag, name = "related_loans") |>
  mutate(share_of_loans = related_loans / nrow(transactions))
topic_totals

weights_by_loan <- tagged_loans |>
  group_by(loan_id) |>
  mutate(tag_count = n(), assigned = 1 / tag_count) |>
  ungroup()
weights_by_loan |>
  select(loan_id, tag, assigned)

weights_by_loan |>
  group_by(tag) |>
  summarize(loan_equivalent = sum(assigned)) |>
  mutate(share_of_assigned = loan_equivalent / sum(loan_equivalent))

# タグが付いていない貸出 ----

new_transaction <- tibble(loan_id = 106L, book_id = "B04")
with_unlabelled <- bind_rows(transactions, new_transaction)
with_unlabelled |>
  anti_join(book_tags, by = "book_id")

tibble(
  all_loans = nrow(with_unlabelled),
  tagged_loans = nrow(semi_join(with_unlabelled, book_tags, by = "book_id")),
  astronomy_loans = nrow(semi_join(with_unlabelled, astronomy_books, by = "book_id"))
) |>
  mutate(
    among_all = astronomy_loans / all_loans,
    among_tagged = astronomy_loans / tagged_loans
  )

# タグ別の貸出件数 ----

# 1. 「歴史と宇宙の両方を扱う本」が何回借りられたかを求めます。「歴史か宇宙の少なくとも片方」と条件を替えた場合も比較し，貸出番号を示してください。

# 問 1 のコード

# 回答
#

# 2. `book_tags` の B03 に `history` を追加すると，もとの 5 件のタグ別の関連件数と均等配分はどう変わるでしょうか。結合前に変わりそうな値を予想します。

# 問 2 のコード

# 回答
#

# 3. 同じ `book_id` と `tag` の組が誤って 2 行あった場合，`semi_join()` を使った貸出件数と `left_join()` 後のタグ別配分にどう響くかを確認します。配分の計算前に，どの組を `count()` しておけば見つかるでしょうか。

# 問 3 のコード

# 回答
#

# 4. 「宇宙関連の貸出が 60 %」と「貸出を均等配分すると宇宙分は 30 %」の両方が成り立つ理由を，実際の貸出番号を一つ選んで説明します。それぞれの数字を使いやすい問いも一つずつ書いてください。

# 問 4 のコード

# 回答
#
