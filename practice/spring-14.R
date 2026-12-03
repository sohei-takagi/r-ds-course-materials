# 第 14 章　Quarto レポート
# 第 1 部　データの整理と可視化

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# レポートの見本は，実習ファイル一式の examples フォルダーにあります。
# https://raw.githubusercontent.com/sohei-takagi/r-ds-course-materials/main/practice/r-course.zip

# 集計と作図 ----

library(tidyverse)
month_id <- 6
month_days <- airquality |>
  filter(Month == month_id)
month_summary <- month_days |>
  summarize(
    days = n(),
    measured = sum(!is.na(Ozone)),
    avg = mean(Ozone, na.rm = TRUE)
  )
month_summary

ggplot(month_days, aes(x = Day, y = Ozone)) +
  geom_point(na.rm = TRUE, color = "#286374", size = 2.4) +
  scale_x_continuous(
    limits = range(month_days$Day),
    breaks = c(1, 10, 20, max(month_days$Day))
  ) +
  labs(x = "Day of month", y = "Ozone (ppb)")

# 原稿の構造 ----

# コードと本文 ----

# 原稿のレンダリング ----

# 対象月の変更 ----

airquality |>
  filter(Month == 7) |>
  summarize(
    days = n(),
    measured = sum(!is.na(Ozone)),
    mean_ppb = round(mean(Ozone, na.rm = TRUE), digits = 1)
  )

report_source <- readLines("examples/ozone-report.qmd", encoding = "UTF-8")
july_source <- sub("month_id <- 6", "month_id <- 7", report_source, fixed = TRUE)
july_source[july_source != report_source]

# エラーの読み方 ----

# 演習 ----

# 1. 7 月の見本を 8 月に替え，暦の日数，濃度の記録がある日数，記録のある日だけで求めた平均濃度を，単位を付けて報告しましょう。原稿をレンダリングし，集計表の日数と平均が本文の値と一致するか確かめてください。配布ノートでは「集計と作図」の `month_id` を 8 に替えると，同じ数値を確かめられます。

# 問 1 のコード

# 回答
#

# 2. 図をほかの人に見せて，「点のない日は，どういう日だと思いますか」と尋ねてみましょう。答えを聞いて，濃度が 0 の日と記録がない日を区別できるように，図注か本文を 1 か所直してください。

# 問 2 のコード

# 回答
#

# 3. 原稿の `.qmd` と図を埋め込んだ `.html` を保存し，作業フォルダーの外でも HTML に図が表示されるか確かめてください。配布ノートを提出する場合は，実行済みの `.ipynb` と，問 2 の修正を反映した `august-report.qmd` を保存します。

# 問 3 のコード

# 回答
#

# CSV を使うレポート（発展） ----

# フォルダーの構造 ----

loan_path <- "data/library-loans.csv"
c(folder = dir.exists(dirname(loan_path)), file = file.exists(loan_path))

branches <- read_csv(file = "data/library-loans.csv", show_col_types = FALSE)
names(branches)
branches

# 1 館分の本文 ----

library_name <- "鶴見"
chosen <- branches |>
  filter(library == library_name)
nrow(chosen)

wrong_name <- "鶴見図書館"
c(requested = wrong_name, rows = sum(branches$library == wrong_name))

stopifnot(nrow(chosen) == 1)
chosen <- chosen |>
  mutate(
    share = 100 * children_2024 / total_2024,
    change = total_2024 - total_2023
  )
chosen |>
  select(library, total_2024, share, change)

branch_source <- readLines("examples/library-report.qmd", encoding = "UTF-8")
writeLines(branch_source[grepl("年度の貸出", branch_source, fixed = TRUE)])

amount <- chosen$total_2024
format(amount, big.mark = ",")
amount + 1

# 1 館分の図 ----

by_year <- chosen |>
  select(total_2022, total_2023, total_2024) |>
  pivot_longer(
    everything(),
    names_to = "year",
    names_prefix = "total_",
    values_to = "books"
  ) |>
  mutate(year = as.integer(year))
by_year

ggplot(by_year, aes(x = year, y = books)) +
  geom_line(color = "#286374") +
  geom_point(size = 2.6) +
  scale_x_continuous(breaks = 2022:2024) +
  labs(x = "Fiscal year", y = "Books loaned")

# 原稿とデータのコピー ----

# 館名の変更 ----

other_name <- "中"
branches |>
  filter(library == other_name) |>
  transmute(
    library,
    books = total_2024,
    share_pct = round(100 * children_2024 / total_2024, digits = 1),
    change = total_2024 - total_2023
  )

change_sentence <- function(difference) {
  if (difference > 0) {
    paste0(format(difference, big.mark = ","), " 冊増えた")
  } else if (difference < 0) {
    paste0(format(abs(difference), big.mark = ","), " 冊減った")
  } else {
    "同じ冊数だった"
  }
}
c(change_sentence(1926), change_sentence(-1581), change_sentence(0))

# 読み手に渡すもの（補足） ----

# 表示する桁数 ----

read_csv(file = "data/library-loans.csv", show_col_types = FALSE) |>
  filter(library %in% c("鶴見", "神奈川")) |>
  transmute(library, raw = 100 * children_2024 / total_2024, shown = round(raw, digits = 1))

# グラフを渡す前の読み合わせ ----

# 館名を替えたレポート（発展） ----

# 1. `library_name` を好きな 2 館に替え，それぞれの HTML を別名で保存します。2 枚目の本文や図に，1 館目の名前や冊数が残った箇所がないか調べてください。

# 問 1 のコード

# 回答
#

# 2. 年度差を渡すと，正なら「○冊増えた」，負なら「○冊減った」，ゼロなら「同じ冊数だった」と返す関数を原稿に加えてください。実際に増えた館，減った館で本文を読み比べます。館名の変更に関数の例があります。

# 問 2 のコード

# 回答
#

# 3. 見本の `echo: false` を `echo: true` に替えます。検算をする読み手と，結果だけを読みたい読み手のどちらに渡すか決め，出力された HTML の違いを一つ示してください。

# 問 3 のコード

# 回答
#

# 4. 元の CSV を直接変えずに，別フォルダーのコピーから任意の館を除きます。その館名を指定したとき，開くべきエラー箇所は読み込みの行でしょうか，`stopifnot()` の行でしょうか。ファイルが存在しない場合との違いを述べてください。

# 問 4 のコード

# 回答
#

# 5. `embed-resources: true` の見本で，本文・図がオフラインで読める部分と，クリックするとインターネットを使う外部の出典リンクを区別してください。図が埋め込まれていることは，出典サイトまで原稿に保存したことを意味するでしょうか。

# 問 5 のコード

# 回答
#

# 実行と表示の設定（補足） ----

# 同じ集計の見せ方 ----

branches <- read_csv(file = "data/library-loans.csv", show_col_types = FALSE)
branches |>
  filter(library %in% c("鶴見", "中")) |>
  transmute(
    library,
    books_2023 = total_2023,
    books_2024 = total_2024,
    difference = books_2024 - books_2023
  )

# コードと本文の入力先 ----

# 図の大きさ ----

by_year <- branches |>
  filter(library == "鶴見") |>
  pivot_longer(
    cols = starts_with("total_"), names_to = "year",
    names_prefix = "total_", values_to = "books"
  ) |>
  mutate(year = as.integer(year))

year_plot <- ggplot(by_year, aes(x = year, y = books)) +
  geom_line(color = "#286374") +
  geom_point(size = 2.6) +
  scale_x_continuous(breaks = 2022:2024) +
  labs(x = "Fiscal year", y = "Books loaned")
year_plot

# 図だけを保存する ----

image_path <- file.path(tempdir(), "yearly-loans.png")
ggsave(
  filename = image_path, plot = year_plot,
  width = 6.8, height = 3.1, units = "in", dpi = 150, bg = "white"
)
tibble(
  file = basename(image_path),
  written = file.exists(image_path),
  bytes = file.size(image_path)
)

tibble(direction = c("width", "height"), inches = c(6.8, 3.1)) |>
  mutate(pixels = inches * 150)

# 配布ファイルの検算（補足） ----

# 中身を限定した ZIP ----

trial_dir <- tempfile("branch-report-")
dir.create(file.path(trial_dir, "data"), recursive = TRUE)
file.copy("examples/library-report.qmd", trial_dir)
file.copy("data/library-loans.csv", file.path(trial_dir, "data"))
report_files <- c("library-report.qmd", "data/library-loans.csv")
tibble(
  path = report_files,
  present = file.exists(file.path(trial_dir, report_files))
)

report_zip <- tempfile("loan-report-", fileext = ".zip")
zip::zipr(zipfile = report_zip, files = report_files, root = trial_dir,
          mode = "mirror", include_directories = FALSE)
zip_index <- zip::zip_list(report_zip)
zip_index |>
  as_tibble() |>
  select(filename, uncompressed_size)

setequal(zip_index$filename, report_files)

received <- tempfile("received-")
dir.create(received)
zip::unzip(report_zip, exdir = received)
received_data <- read_csv(
  file.path(received, "data", "library-loans.csv"),
  show_col_types = FALSE
)
received_data |>
  filter(library == "鶴見") |>
  select(library, total_2023, total_2024)

# 同じファイルかを確かめる ----

source_csv <- file.path(trial_dir, "data", "library-loans.csv")
received_csv <- file.path(received, "data", "library-loans.csv")
unname(tools::md5sum(source_csv)) == unname(tools::md5sum(received_csv))

received_data |>
  summarize(
    libraries = n_distinct(library),
    annual_total = sum(total_2024),
    inconsistent = sum(general_2024 + children_2024 != total_2024)
  )

# 計算環境の記録 ----

packages <- c("tidyverse", "dplyr", "readr", "tidyr", "ggplot2")
tibble(package = packages) |>
  mutate(version = purrr::map_chr(package, function(x) as.character(packageVersion(x))))

# 配布と表示（補足） ----

# 1. 図書館レポートで，計算用チャンクの `echo` だけを変えた出力を比べます。集計結果，コードの表示，図の値のうち何が変わり，何が同じかを，結果が見える箇所を指して説明してください。

# 問 1 のコード

# 回答
#

# 2. 原稿の年度別の図で `fig-width` と `fig-height` を替え，横 6 インチ・縦 3 インチの場合と，縦横ともに 5 インチの場合を別々に保存します。どちらの図で変化が急に見えるでしょうか。3 点が示す貸出冊数も確かめてください。

# 問 2 のコード

# 回答
#

# 3. 練習用のコピーで `data` フォルダーの名前を一時的に変更します。何を元に戻せば Render が通るでしょうか。自分のパソコンの絶対パスを原稿に書かない方法で直します。

# 問 3 のコード

# 回答
#

# 4. 友人の資料が `2024 年度，17 地域館合計` とだけ書いてあり，同じ集計が再現できないとします。年報の何ページのどの表か，中央・窓口行の扱い，CSV，原稿，出力 HTML の中から，初めに求めるものと理由を一つ選んでください。

# 問 4 のコード

# 回答
#
