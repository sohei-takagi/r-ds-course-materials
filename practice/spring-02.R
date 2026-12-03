# 第 2 章　ベクトルとインデックス
# 第 1 部　データの整理と可視化

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# ベクトル ----

# 値の並び ----

c(480, 550, 420, 600, 500)

lunch <- c(480, 550, 420, 600, 500)
lunch

# 合計と平均 ----

sum(lunch)

length(lunch)
sum(lunch) / length(lunch)
mean(lunch)

lunch - 500

# 数値と文字列 ----

day <- c("月", "火", "水", "木", "金")
day
typeof(day)
typeof(lunch)

c(480, "550", 420)
typeof(c(480, "550", 420))

# インデックス ----

# 位置で選ぶ ----

lunch[3]

lunch[1]
lunch[length(lunch)]

lunch[c(1, 5)]
lunch[c(5, 1)]
lunch[2:4]

lunch[-4]
mean(lunch[-4])

# 曜日の名前で選ぶ ----

names(lunch) <- day
lunch
lunch["水"]
lunch[c("月", "金")]

min(lunch)
which.min(lunch)
lunch[which.min(lunch)]

# 記録の訂正 ----

corrected <- lunch
corrected["木"] <- 560
corrected
lunch

sum(corrected) - sum(lunch)
mean(corrected) - mean(lunch)

# 先週との比較 ----

# 曜日ごとの差 ----

last_week <- c(月 = 500, 火 = 500, 水 = 480, 木 = 550, 金 = 520)
sum(last_week)
sum(lunch)

change <- lunch - last_week
change

# 名前と並び順 ----

receipts <- c(金 = 520, 月 = 500, 火 = 500, 水 = 480, 木 = 550)
lunch - receipts

names(lunch)
receipts[names(lunch)]
lunch - receipts[names(lunch)]

# 二つの週を並べる ----

library(tidyverse)
lunch_table <- tibble(
  day = day,
  amount = lunch,
  previous = last_week
)
lunch_table

# 演習 ----

# 昼食代の集計 ----

# 1. `lunch` から火曜日と木曜日の昼食代を取り出し，2 日分の合計を求めてください。曜日名をインデックスにした式と，位置をインデックスにした式を書いてみましょう。

# 問 1 のコード

# 回答
#

# 2. 翌週のレシートが 2 枚あります。木曜日は 570 円，火曜日は 590 円です。この順に金額を並べ，曜日名を付けたベクトルを作ってください。問 1 の記録と比べると，曜日ごとにいくら増減しましたか。2 日分の合計でも比べましょう。

# 問 2 のコード

# 回答
#

# 3. 今週の水曜日と金曜日に，それぞれ 30 円引きのクーポンを使ったとします。`lunch` に入っているのは値引き前の金額です。`lunch` の写しを作り，2 か所をまとめて訂正してください。値引き後の 5 日分の合計と 1 日あたりの平均はいくらになりますか。

# 問 3 のコード

# 回答
#

# 曜日をそろえる ----

# 1. 金額の安い順に並べた先週の記録 `sort(last_week)` を表示してください。最初の値は何曜日の記録でしょうか。

# 問 1 のコード

# 回答
#

# 2. 今週の記録と先週の記録が同じ曜日順になるように，`sort(last_week)` を名前で並べ直してください。今週のほうが安かった曜日と，それぞれ何円安かったかを求めましょう。

# 問 2 のコード

# 回答
#

# 3. `lunch - sort(last_week)` で，曜日をそろえずに引き算してみましょう。5 日分の差を足すと，曜日をそろえて引いたときと同じになるでしょうか。先週と今週の合計を使って理由を説明してください。

# 問 3 のコード

# 回答
#

# 支出と累計（発展） ----

# 水曜日までの昼食代 ----

lunch["水"]
sum(lunch[1:3])

spent <- cumsum(lunch)
spent

budget <- 3000
balance <- budget - spent
balance

# 残額から支出を求める ----

balance["月"] - balance["火"]

diff(balance)

balance_from_start <- c(開始 = budget, balance)
balance_from_start
-diff(balance_from_start)

# 支出のグラフ ----

ggplot(lunch_table, aes(x = day, y = amount)) +
  geom_col(width = 0.65, fill = "#336982") +
  geom_hline(yintercept = 500, linetype = "dashed") +
  scale_x_discrete(
    limits = day,
    labels = c("Mon", "Tue", "Wed", "Thu", "Fri")
  ) +
  labs(x = NULL, y = "Lunch (yen)")

lunch_totals <- lunch_table |>
  mutate(total = cumsum(amount))
lunch_totals

ggplot(lunch_totals, aes(x = day, y = total, group = 1)) +
  geom_line(color = "#336982") +
  geom_point(color = "#336982", size = 2.8) +
  scale_x_discrete(
    limits = day,
    labels = c("Mon", "Tue", "Wed", "Thu", "Fri")
  ) +
  scale_y_continuous(limits = c(0, 3000)) +
  labs(x = NULL, y = "Total spent (yen)")

# 平均の分母（補足） ----

# 買わなかった日 ----

payments <- c(月 = 480, 火 = 0, 水 = 420, 木 = 0, 金 = 500)
mean(payments)

bought <- payments > 0
bought
payments[bought]
mean(payments[bought])

# レシートがない日 ----

incomplete <- payments
incomplete["水"] <- NA
incomplete
mean(incomplete)
mean(incomplete, na.rm = TRUE)

known <- !is.na(incomplete)
day[known]
mean(incomplete[known])

# 2 週間の平均 ----

this_purchases <- payments[bought]
mean(last_week)
mean(this_purchases)

mean(c(mean(last_week), mean(this_purchases)))
mean(c(last_week, this_purchases))
(sum(last_week) + sum(this_purchases)) /
  (length(last_week) + length(this_purchases))

# 並べ替えと順位（発展） ----

# 金額順に並べる ----

sort(lunch)
order(lunch)

cheap_first <- order(lunch)
day[cheap_first]
lunch[cheap_first]
last_week[cheap_first]

tibble(
  day = day[cheap_first],
  amount = lunch[cheap_first],
  previous = last_week[cheap_first]
)

# 同じ値の順位 ----

tibble(
  day = day,
  amount = last_week,
  average_rank = rank(last_week),
  lowest_rank = rank(last_week, ties.method = "min")
)

discount <- last_week
discount["月"] <- discount["月"] - 20
which.min(discount)
which(discount == min(discount))

# ベクトルの長さ（補足） ----

# 要素の追加 ----

six_days <- c(lunch, 土 = 470)
six_days
six_days[length(six_days)]

seq_along(six_days)
lunch[6]
six_days[6]

# リサイクル ----

rep(500, times = 5)
lunch - rep(500, times = 5)
lunch - 500

price <- lunch[1:4]
coupon <- c(50, 0)
price - coupon

rep(coupon, times = 2)
rep(coupon, each = 2)
price - rep(coupon, each = 2)

# 表とベクトル（補足） ----

# 列を取り出す ----

lunch_table$amount
select(lunch_table, amount)

length(lunch_table$amount)
nrow(select(lunch_table, amount))
ncol(select(lunch_table, amount))

# 行を取り出す ----

lunch_table$amount[3]
lunch_table[3, "amount"]
slice(lunch_table, 3)

slice_min(lunch_table, order_by = amount, n = 1)

# 学食のメニュー ----

menu_prices <- c(カレー = 480, うどん = 360, 定食 = 550)
orders <- c("うどん", "カレー", "うどん")
item_prices <- menu_prices[orders]
item_prices
sum(item_prices)

all_orders <- c(orders, "親子丼")
all_prices <- menu_prices[all_orders]
all_prices
all_orders[is.na(all_prices)]
sum(all_prices)

# 1. 親子丼が 520 円だと分かりました。`menu_prices["親子丼"] <- 520` で値段を加え，もう一度 `menu_prices[all_orders]` で 4 人分の金額を取り出してください。合計はいくらになりますか。

# 問 1 のコード

# 回答
#

lunch_receipts <- c(月 = 360, 月 = 120, 火 = 550)
lunch_receipts["月"]

monday_receipts <- lunch_receipts[names(lunch_receipts) == "月"]
monday_receipts
sum(monday_receipts)

# 図書館の貸出冊数（発展） ----

# 館ごとの合計 ----

loans <- read_csv(file = "data/library-loans.csv", show_col_types = FALSE)
loans

general <- loans$general_2024
children <- loans$children_2024
general[1] + children[1]
general + children == loans$total_2024

# 前年度からの増減 ----

change_books <- loans$total_2024 - loans$total_2023
names(change_books) <- loans$library
change_books["保土ケ谷"]

change_books[which.max(change_books)]
change_books[which.min(change_books)]
sum(change_books)

# 1. 2024 年度について，貸出冊数の合計が最も多い館と，児童書の貸出冊数が最も多い館をそれぞれ調べましょう。館名と冊数を示してください。

# 問 1 のコード

# 回答
#

# 2. 17 館から，都筑図書館を除いたときの貸出冊数の増減を求めてください。都筑図書館の位置は `which()` で調べられます。

# 問 2 のコード

# 回答
#

# 3. 次の二つの計算は同じ答えになるでしょうか。一つは 17 館の増減を足す計算，もう一つは年度ごとに 17 館の合計を求めてから引く計算です。この章の昼食代と対応させて説明してください。

# 問 3 のコード

# 回答
#
