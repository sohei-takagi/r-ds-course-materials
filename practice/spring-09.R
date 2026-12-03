# 第 9 章　条件別の割合
# 第 1 部　データの整理と可視化

# Positron では実習用 ZIP の展開先を，RStudio ではその中の r-course.Rproj を開きます。

# ファイルを個別に保存した方は，作業フォルダーの中に data フォルダーを作り，この回で使う CSV をそこに置いてください。

# 割合の分母 ----

library(tidyverse)
loan_counts <- read_csv(file = "data/library-loans.csv", show_col_types = FALSE)
tsurumi <- loan_counts |>
  filter(library == "鶴見") |>
  select(library, children_2024, total_2024)
tsurumi

100 * tsurumi$children_2024 / tsurumi$total_2024

all_children <- sum(loan_counts$children_2024)
all_children
100 * tsurumi$children_2024 / all_children

# 度数表 ----

counts <- as_tibble(UCBAdmissions) |>
  rename(freq = n)
counts

c(rows = nrow(counts), applicants = sum(counts$freq))

counts |>
  count(Gender, Admit)

counts |>
  count(Gender, Admit, wt = freq, name = "applicants")

# クロス集計表の行と列 ----

result_counts <- counts |>
  count(Gender, Admit, wt = freq, name = "people")
result_counts |>
  pivot_wider(names_from = Admit, values_from = people) |>
  mutate(total = Admitted + Rejected)

result_counts |>
  group_by(Gender) |>
  mutate(within_gender = round(100 * people / sum(people), digits = 1)) |>
  select(Gender, Admit, people, within_gender)

result_counts |>
  group_by(Admit) |>
  mutate(within_admit = round(100 * people / sum(people), digits = 1)) |>
  select(Admit, Gender, people, within_admit)

# 専攻別の合格率 ----

overall <- counts |>
  group_by(Gender) |>
  summarize(
    admitted = sum(freq[Admit == "Admitted"]),
    applied = sum(freq)
  ) |>
  mutate(admit_pct = 100 * admitted / applied)
overall

by_dept <- counts |>
  pivot_wider(names_from = Admit, values_from = freq) |>
  mutate(
    applicants = Admitted + Rejected,
    admit_pct = 100 * Admitted / applicants
  )
by_dept |>
  select(Dept, Gender, Admitted, applicants, admit_pct) |>
  arrange(Dept)

ggplot(by_dept, aes(x = Dept, y = admit_pct, shape = Gender, color = Gender)) +
  geom_point(size = 3, position = position_dodge(width = 0.32)) +
  scale_y_continuous(limits = c(0, 100)) +
  scale_color_manual(values = c(Male = "#1F6578", Female = "#A55319")) +
  labs(x = "Department", y = "Admitted (%)")

# 割合に対する 1 人の重み ----

two_departments <- by_dept |>
  filter(Gender == "Female", Dept %in% c("B", "C")) |>
  select(Dept, Admitted, Rejected, applicants, admit_pct)
two_departments

two_departments |>
  mutate(
    pct_if_one_reclassified = 100 * (Admitted + 1) / applicants,
    change_points = pct_if_one_reclassified - admit_pct,
    hand_check = 100 / applicants
  ) |>
  transmute(
    Dept, applicants, original = round(admit_pct, digits = 2),
    reclassified = round(pct_if_one_reclassified, digits = 2),
    change_points = round(change_points, digits = 2), hand_check = round(hand_check, digits = 2)
  )

two_departments |>
  transmute(
    Dept, recorded = admit_pct,
    reclassified = 100 * (Admitted + 1) / applicants,
    additional_applicant = 100 * (Admitted + 1) / (applicants + 1)
  )

# 構成比と加重平均 ----

by_dept |>
  group_by(Gender) |>
  summarize(
    equal_weight = mean(admit_pct),
    overall = 100 * sum(Admitted) / sum(applicants)
  )

composition <- by_dept |>
  group_by(Gender) |>
  mutate(share = applicants / sum(applicants)) |>
  ungroup()
composition |>
  filter(Dept %in% c("A", "F")) |>
  select(Dept, Gender, applicants, share, admit_pct)

100 * (89 / 108) * (108 / 1835)
100 * 89 / 1835

composition |>
  group_by(Gender) |>
  summarize(weighted_pct = sum(admit_pct * share))

# 構成比の調整 ----

common_mix <- by_dept |>
  group_by(Dept) |>
  summarize(dept_total = sum(applicants)) |>
  mutate(weight = dept_total / sum(dept_total))
common_mix

left_join(by_dept, common_mix, by = "Dept", relationship = "many-to-one") |>
  group_by(Gender) |>
  summarize(
    observed = 100 * sum(Admitted) / sum(applicants),
    adjusted = sum(admit_pct * weight)
  )

# 演習 ----

# 1. C 専攻の男性と女性について，合格者数，出願者数，合格率を求めてください。どちらの合格率が高いかは，6 専攻を合わせた場合と同じでしょうか。

# 問 1 のコード

# 回答
#

# 2. `result_counts` を使って，「女性出願者のうち不合格だった割合」と「不合格者のうち女性だった割合」を求めてください。分子は同じです。それぞれ何人を分母にしましたか。

# 問 2 のコード

# 回答
#

# 3. 女性全体の合格率のうち，F 専攻の合格者は何ポイント分でしょうか。F 専攻の女性の合格率に，女性出願者のうち F 専攻を選んだ割合（`composition` の `share`）を掛けてください。重みを全出願者に占める F 専攻の割合（`common_mix` の `weight`）に替えると，何ポイントになりますか。

# 問 3 のコード

# 回答
#

# 4. 6 専攻のデータから伝えられる事実を 2 文で紹介してください。1 文目は全体，2 文目は自分で選んだ専攻の比較にします。調査年と対象も添えてください。

# 問 4 のコード

# 回答
#

# 人数のない区分（補足） ----

# 1 行が表すもの ----

manifest <- as_tibble(Titanic) |>
  rename(freq = n)
manifest
c(cells = nrow(manifest), people = sum(manifest$freq))

manifest |>
  count(Age, Survived, wt = freq, name = "people")

age_totals <- manifest |>
  summarize(
    children_who_survived = sum(freq[Age == "Child" & Survived == "Yes"]),
    all_children = sum(freq[Age == "Child"]),
    all_survivors = sum(freq[Survived == "Yes"])
  )
age_totals
age_totals |>
  transmute(
    child_among_survivors = 100 * children_who_survived / all_survivors,
    survived_among_children = 100 * children_who_survived / all_children
  )

# ゼロと計算できない割合 ----

children <- manifest |>
  filter(Age == "Child") |>
  group_by(Class) |>
  summarize(aboard = sum(freq), survived = sum(freq[Survived == "Yes"]))
children

children |>
  mutate(pct = 100 * survived / aboard)

children |>
  mutate(
    pct = if_else(aboard > 0, 100 * survived / aboard, NA_real_),
    note = if_else(aboard > 0, "", "該当者なし")
  )

# 人数を示す図と割合を示す図 ----

passengers <- manifest |>
  filter(Class != "Crew") |>
  count(Class, Survived, wt = freq, name = "people")
passengers

passenger_plot <- ggplot(passengers, aes(x = Class, y = people, fill = Survived)) +
  scale_fill_manual(values = c(No = "#B7CBD0", Yes = "#975126"))
passenger_plot +
  geom_col() +
  labs(x = "Passenger class", y = "People")

passenger_plot +
  geom_col(position = "fill") +
  scale_y_continuous(labels = function(x) paste0(100 * x, "%")) +
  labs(x = "Passenger class", y = "Share within class")

# 乗船者と生存者 ----

# 1. `Titanic` の記録から，「2 等の成人のうち生存した割合」と「生存した成人のうち 2 等だった割合」を求めてください。分子と分母をそれぞれ人数で示し，後者の分母に乗組員を含めたかも書き添えましょう。

# 問 1 のコード

# 回答
#

# 2. `children` を使って，子ども全体の生存率を求めてください。次に，乗船者がいた区分だけで生存率を単純平均し，全体の生存率と比べましょう。子どもの乗組員の `NaN` を 0 % に置き換えて平均すると，どうして意味が変わるのでしょうか。

# 問 2 のコード

# 回答
#

# 3. 1 等と 3 等で，生存した人が多かったのはどちらでしょうか。生存した人の割合が高かったのはどちらでしょうか。それぞれ，人数と構成比のどちらの図を使ったかも答えてください。

# 問 3 のコード

# 回答
#

# 貸出冊数の割合（発展） ----

branches <- loan_counts |>
  mutate(children_share = children_2024 / total_2024)
branches |>
  select(library, children_2024, total_2024, children_share)

branches |>
  summarize(
    libraries = n(),
    children_books = sum(children_2024),
    all_books = sum(total_2024),
    pct_of_all_books = 100 * sum(children_2024) / sum(total_2024),
    average_branch_pct = 100 * mean(children_share)
  )

branches |>
  mutate(
    weight = total_2024 / sum(total_2024),
    points = 100 * children_share * weight
  ) |>
  select(library, weight, points) |>
  arrange(desc(weight))

# 差の言い表し方 ----

from <- 0.40
to <- 0.50
c(difference_points = 100 * (to - from),
  relative_increase_pct = 100 * (to / from - 1))

branches |>
  summarize(
    min_pct = 100 * min(children_share),
    max_pct = 100 * max(children_share),
    range_points = 100 * (max(children_share) - min(children_share))
  )

# 館別の割合と 17 館の割合 ----

# 1. 各館の児童書の割合を平均した値と，冊数を合計してから求めた割合が一致する例を，2 館分の貸出冊数で作ってください。貸出の総冊数をそろえた場合と，児童書の割合をそろえた場合を試しましょう。

# 問 1 のコード

# 回答
#

# 2. `branches` から 1 館を選んで除くと，残りの 16 館で借りられた本のうち，児童書が占める割合はどう変わるでしょうか。選んだ館の割合と 17 館全体の割合を比べて予想し，計算で確かめてください。

# 問 2 のコード

# 回答
#

# 野球の打率（発展） ----

# 打数と安打 ----

batting <- tribble(
  ~player,   ~year, ~at_bats, ~hits,
  "Jeter",    1995,       48,    12,
  "Jeter",    1996,      582,   183,
  "Justice",  1995,      411,   104,
  "Justice",  1996,      140,    45
)
batting

season_rates <- batting |>
  mutate(average = hits / at_bats)
season_rates |>
  arrange(year, desc(average)) |>
  mutate(shown = sprintf("%.3f", average))

career_pair <- season_rates |>
  group_by(player) |>
  summarize(hits = sum(hits), at_bats = sum(at_bats), average = hits / at_bats)
career_pair

# 選手ごとの打数構成 ----

batting_mix <- season_rates |>
  group_by(player) |>
  mutate(
    year_share = at_bats / sum(at_bats),
    contribution = average * year_share
  ) |>
  ungroup()
batting_mix |>
  select(player, year, at_bats, average, year_share, contribution)

batting_mix |>
  group_by(player) |>
  summarize(
    from_contributions = sum(contribution),
    from_counts = sum(hits) / sum(at_bats),
    equal_years = mean(average)
  )

# 二つの年を線で結ぶ ----

ggplot(season_rates, aes(x = year, y = average, group = player, color = player)) +
  geom_line() +
  geom_point(aes(size = at_bats), alpha = 0.8) +
  scale_x_continuous(breaks = c(1995, 1996)) +
  scale_color_manual(values = c(Jeter = "#266577", Justice = "#A05524")) +
  scale_size_area(max_size = 8, breaks = c(50, 150, 400, 600)) +
  labs(x = "Season", y = "Hits per at bat", color = "Player", size = "At bats")

# 共通の重みを動かす ----

two_year_rates <- season_rates |>
  select(player, year, average) |>
  pivot_wider(names_from = year, names_prefix = "rate_", values_from = average)
two_year_rates

mix_grid <- crossing(two_year_rates, share_1996 = c(0, 0.25, 0.50, 0.75, 1)) |>
  mutate(common_average = rate_1995 * (1 - share_1996) + rate_1996 * share_1996)
mix_grid |>
  select(player, share_1996, common_average) |>
  pivot_wider(names_from = player, values_from = common_average) |>
  mutate(justice_minus_jeter = Justice - Jeter)

# 丸める前に比べる ----

season_rates |>
  filter(year == 1995) |>
  transmute(
    player,
    hits,
    at_bats,
    two_places = sprintf("%.2f", average),
    three_places = sprintf("%.3f", average)
  )

# 打数と通算打率 ----

# 1. `mean(average)` と `weighted.mean(average, at_bats)` を選手別に求めます。実際に数えた打数をすべて含む打率を返すのはどちらでしょうか。

# 問 1 のコード

# 回答
#

# 2. 1995 年と 1996 年を合わせた全選手の打数構成（この例では 2 選手，4 行の合計）を 2 人に共通の重みとして用い，調整後の打率を計算してください。5 段階の `mix_grid` を使った順位と一致しますか。

# 問 2 のコード

# 回答
#

# 3. 仮に両年とも二人の打数がまったく同じであれば，両年で高い方が通算でも高くなる理由を説明してください。「同じ」は年の間か，選手の間か，どちらを指すかを明記します。

# 問 3 のコード

# 回答
#

# 4. 2 年分を一つにした表だけを渡された場合，両方の年でもジーターが高かったと断定できるでしょうか。それを確かめるために追加で欲しい表を，必要な列名で答えてください。

# 問 4 のコード

# 回答
#

# 分類結果の評価（発展） ----

# 判定と実際の状態 ----

parcels <- tribble(
  ~actual,       ~decision,   ~parcels,
  "unreadable",  "flagged",         18,
  "unreadable",  "passed",           2,
  "readable",    "flagged",         49,
  "readable",    "passed",         931
)
parcels |>
  pivot_wider(names_from = decision, values_from = parcels) |>
  mutate(total = flagged + passed)

parcels |>
  group_by(decision) |>
  summarize(parcels = sum(parcels))

inspection <- parcels |>
  summarize(
    all_parcels = sum(parcels),
    unreadable = sum(parcels[actual == "unreadable"]),
    flagged = sum(parcels[decision == "flagged"]),
    found = sum(parcels[actual == "unreadable" & decision == "flagged"])
  )
inspection |>
  mutate(recall = found / unreadable, precision = found / flagged)

# 正解率の比較 ----

parcels |>
  mutate(correct =
           (actual == "unreadable" & decision == "flagged") |
           (actual == "readable" & decision == "passed")) |>
  summarize(
    correct = sum(parcels[correct]),
    total = sum(parcels),
    accuracy = correct / total
  )

parcels |>
  summarize(
    all_passed_accuracy = sum(parcels[actual == "readable"]) / sum(parcels),
    missed_unreadable = sum(parcels[actual == "unreadable"])
  )

# 構成が異なる日の比較 ----

inspection_days <- tribble(
  ~day, ~unreadable, ~readable,
  "A",            20,       980,
  "B",           200,       800
)
day_results <- inspection_days |>
  mutate(
    found = 0.90 * unreadable,
    wrong_alarm = 0.05 * readable,
    flagged = found + wrong_alarm,
    recall = found / unreadable,
    precision = found / flagged
  )
day_results |>
  select(day, unreadable, found, wrong_alarm, flagged, recall, precision)

day_results |>
  select(day, Unreadable = found, Readable = wrong_alarm) |>
  pivot_longer(-day, names_to = "actual", values_to = "parcels") |>
  ggplot(aes(x = parcels, y = day, fill = actual)) +
  geom_col(width = 0.60) +
  scale_fill_manual(values = c(Unreadable = "#A45525", Readable = "#B6CFD2")) +
  labs(x = "Parcels sent for inspection", y = "Day", fill = "Actual label")

# 費用の単位を合わせる ----

policies <- tribble(
  ~policy,          ~reviewed, ~missed,
  "Pass all",               0,      20,
  "Use the machine",       67,       2,
  "Review all",          1000,       0
)
policies |>
  mutate(
    review_minutes = reviewed,
    followup_minutes = 8 * missed,
    total_minutes = review_minutes + followup_minutes
  ) |>
  arrange(total_minutes)

crossing(policies, minutes_per_miss = c(2, 8, 20)) |>
  mutate(total_minutes = reviewed + minutes_per_miss * missed) |>
  select(policy, minutes_per_miss, total_minutes) |>
  pivot_wider(
    names_from = minutes_per_miss,
    names_prefix = "minutes_",
    values_from = total_minutes
  )

# 判定の成績と検査時間 ----

# 1. A 日の荷物について「機械で通したものに限ると，実際に印字が読めた割合」を計算してください。分子と分母を件数で書き，適合率の計算と比べましょう。

# 問 1 のコード

# 回答
#

# 2. 人に回せるのは 1 日 100 個までだとします。A 日と B 日のどちらならこの条件で運用できますか。適合率と人員の都合では，どの日の成績が良く見えるかがどう違いますか。

# 問 2 のコード

# 回答
#

# 3. 2 日分の精度を一つにまとめるとき，各日の適合率を単純平均する計算と，両日の `found` の合計を `flagged` の合計で割る計算を比べてください。後者の計算に相当する重みを挙げましょう。

# 問 3 のコード

# 回答
#

# 4. 全部通す場合と機械を使う場合の合計時間が等しくなる条件を，後からの対応時間を変えて検証してください。検査に 1 個あたり 2 分かかるとき，境目はどちらへ動きますか。

# 問 4 のコード

# 回答
#

# 未回答のある割合（発展） ----

# 回答率と希望割合 ----

responses <- tibble(invited = 100L, yes = 42L, no = 18L) |>
  mutate(answered = yes + no, unanswered = invited - answered)
responses |>
  transmute(
    response_rate = answered / invited,
    yes_among_answers = yes / answered,
    confirmed_yes_among_invited = yes / invited
  )

responses |>
  transmute(
    through_answers = (answered / invited) * (yes / answered),
    directly = yes / invited
  )

# 分かっている範囲 ----

missing_options <- tibble(extra_yes = c(0L, 10L, 20L, 30L, 40L)) |>
  mutate(
    extra_no = responses$unanswered - extra_yes,
    all_yes = responses$yes + extra_yes,
    all_no = responses$no + extra_no,
    all_yes_pct = 100 * all_yes / responses$invited
  )
missing_options

responses |>
  transmute(
    lower_pct = 100 * yes / invited,
    upper_pct = 100 * (yes + unanswered) / invited
  )

# 回答の多さが違う二つの会場 ----

sites <- tribble(
  ~site, ~invited, ~answered, ~yes,
  "A",        100,        75,   45,
  "B",        100,        25,   20
) |>
  mutate(
    no = answered - yes,
    unanswered = invited - answered,
    response_rate = answered / invited,
    yes_rate = yes / answered,
    lower = yes / invited,
    upper = (yes + unanswered) / invited
  )
sites |>
  select(site, response_rate, yes_rate, lower, upper)

ggplot(sites, aes(y = site)) +
  geom_segment(aes(x = lower, xend = upper, yend = site),
               linewidth = 1.4, color = "#9BB9C0") +
  geom_point(aes(x = yes_rate), size = 3.4, color = "#A25526") +
  scale_x_continuous(limits = c(0, 1), labels = function(x) paste0(100 * x, "%")) +
  labs(x = "Percentage requesting Saturday opening", y = "Site")

# 二つの会場のまとめ方 ----

sites |>
  summarize(
    responses_combined = sum(yes) / sum(answered),
    by_response_counts = weighted.mean(yes_rate, answered),
    equal_sites = mean(yes_rate),
    by_invitation_counts = weighted.mean(yes_rate, invited)
  )

# 確認先を決める ----

follow_up <- tribble(
  ~site, ~new_answers, ~new_yes,
  "A",              5,        3,
  "B",             15,        6
)
updated <- sites |>
  left_join(follow_up, by = "site", relationship = "one-to-one") |>
  mutate(
    answered_now = answered + new_answers,
    yes_now = yes + new_yes,
    missing_now = invited - answered_now,
    lower_now = yes_now / invited,
    upper_now = (yes_now + missing_now) / invited
  )
updated |>
  select(site, yes, new_yes, yes_now, missing_now, lower_now, upper_now)

updated |>
  mutate(
    old_width = upper - lower,
    new_width = upper_now - lower_now,
    width_change_pct_points = 100 * (old_width - new_width)
  ) |>
  select(site, new_answers, new_yes, width_change_pct_points)

# 未回答と分母 ----

# 1. 最初の 100 人の例で，希望者が全体の半分を超えるには，未回答のうち少なくとも何人が希望している必要がありますか。「50 % 以上」に替えた場合も確かめてください。

# 問 1 のコード

# 回答
#

# 2. A 会場と B 会場を合わせ，200 人全員を分母にした希望割合の下限と上限を求めます。回答した人に限って計算した 65 % と比べ，図にはどのような凡例を書けばよいでしょうか。

# 問 2 のコード

# 回答
#

# 3. 追加回答後の `updated` から，回答者に限った希望割合の変化を求めます。B で回答率が上がったとき，希望割合も上がったといえるでしょうか。どの集団に何人追加されたかを書いて答えてください。

# 問 3 のコード

# 回答
#

# 4. 質問に答えた人の回答内容は正確に分かったと仮定しました。カフェで尋ねた結果を大学全体について述べるとき，未回答とは別に，どの学生には最初から尋ねていないかという問題が残ります。求めたい集団，依頼した集団，回答した集団の三つを挙げて説明しましょう。

# 問 4 のコード

# 回答
#
