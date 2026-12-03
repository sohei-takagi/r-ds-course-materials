# 収録データと出典

実習に使う 8 個の CSV と 1 個の Excel ファイルは，配布用 ZIP の `data` フォルダーに入っています。ここでは，2026 年 12 月 1〜3 日に確認した原資料と，教材で使う地点や項目をどう選んだかを示します。教材用に整理した CSV の文字コードは UTF-8 です。

## 気象庁

気象庁「過去の気象データ検索」の神奈川県の日ごとの最高気温から，2024 年 6〜8 月の横浜・海老名を収録しました。教材用に地点を選び，日付と品質記号を列に分けています。気象庁ホームページの利用規約に従い出典と加工内容を記します。[6 月](https://www.data.jma.go.jp/stats/etrn/view/daily_h1.php?prec_no=46&block_no=00&year=2024&month=6&day=&view=p3) ／ [7 月](https://www.data.jma.go.jp/stats/etrn/view/daily_h1.php?prec_no=46&block_no=00&year=2024&month=7&day=&view=p3) ／ [8 月](https://www.data.jma.go.jp/stats/etrn/view/daily_h1.php?prec_no=46&block_no=00&year=2024&month=8&day=&view=p3) ／ [利用規約](https://www.jma.go.jp/jma/kishou/info/coment.html)

`kanagawa-temperature.csv` は，3 か月分の表を日付順に並べた 92 行です。6 月 20 日の海老名の最高気温は準正常値の 27.5 ℃ で，この行の `ebina_quality` には `quasi-normal` と記しています。

## 横浜市立図書館

横浜市教育委員会事務局『横浜市の図書館 2025』令和 6 年度利用統計「個人貸出」の貸出冊数と一日平均利用状況。CC BY 4.0。17 地域館を選び，表の列名を付け直しました。館名の表記と測定値には変更を加えていません。[資料・利用条件](https://www.city.yokohama.lg.jp/kurashi/kyodo-manabi/library/unei/Annual-report/nenpou2025.html) ／ [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)

年間貸出冊数を `library-loans.csv` に，1 日平均の利用状況を `library-daily.csv` にまとめました。どちらも 1 行が 1 館です。17 館の数値は冊子と一致します。市の年間貸出 CSV では，末尾 2 行の項目名と冊数の対応が冊子と異なります。インターネットによる貸出延長や図書取次サービスの冊数を調べるときは，冊子の 13 ページを参照してください。[年間貸出 CSV](https://www.city.yokohama.lg.jp/kurashi/kyodo-manabi/library/unei/Annual-report/nenpou2025.files/13_kashidashisassu.csv) ／ [1 日平均の CSV](https://www.city.yokohama.lg.jp/kurashi/kyodo-manabi/library/unei/Annual-report/nenpou2025.files/13_ichinichi.csv) ／ [冊子 13 ページ](https://www.city.yokohama.lg.jp/kurashi/kyodo-manabi/library/unei/Annual-report/nenpou2025.files/0195_20250707.pdf#page=2)

第 30 章では，横浜市が公開している過年度の「貸出冊数」も使います。2023 年版には 2020〜2022 年度，2024 年版には 2021〜2023 年度の冊数があります。次の 2 ファイルはダウンロードした CSV の名前を変更したものです。

| 配布ファイル | 出典 | 元ファイルの文字コード |
|---|---|---|
| `library-report-2023.csv` | [横浜市の図書館 2023](https://www.city.yokohama.lg.jp/kurashi/kyodo-manabi/library/unei/Annual-report/nenpou2023.html)・[元の CSV](https://www.city.yokohama.lg.jp/kurashi/kyodo-manabi/library/unei/Annual-report/nenpou2023.files/0099_20230725.csv) | CP932 |
| `library-report-2024.csv` | [横浜市の図書館 2024](https://www.city.yokohama.lg.jp/kurashi/kyodo-manabi/library/unei/Annual-report/nenpou2024.html)・[元の CSV](https://www.city.yokohama.lg.jp/kurashi/kyodo-manabi/library/unei/Annual-report/nenpou2024.files/0167_20240705.csv) | UTF-8（BOM 付き） |

いずれも CC BY 4.0 です。元ファイルの館名，その前後の空白，数字の桁区切り，改行を保存しているので，文字コードや表記の違いを含めて授業で試せます。

## 横浜市営地下鉄

横浜市『横浜市統計書』第 9 章 12（2）「ブルーライン乗降車人員」の月次表を使いました。配布用の `mitsuzawa-boardings.csv` は，三ツ沢上町駅の 2023 年 1 月から 2025 年 12 月までを抜き出した 36 行の表です。元の `乗降区分` が `乗車人員` の行を使い，年と月を一つの列 `date` に，月間の乗車人員を `boardings` にしました。日付の「1 日」は月を表すために補ったもので，乗車人員の単位は人です。元データのライセンスは CC BY 4.0 です。[統計書と利用条件](https://www.city.yokohama.lg.jp/city-info/yokohamashi/tokei-chosa/portal/tokeisho/09.html)・[元の月次 CSV](https://www.city.yokohama.lg.jp/city-info/yokohamashi/tokei-chosa/portal/tokeisho/09.files/t091202-month.csv)

原表 `t091202-month.csv` は随時更新されます。教材に使ったのは，2026 年 12 月 2 日に取得した，2026 年 9 月分までの版です。表に記した SHA-256 はファイルの内容から計算した値で，手元のファイルが収録時のものと同じかを確かめるのに使えます。

| ファイル | SHA-256 |
|:---|:---|
| 取得時の原表 `t091202-month.csv` | `8704ad0d552478099a75388b99f2fedb960f926ada0a08e31ab419b59b8323e2` |
| 配布用 `mitsuzawa-boardings.csv`（UTF-8，改行 LF） | `0206ae1de261696ec3d6a0afccbacb2933ecb4f741bdfc2b6e60d22e3335488b` |

## 社会生活基本調査

総務省統計局「令和 3 年社会生活基本調査」，調査票 A に基づく結果，主要統計表，第 6 表「男女，教育，行動の種類別総平均時間－週全体，在学者」（2022 年 12 月 14 日公表）。e-Stat の Excel ファイル `a00600.xlsx` を，教材では `time-use-education.xlsx` という名前で収録しています。シート `A00600` の `R24` が，大学に在学する人の 1 日当たりの学業時間（分）です。[e-Stat の第 6 表](https://www.e-stat.go.jp/stat-search/files?stat_infid=000032262871)・[利用規約](https://www.e-stat.go.jp/terms-of-use)

## 手書き数字

E. Alpaydin & C. Kaynak（1998），*Optical Recognition of Handwritten Digits*, UCI Machine Learning Repository，CC BY 4.0。配布用の `digits-38.csv` は原データの数字 3 と 8 を選んだものです。入力 64 列を `r1c1`〜`r8c8` と命名し，各画像の元のファイルと行番号，正解を加えました。[データと引用情報](https://doi.org/10.24432/C50P49) ／ [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)

[UCI の ZIP](https://archive.ics.uci.edu/static/public/80/optical+recognition+of+handwritten+digits.zip) では，学習用の画像が `optdigits.tra`，別の人が書いたテスト用の画像が `optdigits.tes` に分かれています。3 と 8 は学習用に 769 枚，テスト用に 357 枚あります。

第 27 章で拡大した「3」は，同じ ZIP にある `optdigits-orig.tra.Z` の 15 枚目の画像です。元の 32 × 32 画素を 4 × 4 画素ずつに区切ると，64 区画の黒画素数は `optdigits.tra` の 15 行目とすべて一致します。

## シェアサイクル

H. Fanaee-T（2013），*Bike Sharing*, UCI Machine Learning Repository，CC BY 4.0。原資料の `day.csv` を `bike-day.csv` という名前で収録しています。内容は原ファイルと同一です。原ファイルの SHA-256 は `a6bcf826782d3c0fbfdcbeead17cd0884185a0dafe8ff10cd48a874ee7ba18be` です。[UCI の原資料](https://doi.org/10.24432/C5W894) ／ [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)
