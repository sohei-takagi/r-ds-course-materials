# 収録データと再生成方法

以下は 2026 年 12 月 1 日に原資料を確認して作成した配布用ファイルです。教材用に整理した CSV の文字コードは UTF-8 です。原表をそのまま収録したファイルについては，以下に出典と読み方を示します。

## 気象庁

気象庁「過去の気象データ検索」の神奈川県の日ごとの最高気温から，2024 年 6〜8 月の横浜・海老名を収録しました。教材用に地点を選び，日付と品質記号を列に分けています。気象庁ホームページの利用規約に従い出典と加工内容を記します。[6 月](https://www.data.jma.go.jp/stats/etrn/view/daily_h1.php?prec_no=46&block_no=00&year=2024&month=6&day=&view=p3) ／ [7 月](https://www.data.jma.go.jp/stats/etrn/view/daily_h1.php?prec_no=46&block_no=00&year=2024&month=7&day=&view=p3) ／ [8 月](https://www.data.jma.go.jp/stats/etrn/view/daily_h1.php?prec_no=46&block_no=00&year=2024&month=8&day=&view=p3) ／ [利用規約](https://www.jma.go.jp/jma/kishou/info/coment.html)

各月の表を順に `kanagawa-6.html`，`kanagawa-7.html`，`kanagawa-8.html` として同じ作業フォルダーに保存します。`kanagawa-temperature.csv` は 92 行です。6 月 20 日の海老名の準正常値は 27.5 ℃ として保持し，`ebina_quality` に `quasi-normal` を付けています。

## 横浜市立図書館

横浜市教育委員会事務局『横浜市の図書館 2025』令和 6 年度利用統計「個人貸出」の貸出冊数と一日平均利用状況。CC BY 4.0。17 地域館を選び，表の列名を付け直しました。館名の表記と測定値には変更を加えていません。[資料・利用条件](https://www.city.yokohama.lg.jp/kurashi/kyodo-manabi/library/unei/Annual-report/nenpou2025.html) ／ [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)

[貸出冊数](https://www.city.yokohama.lg.jp/kurashi/kyodo-manabi/library/unei/Annual-report/nenpou2025.files/13_kashidashisassu.csv) と[一日平均利用状況](https://www.city.yokohama.lg.jp/kurashi/kyodo-manabi/library/unei/Annual-report/nenpou2025.files/13_ichinichi.csv)を元のファイル名のまま保存します。配布用は `library-loans.csv` と `library-daily.csv` です。どちらも，鶴見から瀬谷までの 17 地域館の行を収録しています。年間表の「総数」と 1 日平均表の「全館平均」は，それぞれ原表で確認できます。

秋の最終回では，横浜市が公開している過年度の「貸出冊数」も使います。2023 年版には 2020〜2022 年度，2024 年版には 2021〜2023 年度の冊数があります。次の 2 ファイルはダウンロードした CSV の名前を変更したものです。

| 配布ファイル | 出典 | 元ファイルの文字コード |
|---|---|---|
| `library-report-2023.csv` | [横浜市の図書館 2023](https://www.city.yokohama.lg.jp/kurashi/kyodo-manabi/library/unei/Annual-report/nenpou2023.html)・[元の CSV](https://www.city.yokohama.lg.jp/kurashi/kyodo-manabi/library/unei/Annual-report/nenpou2023.files/0099_20230725.csv) | CP932 |
| `library-report-2024.csv` | [横浜市の図書館 2024](https://www.city.yokohama.lg.jp/kurashi/kyodo-manabi/library/unei/Annual-report/nenpou2024.html)・[元の CSV](https://www.city.yokohama.lg.jp/kurashi/kyodo-manabi/library/unei/Annual-report/nenpou2024.files/0167_20240705.csv) | UTF-8（BOM 付き） |

いずれも CC BY 4.0 です。元ファイルの館名，その前後の空白，数字の桁区切り，改行を保存しているので，文字コードや表記の違いを含めて授業で試せます。

## 手書き数字

E. Alpaydin & C. Kaynak（1998），*Optical Recognition of Handwritten Digits*, UCI Machine Learning Repository，CC BY 4.0。配布用の `digits-38.csv` は原データの数字 3 と 8 を選んだものです。入力 64 列を `r1c1`〜`r8c8` と命名し，各画像の元のファイルと行番号，正解を加えました。[データと引用情報](https://doi.org/10.24432/C50P49) ／ [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)

[UCI の ZIP](https://archive.ics.uci.edu/static/public/80/optical+recognition+of+handwritten+digits.zip) を `optdigits.zip` として保存します。書き手別の分割を保存するため，`optdigits.tra` と `optdigits.tes` を別々に読みます。抽出後の件数はそれぞれ 769 枚，357 枚です。

## シェアサイクル

H. Fanaee-T（2013），*Bike Sharing*, UCI Machine Learning Repository，CC BY 4.0。原資料の `day.csv` を `bike-day.csv` という名前で収録しています。内容は原ファイルと同一です。原ファイルの SHA-256 は `a6bcf826782d3c0fbfdcbeead17cd0884185a0dafe8ff10cd48a874ee7ba18be` です。[UCI の原資料](https://doi.org/10.24432/C5W894) ／ [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)
