# 仕様書

## 生存時間解析

### data.csv

#### 要件

<dl>
<dt>id</dt>
<dd>マウスID</dd>

<dt>time</dt>
<dd>生存時間(単位はh)</dd>

<dt>status</dt>
<dd>時間打ち切り(0が有;1が無)</dd>

<dt>birth</dt>
<dd>誕生日(YYYY-MM-DD形式)</dd>

<dt>sex</dt>
<dd>性別(male/female)</dd>

<dt>weight</dt>
<dd>体重(単位はg)</dd>

<dt>ctrl</dt>
<dd>対照群(e.g. clodronate+/clodronate-)</dd>
</dl>

#### 例

|id|time|status|birth|sex|weight|ctrl|
---|---|---|---|---|---|---
|1|2|1|2024-04-01|male|18.6|clodronate+|

### survival.r

1. Ctrl+Shift+Enterで一括実行
2. 表示されるダイアログボックスでYYMMDD/data.csvを選択
3. 最終出力の生存曲線をgraph.pngとして手動保存