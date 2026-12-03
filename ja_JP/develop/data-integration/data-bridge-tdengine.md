# TDengine への MQTT データ取り込み

[TDengine](https://tdengine.com/) は、IoT（Internet of Things）および産業用IoT（IIoT）シナリオ向けに設計・最適化されたビッグデータプラットフォームです。中核には高性能な時系列データベースがあり、クラスター指向のアーキテクチャ、クラウドネイティブ設計、ミニマリスティックなアプローチが特徴です。EMQX は TDengine との統合をサポートしており、多数のデバイスやデータコレクターからの大量データの送信、保存、分析、配信を可能にします。これにより、業務運用状態のリアルタイム監視や早期警告が実現され、リアルタイムのビジネスインサイトを提供します。

本ページでは、EMQX と TDengine のデータ統合について包括的に紹介し、データ統合の作成および検証に関する実践的な手順を提供します。

## 動作概要

TDengine データ統合は EMQX に組み込まれた機能です。組み込みの[ルールエンジン](./rules.md)コンポーネントにより、EMQX から TDengine へのデータ取り込みが簡素化され、複雑なコーディングが不要になります。EMQX はルールエンジンと Sink を介してデバイスデータを TDengine に転送します。TDengine データ統合により、MQTT メッセージやクライアントイベントを TDengine に保存可能です。さらに、TDengine 内のデータ更新や削除はイベントによってトリガーされ、デバイスのオンライン状態や過去のオンライン/オフラインイベントの記録が可能となります。

以下の図は、産業用 IoT における EMQX と TDengine のデータ統合の典型的なアーキテクチャを示しています。

![EMQX Integration TDengine](./assets/emqx-integration-tdengine.png)

産業用エネルギー消費管理シナリオを例に取ると、ワークフローは以下の通りです。

1. **メッセージのパブリッシュと受信**：産業用デバイスは MQTT プロトコルを通じて EMQX に正常に接続し、定期的にエネルギー消費データを MQTT プロトコルでパブリッシュします。このデータには生産ライン識別子やエネルギー消費値が含まれます。EMQX はこれらのメッセージを受信すると、ルールエンジン内でマッチング処理を開始します。  
2. **ルールエンジンによるメッセージ処理**：組み込みのルールエンジンは、トピックマッチングに基づき特定のソースからのメッセージを処理します。メッセージが到着するとルールエンジンを通過し、対応するルールとマッチングしてメッセージデータを処理します。これにはデータ形式の変換、特定情報のフィルタリング、コンテキスト情報によるメッセージの付加などが含まれます。
3. **TDengine へのデータ取り込み**：ルールエンジンで定義されたルールは、メッセージを TDengine に書き込む操作をトリガーします。TDengine Sink は SQL テンプレートを提供し、特定のメッセージフィールドを TDengine の対応テーブル・カラムに柔軟に書き込むデータ形式を定義できます。

エネルギー消費データが TDengine に書き込まれた後は、標準 SQL と強力な時系列拡張機能を用いてリアルタイムにデータ分析が可能であり、多数のサードパーティのバッチ分析、リアルタイム分析、レポーティングツール、AI/ML ツール、可視化ツールとシームレスに統合できます。例えば：

- Grafana などの可視化ツールに接続し、エネルギー消費データのチャートを生成・表示。
- ERP や Power BI などのアプリケーションシステムに接続し、生産分析や生産計画の調整に活用。
- ビジネスシステムに接続し、リアルタイムのエネルギー使用分析を実施し、データ駆動型のエネルギー管理を促進。

## 特長と利点

TDengine データ統合は、以下の特長と利点をビジネスにもたらします。

- **効率的なデータ処理**：EMQX は多数の IoT デバイス接続とメッセージスループットを効率的に処理可能です。TDengine はデータの書き込み、保存、クエリに優れており、IoT シナリオのデータ処理要件をシステムに過負荷をかけずに満たします。
- **メッセージ変換**：メッセージは EMQX ルール内で豊富な処理や変換を経てから TDengine に書き込まれます。
- **クラスターとスケーラビリティ**：EMQX と TDengine はクラスター機能をサポートし、クラウドネイティブアーキテクチャ上に構築されているため、クラウドプラットフォームの弾力的なストレージ、計算、ネットワーク資源を最大限に活用し、ビジネスの成長に伴う拡張要求に応じて柔軟な水平スケーリングが可能です。
- **高度なクエリ機能**：TDengine はタイムスタンプデータの効率的なクエリと分析のために最適化された関数、演算子、インデックス技術を提供し、IoT 時系列データから正確なインサイトを抽出できます。

## はじめる前に

本セクションでは、TDengine データ統合の作成を開始する前に必要な準備、TDengine サーバーのセットアップおよびデータテーブルの作成方法について説明します。

### 前提条件

- EMQX データ統合の[ルール](./rules.md)に関する知識
- [データ統合](./data-bridges.md)に関する知識

### TDengine の起動とデータベース作成

TDengine を起動または TDengine サービスに接続し、データベースを作成するには以下の2つの方法があります。

:::: tabs

::: tab Docker

```bash
# TDengine Docker イメージの起動
docker run --name TDengine -p 6041:6041 tdengine/tdengine

# コンテナにアクセス
docker exec -it TDengine bash

# コンテナ内で TDengine サーバーを起動
taos

# データベースの作成と選択
CREATE DATABASE mqtt;

use mqtt;
```

:::

::: tab TDengine Cloud

[TDengine Cloud](https://cloud.tdengine.com/) を利用している場合は、コンソールにログインし、インスタンスを選択して左メニューの **Explorer** をクリックし、SQL 実行画面に入ります。以下のステートメントを実行してデータベースを作成してください。

```bash
# データベース作成と選択

CREATE DATABASE mqtt;

use mqtt;
```

![create database](./assets/tdengine_cloud_create_db.jpg)

:::

::::

### TDengine にデータテーブルを作成

メッセージ保存および状態記録用に、TDengine データベース内に2つのデータテーブルを作成する必要があります。

1. 以下の SQL ステートメントを使用して、`t_mqtt_msg` テーブルを作成します。このテーブルは、メッセージごとのクライアントID、トピック、ペイロード、作成時刻を保存します。

```sql
   CREATE TABLE t_mqtt_msg (
       ts timestamp,
       msgid NCHAR(64),
       mqtt_topic NCHAR(255),
       qos TINYINT,
       payload BINARY(1024),
       arrived timestamp
     );
```

2. 以下の SQL ステートメントを使用して、`emqx_client_events` テーブルを作成します。このテーブルは、クライアントID、イベントタイプ、作成時刻を保存します。

```sql
     CREATE TABLE emqx_client_events (
         ts timestamp,
         clientid VARCHAR(255),
         event VARCHAR(255)
       );
```

## コネクターの作成

本セクションでは、Sink を TDengine サーバーに接続するためのコネクター作成方法を示します。

1. EMQX ダッシュボードに入り、**Integration** -> **Connectors** をクリックします。

2. ページ右上の **Create** をクリックします。

3. **Create Connector** ページで **TDengine** を選択し、**Next** をクリックします。

4. **Configuration** ステップで、接続先に応じて以下の情報を設定します。

   :::: tabs

   ::: tab TDengine への接続

   以下の設定は、EMQX と TDengine の両方をローカルマシンで実行している場合を想定しています。リモートで実行している場合は適宜調整してください。

   - **Connector name**：コネクター名を入力します。英数字の組み合わせで、例：`my_tdengine`
   - **Server Host**：`http://127.0.0.1:6041` または TDengine サーバーの実際の URL
   - **Database Name**：`mqtt`
   - **Username**：`root`
   - **Password**：`taosdata`
   - **Token**：空欄のまま。コネクターは **Username** と **Password** を使って認証を試みます。

   :::

   ::: tab TDengine Cloud への接続

   1. TDengine Cloud コンソールページで正しい **Instance** を選択します。

   2. 左メニューの **Programming** に移動し、**REST API** 接続方法を選択します。以下の画像のように接続 URL と Token を取得できます。

      ![url and token](./assets/tdengine_cloud_url_and_token.png)

   3. 以下のコネクター設定情報を入力します。

      - **Connector name**：英数字の組み合わせの名前を入力（例：`my_tdengine`）
      - **Server Host**：TDengine Cloud が提供する `TDENGINE_CLOUD_URL` の値（例：`https://gw.***.cloud.tdengine.com`）
      - **Database Name**：`mqtt`
      - **Username**：空欄
      - **Password**：空欄
      - **Token**：TDengine Cloud が提供する `TDENGINE_CLOUD_TOKEN` の値（例：`a2ba69cc6****f0c18cd`）
   
      :::
   
      ::::

5. 高度な設定（任意）：詳細は[Sink の機能](./data-bridges.md#features-of-sink)を参照してください。

6. **Create** をクリックする前に、**Test Connectivity** をクリックしてコネクターが TDengine サーバーに接続できるかテストできます。

7. ページ下部の **Create** ボタンをクリックしてコネクターの作成を完了します。ポップアップダイアログで **Back to Connector List** をクリックするか、**Create Rule** をクリックして Sink を使ったルール作成に進めます。詳細は[メッセージ保存用の TDengine Sink を使ったルール作成](#create-a-rule-with-tdengine-sink-for-message-storage)および[イベント記録用の TDengine Sink を使ったルール作成](#create-a-rule-with-tdengine-sink-for-events-recording)を参照してください。

## メッセージ保存用の TDengine Sink を使ったルール作成

本セクションでは、ダッシュボードで MQTT トピック `t/#` からのメッセージを処理し、処理済みデータを設定済み Sink を介して TDengine の `t_mqtt_msg` テーブルに保存するルールの作成方法を示します。

1. EMQX ダッシュボードで **Integration** -> **Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルール ID に `my_rule` と入力し、**SQL Editor** でメッセージ保存用のルールを作成します。例えば、以下のステートメントはトピック `t/#` 配下の MQTT メッセージを TDengine に保存します。

   注意：独自の SQL 構文を指定する場合は、Sink が必要とするすべてのフィールドを `SELECT` 部分に含めてください。

   ```sql
     SELECT
       *,
       now_timestamp('millisecond')  as ts
     FROM
       "t/#"
   ```

   ::: tip

   初心者の方は **SQL Examples** と **Enable Test** をクリックして SQL ルールを学習・テストしてください。

   :::

4. + **Add Action** ボタンをクリックし、ルール発動時にトリガーされるアクションを定義します。このアクションにより、EMQX はルールで処理したデータを TDengine に送信します。

5. **Type of Action** ドロップダウンから `TDengine` を選択します。**Action** はデフォルトの `Create Action` のままにします。既に作成済みの TDengine Sink があれば選択可能です。本例では新規 Sink を作成します。

6. Sink の名前を入力します。英数字の組み合わせで指定してください。

7. **Connector** ドロップダウンから先ほど作成した `my_tdengine` を選択します。隣のボタンから新規コネクター作成も可能です。設定パラメータは[コネクター作成](#create-a-connector)を参照してください。

8. Sink の **SQL Template** を設定します。以下の SQL でデータ挿入を完了できます。CSV ファイルによるバッチ設定もサポートしています。詳細は[バッチ設定](#batch-setting)を参照してください。

   ::: warning 重要なお知らせ

   EMQX 6.0.4 以降、Sink 作成時に SQL テンプレートを解析し、SQL コンテキストに基づいてプレースホルダー値をエスケープし、サポートされていない構文を拒否します。テンプレートは単一の TDengine `INSERT` 文でなければなりません。複数テーブルの `VALUES` 挿入や `USING ... TAGS` 句をサポートします。素のテーブル名やバッククォート付きのテーブル名にプレースホルダーを含めることができ（例：`test_${clientid}`）、EMQX は完全なターゲットを1つの引用識別子としてレンダリングします。SQL コメント、`FILE` 入力、追加ステートメントはサポートされません。

   この検証により、以前のバージョンで受け入れられていたテンプレートが拒否される場合があります。アップグレード前に互換性のないテンプレートを修正してください。

   :::

   ::: tip

   EMQX 6.0.3 では文字列プレースホルダー値を手動で引用符で囲む必要がありましたが、6.0.4 以降はプレースホルダーを完全な値や文字列リテラル内で使用でき、SQL コンテキストに応じて EMQX がレンダリング値をエスケープします。

   :::

   ```sql
   INSERT INTO t_mqtt_msg(ts, msgid, mqtt_topic, qos, payload, arrived) 
       VALUES (${ts}, '${id}', '${topic}', ${qos}, '${payload}', ${timestamp})
   ```

   SQL テンプレート内でプレースホルダー変数が未定義の場合、**SQL template** 上部の **Undefined Vars as Null** スイッチでルールエンジンの挙動を設定できます。

   - **Disabled**（デフォルト）：ルールエンジンは文字列 `undefined` をデータベースに挿入します。
   - **Enabled**：変数が未定義の場合、ルールエンジンは `NULL` を挿入します。

     ::: tip

     可能な限りこのオプションは常に有効にしてください。無効化は後方互換性確保のためのみ使用します。

     :::

9. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。詳細は[フォールバックアクション](./data-bridges.md#fallback-actions)を参照してください。

10. **高度な設定（任意）**：必要に応じて同期（sync）または非同期（async）クエリモードを選択します。詳細は[Sink の機能](./data-bridges.md#features-of-sink)を参照してください。

11. **Create** をクリックする前に、**Test Connectivity** をクリックして Sink が TDengine に接続できるかテストします。

12. **Create** ボタンをクリックして Sink 設定を完了します。新しい Sink が **Action Outputs** に追加されます。

13. **Create Rule** ページに戻り、設定内容を確認して **Create** をクリックしルールを生成します。

これで TDengine Sink 用のルールが正常に作成されました。**Integration** -> **Rules** ページで新規ルールを確認できます。**Actions(Sink)** タブをクリックすると新しい TDengine Sink が表示されます。

また、**Integration** -> **Flow Designer** をクリックするとトポロジーが表示され、トピック `t/#` 配下のメッセージがルール `my_rule` によって解析され、TDengine に送信・保存されていることが確認できます。

### バッチ設定

TDengine では、1つのデータエントリに数百のデータポイントを含むことがあり、SQL ステートメントの作成が困難になる場合があります。この問題に対処するため、EMQX は SQL のバッチ設定機能を提供しています。

SQL テンプレート編集時に、バッチ設定機能を使って CSV ファイルから挿入用フィールドをインポートできます。

1. **SQL Template** 下の **Batch Setting** ボタンをクリックし、**Import Batch Setting** ポップアップを開きます。

2. 指示に従いバッチ設定テンプレートファイルをダウンロードし、テンプレート内のフィールドのキー・値ペアを記入します。デフォルトのテンプレート内容は以下の通りです。

   | Field      | Value             | Char Value | 備考（任意）        |
   | ---------- | ----------------- | ---------- | ------------------ |
   | ts         | now               | FALSE      | 例示               |
   | msgid      | ${id}             | TRUE       |                    |
   | mqtt_topic | ${topic}          | TRUE       |                    |
   | qos        | ${qos}            | FALSE      |                    |
   | temp       | ${payload.temp}   | FALSE      |                    |
   | hum        | ${payload.hum}    | FALSE      |                    |
   | status     | ${payload.status} | FALSE      |                    |

   - **Field**：フィールドキー。定数または `${var}` 形式のプレースホルダーをサポート。
   - **Value**：フィールド値。定数または `${var}` 形式のプレースホルダーをサポート。SQL では文字列型は引用符で囲む必要がありますが、テンプレートファイルでは不要。文字列型かどうかは `Char Value` 列で指定します。
   - **Char Value**：フィールドが文字列型かどうかを指定し、インポート時に SQL 生成時に引用符を付加します。文字列型なら `TRUE` または `1`、それ以外は `FALSE` または `0` を記入。
   - **備考**：CSV ファイル内の注釈用で、EMQX にはインポートされません。

   CSV ファイルのデータ行数は 2048 行を超えないようにしてください。

3. 記入済みテンプレートファイルを保存し、**Import Batch Setting** ポップアップにアップロードして **Import** をクリックし、バッチ設定を完了します。

4. インポート後、**SQL Template** 内の SQL をさらに調整可能です。テーブル名の設定や SQL コードの整形などが行えます。

## イベント記録用の TDengine Sink を使ったルール作成

本セクションでは、クライアントのオンライン/オフライン状態を記録し、イベントデータを設定済み Sink を介して TDengine の `emqx_client_events` テーブルに保存するルールの作成方法を示します。

ルール作成手順は[メッセージ保存用の TDengine Sink を使ったルール作成](#メッセージ保存用の-tdengine-sink-を使ったルール作成)とほぼ同様ですが、SQL ルール構文と SQL テンプレートが異なります。

オンライン/オフライン状態記録用の SQL ルール構文は以下の通りです。

```sql
SELECT
      *,
      now_timestamp('millisecond')  as ts
    FROM 
      "$events/client_connected", "$events/client_disconnected"
```

Sink 用の SQL テンプレートは以下の通りです。

上記の SQL テンプレート制限はこのテンプレートにも適用されます。

以下のテンプレートはシングルクォートで囲まれた文字列プレースホルダーを使用しています。SQL 文の末尾にセミコロン（`;`）を付けないでください。

```sql
INSERT INTO emqx_client_events(ts, clientid, event) VALUES (
      ${ts},
      '${clientid}',
      '${event}'
    )
```

## ルールのテスト

MQTTX を使ってトピック `t/1` にメッセージを送信し、オンライン/オフラインイベントをトリガーします。

```bash
mqttx pub -i emqx_c -t t/1 -m '{ "msg": "hello TDengine" }'
```

2つの Sink の稼働状況を確認すると、1件の新規受信メッセージ、1件の新規送信メッセージ、2件のイベント記録があるはずです。

`t_mqtt_msg` データテーブルにデータが書き込まれているか確認します。

```bash
taos> select * from t_mqtt_msg;
           ts            |             msgid              |           mqtt_topic           | qos  |            payload             |         arrived         |
==============================================================================================================================================================
 2023-02-13 06:10:53.787 | 0005F48EB5A83865F440000014F... | t/1                            |    0 | { "msg": "hello TDengine" }    | 2023-02-13 06:10:53.787 |
Query OK, 1 row(s) in set (0.002968s)
```

`emqx_client_events` テーブル：

```bash
taos> select * from emqx_client_events;
           ts            |            clientid            |             event              |
============================================================================================
 2023-02-13 06:10:53.777 | emqx_c                         | client.connected               |
 2023-02-13 06:10:53.791 | emqx_c                         | client.disconnected            |
Query OK, 2 row(s) in set (0.002327s)
```
