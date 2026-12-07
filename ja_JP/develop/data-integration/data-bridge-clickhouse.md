# ClickHouseへのMQTTデータ取り込み

[ClickHouse](https://clickhouse.com/) は、高性能なカラム指向SQLデータベース管理システム（DBMS）であり、オンライン分析処理（OLAP）に適しています。大量データの低レイテンシ処理と分析に優れており、優れたクエリ性能、柔軟なデータモデル、スケーラブルな分散アーキテクチャを備えているため、さまざまなデータ分析シナリオに適しています。EMQXはClickHouseとの統合をサポートしており、MQTTのメッセージおよびイベントデータをClickHouseに取り込んで、さらなる分析や処理を行うことが可能です。

## 動作概要

ClickHouseとのデータ統合は、EMQXに標準搭載された機能であり、MQTTのリアルタイムデータ収集・送信能力とClickHouseの強力なデータ処理機能を組み合わせることを目的としています。組み込みの[ルールエンジン](https://docs.emqx.com/en/enterprise/v5.1/data-integration/rules.html)コンポーネントにより、EMQXからClickHouseへのデータ取り込みを簡素化し、複雑なコーディングを不要にします。

以下の図は、EMQXとClickHouse間のデータ統合の典型的なアーキテクチャを示しています。

<img src="./assets/clickhouse_architecture.png" alt="clickhouse_architecture" style="zoom:67%;" />

MQTTデータをClickHouseに取り込む流れは以下の通りです：

1. **メッセージのパブリッシュと受信**：産業用IoTデバイスはMQTTプロトコルを通じてEMQXに接続し、機械やセンサー、製造ラインの稼働状態、計測値、トリガーイベントに基づくリアルタイムMQTTデータをEMQXにパブリッシュします。EMQXがこれらのメッセージを受信すると、ルールエンジン内でマッチング処理を開始します。  
2. **メッセージデータの処理**：メッセージが到着するとルールエンジンを通過し、EMQXで定義されたルールに従って処理されます。ルールは事前に定義された条件に基づき、どのメッセージをClickHouseにルーティングするかを決定します。ペイロード変換が指定されている場合は、データ形式の変換、特定情報のフィルタリング、追加コンテキストによるペイロードの拡充などが適用されます。
3. **ClickHouseへのデータ取り込み**：ルールエンジンがClickHouseへの保存対象メッセージを特定すると、メッセージをClickHouseに転送するアクションがトリガーされます。処理済みデータはClickHouseデータベースのコレクションにシームレスに書き込まれます。
4. **データの保存と活用**：データがClickHouseに保存されることで、企業はそのクエリ性能を活用してさまざまなユースケースに利用できます。例えば、物流やサプライチェーン管理分野では、GPSトラッカーや温度センサー、在庫管理システムなどのIoTデバイスからのデータをリアルタイムで監視・分析し、追跡、ルート最適化、需要予測、効率的な在庫管理に役立てることが可能です。

## 特長とメリット

ClickHouseとのデータ統合は、効率的なデータ伝送、保存、活用を実現するための多彩な特長とメリットを提供します：

- **リアルタイムデータストリーミング**：EMQXはリアルタイムデータストリーム処理に最適化されており、ソースシステムからClickHouseへの効率的かつ信頼性の高いデータ伝送を保証します。即時のインサイトやアクションが必要なユースケースに最適です。
- **高性能かつスケーラブル**：EMQXの分散アーキテクチャとClickHouseのカラム型ストレージにより、データ量の増加に応じてシームレスにスケール可能です。大規模データセットでも一貫した性能と応答性を維持します。
- **柔軟なデータ変換**：EMQXは強力なSQLベースのルールエンジンを提供し、ClickHouseに保存する前にデータを前処理できます。フィルタリング、ルーティング、集計、拡充など多様な変換機能により、ニーズに応じたデータ整形が可能です。
- **簡単なデプロイと管理**：EMQXはデータソース設定、前処理ルール、ClickHouse保存設定のためのユーザーフレンドリーなインターフェースを提供し、データ統合プロセスのセットアップと運用管理を簡素化します。
- **高度な分析**：ClickHouseの強力なSQLクエリ言語と複雑な分析関数のサポートにより、IoTデータから価値あるインサイトを得られ、予測分析や異常検知などに活用できます。

## はじめる前に

このセクションでは、EMQXダッシュボードでClickHouseデータ統合を作成する前に必要な準備について説明します。

### 前提条件

- EMQXデータ統合の[ルール](./rules.md)に関する知識
- [データ統合](./data-bridges.md)に関する知識
- UNIXターミナルとコマンドの基本知識

### ClickHouseサーバーの起動

ここでは、[Docker](https://www.docker.com/)を使ってClickHouseサーバーを起動する方法を紹介します。

1. 以下の初期化SQL文を含む`init.sql`ファイルを作成します。このファイルはコンテナ起動時にデータベースを初期化します。

   ```bash
   cat >init.sql <<SQL_INIT
   CREATE DATABASE IF NOT EXISTS mqtt_data;
   CREATE TABLE IF NOT EXISTS mqtt_data.messages (
      data String,
      arrived TIMESTAMP
   ) ENGINE = MergeTree()
   ORDER BY arrived;
   SQL_INIT
   ```

2. 以下のコマンドでClickHouseサーバーを起動します。データベース名、ポート番号、ユーザー名、パスワードを指定し、カレントディレクトリの`init.sql`をコンテナ内にマウントします。

   ```bash
   docker run \
   --rm \
   -e CLICKHOUSE_DB=mqtt_data \
   -e CLICKHOUSE_USER=emqx \
   -e CLICKHOUSE_DEFAULT_ACCESS_MANAGEMENT=1 \
   -e CLICKHOUSE_PASSWORD=public \
   -p 18123:8123 \
   -p 19000:9000 \
   --ulimit nofile=262144:262144 \
   -v $pwd/init.sql:/docker-entrypoint-initdb.d/init.sql \
   clickhouse/clickhouse-server
   ```

Docker上でのClickHouse起動に関する詳細は、[DockerHubのリポジトリ](https://hub.docker.com/r/clickhouse/clickhouse-server)をご参照ください。

## コネクターの作成

このセクションでは、SinkをClickHouseサーバーに接続するためのコネクター作成方法を説明します。

以下の手順は、EMQXとClickHouseをローカルマシンで実行していることを前提としています。リモート環境の場合は適宜設定を調整してください。

1. EMQXダッシュボードにアクセスし、**Integration** -> **Connectors** をクリックします。
2. ページ右上の **Create** をクリックします。
3. **Create Connector** ページで **ClickHouse** を選択し、**Next** をクリックします。
4. **Configuration** ステップで以下を設定します：
   - **Connector name**：コネクター名を入力します。英数字の組み合わせで、例：`my_clickhouse`
   - **Server URL**：`http://127.0.0.1:18123`
   - **Database Name**：`mqtt_data`
   - **Username**：`emqx`
   - **Password**：`public`
5. 詳細設定（任意）：[Advanced Configurations](#advanced-configurations)を参照してください。
6. **Create**をクリックする前に、**Test Connectivity**でClickHouseサーバーへの接続テストが可能です。
7. ページ下部の **Create** ボタンをクリックしてコネクター作成を完了します。ポップアップで **Back to Connector List** または **Create Rule** を選択できます。ルールとSinkの作成については[Create a Rule with ClickHouse Sink](#create-a-rule-with-clickhouse-sink)を参照してください。

## ClickHouse Sinkを用いたルールの作成

このセクションでは、EMQXダッシュボードでMQTTのソーストピック `t/#` からのメッセージを処理し、処理結果を設定済みのClickHouse Sink経由でClickHouseに転送するルールの作成方法を説明します。

1. EMQXダッシュボードの左メニューから **Integration** -> **Rules** をクリックします。
2. ページ右上の **Create** をクリックします。
3. ルールIDを入力します。例：`my_rule`
4. SQLエディターに以下のステートメントを入力します。これはトピックパターン `t/#` にマッチするMQTTメッセージを転送します。

   ```sql
   SELECT 
     payload as data,
     now_timestamp() as timestamp
   FROM
     "t/#"
   ```

   ※ 初心者の場合は、**SQL Examples** と **Enable Test** をクリックしてSQLルールの学習とテストが可能です。

5. + **Add Action** ボタンをクリックし、ルールでトリガーされるアクションを定義します。このアクションにより、EMQXはルールで処理したデータをClickHouseに送信します。
6. **Type of Action** ドロップダウンから `ClickHouse` を選択し、**Action** はデフォルトの `Create Action` のままにします。既存のClickHouse Sinkがあれば選択可能ですが、ここでは新規Sinkを作成します。
7. Sink名を入力します。英数字の組み合わせで入力してください。
8. **Connector** ドロップダウンから先ほど作成した `my_clickhouse` を選択します。新規コネクター作成も可能です。設定パラメータは[Create a Connector](#create-a-connector)を参照してください。
9. **Batch Value Separator** 設定は互換性維持のため残っていますが、EMQX 6.1.5以降は無視されます。バッチモードが有効な場合、EMQXはSQLフォーマットから区切り文字を自動判別します。
10. **SQL Template** に以下のコマンドを入力します：

    ::: warning 重要なお知らせ

    EMQX 6.1.5以降、Sink作成時にSQLテンプレートの解析を行い、SQLコンテキストに基づいてプレースホルダーのエスケープを実施し、サポートされない構文は拒否されます。テンプレートは単一のClickHouse `INSERT` 文で、`VALUES`、`FORMAT Values`、または `FORMAT JSONCompactEachRow` を使用する必要があります。プレースホルダーは値の位置または文字列リテラル内でのみサポートされ、SQLコメントや追加ステートメント、識別子内のプレースホルダーは非対応です。

    この検証により、以前のバージョンで受け入れられたテンプレートが拒否される場合があります。アップグレード前に互換性のないテンプレートを修正してください。

    :::

    ```sql
    INSERT INTO messages(data, arrived) VALUES ('${data}', ${timestamp})
    ```

    ここで `${data}` と `${timestamp}` はメッセージ内容とタイムスタンプを表し、後述のルール設定で転送時に置換されます。

    SQLテンプレート内で未定義のプレースホルダー変数がある場合、**SQL Template** 上部の **Undefined Vars as Null** スイッチでルールエンジンの動作を切り替えられます：

    - **無効（デフォルト）**：ルールエンジンは文字列 `undefined` をデータベースに挿入します。
    - **有効**：未定義変数の場合、ルールエンジンは `NULL` を挿入します。

      ::: tip

      可能な限りこのオプションは有効にしてください。無効化は後方互換性確保のためのみ推奨されます。

      :::

11. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。これらはプライマリSinkがメッセージ処理に失敗した場合にトリガーされます。詳細は[フォールバックアクション](./data-bridges.md#fallback-actions)を参照してください。
12. 詳細設定（任意）：[Advanced Configurations](#advanced-configurations)を参照してください。
13. **Create**をクリックする前に、**Test Connectivity** ボタンでClickHouseサーバーへの接続確認が可能です。
14. **Create** ボタンをクリックしてSink設定を完了します。**Create Rule** ページの **Action Outputs** タブに新しいSinkが表示されます。
15. **Create Rule** ページで設定内容を確認し、**Create** をクリックしてルールを生成します。作成したルールはルール一覧に表示され、**status** は接続済みを示します。

これでルールが正常に作成され、**Rule** ページに新しいルールが表示されます。**Actions(Sink)** タブをクリックすると、新しいClickHouse Sinkが確認できます。

また、**Integration** -> **Flow Designer** をクリックするとトポロジーが表示され、トピック `t/#` のメッセージがルール `my_rule` により解析され、ClickHouseに送信・保存されている様子が確認できます。

## ルールのテスト

EMQXダッシュボード内蔵のWebSocketクライアントを使って、ルールが期待通り動作するかテストできます。

ダッシュボード左メニューの **Diagnose** -> **WebSocket Client** をクリックしてWebSocketクライアントにアクセスし、以下の手順でトピック `t/test` にメッセージを送信します：

1. 現在のEMQXインスタンスの接続情報を入力します。ローカルでEMQXを実行している場合は、デフォルト値を使用できます（認証設定を変更している場合はユーザー名・パスワードを入力してください）。
2. **Connect** をクリックしてクライアントをEMQXに接続します。
3. ページ下部のパブリッシュ欄に以下を入力します：
   - **Topic**：`t/test`
   - **Payload**：`Hello World Clickhouse from EMQX`
   - **QoS**：2
4. **Publish** をクリックしてメッセージを送信します。ClickHouseサーバーのデータベース `mqtt_data` 内のテーブル `messages` にエントリが挿入されているはずです。以下のコマンドで確認できます：

   ```bash
   curl -u emqx:public -X POST -d "SELECT * FROM mqtt_data.messages" http://localhost:18123
   ```

5. 正常に動作していれば、以下のような出力が得られます（タイムスタンプは異なります）：

   ```
   Hello World Clickhouse from EMQX        2024-01-17 09:40:06
   ```

## 詳細設定

このセクションでは、EMQX ClickHouseコネクターの詳細設定オプションについて説明します。ダッシュボードでコネクター設定時に **Advanced Settings** に移動し、以下のパラメータをニーズに合わせて調整してください。

| **項目**                  | **説明**                                                                                          | **推奨値**           |
| ------------------------- | ------------------------------------------------------------------------------------------------ | -------------------- |
| **Connection Pool Size**  | ClickHouseサービスとの接続プールで維持可能な同時接続数を指定します。システムリソース、ネットワークレイテンシ、ワークロードに応じて適切に設定してください。大きすぎるとリソース枯渇、小さすぎるとスループット制限となります。 | `8`                  |
| **Clickhouse Timeout**    | ClickHouseサーバーへの接続確立時にコネクターが待機する最大秒数を指定します。パフォーマンスとリソース利用のバランスを考慮し、ネットワーク環境に応じて最適値を設定してください。 | `15`                 |
| **Start Timeout**         | 自動起動されたリソースが正常状態になるまでの最大待機秒数を指定します。これにより、ClickHouseなどの接続先リソースが完全に稼働準備できるまで処理を進めません。 | `5`                  |
| **Buffer Pool Size**      | EMQXとClickHouse間のエグレス型Sinkでデータフロー管理に割り当てるバッファーワーカープロセス数を指定します。データ送信前の一時保管・処理を担います。イングレスのみのブリッジでは「0」に設定可能です。 | `16`                 |
| **Request TTL**           | バッファに入ったリクエストが有効とみなされる最大秒数を指定します。TTLを超えたリクエストや応答がタイムアウトしたものは期限切れと見なされます。 | `45`                 |
| **Health Check Interval** | コネクターがClickHouse接続のヘルスチェックを自動実行する間隔（秒）を指定します。 | `15`                 |
| **Max Buffer Queue Size** | ClickHouseコネクターの各バッファーワーカーがバッファリング可能な最大バイト数を指定します。システム性能やデータ転送要件に応じて調整してください。 | `256`                |
| **Max Batch Size**        | EMQXからClickHouseへ一度に転送可能なデータバッチの最大サイズを指定します。`1`に設定すると、データはバッチ化せず個別に送信されます。 | `1`                  |
| **Query Mode**            | メッセージ送信要件に応じて `asynchronous`（非同期）または `synchronous`（同期）モードを選択します。非同期モードではClickHouseへの書き込みがMQTTパブリッシュ処理をブロックしませんが、クライアントがClickHouse到着前にメッセージを受信する可能性があります。 | `Async`              |
| **Inflight Window**       | コネクターがClickHouseと通信中に同時に存在可能な未応答クエリ（in-flight query）の最大数を制御します。**Query Mode** が `async` の場合、同一MQTTクライアントのメッセージを厳密に順序処理したい場合はこの値を1に設定してください。 | `100`                |

## 参考情報

以下のリンクからさらに詳しく学べます：

**ブログ**：

- [EMQX + ClickHouseによるIoTデータ収集と分析の実装](https://www.emqx.com/en/blog/emqx-and-clickhouse-for-iot-data-access-and-analysis)
- [MQTTからClickHouseへの統合：リアルタイムIoTデータ分析の推進](https://www.emqx.com/en/blog/mqtt-to-clickhouse-integration)
