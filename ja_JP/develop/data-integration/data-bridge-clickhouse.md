# ClickHouseへのMQTTデータ取り込み

[ClickHouse](https://clickhouse.com/) は、高性能なカラム指向のSQLデータベース管理システム（DBMS）であり、オンライン分析処理（OLAP）に優れています。大量データの処理と分析を低レイテンシで実現し、優れたクエリ性能、柔軟なデータモデル、スケーラブルな分散アーキテクチャを備えているため、さまざまなデータ分析シナリオに適しています。EMQXはClickHouseとの統合をサポートしており、MQTTのメッセージおよびイベントデータをClickHouseに取り込み、さらなる分析や処理を可能にします。

## 動作概要

ClickHouseとのデータ統合は、EMQXに標準搭載された機能であり、MQTTのリアルタイムデータ取得・送信機能とClickHouseの強力なデータ処理機能を組み合わせます。組み込みの[ルールエンジン](https://docs.emqx.com/en/enterprise/v5.1/data-integration/rules.html)コンポーネントにより、EMQXからClickHouseへのデータ取り込みを簡素化し、複雑なコーディングを不要にします。

以下の図は、EMQXとClickHouse間の典型的なデータ統合アーキテクチャを示しています。

<img src="./assets/clickhouse_architecture.png" alt="clickhouse_architecture" style="zoom:67%;" />

MQTTデータのClickHouseへの取り込みは以下のように動作します：

1. **メッセージのパブリッシュと受信**：産業用IoTデバイスはMQTTプロトコルを介してEMQXに正常に接続し、機械、センサー、製品ラインの稼働状態、計測値、またはトリガーイベントに基づくリアルタイムのMQTTデータをEMQXにパブリッシュします。EMQXはこれらのメッセージを受信すると、ルールエンジン内でマッチング処理を開始します。  
2. **メッセージデータの処理**：メッセージが到着すると、ルールエンジンを通過し、EMQXで定義されたルールにより処理されます。ルールは事前に定義された条件に基づき、ClickHouseにルーティングすべきメッセージを判別します。ペイロード変換が指定されている場合は、データフォーマットの変換、特定情報のフィルタリング、追加コンテキストによるペイロードの拡充などが適用されます。
3. **ClickHouseへのデータ取り込み**：ルールエンジンがClickHouseへの保存対象メッセージを特定すると、メッセージをClickHouseに転送するアクションがトリガーされます。処理済みデータはClickHouseデータベースのコレクションにシームレスに書き込まれます。
4. **データの保存と活用**：データがClickHouseに保存されることで、企業はそのクエリ機能を活用し、さまざまなユースケースに利用できます。たとえば、物流やサプライチェーン管理分野では、GPSトラッカー、温度センサー、在庫管理システムなどのIoTデバイスからのデータをリアルタイムで監視・分析し、追跡、ルート最適化、需要予測、効率的な在庫管理に役立てることが可能です。

## 特長と利点

ClickHouseとのデータ統合は、効率的なデータ送信、保存、活用を実現するために以下の機能と利点を提供します：

- **リアルタイムデータストリーミング**：EMQXはリアルタイムデータストリーム処理に特化しており、ソースシステムからClickHouseへの効率的かつ信頼性の高いデータ送信を保証します。即時の洞察とアクションが必要なユースケースに最適です。
- **高性能かつスケーラブル**：EMQXの分散アーキテクチャとClickHouseのカラム型ストレージ形式により、データ量の増加に応じてシームレスにスケール可能です。大規模データセットでも一貫した性能と応答性を維持します。
- **柔軟なデータ変換**：EMQXは強力なSQLベースのルールエンジンを提供し、ClickHouseに保存する前にデータの前処理が可能です。フィルタリング、ルーティング、集約、拡充など多様なデータ変換機能により、ニーズに応じたデータ整形を実現します。
- **簡単なデプロイと管理**：EMQXはデータソース設定、前処理ルール、ClickHouse保存設定をユーザーフレンドリーなインターフェースで提供し、データ統合のセットアップと運用を簡素化します。
- **高度な分析機能**：ClickHouseの強力なSQLクエリ言語と複雑な分析関数のサポートにより、IoTデータから価値ある洞察を引き出し、予測分析や異常検知などを実現します。

## はじめる前に

このセクションでは、EMQXダッシュボードでClickHouseデータ統合を作成する前に必要な準備について説明します。

### 前提条件

- EMQXデータ統合の[ルール](./rules.md)に関する知識
- [データ統合](./data-bridges.md)に関する知識
- UNIXターミナルとコマンドの基本知識

### ClickHouseサーバーの起動

このセクションでは、[Docker](https://www.docker.com/)を使ったClickHouseサーバーの起動方法を紹介します。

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

2. 以下のコマンドでClickHouseサーバーを起動します。このコマンドはデータベース名、ポート番号、ユーザー名、パスワードを指定し、カレントディレクトリの`init.sql`ファイルをdockerの初期化ディレクトリにマウントします。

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

DockerでのClickHouseの実行に関する詳細は[dockerhub](https://hub.docker.com/r/clickhouse/clickhouse-server)をご参照ください。

## コネクターの作成

このセクションでは、SinkをClickHouseサーバーに接続するためのコネクター作成方法を説明します。

以下の手順は、EMQXとClickHouseをローカルマシンで実行していることを前提としています。リモートで実行している場合は設定を適宜調整してください。

1. EMQXダッシュボードに入り、左メニューから **Integration** -> **Connectors** をクリックします。
2. ページ右上の **Create** をクリックします。
3. **Create Connector** ページで **ClickHouse** を選択し、**Next** をクリックします。
4. **Configuration** ステップで以下を設定します：
   - **Connector name**：コネクター名を入力します。英数字の組み合わせで、例：`my_clickhouse`
   - **Server URL**：`http://127.0.0.1:18123`
   - **Database Name**：`mqtt_data`
   - **Username**：`emqx`
   - **Password**：`public`
5. 詳細設定（任意）：[Advanced Configurations](#advanced-configurations)を参照してください。
6. **Create**をクリックする前に、**Test Connectivity**を押してClickHouseサーバーへの接続をテストできます。
7. ページ下部の **Create** ボタンをクリックしてコネクター作成を完了します。ポップアップで **Back to Connector List** または **Create Rule** を選択可能です。ルールとSinkの作成については[Create a Rule with ClickHouse Sink](#create-a-rule-with-clickhouse-sink)を参照してください。

## ClickHouse Sinkを用いたルール作成

このセクションでは、DashboardでMQTTのソーストピック `t/#` からのメッセージを処理し、処理結果を設定済みのSink経由でClickHouseに転送するルールの作成方法を説明します。

1. EMQXダッシュボードで左メニューから **Integration** -> **Rules** をクリックします。
2. ページ右上の **Create** をクリックします。
3. ルールIDを入力します。例：`my_rule`
4. SQLエディタに以下のステートメントを入力します。これはトピックパターン `t/#` にマッチするMQTTメッセージを転送します。

   ```sql
   SELECT 
     payload as data,
     now_timestamp() as timestamp
   FROM
     "t/#"
   ```

   ※ 初心者の方は **SQL Examples** と **Enable Test** をクリックしてSQLルールの学習とテストが可能です。

5. + **Add Action** ボタンをクリックし、ルールによりトリガーされるアクションを定義します。このアクションによりEMQXはルールで処理したデータをClickHouseに送信します。
6. **Type of Action** ドロップダウンから `ClickHouse` を選択します。**Action** はデフォルトの `Create Action` のままにします。既存のClickHouse Sinkがあれば選択可能ですが、ここでは新規Sinkを作成します。
7. Sink名を入力します。英数字の組み合わせで入力してください。
8. **Connector** ドロップダウンから先ほど作成した `my_clickhouse` を選択します。新規作成も可能です。設定パラメータは[Create a Connector](#create-a-connector)を参照してください。
9. **Batch Value Separator** 設定は互換性維持のため残っていますが、EMQX 6.0.4以降は無視されます。バッチモードが有効な場合、区切り文字はSQLフォーマットから自動判別されます。
10. **SQL Template** に以下のコマンドを入力します：

    ::: warning 重要なお知らせ

    EMQX 6.0.4以降、Sink作成時にSQLテンプレートを解析し、SQLコンテキストに基づいてプレースホルダー値をエスケープし、サポートされない構文は拒否されます。テンプレートは単一のClickHouse `INSERT` 文で、`VALUES`、`FORMAT Values`、または`FORMAT JSONCompactEachRow`を使用する必要があります。プレースホルダーは値の位置および文字列リテラル内でのみサポートされます。SQLコメント、追加ステートメント、識別子内のプレースホルダーはサポートされません。

    この検証により、以前のバージョンで受け入れられたテンプレートが拒否される場合があります。アップグレード前に互換性のないテンプレートを修正してください。

    :::

    ```sql
    INSERT INTO messages(data, arrived) VALUES ('${data}', ${timestamp})
    ```

    ここで `${data}` と `${timestamp}` はメッセージ内容とタイムスタンプを表し、後述のルール設定で指定します。EMQXは転送前に対応する内容に置き換えます。

    SQLテンプレート内でプレースホルダー変数が未定義の場合、**SQL Template** 上部の **Undefined Vars as Null** スイッチでルールエンジンの挙動を切り替えられます：

    - **無効**（デフォルト）：ルールエンジンは文字列 `undefined` をデータベースに挿入します。
    - **有効**：未定義変数の場合に `NULL` を挿入可能にします。

      ::: tip

      可能な限りこのオプションは有効にしてください。無効化は後方互換性確保のためのみ推奨されます。

      :::

11. **フォールバックアクション（任意）**：メッセージ配信失敗時の信頼性向上のため、1つ以上のフォールバックアクションを定義できます。これらはプライマリSinkがメッセージ処理に失敗した場合にトリガーされます。詳細は[Fallback Actions](./data-bridges.md#fallback-actions)を参照してください。
12. 詳細設定（任意）：[Advanced Configurations](#advanced-configurations)を参照してください。
13. **Create**をクリックする前に、**Test Connectivity** ボタンでClickHouseサーバーへの接続確認が可能です。
14. **Create** ボタンをクリックしてSink設定を完了します。**Create Rule** ページの **Action Outputs** タブに新しいSinkが表示されます。
15. **Create Rule** ページで設定内容を確認し、**Create** ボタンをクリックしてルールを生成します。作成したルールはルール一覧に表示され、**status** は `connected` となります。

これでルールが正常に作成され、**Rule** ページに新しいルールが表示されます。**Actions(Sink)** タブをクリックすると、新しいClickHouse Sinkが確認できます。

また、**Integration** -> **Flow Designer** をクリックするとトポロジーが表示され、トピック `t/#` のメッセージがルール `my_rule` により解析され、ClickHouseに送信・保存されている様子が確認できます。

## ルールのテスト

EMQXダッシュボード内蔵のWebSocketクライアントを使って、ルールが期待通りに動作するかテストできます。

ダッシュボード左メニューの **Diagnose** -> **WebSocket Client** をクリックし、WebSocketクライアントにアクセスします。以下の手順でWebSocketクライアントを設定し、トピック `t/test` にメッセージを送信します：

1. 現在のEMQXインスタンスの接続情報を入力します。ローカルでEMQXを実行している場合、デフォルト値を使用できます（認証設定を変更している場合はユーザー名・パスワードの入力が必要です）。
2. **Connect** をクリックしてクライアントをEMQXに接続します。
3. 下にスクロールしてパブリッシュエリアに以下を入力します：
   - **Topic**：`t/test`
   - **Payload**：`Hello World Clickhouse from EMQX`
   - **QoS**：2
4. **Publish** をクリックしてメッセージを送信します。ClickHouseサーバーのデータベース `mqtt_data` のテーブル `messages` にエントリが挿入されているはずです。以下のコマンドで確認できます：

   ```bash
   curl -u emqx:public -X POST -d "SELECT * FROM mqtt_data.messages" http://localhost:18123
   ```

5. 正常に動作していれば、上記コマンドは以下のような出力を返します（タイムスタンプは異なります）：

   ```
   Hello World Clickhouse from EMQX        2024-01-17 09:40:06
   ```

## 詳細設定

このセクションでは、EMQX ClickHouseコネクターの詳細設定オプションについて説明します。ダッシュボードでコネクターを設定する際、**Advanced Settings** にて以下のパラメータを調整し、要件に合わせて最適化できます。

| **項目**                  | **説明**                                                                                   | **推奨値**           |
| ------------------------- | ------------------------------------------------------------------------------------------ | --------------------- |
| **Connection Pool Size**  | ClickHouseサービスとの接続プールで維持可能な同時接続数を指定します。システムリソース、ネットワークレイテンシ、アプリケーションのワークロードに応じて適切に設定してください。大きすぎるとリソース枯渇、小さすぎるとスループット制限の原因となります。 | `8`                   |
| **Clickhouse Timeout**    | ClickHouseサーバーへの接続確立を試みる最大待機時間（秒）を指定します。システム性能とリソース利用のバランスを考慮し、ネットワーク環境に応じて最適な値を設定してください。 | `15`                  |
| **Start Timeout**         | 自動起動されたリソースが正常状態になるまで待機する最大時間（秒）を指定します。ClickHouseのデータベースインスタンスなど、接続先リソースが完全に稼働し準備完了するまで処理を進めないための設定です。 | `5`                   |
| **Buffer Pool Size**      | EMQXとClickHouse間の送信（egress）型Sinkのデータフロー管理に割り当てるバッファワーカープロセス数を指定します。これらのワーカーはデータ送信前の一時保管と処理を担当します。受信（ingress）専用のブリッジでは「0」に設定可能です。 | `16`                  |
| **Request TTL**           | バッファに入ったリクエストが有効とみなされる最大時間（秒）を指定します。TTLを超えたリクエストや、送信後にClickHouseからの応答やアック（ACK）がタイムリーに得られない場合、そのリクエストは期限切れとみなされます。 | `45`                  |
| **Health Check Interval** | ClickHouseへの接続状態を自動的に監視する間隔（秒）を指定します。 | `15`                  |
| **Max Buffer Queue Size** | ClickHouseコネクターの各バッファワーカーが一時的に保管可能な最大バイト数を指定します。システム性能やデータ転送要件に応じて調整してください。 | `256`                 |
| **Max Batch Size**        | EMQXからClickHouseへ一度に転送可能なデータバッチの最大サイズを指定します。サイズを調整することで転送効率と性能を最適化できます。`1`に設定すると、データはバッチ化せず個別に送信されます。 | `1`                   |
| **Query Mode**            | メッセージ送信の最適化のため、`asynchronous`（非同期）または`synchronous`（同期）モードを選択します。非同期モードではClickHouseへの書き込みがMQTTメッセージのパブリッシュ処理をブロックしませんが、クライアントがClickHouseへの到達前にメッセージを受信する可能性があります。 | `Async`               |
| **Inflight Window**       | 「インフライトクエリ」とは、送信済みだがまだ応答やアック（ACK）を受け取っていないクエリを指します。ConnectorがClickHouseと通信中に同時に存在可能なインフライトクエリの最大数を制御します。<br/>**Query Mode** が `async` の場合、この値は特に重要です。同一MQTTクライアントからのメッセージを厳密な順序で処理したい場合は `1` に設定してください。 | `100`                 |

## 参考情報

以下のリンクもご参照ください：

**ブログ**：

- [EMQX + ClickHouseによるIoTデータ収集と分析の実装](https://www.emqx.com/en/blog/emqx-and-clickhouse-for-iot-data-access-and-analysis)
- [MQTTからClickHouse統合：リアルタイムIoTデータ分析の推進](https://www.emqx.com/en/blog/mqtt-to-clickhouse-integration)
