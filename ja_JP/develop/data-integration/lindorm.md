---
description: "MySQL 互換エンドポイントを使用して MQTT デバイスの測定値を Lindorm の demo_sensor テーブルに送信します。"
---

# MQTT データを Lindorm に送信する

MySQL 互換エンドポイントを使用して MQTT デバイスの測定値を Lindorm の `demo_sensor` テーブルに送信します。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして、対象システムで確認します。

<a id="before-you-begin"></a>

## 前提条件

- 稼働中の EMQX Enterprise と、コネクター、ルール、およびアクション（Sink）を作成できるダッシュボードアカウント。
- **すべての EMQX ノード**から対象システムにネットワークアクセスできること。ポート、認証、TLS の要件を満たしてください。`127.0.0.1` は現在のプロセスまたはコンテナを指します。異なるコンテナにアクセスできるのは、同じネットワークネームスペースを共有している場合のみです。
- MQTTX CLI などの MQTT クライアントと、以下で使用するトピックへのパブリッシュ権限。CLI の例ではポート `1883` のローカルの平文リスナーを使用します。ブローカーに合わせてホスト、ポート、認証、TLS のオプションを変更してください。
- 専用のテスト用システム、または既存のシステムにテストデータを追加する権限。管理者アカウントでデータベースオブジェクトを作成してから、コネクターにはアプリケーションアカウントを使用してください。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 対象システムを準備する

SQL エンドポイントを有効にした Lindorm インスタンスを使用します。インスタンスのアクセスホワイトリストに各 EMQX ノードを追加します。アクセス可能な Alibaba Cloud VPC では内部エンドポイントを使用してください。パブリックエンドポイントは、その経路でアクセスするように設定している場合に限り使用してください。

SQL クライアントでデータベース `emqx_data` を作成して選択し、次を作成します。

```sql
CREATE TABLE demo_sensor (
  device_id VARCHAR(255) COMMENT 'TAG',
  time BIGINT,
  msg VARCHAR(255),
  PRIMARY KEY (device_id, time)
);
```

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターを作成する

1. EMQX ダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **MySQL** を選択し、コネクター名を `docs_lindorm` に設定します。
3. 接続設定を行います。

   | フィールド | このタスクで使用する値 |
   | --- | --- |
   | Server Host | Lindorm の MySQL 互換 SQL エンドポイントとポート |
   | Database Name | `emqx_data` |
   | Username / Password | Lindorm のデータベースアカウント |

4. **Test Connectivity** をクリックします。テストに失敗した場合は、[接続テストの失敗をトラブルシューティングする](connector.md#troubleshoot-a-failed-connection-test) の手順に従って再試行します。
5. テストに成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールと Sink を作成する

1. **Integration -> Rules -> Create** に移動し、ルール ID に `docs_lindorm_send` を指定します。
2. 次のルール SQL を入力します。

   ```sql
   SELECT clientid AS device_id, timestamp AS time, payload.msg AS msg
   FROM "sensor/#"
   ```

3. **Add Action** をクリックし、**MySQL** を選択して新しいアクション（Sink）を作成します。名前を `docs_lindorm_sink` に設定し、先ほど作成したコネクターを選択します。
4. アクションタイプとして **MySQL** を選択し、次の SQL テンプレートを設定します。ルールの出力名 `device_id`、`time`、`msg` をテンプレートのプレースホルダーと一致させてください。

   ```sql
   INSERT INTO demo_sensor(device_id, time, msg) VALUES (
     ${device_id},
     ${time},
     ${msg}
   )
   ```

5. Sink を作成してルールを保存します。ルールの Action Outputs に Sink が表示されている必要があります。基本的な書き込みが成功するまで、オプションのフォールバック設定やチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュして検証する

MQTT クライアントのマシンから次を実行します。`MQTT_HOST` にアクセス可能なブローカーのアドレスを設定し、必要に応じてリスナーの認証や TLS のオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-lindorm-001 -t sensor/1 -m '{"msg":"docs-lindorm-001"}'
```

データベースクライアントで次を実行します。

```sql
SELECT * FROM demo_sensor WHERE device_id = 'docs-lindorm-001';
```

行の `msg` に `docs-lindorm-001` が含まれていることを確認します。

テストを繰り返すときは異なるサンプルマーカーやテスト値を使用し、以前の結果を新しい書き込みと誤認しないようにしてください。EMQX のルールと Sink の統計は障害箇所の特定に役立ちますが、完了は対象システムでの結果によって確認します。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQX ノードからの到達性をテストし、エンドポイント、認証情報、TLS 証明書、必要なドライバーやクライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュがこのブローカーに届いていること、ルールが有効であること、トピックフィルターとネームスペースにこのクライアントが含まれることを確認します。 |
| ルールはマッチするが書き込みに失敗する | Sink のエラーを調べ、選択した SQL フィールドとテンプレート変数、対象オブジェクト名、フィールド型、およびアカウントの権限を比較します。 |
| Lindorm 固有の確認 | Lindorm のアクセスホワイトリストに各 EMQX ノードが含まれること、MySQL 互換 SQL エンドポイントを使用していることを確認します。 |

<a id="clean-up"></a>

## クリーンアップ

テストパブリッシャーを停止します。テストルールが不要になったら無効化します。Sink を削除する前に保留中のリクエストと配信結果を確認し、他のアクションや Source が使用していない場合に限りコネクターを削除します。対象システムのレコードやオブジェクトは、このテスト用に作成され、不要になった場合に限り削除してください。ルールを削除しても対象システムに書き込み済みのデータは削除されません。

<a id="options-and-behavior"></a>

## オプションと動作

コネクターとアクションの両方で **MySQL** を選択します。Lindorm には MySQL 互換 SQL エンドポイントを介してアクセスします。Lindorm の実際のエンドポイントポート、データベース、認証情報を使用してください。サンプルルートは `sensor/#` に限定されているため、無関係な MQTT トラフィックはこのテーブルに書き込まれません。

確認応答の境界、リトライ、重複、バッファ、およびフォールバック動作については、[配信と障害処理](delivery.md) を参照してください。サンプルの成功を配信保証と見なさず、計測した要件に基づいて本番設定を選択してください。

ルール値が欠落している場合に SQL の `NULL` として書き込むには **Undefined Vars as Null** を使用します。このオプションを無効にすると、欠落している値が文字列 `undefined` として書き込まれる可能性があります。対象カラムがその結果を受け入れられることを確認してください。
