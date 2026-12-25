---
description: "個々の MQTT ペイロードを Couchbase にドキュメントとして保存し、クエリします。"
---

# MQTT データを Couchbase に送信する

個々の MQTT ペイロードを Couchbase にドキュメントとして保存し、クエリします。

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

テストクラスターがまだ存在せず、EMQX がローカルホストで稼働している場合は、一時的な Couchbase Server コンテナを起動します。このコマンドの Web Console と Query Service のポートは localhost にバインドされます。

```bash
docker run -d --name docs-couchbase -p 127.0.0.1:8091:8091 -p 127.0.0.1:8093:8093 couchbase/server:enterprise-7.2.0
```

ブラウザーで `http://localhost:8091` を開きます。**Setup New Cluster** を選択し、クラスター名と管理者の認証情報を入力して、利用規約に同意し、**Finish with Defaults** を選択します。Data、Query、Index の各サービスが有効であることを確認します。EMQX が別のコンテナで稼働している場合は、共有ネットワークと EMQX からアクセス可能な Query Service のアドレスを使用してください。

Couchbase Web Console で **Buckets** → **Add Bucket** を開き、`emqx_data` を作成します。そのバケットの `_default` スコープと `_default` コレクションを使用します。検証用クエリでドキュメントを検索できるよう、Query workbench でプライマリインデックスを作成します。

```sql
CREATE PRIMARY INDEX ON default:emqx_data._default._default;
```

このコレクションへの書き込みとクエリが許可されている認証情報を使用します。この例ではすべての手順でバケット名を `emqx_data` にする必要があります。

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターを作成する

1. EMQX ダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **Couchbase** を選択し、コネクター名を `docs_couchbase` に設定します。
3. 接続設定を行います。

   | フィールド | このタスクで使用する値 |
   | --- | --- |
   | Server Host | Couchbase Query Service のアドレス。ローカルテストの例：`127.0.0.1:8093` |
   | Username / Password | 対象バケットへのアクセス権限を持つ認証情報 |

4. **Test Connectivity** をクリックします。テストに失敗した場合は、[接続テストの失敗をトラブルシューティングする](connector.md#troubleshoot-a-failed-connection-test)の手順に従って再試行します。
5. テストに成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールと Sink を作成する

1. **Integration -> Rules -> Create** に移動し、ルール ID に `docs_couchbase_send` を指定します。
2. 次のルール SQL を入力します。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

3. **Add Action** をクリックし、**Couchbase** を選択して新しいアクション（Sink）を作成します。名前を `docs_couchbase_sink` に設定し、先ほど作成したコネクターを選択します。
4. **SQL Template** に以下の INSERT 文を設定します。`${.id}` は MQTT メッセージ ID、`${.payload}` はペイロードです。バケットとクエリ対象はどちらも `emqx_data` です。

   ```sql
   insert into emqx_data (key, value) values (${.id}, ${.payload})
   ```

5. Sink を作成してルールを保存します。ルールの Action Outputs に Sink が表示されている必要があります。基本的な書き込みが成功するまで、オプションのフォールバック設定やチューニング設定は変更しないでください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュして検証する

MQTT クライアントのマシンから次を実行します。`MQTT_HOST` にアクセス可能なブローカーのアドレスを設定し、必要に応じてリスナーの認証や TLS のオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-couchbase-001 -t t/test -m 'docs-couchbase-001'
```

Couchbase Query workbench で次を実行します。

```sql
SELECT META(d).id, d FROM emqx_data._default._default AS d LIMIT 20;
```

ドキュメントの値 `docs-couchbase-001` を探します。結果が見つからない場合の診断を始める前に、インデックスの更新が反映されるまで待ってください。キーとして使用されるメッセージ ID は EMQX によって生成されます。

テストを繰り返すときは異なるサンプルマーカーやテスト値を使用し、以前の結果を新しい書き込みと誤認しないようにしてください。EMQX のルールと Sink の統計は障害箇所の特定に役立ちますが、完了は対象システムでの結果によって確認します。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQX ノードからの到達性をテストした後、エンドポイント、認証情報、TLS 証明書、必要なドライバーやクライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュがこのブローカーに到達したこと、ルールが有効であること、トピックフィルターとネームスペースがこのクライアントを対象としていることを確認します。 |
| ルールがマッチするが書き込みが失敗する | Sink のエラーを確認し、SQL で選択したフィールドとテンプレート変数、対象オブジェクト名、フィールド型、アカウント権限を照合します。 |
| 対象システム固有の確認 | インデックス、INSERT 文、クエリのバケット名が `emqx_data` であることを確認し、クエリ用インデックスの更新が反映されるまで待ちます。 |

<a id="clean-up"></a>

## クリーンアップ

テストパブリッシャーを停止します。テストルールが不要になったら無効化します。Sink を削除する前に保留中のリクエストと配信結果を確認し、他のアクションや Source が使用していない場合に限りコネクターを削除します。対象システムのレコードやオブジェクトは、このテスト用に作成され、不要になった場合に限り削除してください。ルールを削除しても対象システムに書き込み済みのデータは削除されません。

<a id="options-and-behavior"></a>

## 設定オプションと動作

確認応答の境界、リトライ、重複、バッファ、およびフォールバック動作については、[配信と障害処理](delivery.md) を参照してください。サンプルの成功を配信保証と見なさず、計測した要件に基づいて本番設定を選択してください。

<a id="tune-connector-settings"></a>

### コネクター設定のチューニング

コネクターの **Advanced Settings** で、ワークロードに合わせて以下のパラメーターを調整します。

| 設定 | 制御する内容 |
| --- | --- |
| **HTTP Pipelining** | 接続が応答を待たずに送信できるリクエスト数。`1` に設定すると、各応答を待ってから次のリクエストを送信します。 |
| **Connection Pool Size** | EMQX ノードごとの接続数。[接続プールのサイズ設定](connector.md#size-a-connection-pool)を参照してください。 |
| **Connect Timeout** | Couchbase への接続確立時の待機時間。 |
| **Start Timeout** | コネクターの作成時にリソースが正常になるまで待機する時間。 |
| **Health Check Interval** | EMQX が接続を確認する間隔。 |

暗号化された接続には、Couchbase 環境が提供する TLS 対応の Query Service エンドポイントを使用します。[アウトバウンド TLS の設定](connector.md#configure-outbound-tls)を参照してください。
