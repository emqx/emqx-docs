---
description: "MQTT の JSON ペイロードを Elasticsearch インデックスに書き込みます。識別可能な 2 件のメッセージをパブリッシュし、インデックスを検索して内容を比較し、配信を確認します。"
---

# MQTT データを Elasticsearch に送信する

MQTT の JSON ペイロードを Elasticsearch インデックスに書き込みます。識別可能な 2 件のメッセージをパブリッシュし、インデックスを検索して内容を比較し、配信を確認します。

**検証済みの環境:** macOS ARM64 の Docker ホスト上の EMQX Enterprise 6.3.1、Elasticsearch 8.17.5、MQTTX CLI 1.13.0。コネクター、Sink、ルールは Dashboard で作成しました。アプリケーションアカウントで 2 件のドキュメントを読み取り、ペイロードとミリ秒単位のタイムスタンプが一致しました。

<a id="before-you-begin"></a>

## 前提条件

Linux コンテナを実行する Docker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、EMQX Dashboard へのアクセスが必要です。このチュートリアルでは、一時的なローカルテスト環境で EMQX Enterprise 6.3.1 と Elasticsearch 8.17.5 を使用します。

共有 Docker ネットワーク `emqx-integration-network` 上で EMQX コンテナ `emqx-integration` がすでに稼働している場合は、このテスト環境を再利用します。それ以外の場合は、HTTP チュートリアルの[共有テスト環境の準備](data-bridge-webhook.md#before-you-begin)を完了してから、このページに戻ってください。HTTP 受信サービスの起動や HTTP データ統合の作成は不要です。[RabbitMQ](data-bridge-rabbitmq-receive.md) のチュートリアルで使用した環境も再利用できます。

このテスト環境では Elasticsearch のホストポートを公開しません。EMQX は共有 Docker ネットワーク経由でアクセスします。認証は有効のままにし、TLS を使用しない HTTP はこの一時的なテスト環境内でのみ使用します。別の環境では、すべての EMQX ノードからアクセス可能なアドレス、認証情報、必要な TLS 設定を使用してください。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 転送先を準備する

手元のコンピューターで以下を実行します。

```bash
docker run -d --name docs-di-elasticsearch --network emqx-integration-network --network-alias elasticsearch -m 2g -e discovery.type=single-node -e xpack.security.enabled=true -e xpack.security.http.ssl.enabled=false -e ELASTIC_PASSWORD=emqx-root-local-demo -e 'ES_JAVA_OPTS=-Xms512m -Xmx512m' docker.elastic.co/elasticsearch/elasticsearch:8.17.5
docker exec docs-di-elasticsearch curl -fsS -u elastic:emqx-root-local-demo http://127.0.0.1:9200/
```

`version.number` を含む JSON が返されるまで 2 つ目のコマンドを繰り返します。以下の公開パスワードはこのテスト環境用のサンプルです。管理者アカウントはインデックスとアプリケーションアカウントの準備にのみ使用してください。

明示的なマッピングを指定して `device_data` を作成します。手元のコンピューターで以下のブロック全体を実行します。

```bash
docker exec -i docs-di-elasticsearch curl -fsS -u elastic:emqx-root-local-demo -X PUT http://127.0.0.1:9200/device_data -H 'Content-Type: application/json' --data-binary @- <<'JSON'
{
  "mappings": {
    "properties": {
      "ts": {"type": "date", "format": "epoch_millis"},
      "clientid": {"type": "keyword"},
      "payload": {
        "properties": {
          "event_id": {"type": "keyword"},
          "temp": {"type": "double"},
          "humidity": {"type": "double"}
        }
      }
    }
  }
}
JSON
```

レスポンスには `"acknowledged":true` が含まれるはずです。このマッピングはアプリケーションアカウントにインデックススキーマの変更を許可せずに、サンプルのフィールドを受け入れます。

コネクターと確認用クエリに使用するロールとユーザーを作成します。

```bash
docker exec -i docs-di-elasticsearch curl -fsS -u elastic:emqx-root-local-demo -X PUT http://127.0.0.1:9200/_security/role/docs_di_writer -H 'Content-Type: application/json' --data-binary @- <<'JSON'
{"cluster":["monitor"],"indices":[{"names":["device_data"],"privileges":["create_doc","read"]}]}
JSON
docker exec -i docs-di-elasticsearch curl -fsS -u elastic:emqx-root-local-demo -X POST http://127.0.0.1:9200/_security/user/emqx -H 'Content-Type: application/json' --data-binary @- <<'JSON'
{"password":"emqx-local-demo","roles":["docs_di_writer"]}
JSON
```

`emqx` は `device_data` 内のドキュメントの作成と読み取り、およびクラスターの監視情報の読み取りのみを実行できます。マッピングの変更、ドキュメントの削除、ユーザーの管理はできません。同じ名前のリソースがすでに存在する環境では、作成手順を再実行しないでください。

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターを作成する

1. **Integration -> Connectors** を開きます。一覧が空の場合は **Elasticsearch** を選択します。それ以外の場合は **Create -> Elasticsearch -> Next** を選択し、以下のように設定します。

   | 設定 | 値 |
   | --- | --- |
   | Connector Name | `docs_elasticsearch` |
   | Server | `elasticsearch:9200` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |
   | TLS | このローカルテスト環境では無効 |

   ホストとポートを入力します。`http://` プレフィックスは付けないでください。ここで `127.0.0.1` を使用すると Elasticsearch ではなく EMQX コンテナを指します。

2. **Test Connectivity** を選択し、続いて **Create** を選択します。成功ダイアログで **Back to Connector List** を選択し、コネクターが接続済みであることを確認します。認証情報、ドキュメントの権限、実際の書き込みは以下の転送先へのクエリによって別途確認します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールと Sink を作成する

1. **Integration -> Rules -> Create** を開き、**ID** を `docs_elasticsearch_send` に設定して SQL を以下に置き換えます。

   ```sql
   SELECT clientid, timestamp AS ts, payload
   FROM "docs/elasticsearch"
   ```

2. **Add Action** を選択し、**Type of Action** を **Elasticsearch**、**Action** は **Create Action** のままにします。Sink 名を `docs_elasticsearch_sink` とし、**Connectors** で `docs_elasticsearch` を選択して、以下のように設定します。

   | 設定 | 値 |
   | --- | --- |
   | Action | **Create** |
   | Index Name | `device_data` |
   | Document ID | Elasticsearch が ID を生成するように空欄のままにする |
   | Document Template | 以下のテンプレート |
   | Overwrite Document | 作成のみを行うこの手順では無効 |

   ```text
   {
     "clientid": "${clientid}",
     "ts": ${ts},
     "payload": ${payload}
   }
   ```

   その他のフィールドは変更しません。アクションフォームで **Create** を選択し、**Action Outputs** に Sink が表示されていることを確認してから、ルールのメインページで **Save** を選択します。Sink の作成だけではルールは保存されません。

   引用符で囲まれていない `${payload}` は JSON オブジェクトを挿入します。引用符で囲むと値が文字列に変わります。`ts` はミリ秒単位の MQTT メッセージのタイムスタンプであり、インデックスの `epoch_millis` マッピングに対応します。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュと確認

1. 手元のコンピューターで以下を実行します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-elasticsearch-pub -t docs/elasticsearch -m '{"event_id":"elasticsearch-001","temp":21.5,"humidity":41}'
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-elasticsearch-pub -t docs/elasticsearch -m '{"event_id":"elasticsearch-002","temp":22.5,"humidity":42}'
   ```

2. アプリケーションアカウントでクエリします。

   ```bash
   docker exec -i docs-di-elasticsearch curl -fsS -u emqx:emqx-local-demo 'http://127.0.0.1:9200/device_data/_search?pretty' -H 'Content-Type: application/json' --data-binary @- <<'JSON'
   {
     "query": {"terms": {"payload.event_id": ["elasticsearch-001", "elasticsearch-002"]}},
     "sort": [{"ts": "asc"}]
   }
   JSON
   ```

   `hits.total.value` が `2` であることを確認します。2 つの `_source` オブジェクトに対応するイベント ID と温度が含まれ、`clientid` が `docs-elasticsearch-pub`、`ts` が直近のミリ秒単位のタイムスタンプである必要があります。書き込みが成功してもインデックスがリフレッシュされるまでは検索結果に反映されない場合があります。必要に応じて数秒待ってからクエリを再実行してください。

   テストを繰り返す場合は新しいイベント ID を使用してください。自動生成のドキュメント ID を使用する場合、同じイベントを再送すると別のドキュメントが作成されます。Dashboard のカウンターは失敗箇所の特定に役立ちます。完了したことは転送先で一致するドキュメントによって確認してください。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | 共有ネットワーク、`elasticsearch:9200`、サーバーの準備状態、TLS 設定を確認します。URL スキームを付けずにホストとポートを使用してください。 |
| ルールがマッチしない | 対象のブローカーで `docs/elasticsearch` にパブリッシュし、ルールが有効になっていることを確認します。 |
| 書き込みで `401` または `403` が返される | アプリケーションのユーザー名とパスワード、および `device_data` に対する `create_doc` 権限を確認します。Document ID を設定する場合は、作成専用の動作を維持するため上書きを無効にしてください。 |
| 書き込みでマッピングエラーが返される | JSON フィールドや数値型を明示的なマッピングと比較します。サンプルアカウントはフィールドの追加やマッピングの変更ができません。例を拡張する場合は管理者アカウントで意図的にマッピングを更新してください。 |
| ルールにはマッチするが検索結果が空 | Sink のエラー、インデックス名、サンプル ID、リフレッシュの遅延を確認します。数秒待ってからクエリを再実行します。 |

原因を修正した後、新しいイベント ID でパブリッシュし、インデックスで確認してください。

<a id="clean-up"></a>

## クリーンアップ

`docs_elasticsearch_send` を無効にして未処理の書き込みを確認し、ルールと `docs_elasticsearch_sink` を削除します。他のアクションが使用していない場合にのみ `docs_elasticsearch` を削除します。

上記の一時的な Elasticsearch コンテナを作成し、そのデータが不要になった場合は以下を実行します。

```bash
docker rm -f -v docs-di-elasticsearch
```

これによりコンテナとともにテスト用のインデックス、ユーザー、ロールが削除されます。共有の Elasticsearch 環境では、テスト用レコードとリソースのみを削除するよう管理者に依頼してください。次のチュートリアルに進む場合は `emqx-integration` と `emqx-integration-network` を保持します。すべてのテストが終了したら[HTTP テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)を実施してください。

<a id="options-and-behavior"></a>

## 設定オプションと動作

**Create** はドキュメントを挿入します。**Update** と **Delete** には Document ID とそれぞれ異なるアカウント権限が必要です。Create で ID を明示的に指定する場合、上書き設定によって既存のドキュメントを置き換えられるかどうかが決まります。作成専用アカウントでは上書きを無効にします。その場合、同じ ID を再使用すると競合が発生します。**Upsert** が有効な場合、対象 ID が存在しないときに Update がドキュメントを作成します。

**Index Name** にはインデックスまたはインデックスのエイリアスを指定できます。**Index Name**、**Document ID**、**Document Template** はプレースホルダーに対応しています。ドキュメントテンプレートの展開結果は JSON オブジェクトである必要があります。カスタムの **Routing** を設定した場合、そのドキュメントを更新または削除する際は同じルーティング値を指定します。

EMQX 6.3.3 では **Max Retries** のデフォルト値は `2` です。1 回のアクションクエリ内で失敗した HTTP リクエストのリトライを制御します。アクションのバッファーでも復旧可能なエラーを独立して再試行できます。確認応答の範囲、リトライの動作、バッファリング、フォールバックアクションについては[配信と障害処理](delivery.md)を参照してください。
