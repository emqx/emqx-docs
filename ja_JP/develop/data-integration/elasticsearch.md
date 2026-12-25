---
description: "MQTTのJSONペイロードをElasticsearchインデックスに書き込みます。識別可能なメッセージを2つパブリッシュし、インデックスを検索して内容を比較し、配信を確認します。"
---

# MQTTデータをElasticsearchに送信する

MQTTのJSONペイロードをElasticsearchインデックスに書き込みます。識別可能なメッセージを2つパブリッシュし、インデックスを検索して内容を比較し、配信を確認します。

**テスト環境:** EMQX Enterprise 6.3.1、Elasticsearch 8.17.5、MQTTX CLI 1.13.0をmacOS ARM64のDockerホスト上で使用しました。コネクター、シンク、ルールはダッシュボードで作成しました。アプリケーションアカウントで2つのドキュメントを読み戻し、ペイロードとミリ秒単位のタイムスタンプが一致しました。

## はじめる前に

Linuxコンテナを実行できるDocker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、およびEMQXダッシュボードへのアクセスが必要です。このチュートリアルでは、使い捨てのローカルテスト環境としてEMQX Enterprise 6.3.1とElasticsearch 8.17.5を使用します。

共有Dockerネットワーク `emqx-integration-network` が既に存在し、EMQXコンテナ `emqx-integration` がその上で稼働している場合は、この共有テスト環境を再利用してください。そうでない場合は、HTTPチュートリアルの[共有テスト環境のセットアップ](data-bridge-webhook.md#before-you-begin)に従い、その後ここに戻ってください。HTTPレシーバーを起動したりHTTPインテグレーションを作成したりする必要はありません。また、同じ環境を使って[RabbitMQ](data-bridge-rabbitmq-receive.md)から続けることも可能です。

このテスト環境のElasticsearchはホストポートを公開していません。EMQXは共有Dockerネットワーク経由でアクセスします。認証は有効のままで、HTTPはTLSなしでこの使い捨てテスト環境内のみで使用します。別のデプロイメントでは、すべてのEMQXノードから到達可能なアドレス、認証情報、および必要なTLS設定を使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

ご自身のコンピューターで以下を実行してください。

```bash
docker run -d --name docs-di-elasticsearch --network emqx-integration-network --network-alias elasticsearch -m 2g -e discovery.type=single-node -e xpack.security.enabled=true -e xpack.security.http.ssl.enabled=false -e ELASTIC_PASSWORD=emqx-root-local-demo -e 'ES_JAVA_OPTS=-Xms512m -Xmx512m' docker.elastic.co/elasticsearch/elasticsearch:8.17.5
docker exec docs-di-elasticsearch curl -fsS -u elastic:emqx-root-local-demo http://127.0.0.1:9200/
```

2つ目のコマンドを、`version.number`を含むJSONが返るまで繰り返してください。以下のパスワードはこのテスト環境の例です。インデックスとアプリケーションアカウントの準備には管理者のみを使用してください。

明示的なマッピングで `device_data` を作成します。以下のブロックをコンピューターで実行してください。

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

レスポンスに `"acknowledged":true` が含まれていることを確認してください。このマッピングはサンプルフィールドを受け入れ、アプリケーションアカウントがインデックススキーマを変更することを許可しません。

コネクターと検証クエリ用のロールとユーザーを作成します。

```bash
docker exec -i docs-di-elasticsearch curl -fsS -u elastic:emqx-root-local-demo -X PUT http://127.0.0.1:9200/_security/role/docs_di_writer -H 'Content-Type: application/json' --data-binary @- <<'JSON'
{"cluster":["monitor"],"indices":[{"names":["device_data"],"privileges":["create_doc","read"]}]}
JSON
docker exec -i docs-di-elasticsearch curl -fsS -u elastic:emqx-root-local-demo -X POST http://127.0.0.1:9200/_security/user/emqx -H 'Content-Type: application/json' --data-binary @- <<'JSON'
{"password":"emqx-local-demo","roles":["docs_di_writer"]}
JSON
```

`emqx` ユーザーは `device_data` に対してドキュメントの作成と読み取り、およびクラスター監視情報の読み取りのみ可能です。マッピングの変更、ドキュメントの削除、ユーザー管理はできません。既存のリソースに対してこれらの作成手順を繰り返さないでください。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. **Integration -> Connectors** を開きます。空のリストの場合は **Elasticsearch** を選択します。そうでない場合は **Create -> Elasticsearch -> Next** を選択し、以下を設定します。

   | 設定項目 | 値 |
   | --- | --- |
   | Connector Name | `docs_elasticsearch` |
   | Server | `elasticsearch:9200` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |
   | TLS | このローカルテスト環境では無効 |

   ホストとポートを `http://` プレフィックスなしで入力してください。ここで `127.0.0.1` を指定するとEMQXコンテナ自身を指し、Elasticsearchには接続できません。

2. **Test Connectivity** を選択し、次に **Create** を選択します。成功ダイアログで **Back to Connector List** を選び、コネクターが接続されていることを確認してください。以下の宛先クエリは資格情報、ドキュメント権限、実際の書き込みを個別にチェックします。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create** を開き、**ID** に `docs_elasticsearch_send` を設定し、SQLを以下に置き換えます。

   ```sql
   SELECT clientid, timestamp AS ts, payload
   FROM "docs/elasticsearch"
   ```

2. **Add Action** を選択し、**Type of Action** を **Elasticsearch** に設定、**Action** は **Create Action** のままにします。シンク名を `docs_elasticsearch_sink` とし、**Connectors** で `docs_elasticsearch` を選択、以下を設定します。

   | 設定項目 | 値 |
   | --- | --- |
   | Action | **Create** |
   | Index Name | `device_data` |
   | Document ID | 空欄（ElasticsearchがIDを生成） |
   | Document Template | 以下のテンプレート |
   | Overwrite Document | 無効（作成専用タスクのため） |

   ```text
   {
     "clientid": "${clientid}",
     "ts": ${ts},
     "payload": ${payload}
   }
   ```

   他のフィールドは変更せずに残します。アクションフォームで **Create** を選択し、シンクが **Action Outputs** に表示されることを確認してから、メインのルールページで **Save** を選択してください。シンクを作成しただけではルールは保存されません。

   クォートされていない `${payload}` はJSONオブジェクトを挿入します。引用符で囲むと文字列に変わってしまいます。`ts` はMQTTメッセージのミリ秒単位タイムスタンプで、インデックスの `epoch_millis` マッピングと一致します。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

1. ご自身のコンピューターで以下を実行します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-elasticsearch-pub -t docs/elasticsearch -m '{"event_id":"elasticsearch-001","temp":21.5,"humidity":41}'
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-elasticsearch-pub -t docs/elasticsearch -m '{"event_id":"elasticsearch-002","temp":22.5,"humidity":42}'
   ```

2. アプリケーションアカウントでクエリを実行します。

   ```bash
   docker exec -i docs-di-elasticsearch curl -fsS -u emqx:emqx-local-demo 'http://127.0.0.1:9200/device_data/_search?pretty' -H 'Content-Type: application/json' --data-binary @- <<'JSON'
   {
     "query": {"terms": {"payload.event_id": ["elasticsearch-001", "elasticsearch-002"]}},
     "sort": [{"ts": "asc"}]
   }
   JSON
   ```

   `hits.total.value` が `2` であることを確認してください。2つの `_source` オブジェクトは一致するイベントIDと温度を含み、`clientid` は `docs-elasticsearch-pub`、`ts` は最近のミリ秒単位タイムスタンプである必要があります。検索の可視性はインデックスのリフレッシュまで遅れる場合があるため、必要に応じて数秒待ってからクエリを繰り返してください。

   テストを繰り返す場合は新しいイベントIDを使用してください。生成されたドキュメントIDでは、同じイベントを再送信すると別のドキュメントが作成されます。ダッシュボードのカウンターは失敗箇所の特定に役立ちますが、宛先ドキュメントの一致が完了の確認となります。

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | 共有ネットワーク、`elasticsearch:9200`、サーバーの準備状況、TLS設定を確認してください。URLスキームなしのホストとポートを使用してください。 |
| ルールがマッチしない | このブローカーの `docs/elasticsearch` にパブリッシュし、ルールが有効か確認してください。 |
| 書き込みが `401` または `403` を返す | アプリケーションのユーザー名/パスワードと `device_data` に対する `create_doc` 権限を確認してください。Document IDを設定する場合は、作成専用動作のために上書きを無効にしてください。 |
| 書き込みがマッピングエラーを返す | JSONフィールドと数値型が明示的なマッピングと一致しているか確認してください。サンプルアカウントはフィールド追加やマッピング変更ができません。例を拡張する場合は管理者がマッピングを意図的に更新してください。 |
| ルールはマッチするが検索結果が空 | シンクのエラー、インデックス名、サンプルID、リフレッシュ遅延を確認してください。数秒後に再度クエリを実行してください。 |

原因を修正したら、新しいイベントIDをパブリッシュしてインデックスで確認してください。

## クリーンアップ

`docs_elasticsearch_send` を無効にし、保留中の書き込みを確認してからルールと `docs_elasticsearch_sink` を削除してください。ほかのアクションで使用されていなければ `docs_elasticsearch` も削除して構いません。

上記で作成した使い捨てElasticsearchコンテナとそのデータが不要な場合は、以下を実行してください。

```bash
docker rm -f -v docs-di-elasticsearch
```

これによりテスト用インデックス、ユーザー、ロールがコンテナとともに削除されます。共有Elasticsearchデプロイメントの場合は、管理者にテスト用レコードとリソースのみの削除を依頼してください。次のチュートリアルのために `emqx-integration` と `emqx-integration-network` は残してください。共有テスト環境全体の終了時にはHTTPチュートリアルの[共有テスト環境のクリーンアップ](data-bridge-webhook.md#clean-up)を参照してください。

## オプションと動作

**Create** はドキュメントを挿入します。**Update** と **Delete** はDocument IDと異なるアカウント権限が必要です。明示的なIDでCreateする場合、上書き設定は既存ドキュメントの置換可否を決定します。作成専用アカウントでは上書きを無効にし、同じIDの繰り返しは競合を引き起こします。**Upsert** を有効にすると、Updateは対象IDが存在しない場合にドキュメントを作成します。

**Index Name** はインデックス名またはインデックスエイリアスを受け入れます。**Index Name**、**Document ID**、**Document Template** はプレースホルダーをサポートします。ドキュメントテンプレートはJSONオブジェクトにレンダリングされる必要があります。カスタムの**Routing**を設定した場合は、更新や削除時にも同じルーティング値を使用してください。

EMQX 6.3.3では、**Max Retries** のデフォルトは `2` で、単一アクションクエリ内の失敗したHTTPリクエストの再試行回数を制御します。アクションバッファは回復可能なエラーを独立して再試行できます。[配信と障害処理](delivery.md)ではアック境界、再試行動作、バッファリング、フォールバックアクションについて説明しています。
