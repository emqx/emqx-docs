---
description: "MQTTのJSONペイロードをElasticsearchインデックスに書き込みます。識別可能なメッセージを2つパブリッシュし、インデックスを検索して内容を比較し、配信を確認します。"
---

# MQTTデータをElasticsearchに送信する

MQTTのJSONペイロードをElasticsearchインデックスに書き込みます。識別可能なメッセージを2つパブリッシュし、インデックスを検索して内容を比較し、配信を確認します。

**テスト環境:** EMQX Enterprise 6.3.1、Elasticsearch 8.17.5、MQTTX CLI 1.13.0（macOS ARM64 Dockerホスト上）。コネクター、シンク、およびルールはダッシュボードで作成しました。アプリケーションアカウントで2つのドキュメントを読み取り、ペイロードとミリ秒単位のタイムスタンプが一致しました。

## はじめに

Linuxコンテナを実行できるDocker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、およびEMQXダッシュボードへのアクセスが必要です。本チュートリアルでは、使い捨てのローカルラボ環境としてEMQX Enterprise 6.3.1とElasticsearch 8.17.5を使用します。

[HTTPラボセットアップ](data-bridge-webhook.md#before-you-begin)から`docs-di-lab`と`docs-di-emqx`を再利用してください。存在しない場合は、そのセットアップセクションのみを完了してからここに戻ってください。HTTPレシーバーは必要ありません。同じブローカーを使って[RabbitMQ](data-bridge-rabbitmq-receive.md)から続行することも可能です。

このラボのElasticsearchはホストポートを公開していません。EMQXは共有Dockerネットワーク経由でアクセスします。認証は有効のままで、HTTP（TLSなし）はこの使い捨てラボ内のみで使用します。別のデプロイメントでは、すべてのEMQXノードから到達可能なアドレス、認証情報、および必要なTLS設定を使用してください。

<a id="1-prepare-the-destination"></a>

## 宛先の準備

ご自身のコンピューターで以下を実行してください。

```bash
docker run -d --name docs-di-elasticsearch --network docs-di-lab --network-alias elasticsearch -m 2g -e discovery.type=single-node -e xpack.security.enabled=true -e xpack.security.http.ssl.enabled=false -e ELASTIC_PASSWORD=emqx-root-local-demo -e 'ES_JAVA_OPTS=-Xms512m -Xmx512m' docker.elastic.co/elasticsearch/elasticsearch:8.17.5
docker exec docs-di-elasticsearch curl -fsS -u elastic:emqx-root-local-demo http://127.0.0.1:9200/
```

2つ目のコマンドは、`version.number`を含むJSONが返るまで繰り返してください。以下の公開パスワードはこのラボ用の例です。管理者アカウントはインデックスとアプリケーションアカウントの準備にのみ使用してください。

明示的なマッピングを指定して`device_data`を作成します。以下のブロックをコンピューター上で実行してください。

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

レスポンスに`"acknowledged":true`が含まれていることを確認してください。このマッピングはサンプルフィールドを受け入れ、アプリケーションアカウントがインデックススキーマを変更することはできません。

コネクターと検証クエリ用のロールとユーザーを作成します。

```bash
docker exec -i docs-di-elasticsearch curl -fsS -u elastic:emqx-root-local-demo -X PUT http://127.0.0.1:9200/_security/role/docs_di_writer -H 'Content-Type: application/json' --data-binary @- <<'JSON'
{"cluster":["monitor"],"indices":[{"names":["device_data"],"privileges":["create_doc","read"]}]}
JSON
docker exec -i docs-di-elasticsearch curl -fsS -u elastic:emqx-root-local-demo -X POST http://127.0.0.1:9200/_security/user/emqx -H 'Content-Type: application/json' --data-binary @- <<'JSON'
{"password":"emqx-local-demo","roles":["docs_di_writer"]}
JSON
```

`emqx`ユーザーは`device_data`に対してドキュメントの作成と読み取り、およびクラスター監視情報の読み取りのみ可能です。マッピングの変更、ドキュメントの削除、ユーザー管理はできません。既存のリソースに対して同じ名前で作成手順を再実行しないでください。

<a id="2-create-the-connector"></a>

## コネクターの作成

1. **Integration -> Connectors** を開きます。リストが空の場合は **Elasticsearch** を選択します。そうでなければ **Create -> Elasticsearch -> Next** を選択し、以下のように設定します。

   | 設定項目 | 値 |
   | --- | --- |
   | Connector Name | `docs_elasticsearch` |
   | Server | `elasticsearch:9200` |
   | Username | `emqx` |
   | Password | `emqx-local-demo` |
   | TLS | このローカルラボでは無効 |

   ホストとポートは`http://`プレフィックスなしで入力してください。ここで`127.0.0.1`を指定するとEMQXコンテナ自身を指し、Elasticsearchには接続できません。

2. **Test Connectivity** を選択し、成功したら **Create** をクリックします。成功ダイアログで **Back to Connector List** を選択し、コネクターが接続済みであることを確認してください。以下の宛先クエリは認証情報、ドキュメント権限、実際の書き込みを個別にチェックします。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create** を開き、**ID** に `docs_elasticsearch_send` を設定し、SQLを以下に置き換えます。

   ```sql
   SELECT clientid, timestamp AS ts, payload
   FROM "docs/elasticsearch"
   ```

2. **Add Action** を選択し、**Type of Action** を **Elasticsearch** に設定、**Action** は **Create Action** のままにします。シンク名を `docs_elasticsearch_sink` とし、**Connectors** で `docs_elasticsearch` を選択、以下のように設定します。

   | 設定項目 | 値 |
   | --- | --- |
   | Action | **Create** |
   | Index Name | `device_data` |
   | Document ID | 空欄（ElasticsearchがIDを生成） |
   | Document Template | 以下のテンプレート |
   | Overwrite Document | 無効（作成のみのタスクのため） |

   ```text
   {
     "clientid": "${clientid}",
     "ts": ${ts},
     "payload": ${payload}
   }
   ```

   他のフィールドは変更しないでください。アクションフォームで **Create** を選択し、シンクが **Action Outputs** に表示されたことを確認してから、メインのルールページで **Save** を選択します。シンクを作成しただけではルールは保存されません。

   クォートされていない`${payload}`はJSONオブジェクトを挿入します。クォートすると文字列になります。`ts`はMQTTメッセージのミリ秒単位のタイムスタンプで、インデックスの`epoch_millis`マッピングに対応しています。

<a id="4-publish-and-verify"></a>

## パブリッシュと検証

1. ご自身のコンピューターで以下を実行してください。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-elasticsearch-pub -t docs/elasticsearch -m '{"event_id":"elasticsearch-001","temp":21.5,"humidity":41}'
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-elasticsearch-pub -t docs/elasticsearch -m '{"event_id":"elasticsearch-002","temp":22.5,"humidity":42}'
   ```

2. アプリケーションアカウントで以下のクエリを実行します。

   ```bash
   docker exec -i docs-di-elasticsearch curl -fsS -u emqx:emqx-local-demo 'http://127.0.0.1:9200/device_data/_search?pretty' -H 'Content-Type: application/json' --data-binary @- <<'JSON'
   {
     "query": {"terms": {"payload.event_id": ["elasticsearch-001", "elasticsearch-002"]}},
     "sort": [{"ts": "asc"}]
   }
   JSON
   ```

   `hits.total.value` が `2` であることを確認してください。2つの`_source`オブジェクトには一致するイベントIDと温度が含まれ、`clientid`は`docs-elasticsearch-pub`で、`ts`は最近のミリ秒タイムスタンプである必要があります。インデックスのリフレッシュまでに書き込みの検索反映が遅れることがあるため、必要に応じて数秒待って再度クエリを実行してください。

   テストを繰り返す場合は新しいイベントIDを使用してください。生成されたドキュメントIDの場合、同じイベントを再送信すると別のドキュメントが作成されます。ダッシュボードのカウンターは失敗箇所の特定に役立ちますが、宛先ドキュメントの一致が完了確認となります。

## データが見つからない場合

| 症状 | 確認すべき事項 |
| --- | --- |
| コネクターが切断されている | 共有ネットワーク、`elasticsearch:9200`、サーバーの準備状況、TLS設定を確認してください。URLスキームなしのホストとポートを使用してください。 |
| ルールがマッチしない | このブローカーの`docs/elasticsearch`にパブリッシュし、ルールが有効か確認してください。 |
| 書き込みで`401`または`403`が返る | アプリケーションのユーザー名/パスワードと`device_data`に対する`create_doc`権限を確認してください。Document IDを設定する場合は、作成のみの動作を維持するために上書きを無効にしてください。 |
| 書き込みでマッピングエラーが返る | JSONフィールドと数値型が明示的なマッピングと一致しているか確認してください。サンプルアカウントはフィールド追加やマッピング変更ができません。例を拡張する場合は管理者権限でマッピングを意図的に更新してください。 |
| ルールはマッチするが検索結果が空 | シンクのエラー、インデックス名、サンプルID、リフレッシュ遅延を確認してください。数秒後に再度クエリを実行してください。 |

原因を修正後、新しいイベントIDでパブリッシュし、インデックスに反映されていることを確認してください。

## クリーンアップ

`docs_elasticsearch_send`を無効化し、保留中の書き込みを確認してからルールと`docs_elasticsearch_sink`を削除してください。ほかのアクションで使用されていなければ`docs_elasticsearch`も削除します。

上記で作成した使い捨てElasticsearchコンテナが不要になった場合は、以下を実行してください。

```bash
docker rm -f -v docs-di-elasticsearch
```

これによりラボのインデックス、ユーザー、ロールがコンテナとともに削除されます。共有Elasticsearch環境の場合は、管理者にテスト用レコードとリソースのみの削除を依頼してください。次のチュートリアルのために`docs-di-emqx`と`docs-di-lab`は保持し、完全なラボ終了時には[HTTPラボのクリーンアップ](data-bridge-webhook.md#clean-up)を実行してください。

## オプションと動作

**Create**はドキュメントを挿入します。**Update**と**Delete**はDocument IDと異なるアカウント権限が必要です。明示的なIDでCreateする場合、上書き設定により既存ドキュメントの置換可否を制御します。作成のみアカウントでは上書きを無効にし、同じIDの再送信は競合エラーになります。**Upsert**が有効ならUpdateは対象IDが存在しない場合にドキュメントを作成します。

**Index Name**はインデックス名またはインデックスエイリアスを受け入れます。**Index Name**、**Document ID**、**Document Template**はプレースホルダーをサポートします。ドキュメントテンプレートはJSONオブジェクトとしてレンダリングされる必要があります。カスタム**Routing**を設定した場合、更新や削除時にも同じルーティング値を使用してください。

EMQX 6.3.3では、**Max Retries**のデフォルトは`2`で、単一アクションクエリ内の失敗したHTTPリクエストの再試行回数を制御します。アクションバッファは回復可能なエラーを独立して再試行可能です。[配信と障害処理](delivery.md)を参照すると、アック境界、再試行動作、バッファリング、フォールバックアクションについて詳しく説明しています。
