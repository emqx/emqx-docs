---
description: "my-iot-core からメッセージを受信し、そのデータを EMQX の gcp/incoming に再パブリッシュします。"
---

# MQTTでGoogle Cloud Pub/Subメッセージを受信する

`my-iot-core` からメッセージを読み取り、そのデータを EMQX の `gcp/incoming` に再パブリッシュします。

## はじめに

- Google Cloud 上で、テストプロジェクトに `my-iot-core` という名前の Pub/Sub トピックを作成します。パブリッシュするIDはそのトピックにパブリッシュできる必要があり、コンシュームするIDはトピックの確認と、EMQX が使用するサブスクリプションの作成・消費ができる必要があります。
- [サービスアカウントJSON、Workload Identity Federation、またはアタッチされたサービスアカウント](data-bridge-gcp-pubsub-reference.md#authentication)のいずれかを選択します。対象リソースの IAM を設定し、各 EMQX ノードからの HTTPS アウトバウンド通信を許可してください。
- 既存の EMQX Enterprise デプロイメントと、統合管理が可能なダッシュボードアカウントを使用します。[MQTTX CLI](https://mqttx.app/cli)をインストールしてください。ローカルテストコマンドは MQTT リスナーが `127.0.0.1:1883` であることを前提としています。デプロイメントに応じてホスト、TLS、認証情報を変更してください。

<a id="1-create-the-consumer-connector"></a>

## コンシューマーコネクターの作成

**Integration -> Connectors** で、`my-pubsub-consumer` という名前の **Google PubSub Consumer** コネクターを作成します。認証方法を選択し、[認証フィールド](data-bridge-gcp-pubsub-reference.md#authentication)を入力してください。**Test Connectivity** と **Create** を実行します。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターが **Connected** になっていることを確認してください。

<a id="2-add-the-source-to-a-rule"></a>

## ルールにソースを追加する

1. **Integration -> Rules** で `pubsub-to-mqtt` を作成します。
2. **Data Inputs** でデフォルトの MQTT Message 入力を削除し、**Add Input -> Google PubSub Consumer -> Create Source** を選択します。
3. ソース名を `pubsub-in` とし、`my-pubsub-consumer` を選択します。
4. **GCP PubSub Topic** に `my-iot-core` を設定します。最初のテストでは **Maximum Messages to Pull** はデフォルト値のままにしてください。
5. ソースを作成し、SQL が以下のように読めることを確認します。

```sql
SELECT * FROM "$bridges/gcppubsub:pubsub-in"
```

各 Pub/Sub トピックは設定されたトピックマッピング内で一度だけ使用できます。クロスプロジェクトのトピックの場合は完全修飾パスを使用してください。コンシューマーサブスクリプションはサービスアカウントのプロジェクトに残ります。参照されるトピックとサブスクリプションの両方の操作権限を付与してください。

<a id="3-add-republish"></a>

## 再パブリッシュを追加する

**Action Outputs** の下で、**Republish** アクションを追加します。

| フィールド | 値 |
| --- | --- |
| Topic | `gcp/incoming` |
| QoS | `1` |
| Retain | `false` |
| Payload | `${value}` |

ルールを保存します。Pub/Sub には MQTT の QoS フィールドがないため、新しくパブリッシュされる MQTT メッセージには固定の QoS を使用してください。完全なソースレコードを使用したい場合のみ `${value}` の代わりに `${.}` を使用してください。

<a id="4-verify-the-mqtt-message"></a>

## MQTTメッセージの確認

MQTT クライアントマシンで、まずサブスクライブします。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i gcp-check-sub -t gcp/incoming -q 1
```

ソースとサブスクリプションが接続されるのを待ちます。Google Cloud の **Pub/Sub -> Topics -> my-iot-core** で以下をパブリッシュします。

```json
{"test_id":"pubsub-in-001","temperature":25.6}
```

MQTT クライアントが `gcp/incoming` で正確にそのデータを受信することを確認してください。受信できない場合は、ソースのエラー、サービスアカウントの権限、サブスクリプションのバックログ、再パブリッシュのテンプレートを確認してください。テスト中は別のクライアントで EMQX のコンシューマーサブスクリプションからプルしないでください。

## クリーンアップ

MQTT クライアントを停止し、`pubsub-to-mqtt` を無効化してから、そのソースと未使用のコネクターを削除してください。Google Cloud プロジェクト内のテスト用コンシューマーサブスクリプションを削除前に確認してください。EMQX オブジェクトを削除したからといってリモートリソースも削除されるとは限りません。

[ソースのアックとパラメータ](data-bridge-gcp-pubsub-reference.md)および[配信動作](delivery.md)もご参照ください。
