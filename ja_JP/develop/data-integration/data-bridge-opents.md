---
description: "MQTT のメトリックを OpenTSDB に書き込み、そのデータポイントをクエリします。"
---

# MQTT データを OpenTSDB に送信する

MQTT のメトリックを OpenTSDB に書き込み、そのデータポイントをクエリします。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして送信先で確認します。

EMQX Enterprise 6.3.1 が対象です。以下の書き込みとクエリは OpenTSDB 2.4.0 で検証済みです。ローカルのバックエンドはエミュレーション環境の x86 コンテナで動作させました。この検証はサンプルのデータ経路を対象としています。本番プラットフォームや容量の推奨を示すものではありません。

<a id="before-you-begin"></a>

## 前提条件

- 稼働中のEMQX Enterprise環境と、コネクター、ルール、アクション（Sink）を作成できるダッシュボードアカウント。
- **すべてのEMQXノード**から送信先へのネットワークアクセスが可能で、ポート、認証、TLSの要件を満たしていること。`127.0.0.1` は現在のプロセスまたはコンテナを指し、異なるコンテナにアクセスできるのは、同じネットワークネームスペースを共有する場合に限られます。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックにパブリッシュする権限。CLIの例ではポート `1883` の平文ローカルリスナーを使用します。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- テスト専用の送信先、または既存の送信先にテストデータを追加する権限。管理者アカウントでデータベースオブジェクトを作成し、コネクターにはアプリケーションアカウントを使用します。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 送信先の準備

EMQX からアクセス可能な OpenTSDB の HTTP エンドポイントを使用します。`cpu` メトリックとタグポリシーで書き込みが許可されていることを確認します。この例ではペイロードからタイムスタンプを省略する方法に依存せず、ミリ秒単位の EMQX パブリッシュタイムスタンプを明示的にマッピングします。

メトリックの自動作成が無効で `cpu` が存在しない場合は、OpenTSDB の管理者に依頼して事前に作成してください。UID API が有効なテストインスタンスでは、OpenTSDB にアクセス可能なマシンから以下のリクエストを送信します。必要な認証および TLS のオプションを追加してください。

```bash
OPENTSDB_URL=http://127.0.0.1:4242
curl --fail-with-body -X POST "$OPENTSDB_URL/api/uid/assign" \
  -H 'Content-Type: application/json' \
  -d '{"metric":["cpu"],"tagk":["host"]}'
```

割り当てに成功するとメトリックとタグの UID が返されます。すでに割り当て済みの名前の場合、`Name already exists` エントリーを含む HTTP 400 が返されることがあります。この具体的なレスポンスを確認してください。HTTP 400 のすべてを成功として扱わないでください。タグポリシーはテストの `host` の値も許可する必要があります。[OpenTSDB UID API](https://opentsdb.net/docs/build/html/api_http/uid/assign.html) を参照してください。

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **OpenTSDB** を選択し、コネクター名を `docs_opentsdb` に設定します。
3. 接続設定を入力します。

   | フィールド | この手順での値 |
   | --- | --- |
   | Server | OpenTSDB の HTTP エンドポイント。ローカルの例は `http://127.0.0.1:4242` |

4. **Test Connectivity** をクリックします。テストが失敗した場合は[接続テストが失敗した場合のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)に従って再試行します。
5. テストが成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックします。パブリッシュする前に、コネクターのステータスが **Connected** になるまで待ちます。

OpenTSDB への HTTPS 接続では、EMQX 6.3.3 以降 **Enable TLS** によりアウトバウンド TLS を設定できます。サーバー証明書の検証はデフォルトで有効です。エンドポイントがプライベート CA を使用している場合は発行元の CA を指定してください。[外部リソースへのアクセス用 TLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールとSinkの作成

1. **Integration -> Rules -> Create** に移動し、ルール ID を `docs_opentsdb_send` に設定します。
2. 次のルールSQLを入力します。

   ```sql
   SELECT timestamp, payload.metric AS metric, payload.tags AS tags, payload.value AS value
   FROM "t/#"
   ```

3. **Add Action** をクリックし、**OpenTSDB** を選択して新しいアクション (Sink) を作成します。名前を `docs_opentsdb_sink` に設定し、先ほど作成したコネクターを選択します。
4. **Write Data** に 1 件のエントリーを追加します。**Timestamp** を `${timestamp}`、**Metric** を `${metric}`、**Tags** を `${tags}`、**Value** を `${value}` に設定します。Tags には選択されたマップを使用し、JSON を含むリテラル文字列にしないでください。

5. Sinkを作成し、ルールを保存します。ルールのAction OutputsにSinkが表示されていることを確認してください。基本的な書き込みが成功するまでは、任意のフォールバック設定やチューニング設定を変更しないでください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュと検証

1. MQTT クライアントマシンから以下を実行します。`MQTT_HOST` をブローカーのアクセス可能なアドレスに設定し、必要に応じてリスナーの認証および TLS オプションを追加します。

   ```bash
   MQTT_HOST=127.0.0.1
   mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-opentsdb-001 -t t/opents -m '{"metric":"cpu","tags":{"host":"docs-opentsdb-001"},"value":12}'
   ```

2. デプロイメントに必要な認証設定と TLS 設定を使用し、以下の JSON ボディで OpenTSDB の `/api/query` エンドポイントをクエリします。

   ```json
   {"start":"1h-ago","queries":[{"aggregator":"last","metric":"cpu","tags":{"host":"docs-opentsdb-001"}}]}
   ```

   レスポンスに `metric=cpu`、`host=docs-opentsdb-001`、値が `12` の直近のデータポイントが含まれていることを確認します。

   テストを繰り返す場合は、新しい書き込みを以前の結果と取り違えないように異なるサンプルマーカーやテスト値を使用してください。EMQXのルールとSinkの統計は障害箇所の特定に役立ちますが、完了の確認は送信先の結果に基づいて行います。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュがこのブローカーに到達したこと、ルールが有効であること、トピックフィルターとネームスペースがこのクライアントを含むことを確認します。 |
| ルールはマッチするが書き込みが失敗する | Sinkのエラーを確認し、SQLで選択したフィールドをテンプレート変数、送信先オブジェクト名、フィールド型、アカウント権限と照合します。 |
| 送信先固有の確認事項 | 数値とタイムスタンプの単位を確認し、クエリで `cpu` メトリックと一致する host タグを使用します。 |
| クエリが `No such name for 'metrics': 'cpu'` を報告する | ポリシー上必要であればメトリックを作成し、Sink がデータポイントを配信したことを確認してクエリを繰り返します。 |

<a id="clean-up"></a>

## クリーンアップ

テスト用パブリッシャーを停止します。不要になったテストルールを無効化します。Sinkを削除する前に処理待ちリクエストと配信結果を確認し、他のアクションまたはSourceが使用していない場合に限りコネクターを削除してください。送信先のレコードやオブジェクトは、このテストで作成したもので、不要になった場合にのみ削除します。ルールを削除しても、送信先に既に書き込まれたデータは削除されません。

<a id="options-and-behavior"></a>

## オプションと動作

タイムスタンプの単位は OpenTSDB エンドポイントで受け入れられる必要があります。EMQX の `timestamp` はミリ秒単位です。ルール出力と **Write Data** 設定でメトリック名、タグマップ、数値が一致するようにしてください。明示的にインストールされた OpenTSDB サービスを使用します。このタスクでは従来のサードパーティー Docker イメージは不要です。

アックの境界、再試行、重複、バッファー、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。サンプル手順が成功したからといって配信が保証されるわけではありません。本番環境の設定は測定した要件に基づいて選択してください。
