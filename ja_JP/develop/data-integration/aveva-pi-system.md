# MQTTデータをAVEVA PIシステムに送信する

HTTPサーバーシンクを使用して、MQTTテレメトリをPI Web APIにOpen Message Format（OMF）データとして送信します。ルールは測定値を抽出し、そのタイムスタンプをフォーマットします。PI Web APIは値をPI Data Archiveに書き込みます。

すでにSparkplugデータを収集するためにPI Connector for MQTTを使用している場合は、[Connect PI Connector for MQTT to EMQX](../connect-emqx/aveva-pi-system.md)を参照してください。

## はじめに

- OMFサービスが有効化され、対象のAFデータベースおよびPI Data Archive向けに設定されたPI Web APIインスタンスを準備してください。この例ではOMF 1.2とHTTPS経由のBasic認証を使用しています。どちらもデプロイメントで有効になっていることを確認してください。
- OMFタイプおよびコンテナの登録と値の書き込み権限を持つPI Web APIアカウントを使用してください。本番環境では、シンクが継続的な書き込みに必要な権限のみを付与してください。
- すべてのEMQXノードがPI Web APIにアクセスでき、TLS証明書を信頼していることを確認してください。
- MQTTクライアント（例：MQTTX CLI）と`sensors/pi`へのパブリッシュ権限を準備してください。

## OMFタイプとコンテナの登録

数値測定値とタイムスタンプを定義するTypeメッセージを送信し、その測定値の送信先を登録するContainerメッセージを送信します。Dataメッセージを送信する前に一度だけ登録してください。例のホスト名とユーザー名は置き換えてください。Curlはアカウントのパスワードを求めます。PI Web APIがプライベートCAを使用している場合は、curlコマンドに`--cacert /path/to/ca.pem`を追加してください。

```bash
PI_OMF_URL='https://pi-web-api.example.com/piwebapi/omf'
PI_USER='pi-writer'

send_omf() {
  curl --fail-with-body --user "$PI_USER" --request POST "$PI_OMF_URL" \
    --header 'Content-Type: application/json' \
    --header 'X-Requested-With: XMLHttpRequest' \
    --header 'omfversion: 1.2' \
    --header 'action: create' \
    --header 'messageformat: json' \
    --header "messagetype: $1" \
    --data "$2"
}

send_omf type '[{"id":"emqx-sensor-type","classification":"dynamic","type":"object","properties":{"timestamp":{"type":"string","format":"date-time","isindex":true},"value":{"type":"number"}}}]'
send_omf container '[{"id":"sensor-001-temperature","typeid":"emqx-sensor-type"}]'
```

続行する前に、各リクエストのHTTPステータスとレスポンスボディを確認してください。PI Web APIがOMF処理エラーを報告した場合は、Dataメッセージを送信する前に解決してください。PI System Explorerで、タイプと`sensor-001-temperature`の送信先が作成されていることを確認してください。[AVEVAのOMFタイプ例](https://docs.aveva.com/bundle/omf-with-pi-web-api/page/1017370.html)および[OMFイベントレスポンス](https://docs.aveva.com/bundle/omf-with-pi-web-api/page/1016901.html)も参照してください。

## HTTPコネクターの作成

1. EMQXダッシュボードで、**Integration** -> **Connectors**に移動し、**Create**をクリックして**HTTP Server**を選択します。
2. コネクター名を`aveva_pi_connector`に設定し、**URL**にPI Web APIのベースアドレス（例：`https://pi-web-api.example.com`）を入力します。
3. TLSを有効にし、必要に応じて信頼済みCAを設定します。**Headers**に`Authorization`を追加し、値を`Basic <base64-encoded-credentials>`に設定します。ここでエンコードされた値はPI Web APIアカウントの`username:password`です。
4. **Test Connectivity**をクリックし、テストが成功したら**Create**をクリックします。**Created Successfully**ダイアログで**Back to Connector List**をクリックし、コネクターが**Connected**になっていることを確認します。

## ルールとシンクの作成

1. **Integration** -> **Rules**に移動し、以下のSQLでルールを作成します。EMQXのミリ秒タイムスタンプをUTCの日時文字列に変換し、登録済みのコンテナに限定しています。

   ```sql
   SELECT
     payload.sensor_id AS container_id,
     payload.value AS value,
     format_date('millisecond', 'Z', '%Y-%m-%dT%H:%M:%S.%3N%:z', timestamp) AS observed_at
   FROM "sensors/pi"
   WHERE payload.sensor_id = 'sensor-001-temperature' AND is_num(payload.value)
   ```

2. **HTTP Server**アクションを追加し、`aveva_pi_connector`を選択します。**Method**を`POST`に、**URL Path**を`/piwebapi/omf`に設定します。
3. リクエストヘッダーを設定します。

   | Header              | Value             |
   | ------------------- | ----------------- |
   | `Content-Type`      | `application/json` |
   | `X-Requested-With`  | `XMLHttpRequest`  |
   | `omfversion`        | `1.2`             |
   | `action`            | `create`          |
   | `messageformat`     | `json`            |
   | `messagetype`       | `data`            |

4. **Body**に以下のテンプレートを設定し、シンクを作成してルールを保存します。

   ```json
   [{"containerid":"${container_id}","values":[{"timestamp":"${observed_at}","value":${value}}]}]
   ```

## パブリッシュと検証

サンプルメッセージをパブリッシュします。ブローカーのアドレス、ポート、TLS、認証オプションはデプロイメントに合わせて調整してください。

```bash
mqttx pub -h localhost -p 1883 -t sensors/pi \
  -m '{"sensor_id":"sensor-001-temperature","value":23.5}'
```

PI System Explorer、PI Vision、またはPI DataLinkで、`sensor-001-temperature`に関連付けられたPIポイントに新しい値`23.5`と期待されるUTCタイムスタンプがあることを確認してください。値が表示されない場合は、ルールとシンクの統計情報、OMFレスポンス、PI Web APIに登録されたコンテナIDを確認してください。

## 統合の適応

- 追加のセンサーをルーティングするには、それらのコンテナを登録し、対応するコンテナIDと数値値を選択するようルールを調整してください。メッセージあたり複数の読み取り値がある場合は、別々のルールを使うか、複数のエントリを含むDataメッセージを構築してください。
- デバイスからの測定時刻を使用する場合は、ブローカーのタイムスタンプの代わりにペイロード内の検証済みISO 8601タイムスタンプを使用してください。
- リクエスト構築については[HTTPリクエストテンプレート](data-bridge-webhook.md#build-requests-from-rule-results)、リトライ、バッファリング、フォールバック処理については[配信と障害処理](delivery.md)を参照してください。
