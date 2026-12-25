# MQTTデータをAVEVA PI Systemに送信する

HTTP Server Sinkを使用してMQTTテレメトリをOpen Message Format（OMF）データとしてPI Web APIに送信します。ルールで測定値を抽出し、タイムスタンプの形式を整えます。PI Web APIは値をPI Data Archiveに書き込みます。

既にPI Connector for MQTTを使用してSparkplugデータを収集している場合は、[PI Connector for MQTTをEMQXに接続する](../connect-emqx/aveva-pi-system.md)を参照してください。

<a id="before-you-begin"></a>

## 前提条件

- OMF Servicesが有効になっており、対象のAFデータベースとPI Data Archiveが設定されているPI Web APIインスタンスを準備します。この例ではOMF 1.2とHTTPS経由のBasic認証を使用します。実際の環境で両方が有効であることを確認してください。
- OMFのタイプとコンテナを登録し、値を書き込む権限を持つPI Web APIアカウントを使用します。本番環境では、Sinkが使用するアカウントに継続的な書き込みに必要な権限のみを付与してください。
- すべてのEMQXノードからPI Web APIにアクセス可能であり、そのTLS証明書を信頼していることを確認してください。
- MQTTX CLIなどのMQTTクライアントと、`sensors/pi` にパブリッシュする権限を準備します。

<a id="register-the-omf-type-and-container"></a>

## OMFタイプとコンテナの登録

Typeメッセージを送信してタイムスタンプ付きの数値測定値を定義し、Containerメッセージを送信してその測定値の書き込み先を登録します。Dataメッセージの送信前に一度登録してください。例のホスト名とユーザー名を実際の値に置き換えます。Curlからアカウントのパスワードの入力を求められます。PI Web APIがプライベートCAを使用する場合は、curlコマンドに `--cacert /path/to/ca.pem` を追加します。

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

続行する前に、各リクエストのHTTPステータスとレスポンスボディを確認してください。PI Web APIがOMF処理エラーを報告した場合は、Dataメッセージを送信する前に解消します。PI System Explorerで、タイプと `sensor-001-temperature` の書き込み先が作成されていることを確認してください。[AVEVAのOMF Typeの例](https://docs.aveva.com/bundle/omf-with-pi-web-api/page/1017370.html)および[OMFイベントの応答](https://docs.aveva.com/bundle/omf-with-pi-web-api/page/1016901.html)を参照してください。

<a id="create-the-http-connector"></a>

## HTTPコネクターの作成

1. EMQXダッシュボードで **Integration** -> **Connectors** に移動し、**Create** をクリックして **HTTP Server** を選択します。
2. コネクター名を `aveva_pi_connector` に設定します。**URL** には `https://pi-web-api.example.com` などのPI Web APIのベースアドレスを設定します。
3. TLSを有効にし、必要に応じて信頼済みCAを設定します。**Headers** で `Authorization` を追加し、値に `Basic <base64-encoded-credentials>` を指定します。エンコードする値はPI Web APIアカウントの `username:password` です。
4. **Test Connectivity** をクリックします。テストに成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="create-the-rule-and-sink"></a>

## ルールとSinkの作成

1. **Integration** -> **Rules** に移動し、以下のSQLを使用してルールを作成します。このSQLはEMQXのミリ秒単位のタイムスタンプをUTCの日付時刻文字列に変換し、この例の対象を登録済みコンテナに限定します。

   ```sql
   SELECT
     payload.sensor_id AS container_id,
     payload.value AS value,
     format_date('millisecond', 'Z', '%Y-%m-%dT%H:%M:%S.%3N%:z', timestamp) AS observed_at
   FROM "sensors/pi"
   WHERE payload.sensor_id = 'sensor-001-temperature' AND is_num(payload.value)
   ```

2. **HTTP Server** アクションを追加し、`aveva_pi_connector` を選択します。**Method** を `POST`、**URL Path** を `/piwebapi/omf` に設定します。
3. リクエストヘッダーを設定します。

   | ヘッダー | 値 |
   | --- | --- |
   | `Content-Type` | `application/json` |
   | `X-Requested-With` | `XMLHttpRequest` |
   | `omfversion` | `1.2` |
   | `action` | `create` |
   | `messageformat` | `json` |
   | `messagetype` | `data` |

4. **Body** に以下のテンプレートを設定し、Sinkを作成してルールを保存します。

   ```json
   [{"containerid":"${container_id}","values":[{"timestamp":"${observed_at}","value":${value}}]}]
   ```

<a id="publish-and-verify"></a>

## パブリッシュと検証

サンプルメッセージをパブリッシュします。環境に合わせてブローカーのアドレス、ポート、TLS、認証オプションを調整してください。

```bash
mqttx pub -h localhost -p 1883 -t sensors/pi \
  -m '{"sensor_id":"sensor-001-temperature","value":23.5}'
```

PI System Explorer、PI Vision、またはPI DataLinkで、`sensor-001-temperature` に関連付けられたPIポイントに期待されるUTCタイムスタンプと新しい値 `23.5` が記録されていることを確認します。値がない場合はルールとSinkの統計、OMFレスポンス、PI Web APIに登録されたコンテナIDを確認してください。

<a id="adapt-the-integration"></a>

## データ統合の応用

- センサーを追加してデータをルーティングするには、対応するコンテナを登録し、コンテナIDと数値を選択するようルールを調整します。1つのメッセージに複数の測定値がある場合は、ルールを分けるか、複数のエントリを含むDataメッセージを作成します。
- デバイスで測定した時刻を使用する場合は、ブローカーのタイムスタンプの代わりにペイロード内の検証済みISO 8601タイムスタンプを使用します。
- リクエストの構築については[HTTPリクエストテンプレート](data-bridge-webhook.md#build-requests-from-rule-results)、再試行、バッファリング、フォールバックアクションについては[配信と障害処理](delivery.md)を参照してください。
