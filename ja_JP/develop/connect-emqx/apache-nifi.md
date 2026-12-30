# Apache NiFi を EMQX と連携する

Apache NiFi を MQTT クライアントとして EMQX に接続します。この例では、NiFi が `PublishMQTT` を介してテスト用 FlowFile をパブリッシュし、`ConsumeMQTT` を介して受信します。独立した MQTT クライアントで両方向の動作を検証します。

<a id="before-you-begin"></a>

## 前提条件

- 稼働中の EMQX ブローカーと、NiFi からアクセス可能な MQTT リスナーを準備します。この例では NiFi と EMQX が同じホスト上で稼働しているため、`tcp://localhost:1883` を使用します。コンテナやリモート環境の場合は、NiFi からアクセス可能なブローカーのアドレスを使用してください。
- EMQX で認証が必要な場合は、NiFi クライアントの認証情報を作成します。認可が有効な場合は、このクライアントに `nifi/demo/logs` へのパブリッシュとサブスクライブを許可してください。テスト用クライアントにも同じトピックの使用権限を付与します。
- スクリーンショットに示す NiFi 2.6.0 の環境には Java 21 をインストールし、`java -version` で確認してください。別の NiFi バージョンを使用する場合は、その Java 要件を確認します。

<a id="start-apache-nifi"></a>

## Apache NiFi を起動する

1. [Apache NiFi ダウンロードページ](https://nifi.apache.org/download/)からバイナリ配布ファイルをダウンロードし、展開します。以前のリリースを使用する場合は、そのページにリンクされているアーカイブを使用します。
2. 展開したディレクトリからシングルユーザーの認証情報を設定し、NiFi を起動します。12 文字以上のパスワードを使用し、両方のプレースホルダーの値を置き換えてください。

   ```bash
   ./bin/nifi.sh set-single-user-credentials 'your-nifi-user' 'your-nifi-password'
   ./bin/nifi.sh start
   ```

3. `https://localhost:8443/nifi` を開いてログインします。ループバックでリッスンするリモートインスタンスの場合は SSH トンネルを使用し、ローカルで同じ URL を開きます。

   ```bash
   ssh -N -L 8443:localhost:8443 your-user@your-nifi-host
   ```

共有環境の場合は、[NiFi 管理ガイド](https://nifi.apache.org/nifi-docs/administration-guide.html)に従い、NiFi へのアクセスに使用するホスト名と一致する証明書で HTTPS を設定してください。

<a id="build-the-mqtt-flow"></a>

## MQTT フローを構築する

1. **GenerateFlowFile**、[**PublishMQTT**](https://nifi.apache.org/components/org.apache.nifi.processors.mqtt.PublishMQTT/)、[**ConsumeMQTT**](https://nifi.apache.org/components/org.apache.nifi.processors.mqtt.ConsumeMQTT/)、**LogAttribute** をキャンバスに追加します。
2. **GenerateFlowFile** で **Data Format** に **Text**、**Unique FlowFiles** に `false`、**Custom Text** に `nifi-generated-test` を設定します。**Scheduling** の **Run Schedule** に `5 sec` を設定します。その `success` リレーションシップを **PublishMQTT** に接続します。
3. 両方の MQTT プロセッサーを設定します。

   | 設定 | PublishMQTT | ConsumeMQTT |
   | --- | --- | --- |
   | Broker URI | `tcp://localhost:1883` | `tcp://localhost:1883` |
   | Client ID | `nifi-demo-pub` | `nifi-demo-sub` |
   | Topic / Topic Filter | `nifi/demo/logs` | `nifi/demo/logs` |
   | MQTT Specification Version | MQTT 5 | MQTT 5 |
   | Quality of Service (QoS) | `1` | `1` |

   リスナーで必要な場合は **Username** と **Password** を入力します。元のペイロードを転送するため、**ConsumeMQTT** の **Record Reader** は未設定のままにします。

4. **ConsumeMQTT** の `Message` リレーションシップを **LogAttribute** に接続し、サンプルメッセージに対して **Log Payload** を有効にします。このテストフローでは、**PublishMQTT**、**ConsumeMQTT**、**LogAttribute** の未使用リレーションシップを自動終了するように設定します。本番フローでは、失敗を適切なハンドラーにルーティングしてください。

以下の NiFi 2.6.0 のスクリーンショットには同じ 4 つのプロセッサーが表示されています。さらにパブリッシャーの出力と解析失敗のリレーションシップが **LogAttribute** にルーティングされています。

![GenerateFlowFile、PublishMQTT、ConsumeMQTT、LogAttribute を配置した NiFi キャンバス](./assets/apache_nifi_example.png)

<a id="verify-publishing-and-subscribing"></a>

## パブリッシュとサブスクライブを検証する

1. **LogAttribute** と **ConsumeMQTT** の **Start** をクリックし、両方が **Running** であることを確認します。[MQTTX](https://mqttx.app/) で同じブローカーに接続し、`nifi/demo/logs` をサブスクライブします。
2. **PublishMQTT** を起動し、次に **GenerateFlowFile** を起動します。MQTTX が `nifi-generated-test` を受信することを確認します。
3. MQTTX から同じトピックに `mqttx-to-nifi-test` をパブリッシュします。**ConsumeMQTT** が FlowFile を生成すること、および `logs/nifi-app.log` に別のペイロード `mqttx-to-nifi-test` が含まれることを確認します。テストが完了したら **GenerateFlowFile** を停止します。

<a id="connect-nifi-to-emqx-over-tls"></a>

## NiFi を TLS 経由で EMQX に接続する

`ssl://broker.example.com:8883` などの TLS リスナーの場合は、両方の MQTT プロセッサーで共有の **SSL Context Service** を設定します。NiFi はブローカー URI の `tcp`、`ssl`、`ws`、`wss` スキームをサポートします。選択した EMQX リスナーに対応するスキームを使用してください。

1. EMQX のサーバー証明書に署名した CA 証明書を取得します。NiFi ホストの JKS トラストストアにインポートします。

   ```bash
   keytool -importcert -alias emqx-ca -file emqx-ca.crt \
     -keystore truststore.jks -storetype JKS
   ```

2. **StandardRestrictedSSLContextService** を作成し、**Truststore Filename**、**Truststore Password**、**Truststore Type**（`JKS`）を設定します。NiFi が読み取れるパスを使用し、サービスを有効にします。
3. 両方の MQTT プロセッサーの **SSL Context Service** で、このサービスを選択し、**Broker URI** を更新します。サーバー証明書と一致するブローカーのホスト名を使用してください。リスナーで相互 TLS が必要な場合は、サービスのキーストア設定でクライアント証明書と秘密鍵も設定します。
