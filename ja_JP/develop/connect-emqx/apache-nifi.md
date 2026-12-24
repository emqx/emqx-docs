# EMQXでApache NiFiを使用する

Apache NiFiをMQTTクライアントとしてEMQXに接続します。この例では、NiFiが`PublishMQTT`を通じてテスト用のFlowFileをパブリッシュし、`ConsumeMQTT`で受信します。双方向の動作は独立したMQTTクライアントで検証します。

## はじめに

- NiFiから到達可能なEMQXブローカーとMQTTリスナーを準備してください。この例では、NiFiとEMQXが同じホスト上で動作し、`tcp://localhost:1883`を使用しています。コンテナやリモート環境の場合は、NiFiから到達可能なブローカーのアドレスを使用してください。
- EMQXで認証が必要な場合は、NiFiクライアントの認証情報を作成してください。認可が有効な場合は、このクライアントに`nifi/demo/logs`へのパブリッシュおよびサブスクライブ権限を付与してください。テスト用クライアントにも同じトピックの使用権限を与えてください。
- スクリーンショットで示したNiFi 2.6.0のセットアップにはJava 21が必要です。`java -version`で確認してください。別のNiFiバージョンを使用する場合は、そのJava要件を確認してください。

## Apache NiFiの起動

1. [Apache NiFiダウンロードページ](https://nifi.apache.org/download/)からバイナリ配布をダウンロードして展開します。古いリリースを使う場合は、同ページのアーカイブリンクを利用してください。
2. 展開したディレクトリから、シングルユーザー認証情報を設定し、NiFiを起動します。パスワードは12文字以上にし、プレースホルダーを置き換えてください。

   ```bash
   ./bin/nifi.sh set-single-user-credentials 'your-nifi-user' 'your-nifi-password'
   ./bin/nifi.sh start
   ```

3. `https://localhost:8443/nifi`を開き、サインインします。リモートインスタンスでループバックのみリッスンしている場合は、SSHトンネルを作成して同じURLにローカルからアクセスしてください。

   ```bash
   ssh -N -L 8443:localhost:8443 your-user@your-nifi-host
   ```

共有環境でのデプロイの場合は、[NiFi管理ガイド](https://nifi.apache.org/nifi-docs/administration-guide.html)に従い、NiFiアクセス時のホスト名に合致する証明書でHTTPSを設定してください。

## MQTTフローの構築

1. キャンバスに**GenerateFlowFile**、[**PublishMQTT**](https://nifi.apache.org/components/org.apache.nifi.processors.mqtt.PublishMQTT/)、[**ConsumeMQTT**](https://nifi.apache.org/components/org.apache.nifi.processors.mqtt.ConsumeMQTT/)、および**LogAttribute**を追加します。
2. **GenerateFlowFile**で、**Data Format**を**Text**、**Unique FlowFiles**を`false`、**Custom Text**を`nifi-generated-test`に設定します。**Scheduling**の**Run Schedule**は`5 sec`に設定し、`success`のリレーションシップを**PublishMQTT**に接続します。
3. 両方のMQTTプロセッサを設定します。

   | 設定項目 | PublishMQTT | ConsumeMQTT |
   | --- | --- | --- |
   | Broker URI | `tcp://localhost:1883` | `tcp://localhost:1883` |
   | Client ID | `nifi-demo-pub` | `nifi-demo-sub` |
   | トピック / トピックフィルター | `nifi/demo/logs` | `nifi/demo/logs` |
   | MQTT仕様バージョン | MQTT 5 | MQTT 5 |
   | QoS（サービス品質） | `1` | `1` |

   リスナーが認証を要求する場合は**Username**と**Password**を入力してください。**ConsumeMQTT**の**Record Reader**は未設定のままにして、元のペイロードを転送します。

4. **ConsumeMQTT**の`Message`リレーションシップを**LogAttribute**に接続し、サンプルメッセージの**Log Payload**を有効にします。このテストフローでは、**PublishMQTT**、**ConsumeMQTT**、**LogAttribute**の未使用リレーションシップは自動終了に設定しています。実運用では失敗を適切なハンドラーにルーティングしてください。

以下のNiFi 2.6.0のスクリーンショットは同じ4つのプロセッサを示しており、パブリッシャーの出力と解析失敗のリレーションシップも**LogAttribute**にルーティングしています。

![GenerateFlowFile、PublishMQTT、ConsumeMQTT、LogAttributeを表示したNiFiキャンバス](./assets/apache_nifi_example.png)

## パブリッシュとサブスクライブの検証

1. **LogAttribute**と**ConsumeMQTT**の**Start**をクリックし、両方が**Running**になっていることを確認します。[MQTTX](https://mqttx.app/)で同じブローカーに接続し、`nifi/demo/logs`をサブスクライブします。
2. **PublishMQTT**を開始し、続けて**GenerateFlowFile**を開始します。MQTTXで`nifi-generated-test`が受信されることを確認してください。
3. MQTTXから同じトピックに`mqttx-to-nifi-test`をパブリッシュします。**ConsumeMQTT**がFlowFileを生成し、`logs/nifi-app.log`に異なるペイロード`mqttx-to-nifi-test`が記録されていることを確認してください。テスト完了後は**GenerateFlowFile**を停止してください。

## TLS経由でNiFiをEMQXに接続する

`ssl://broker.example.com:8883`のようなTLSリスナーを使用する場合は、両方のMQTTプロセッサで共有の**SSL Context Service**を設定します。NiFiは`tcp`、`ssl`、`ws`、`wss`のブローカーURIスキームをサポートしており、使用するEMQXリスナーが対応するスキームを選択してください。

1. EMQXサーバー証明書を署名したCA証明書を取得し、NiFiホスト上のJKSトラストストアにインポートします。

   ```bash
   keytool -importcert -alias emqx-ca -file emqx-ca.crt \
     -keystore truststore.jks -storetype JKS
   ```

2. **StandardRestrictedSSLContextService**を作成し、**Truststore Filename**、**Truststore Password**、**Truststore Type**（`JKS`）を設定します。NiFiが読み取れるパスを指定し、サービスを有効化してください。
3. 両方のMQTTプロセッサの**SSL Context Service**にこのサービスを選択し、**Broker URI**を更新します。サーバー証明書に合致するブローカーホスト名を使用してください。リスナーが相互TLSを要求する場合は、サービスのキーストア設定でクライアント証明書と秘密鍵も設定してください。
